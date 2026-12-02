# Sends the improved sourcing prompt to a model running on this computer through Ollama, one article at a time, and saves every answer plus a table of sources for the sourcing chapter.
# Nothing here leaves the machine, which is the whole point of the local version. Run it on purpose from the project folder with Rscript scripts/run_local_model.R, optionally followed by a model name and no-thinking; the book only reads what this saves.
# Gemma 4 got stuck thinking in circles on the first article and never answered, so it runs with thinking off, like Rscript scripts/run_local_model.R gemma4:12b no-thinking

library(tidyverse)
library(httr2)
library(jsonlite)

# STEP 1: which local model to use, qwen3.5:9b unless another one is named, and whether it gets to think before answering
script_arguments <- commandArgs(trailingOnly = TRUE)
local_model <- if (length(script_arguments) > 0) script_arguments[1] else "qwen3.5:9b"
let_model_think <- !(length(script_arguments) > 1 && script_arguments[2] == "no-thinking")

# A cap on how much the model can write for one article, since a stuck model will otherwise keep going until the request times out
most_tokens_per_answer <- 16000
most_tries_per_article <- 3

# STEP 2: the same prompt as the Claude run, reworded where it talks about the whole file or the spreadsheet
prompt_text <- read_file("prompts/sourcing_prompt_v2.md") |>
  str_remove_all("(?m)^> ?") |>
  str_replace("with this file of CNS articles", "with this CNS article") |>
  str_replace(
    "Put the results in a spreadsheet with these column headers: Article, Name, Job title, Job title sentence, Evidence CNS talked to them, First sentence, Headline, Date, Link, Flags.",
    "Return the results in the JSON format you've been given, with one entry per person."
  ) |>
  str_replace("Do all 35 articles at once.", "This is one article, so only list people from it.")

answer_format <- read_json("prompts/sourcing_schema.json")

# STEP 3: split the 35-article file into one piece per article, keeping each article's header so the model sees its number
article_file_text <- read_file("data/cns_handcode_sample.txt")

articles_to_send <- tibble(
  article = str_match_all(article_file_text, "=== ARTICLE (\\d+) ===")[[1]][, 2] |>
    as.numeric(),
  text = str_split(article_file_text, "(?==== ARTICLE \\d+ ===)")[[1]][-1]
)

# STEP 4: one call to the local model for one article
ask_local_model <- function(article_text) {
  request("http://localhost:11434/api/chat") |>
    req_body_raw(
      toJSON(
        list(
          model = local_model,
          stream = FALSE,
          think = let_model_think,
          format = answer_format,
          options = list(num_ctx = 16384, num_predict = most_tokens_per_answer),
          messages = list(
            list(role = "user", content = str_c(article_text, "\n\n", prompt_text))
          )
        ),
        auto_unbox = TRUE
      ),
      type = "application/json"
    ) |>
    req_timeout(1800) |>
    req_perform()
}

# STEP 5: send every article and save each raw answer, in a folder named for the model and when it ran
model_folder_name <- str_replace_all(local_model, "[:/]", "-")

# A run that got cut off has no sources.csv yet, so pick that folder back up instead of starting over
unfinished_runs <- Sys.glob(str_glue("data/local_runs/{model_folder_name}_*")) |>
  keep(\(folder) !file.exists(file.path(folder, "sources.csv")))

run_folder <- if (length(unfinished_runs) > 0) {
  last(sort(unfinished_runs))
} else {
  str_glue("data/local_runs/{model_folder_name}_{format(Sys.time(), '%Y-%m-%d_%H%M')}")
}

dir.create(run_folder, recursive = TRUE, showWarnings = FALSE)

# Save the settings next to the answers so anyone reading them knows how the model was run
write_json(
  list(model = local_model, thinking = let_model_think, most_tokens_per_answer = most_tokens_per_answer, most_tries_per_article = most_tries_per_article),
  file.path(run_folder, "settings.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

for (article_number in articles_to_send$article) {
  answer_file <- str_glue("{run_folder}/article_{article_number}.json")

  if (file.exists(answer_file)) {
    next
  }

  started <- Sys.time()

  # If the model hits the cap, it was repeating itself, so ask again, and keep a record of how many tries each article took
  for (try_number in seq_len(most_tries_per_article)) {
    local_response <- articles_to_send |>
      filter(article == article_number) |>
      pull(text) |>
      ask_local_model()

    if (resp_body_json(local_response)$done_reason != "length") {
      break
    }
  }

  write_file(resp_body_string(local_response), answer_file)

  write_csv(
    tibble(article = article_number, tries = try_number, finished = resp_body_json(local_response)$done_reason != "length"),
    file.path(run_folder, "tries.csv"),
    append = file.exists(file.path(run_folder, "tries.csv"))
  )

  cat("Article", article_number, "took", round(as.numeric(difftime(Sys.time(), started, units = "secs"))), "seconds and", try_number, "tries\n")
}

# STEP 6: pull the sources out of every saved answer and write them with the same column headers as the Claude run
read_local_answer <- function(answer_file) {
  # An answer that got cut off at the cap isn't finished JSON, so it counts as no answer for that article
  local_answer <- tryCatch(
    fromJSON(answer_file)$message$content |>
      fromJSON(),
    error = \(problem) list(sources = NULL)
  )

  if (length(local_answer$sources) == 0) {
    return(tibble())
  }

  local_answer$sources |>
    as_tibble() |>
    # The article number comes from the file name, not from the model, in case it gets the number wrong
    mutate(article = parse_number(basename(answer_file)))
}

local_sources <- list.files(run_folder, pattern = "^article_.*json$", full.names = TRUE) |>
  map(read_local_answer) |>
  list_rbind()

local_sources |>
  transmute(
    Article = article,
    Name = name,
    `Job title` = job_title,
    `Job title sentence` = job_title_sentence,
    `Evidence CNS talked to them` = evidence,
    `First sentence` = first_sentence,
    Headline = headline,
    Date = date,
    Link = link,
    Flags = flags
  ) |>
  write_csv(str_glue("{run_folder}/sources.csv"))

cat("Saved", nrow(local_sources), "sources to", str_glue("{run_folder}/sources.csv"), "\n")
