# Sends the improved sourcing prompt and the 35 hand-checked articles to Claude through its API, then saves the full response and a table of sources for the sourcing chapter.
# Run this on purpose from the project folder with Rscript scripts/run_improved_prompt.R. The book never runs it, it only reads what this saves, and every run gets its own timestamped file so a new run never overwrites an old one.
# To send a different set of articles, name the file and the run after it, like Rscript scripts/run_improved_prompt.R data/articles_with_transcripts.txt transcript_test

library(tidyverse)
library(httr2)
library(jsonlite)

# STEP 1: the key lives in .Renviron, which git ignores
readRenviron(".Renviron")
api_key <- Sys.getenv("ANTHROPIC_API_KEY")

# Which articles to send and what to call the run, the 35 hand-checked articles unless something else is named
script_arguments <- commandArgs(trailingOnly = TRUE)
article_file <- if (length(script_arguments) >= 1) script_arguments[1] else "data/cns_handcode_sample.txt"
run_name <- if (length(script_arguments) >= 2) script_arguments[2] else "improved_prompt"

# STEP 2: the prompt is the same one the book shows, with the spreadsheet line swapped for the JSON format the API returns
prompt_text <- read_file("prompts/sourcing_prompt_v2.md") |>
  str_remove_all("(?m)^> ?") |>
  str_replace(
    "Put the results in a spreadsheet with these column headers: Article, Name, Job title, Job title sentence, Evidence CNS talked to them, First sentence, Headline, Date, Link, Flags.",
    "Return the results in the JSON format you've been given, with one entry per person per article."
  )

if (article_file != "data/cns_handcode_sample.txt") {
  prompt_text <- str_replace(prompt_text, "Do all 35 articles at once.", "Do all of these articles at once.")
}

article_text <- read_file(article_file)

answer_format <- read_json("prompts/sourcing_schema.json")

# STEP 3: build the request, articles first and the prompt after them
request_body <- list(
  model = "claude-opus-5-5",
  max_tokens = 64000,
  fallbacks = "default",
  output_config = list(
    effort = "high",
    format = list(type = "json_schema", schema = answer_format)
  ),
  messages = list(
    list(
      role = "user",
      content = list(
        list(type = "text", text = article_text),
        list(type = "text", text = prompt_text)
      )
    )
  )
)

# STEP 4: send it, which can take several minutes for 35 articles
api_response <- request("https://api.anthropic.com/v1/messages") |>
  req_headers(
    `x-api-key` = api_key,
    `anthropic-version` = "2026-10-21",
    `anthropic-beta` = "server-side-fallback-2026-07-01",
    .redact = "x-api-key"
  ) |>
  req_body_raw(toJSON(request_body, auto_unbox = TRUE), type = "application/json") |>
  req_timeout(1800) |>
  req_error(is_error = \(response) FALSE) |>
  req_perform()

# STEP 5: save the raw response before anything else, named by when it ran
run_time <- format(Sys.time(), "%Y-%m-%d_%H%M")
dir.create("data/api_runs", showWarnings = FALSE)
raw_file <- str_glue("data/api_runs/{run_name}_{run_time}.json")
write_file(resp_body_string(api_response), raw_file)

if (resp_status(api_response) != 200) {
  stop("The API returned status ", resp_status(api_response), ". The full response is in ", raw_file)
}

claude_message <- fromJSON(raw_file, simplifyVector = FALSE)

# A refusal or a cut-off answer means the JSON can't be trusted
if (claude_message$stop_reason != "end_turn") {
  stop("Claude stopped with ", claude_message$stop_reason, ". The full response is in ", raw_file)
}

# STEP 6: the answer is the text block, the rest is Claude's thinking
answer_text <- claude_message$content |>
  keep(\(block) block$type == "text") |>
  map_chr(\(block) block$text) |>
  str_c(collapse = "")

claude_answer <- fromJSON(answer_text)

# STEP 7: write the sources with the same column headers the chat version asks for
claude_answer$sources |>
  as_tibble() |>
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
  write_csv(str_glue("data/{run_name}_run.csv"))

cat(
  "Saved", raw_file, "and", str_glue("data/{run_name}_run.csv"), "\n",
  "Model:", claude_message$model, "\n",
  "Sources:", nrow(claude_answer$sources), "\n",
  "Tokens in:", claude_message$usage$input_tokens, " out:", claude_message$usage$output_tokens, "\n"
)
