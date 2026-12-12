# Scores every sourcing run against my hand-coded answer key and checks the models' copying against the story text.
# The sourcing chapter runs this when the guide is built, so every number in the chapter comes from these files. It never calls a model, it only reads answers that were already saved.

library(tidyverse)
library(readxl)

# STEP 1: my hand-coded sources and the 35 articles they come from
original_hand_coded_sources <- read_excel("data/cns_handcode_sheet.xlsx", sheet = "Sources") |>
  rename(
    article = `Article number`,
    name = `Full name`,
    title = `Job title or description (exact)`,
    how = `How they show up`,
    sentence = `First sentence they're named (exact)`
  )

# Sources I added after going back to a video, with the reason for each, kept separate so the original key stays as I first coded it
hand_code_corrections <- read_csv("data/hand_code_corrections.csv", show_col_types = FALSE)

hand_coded_sources <- original_hand_coded_sources |>
  bind_rows(hand_code_corrections |> select(article, name, title, how, sentence))

hand_coded_articles <- read_excel("data/cns_handcode_sheet.xlsx", sheet = "Articles")

# STEP 2: the second chat run's spreadsheet, renamed to match
second_run_sources <- read_excel("data/claude_35_article_run.xlsx", sheet = "Sources") |>
  rename(
    article = `Article #`,
    name = `Full name (as first named)`,
    title = `Title / description at first naming (exact)`,
    how = `How they appear`,
    sentence = `Sentence where first named (exact)`
  )

# STEP 3: helpers for cleaning names and grouping the "how" labels
clean_text <- function(text) {
  text |>
    str_replace_all("[‘’]", "'") |>
    str_replace_all("[“”]", '"') |>
    str_squish() |>
    replace_na("")
}

# Anything after a comma is a title, like "Sen. Chris Van Hollen, D-Md.", so it comes off before taking the last word
last_name <- function(name) {
  name |>
    clean_text() |>
    str_remove(",.*$") |>
    str_to_lower() |>
    str_remove_all("[^a-z\\- ]") |>
    word(-1)
}

# The order matters here: a label like "Interviewed by CNS; Spoke at public event" counts as interviewed
how_group <- function(label) {
  label <- str_to_lower(clean_text(label))
  case_when(
    str_detect(label, "declin") ~ "declined",
    str_detect(label, "interview") ~ "interviewed",
    str_detect(label, "event|hearing") ~ "event or hearing",
    str_detect(label, "statement") ~ "statement",
    str_detect(label, "document|outlet") ~ "document or outlet",
    label == "" ~ "(blank)",
    TRUE ~ label
  )
}

# STEP 4: give every row an id so each of Claude's rows gets used only once
hand_coded_people <- hand_coded_sources |>
  mutate(
    hand_id = row_number(),
    clean_name = str_to_lower(clean_text(name)),
    last = last_name(name)
  )

second_run_people <- second_run_sources |>
  mutate(
    claude_id = row_number(),
    clean_name = str_to_lower(clean_text(name)),
    last = last_name(name)
  )

# STEP 5: match a model's list to my key, first on full name within the same article, then on last name for whoever is left
match_to_my_key <- function(claude_people) {
  exact_name_matches <- hand_coded_people |>
    inner_join(
      claude_people |> select(article, clean_name, claude_id),
      by = c("article", "clean_name")
    ) |>
    distinct(hand_id, .keep_all = TRUE) |>
    mutate(matched_on = "full name")

  last_name_matches <- hand_coded_people |>
    filter(!hand_id %in% exact_name_matches$hand_id) |>
    inner_join(
      claude_people |>
        filter(!claude_id %in% exact_name_matches$claude_id) |>
        select(article, last, claude_id),
      by = c("article", "last")
    ) |>
    distinct(hand_id, .keep_all = TRUE) |>
    mutate(matched_on = "last name")

  bind_rows(exact_name_matches, last_name_matches)
}

# STEP 6: score the second chat run, which used my first prompt
matched_people <- match_to_my_key(second_run_people)

missed_by_claude <- hand_coded_people |>
  filter(!hand_id %in% matched_people$hand_id) |>
  select(article, name, how)

extra_from_claude <- second_run_people |>
  filter(!claude_id %in% matched_people$claude_id) |>
  mutate(
    how_grouped = how_group(how),
    why_extra = if_else(
      how_grouped %in% c("event or hearing", "document or outlet"),
      "event or document quote, which my rule leaves out",
      "judgment call"
    )
  )

judgment_calls <- extra_from_claude |>
  filter(why_extra == "judgment call") |>
  select(article, name, how)

# STEP 7: split the 35-article file back into one row per article
article_file_text <- read_file("data/cns_handcode_sample.txt")

hand_coded_article_text <- tibble(
  article = str_match_all(article_file_text, "=== ARTICLE (\\d+) ===")[[1]][, 2] |>
    as.numeric(),
  body = str_split(article_file_text, "=== ARTICLE \\d+ ===\n")[[1]][-1]
) |>
  mutate(body = clean_text(body))

# STEP 8: is each name and sentence from the second run in its article word for word?
text_check <- second_run_people |>
  left_join(hand_coded_article_text, by = "article") |>
  mutate(
    name_in_article = str_detect(body, fixed(clean_text(name))),
    sentence_in_article = str_detect(body, fixed(clean_text(sentence)))
  )

# STEP 9: the first chat run's people and labels for the 35 articles, matched to the second run
first_run_people <- read_excel("data/scorecard_all35.xlsx", sheet = "Checklist") |>
  transmute(
    article = Article,
    name = Person,
    first_run_how = `Claude's how`,
    clean_name = str_to_lower(clean_text(name)),
    last = last_name(name)
  )

runs_by_full_name <- first_run_people |>
  inner_join(
    second_run_people |> select(article, clean_name, second_run_how = how),
    by = c("article", "clean_name")
  )

runs_by_last_name <- first_run_people |>
  anti_join(runs_by_full_name, by = c("article", "clean_name")) |>
  inner_join(
    second_run_people |> select(article, last, second_run_how = how),
    by = c("article", "last")
  )

people_in_both_runs <- bind_rows(runs_by_full_name, runs_by_last_name) |>
  distinct(article, name, .keep_all = TRUE)

label_changes <- people_in_both_runs |>
  filter(how_group(first_run_how) != how_group(second_run_how)) |>
  select(article, name, first_run_how, second_run_how)

dropped_in_second_run <- first_run_people |>
  anti_join(people_in_both_runs, by = c("article", "name")) |>
  select(article, name, first_run_how)

# STEP 10: the first chat run's full spreadsheet for all 122 stories, including the stories where it found no sources
first_run_all_sources <- read_excel("data/cns_sources_1-122.xlsx", sheet = "Sources")
first_run_all_people <- read_excel("data/cns_sources_1-122.xlsx", sheet = "People")

first_run_no_sources <- read_excel("data/cns_sources_1-122.xlsx", sheet = "Articles with no sources") |>
  mutate(kind = if_else(str_detect(Note, "^Video story summary"), "video story summary", "news quiz"))

# STEP 11: the improved prompt's API run, both the raw answer and the table of sources
latest_api_run_file <- list.files("data/api_runs", pattern = "^improved_prompt_.*json$", full.names = TRUE) |>
  sort() |>
  last()

latest_api_run <- jsonlite::fromJSON(latest_api_run_file, simplifyVector = FALSE)

latest_api_answer <- latest_api_run$content |>
  keep(\(block) block$type == "text") |>
  map_chr(\(block) block$text) |>
  str_c(collapse = "") |>
  jsonlite::fromJSON()

improved_run_people <- read_csv("data/improved_prompt_run.csv", show_col_types = FALSE) |>
  rename(
    article = Article,
    name = Name,
    title = `Job title`,
    title_sentence = `Job title sentence`,
    evidence = `Evidence CNS talked to them`,
    sentence = `First sentence`,
    flags = Flags
  ) |>
  mutate(
    claude_id = row_number(),
    clean_name = str_to_lower(clean_text(name)),
    last = last_name(name)
  )

improved_matches <- match_to_my_key(improved_run_people)

improved_missed <- hand_coded_people |>
  filter(!hand_id %in% improved_matches$hand_id) |>
  select(article, name, how)

improved_extras <- improved_run_people |>
  filter(!claude_id %in% improved_matches$claude_id) |>
  select(article, name, evidence)

# STEP 12: split off the note Claude adds before the quotes when a story only says "said", then check every quote word for word
improved_evidence <- improved_run_people |>
  left_join(hand_coded_article_text, by = "article") |>
  mutate(
    evidence_kind = case_when(
      str_detect(evidence, "^(Only|No) ") ~ "story only says said, or less",
      str_detect(evidence, "survey") ~ "answered a candidate survey",
      TRUE ~ "story says CNS talked to them"
    ),
    # The note comes before "Sentence:", "Sentences:", "Attribution:" or "The only language is:", and the quotes come after
    evidence_quotes = if_else(
      str_detect(evidence, "(Sentences?|Attribution|The only language is): "),
      str_remove(evidence, "^.*?(Sentences?|Attribution|The only language is): "),
      evidence
    )
  )

improved_text_check <- improved_evidence |>
  mutate(
    evidence_in_article = map2_lgl(
      evidence_quotes,
      body,
      \(quotes, article_body) all(str_detect(article_body, fixed(clean_text(str_split_1(quotes, " / ")))))
    ),
    title_sentence_in_article = str_detect(body, fixed(clean_text(title_sentence))),
    sentence_in_article = str_detect(body, fixed(clean_text(sentence)))
  )

# STEP 13: the video tests, Gemma's description of each frame and Claude's answer once it had the transcript
frame_descriptions <- read_csv("data/video_frames/frame_descriptions_gemma4-12b.csv", show_col_types = FALSE) |>
  arrange(frame) |>
  select(frame, shot_type, someone_talking, talking_to, on_screen_text)

transcript_test_file <- list.files("data/api_runs", pattern = "^transcript_test_.*json$", full.names = TRUE) |>
  sort() |>
  last()

transcript_test_answer <- jsonlite::fromJSON(transcript_test_file, simplifyVector = FALSE)$content |>
  keep(\(block) block$type == "text") |>
  map_chr(\(block) block$text) |>
  str_c(collapse = "") |>
  jsonlite::fromJSON()

# STEP 14: the most recent finished run for each local model, and how long it took from the raw answers Ollama saved
finished_local_runs <- tibble(folder = dirname(Sys.glob("data/local_runs/*/sources.csv"))) |>
  mutate(model_folder = str_remove(basename(folder), "_\\d{4}-\\d{2}-\\d{2}_\\d{4}$")) |>
  group_by(model_folder) |>
  slice_max(folder, n = 1) |>
  ungroup()

read_local_timing <- function(run_folder) {
  list.files(run_folder, pattern = "^article_.*json$", full.names = TRUE) |>
    map(\(answer_file) jsonlite::fromJSON(answer_file)) |>
    map(\(local_answer) tibble(
      model = local_answer$model,
      seconds = local_answer$total_duration / 1e9,
      tokens_out = local_answer$eval_count
    )) |>
    list_rbind()
}

local_timing <- finished_local_runs$folder |>
  map(read_local_timing) |>
  list_rbind()

local_timing_summary <- local_timing |>
  group_by(model) |>
  summarise(
    articles = n(),
    total_minutes = round(sum(seconds) / 60),
    slowest_article_minutes = round(max(seconds) / 60, 1),
    tokens_out = sum(tokens_out)
  )

gemma_minutes_with_retries <- read_csv("data/local_runs/gemma4-12b_2026-11-30_1308/wall_clock_seconds.csv", show_col_types = FALSE)$seconds_including_retries |>
  sum() |>
  (\(seconds) round(seconds / 60))()

# STEP 15: every local model's sources, matched to my key the same way as Claude's
read_local_sources <- function(run_folder) {
  read_csv(file.path(run_folder, "sources.csv"), show_col_types = FALSE) |>
    rename(
      article = Article,
      name = Name,
      title = `Job title`,
      title_sentence = `Job title sentence`,
      evidence = `Evidence CNS talked to them`,
      sentence = `First sentence`,
      link = Link,
      flags = Flags
    ) |>
    mutate(
      model = first(read_local_timing(run_folder)$model),
      claude_id = row_number(),
      clean_name = str_to_lower(clean_text(name)),
      last = last_name(name)
    )
}

local_run_people <- finished_local_runs$folder |>
  map(read_local_sources) |>
  list_rbind()

local_matches <- local_run_people |>
  group_by(model) |>
  group_map(\(model_people, model_name) match_to_my_key(model_people) |> mutate(model = model_name$model)) |>
  list_rbind()

local_missed <- hand_coded_people |>
  cross_join(distinct(local_run_people, model)) |>
  anti_join(local_matches, by = c("model", "hand_id")) |>
  select(model, article, name, how)

local_extras <- local_run_people |>
  anti_join(local_matches, by = c("model", "claude_id")) |>
  select(model, article, name, evidence)

local_scorecard <- local_run_people |>
  count(model, name = "people_listed") |>
  left_join(count(local_matches, model, name = "my_sources_found"), by = "model") |>
  left_join(count(local_missed, model, name = "my_sources_missed"), by = "model") |>
  left_join(count(local_extras, model, name = "extras"), by = "model") |>
  mutate(across(where(is.numeric), \(count) replace_na(count, 0)))

# STEP 16: sort the local models' extras, since most of them can be settled without going back to the stories
claude_left_out <- as_tibble(latest_api_answer$left_out) |>
  mutate(last = last_name(name)) |>
  distinct(article, last, .keep_all = TRUE) |>
  select(article, last, claude_reason = reason)

local_extras_sorted <- local_run_people |>
  anti_join(local_matches, by = c("model", "claude_id")) |>
  left_join(claude_left_out, by = c("article", "last")) |>
  left_join(
    local_matches |> distinct(model, article, last) |> mutate(already_found = TRUE),
    by = c("model", "article", "last")
  ) |>
  mutate(
    how_settled = case_when(
      already_found ~ "listed the same person twice",
      str_detect(str_to_lower(name), "spokesperson|unnamed|anonymous") ~ "unnamed, which my rule leaves out",
      !is.na(claude_reason) ~ "Claude left them out too, with a reason",
      TRUE ~ "needs a call from me"
    )
  )

local_retries <- finished_local_runs$folder |>
  keep(\(run_folder) file.exists(file.path(run_folder, "tries.csv"))) |>
  map(\(run_folder) read_csv(file.path(run_folder, "tries.csv"), show_col_types = FALSE) |> mutate(model = first(read_local_timing(run_folder)$model))) |>
  list_rbind() |>
  filter(tries > 1)

# STEP 17: are each local model's names, first sentences and links really in the articles? A sentence that only fails because its quote marks changed gets its own label
real_article_links <- tibble(
  article = str_match_all(article_file_text, "=== ARTICLE (\\d+) ===")[[1]][, 2] |>
    as.numeric(),
  real_link = str_match_all(article_file_text, "Link: (\\S+)")[[1]][, 2]
)

without_quote_marks <- function(text) {
  text |>
    clean_text() |>
    str_remove_all("[\"']")
}

local_text_check <- local_run_people |>
  left_join(hand_coded_article_text, by = "article") |>
  left_join(real_article_links, by = "article") |>
  mutate(
    name_in_article = str_detect(body, fixed(clean_text(name))),
    sentence_check = case_when(
      str_detect(body, fixed(clean_text(sentence))) ~ "word for word",
      str_detect(without_quote_marks(body), fixed(without_quote_marks(sentence))) ~ "same words, quote marks changed",
      TRUE ~ "words changed"
    ),
    link_is_right = link == real_link
  )
