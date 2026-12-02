# Transcribes CNS videos with Whisper on this computer, then adds each transcript under its article's text so the sourcing prompt can read what was said in the video.
# Put each video in data/videos/ named for its article, like article_41.mp4, then run Rscript scripts/transcribe_videos.R from the project folder. Like the local models, nothing here leaves the machine.

library(tidyverse)

whisper_model <- "~/whisper_models/ggml-large-v3-turbo.bin"

dir.create("data/transcripts", showWarnings = FALSE)

# STEP 1: every video waiting in data/videos, and the article number in its file name
videos_to_transcribe <- tibble(video_file = list.files("data/videos", pattern = "^article_", full.names = TRUE)) |>
  mutate(article = parse_number(basename(video_file)))

# STEP 2: pull the audio out of each video and transcribe it, skipping any video that already has a transcript
for (row_number in seq_len(nrow(videos_to_transcribe))) {
  video_file <- videos_to_transcribe$video_file[row_number]
  transcript_base <- str_glue("data/transcripts/article_{videos_to_transcribe$article[row_number]}")

  if (file.exists(str_glue("{transcript_base}.txt"))) {
    next
  }

  # Whisper wants 16 kHz mono audio, so ffmpeg converts it first
  audio_file <- tempfile(fileext = ".wav")
  system2("ffmpeg", c("-y", "-loglevel", "error", "-i", shQuote(video_file), "-ar", "16000", "-ac", "1", audio_file))

  # -otxt writes the plain transcript and -osrt writes a timestamped copy for checking it against the video
  system2(
    "whisper-cli",
    c("-m", path.expand(whisper_model), "-f", audio_file, "-l", "en", "-otxt", "-osrt", "-of", transcript_base, "-np"),
    stdout = FALSE
  )

  cat("Transcribed", basename(video_file), "\n")
}

# STEP 3: put each transcript under its article in the same format as the 35-article file
article_file_text <- read_file("data/cns_handcode_sample.txt")

articles_by_number <- tibble(
  article = str_match_all(article_file_text, "=== ARTICLE (\\d+) ===")[[1]][, 2] |>
    as.numeric(),
  text = str_split(article_file_text, "(?==== ARTICLE \\d+ ===)")[[1]][-1]
)

articles_with_transcripts <- articles_by_number |>
  filter(article %in% videos_to_transcribe$article) |>
  mutate(
    transcript = map_chr(article, \(article_number) read_file(str_glue("data/transcripts/article_{article_number}.txt"))),
    text = str_c(str_trim(text), "\n\nVideo transcript (machine transcription with Whisper, not checked by a person):\n", str_squish(transcript), "\n\n")
  )

write_file(str_c(articles_with_transcripts$text, collapse = ""), "data/articles_with_transcripts.txt")

cat("Wrote data/articles_with_transcripts.txt with", nrow(articles_with_transcripts), "articles\n")
