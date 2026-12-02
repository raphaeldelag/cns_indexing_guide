# Pulls one still frame every nine seconds out of a CNS video and asks a local model what kind of shot each one is, so a model can see what a transcript can't, like whether someone is sitting for an interview or standing at a press conference.
# Put each video in data/videos/ named like video_article_41.mp4, then run Rscript scripts/describe_video_frames.R from the project folder, optionally followed by a model name. Nothing leaves the machine, and the prompt tells the model to describe the scene, never to identify anyone by their face.

library(tidyverse)
library(httr2)
library(jsonlite)

# STEP 1: which local model looks at the frames, gemma4:12b unless another one is named
script_arguments <- commandArgs(trailingOnly = TRUE)
vision_model <- if (length(script_arguments) > 0) script_arguments[1] else "gemma4:12b"

frame_prompt <- "This is a still frame from a Capital News Service video. Describe only what you can see. Do not try to identify anyone from their face. Say what kind of shot it is: a sit-down interview, a press conference, a public event or speech, b-roll of a place or activity, a graphic, or something else. Copy any words that appear on screen exactly, including name captions, and leave that blank if there are none. Say whether anyone appears to be talking, and if so whether they are facing the camera, facing someone just off camera, or facing a crowd or podium."

frame_answer_format <- list(
  type = "object",
  properties = list(
    shot_type = list(type = "string", enum = list("sit-down interview", "press conference", "public event or speech", "b-roll", "graphic", "other")),
    on_screen_text = list(type = "string"),
    someone_talking = list(type = "boolean"),
    talking_to = list(type = "string"),
    description = list(type = "string")
  ),
  required = list("shot_type", "on_screen_text", "someone_talking", "talking_to", "description")
)

# STEP 2: one call to the local model for one frame, with the picture sent along as an image
ask_about_frame <- function(frame_file) {
  request("http://localhost:11434/api/chat") |>
    req_body_raw(
      toJSON(
        list(
          model = vision_model,
          stream = FALSE,
          format = frame_answer_format,
          messages = list(
            list(
              role = "user",
              content = frame_prompt,
              images = list(base64_enc(read_file_raw(frame_file)))
            )
          )
        ),
        auto_unbox = TRUE
      ),
      type = "application/json"
    ) |>
    req_timeout(600) |>
    req_perform()
}

# STEP 3: for every video, pull the frames and describe each one, skipping frames that already have an answer
videos_to_describe <- tibble(video_file = list.files("data/videos", pattern = "^video_article_\\d+\\.mp4$", full.names = TRUE)) |>
  mutate(article = parse_number(basename(video_file)))

model_folder_name <- str_replace_all(vision_model, "[:/]", "-")

for (row_number in seq_len(nrow(videos_to_describe))) {
  article_number <- videos_to_describe$article[row_number]
  frame_folder <- str_glue("data/video_frames/article_{article_number}")
  answer_folder <- str_glue("data/video_frames/article_{article_number}/{model_folder_name}")
  dir.create(answer_folder, recursive = TRUE, showWarnings = FALSE)

  # One frame every nine seconds, the same spacing as the frame grid in the chapter
  if (length(list.files(frame_folder, pattern = "jpg$")) == 0) {
    system2("ffmpeg", c("-loglevel", "error", "-y", "-i", shQuote(videos_to_describe$video_file[row_number]), "-vf", "fps=1/9,scale=960:-1", "-q:v", "3", str_glue("{frame_folder}/frame_%02d.jpg")))
  }

  for (frame_file in list.files(frame_folder, pattern = "jpg$", full.names = TRUE)) {
    answer_file <- str_glue("{answer_folder}/{str_replace(basename(frame_file), 'jpg$', 'json')}")

    if (file.exists(answer_file)) {
      next
    }

    write_file(resp_body_string(ask_about_frame(frame_file)), answer_file)
    cat("Article", article_number, basename(frame_file), "done\n")
  }
}

# STEP 4: one table of every frame and what the model said about it
frame_descriptions <- Sys.glob(str_glue("data/video_frames/article_*/{model_folder_name}/frame_*.json")) |>
  map(\(answer_file) {
    fromJSON(fromJSON(answer_file)$message$content) |>
      as_tibble() |>
      mutate(
        article = parse_number(str_extract(answer_file, "article_\\d+")),
        frame = parse_number(basename(answer_file)),
        seconds_in = (frame - 1) * 9,
        model = vision_model
      )
  }) |>
  list_rbind()

write_csv(frame_descriptions, str_glue("data/video_frames/frame_descriptions_{model_folder_name}.csv"))

cat("Saved", nrow(frame_descriptions), "frame descriptions\n")
