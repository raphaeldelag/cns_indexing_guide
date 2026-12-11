# Indexing a Newsroom Archive with AI

A guide for journalists to using AI to index and search a newsroom's own archive, and the tests behind it. We tested it on the Capital News Service archive, a WordPress export of 16,995 posts from 1995 to 2026.

Read the guide at https://raphaeldelag.github.io/cns_indexing_guide/

By Casey Glickman, Zaka Hossain, Mark Myers and Raphael Romero Ruiz.

## What's here

- `index.qmd` and the chapter files (`sourcing-card.qmd`, `sourcing-data.qmd`, `sourcing.qmd`) are the guide itself, written in Quarto. Each team member's area gets its own chapters.
- `prompts/` has the prompts and the answer format the scripts send to the models.
- `scripts/` has the code that calls the models. None of it runs when the guide is built, so building it never sends anything anywhere.
  - `run_improved_prompt.R` sends stories to Claude through its API.
  - `run_local_model.R` sends stories one at a time to a model running on the same computer through Ollama.
  - `transcribe_videos.R` transcribes CNS videos with Whisper on the same computer.
  - `describe_video_frames.R` asks a local model what kind of shot each video frame is.
  - `summarize_archive.R` summarizes the full archive by year.
- `data/` has the 35 hand-checked stories, the hand-coded answer key and every saved model answer. The checks in the guide rerun against these files each time it's built.

## Building it

You need R with the tidyverse, readxl and jsonlite packages, and Quarto. From this folder:

```
quarto render
```

The rendered site goes to `_book/`. To publish a new version to the website, run `quarto publish gh-pages`.

## Running the scripts

The Claude script needs an Anthropic API key in a file called `.Renviron` in this folder, with one line, `ANTHROPIC_API_KEY=` followed by the key. Git ignores that file, so the key never goes to GitHub. The local scripts need Ollama with the model pulled, and the transcription script needs whisper.cpp and ffmpeg. The CNS video files themselves aren't in this repo; `data/videos/video_sources.csv` lists where each one came from.
