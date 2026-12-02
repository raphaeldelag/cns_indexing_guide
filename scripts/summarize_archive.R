# Summarizes the full CNS WordPress export by year and saves one raw post as an example, so the guide can show the whole archive without copying all 16,995 posts into it.
# Run once from the project folder with Rscript scripts/summarize_archive.R. It reads the export from ~/Downloads/data/posts, one JSON file per year.

library(tidyverse)
library(jsonlite)

# STEP 1: read every year's file and keep what the summary needs
archive_posts <- list.files("~/Downloads/data/posts", pattern = "^\\d{4}\\.json$", full.names = TRUE) |>
  map(\(year_file) {
    fromJSON(year_file, simplifyVector = FALSE) |>
      map(\(post) tibble(
        id = post$id,
        date = as_date(str_sub(post$date, 1, 10)),
        link = post$link,
        words = str_count(post$content %||% "", "\\S+")
      )) |>
      list_rbind()
  }) |>
  list_rbind()

# STEP 2: posts per year, and how many have no story text at all
archive_by_year <- archive_posts |>
  mutate(year = year(date)) |>
  group_by(year) |>
  summarise(
    posts = n(),
    posts_with_no_text = sum(words == 0),
    median_words = median(words)
  )

write_csv(archive_by_year, "data/archive_by_year.csv")

# STEP 3: the SNAP story's record exactly as the export has it, to show what one post looks like to a computer
example_post <- list.files("~/Downloads/data/posts", pattern = "^2026\\.json$", full.names = TRUE) |>
  fromJSON(simplifyVector = FALSE) |>
  keep(\(post) post$link == "https://cnsmaryland.org/2026/10/06/snap-assistance/") |>
  first()

write_json(example_post, "data/example_post.json", auto_unbox = TRUE, pretty = TRUE)

cat("Posts:", nrow(archive_posts), "| years:", nrow(archive_by_year), "| example post found:", !is.null(example_post), "\n")
