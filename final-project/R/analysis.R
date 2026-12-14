library(dplyr)
library(readr)
library(stringr)

read_spotify <- function() {
  songs <- read_csv("data/spotify.csv", na = "",
                    col_types = cols(.default = "c", popularity = "i"))
  stopifnot(nrow(songs) == 10000, !anyDuplicated(songs$track_id),
            all(songs$popularity %in% 0:100))
  songs |>
    mutate(release_year = as.integer(str_sub(release_date, 1, 4)),
           isrc = str_to_upper(isrc), age = 2025L - release_year,
           age_group = cut(age, c(-Inf, 2, 9, Inf),
                           labels = c("0-2 years", "3-9 years", "10+ years")))
}
sample_tracks <- function(songs) {
  set.seed(607, sample.kind = "Rejection")
  slice_sample(songs, n = 1000)
}

normalize <- function(x) {
  x |> str_to_lower(locale = "en") |>
    str_replace_all("[^[:alnum:]]+", " ") |> str_squish()
}

# Compare corresponding pairs only. Both implementations use Levenshtein edits.
similarity <- function(x, y) {
  if (requireNamespace("stringdist", quietly = TRUE)) {
    edits <- stringdist::stringdist(x, y, method = "lv")
  } else {
    edits <- mapply(function(a, b) as.numeric(adist(a, b)), x, y, USE.NAMES = FALSE)
  }
  1 - edits / pmax(1, str_length(x), str_length(y))
}

audit_matches <- function(tracks, cache) {
  stopifnot(!anyDuplicated(cache$track_id), setequal(cache$track_id, tracks$track_id),
            all(cache$status %in% c("found", "not_found", "ambiguous")))
  joined <- left_join(tracks, cache, by = c("track_id", "isrc"))
  stopifnot(!anyNA(joined$status))
  joined |>
    mutate(title_score = similarity(normalize(track_name), normalize(mb_title)),
           match_type = case_when(
             status == "not_found" ~ "Not found",
             status == "ambiguous" ~ "Multiple recordings",
             !is.finite(listeners) | listeners < 0 ~ "No listener data",
             is.na(title_score) | title_score < 0.90 | normalize(mb_title) == "" ~ "Review title",
             title_score == 1 ~ "Exact",
             TRUE ~ "Close"))
}

rho <- function(x, y) {
  if (n_distinct(x) < 2 || n_distinct(y) < 2) return(NA_real_)
  cor(x, y, method = "spearman")
}

by_group <- function(songs, group) {
  songs |>
    group_by({{ group }}) |>
    summarise(tracks = n(), spearman = rho(popularity, listeners), .groups = "drop") |>
    filter(tracks >= 30)
}
