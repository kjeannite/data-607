# Optional rebuild from the original Kaggle data/songs.csv.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) stop("Usage: Rscript prepare.R path/to/songs.csv")
spotify <- readr::read_csv(args[1], col_types = readr::cols_only(
  track_id = "c", track_name = "c", artist_names = "c", popularity = "i",
  release_date = "c", main_genres = "c", isrc = "c"
), na = "")
stopifnot(nrow(spotify) == 10000, !anyDuplicated(spotify$track_id),
          !anyNA(spotify[1:5]), all(spotify$popularity %in% 0:100))
readr::write_csv(spotify, "data/spotify.csv", na = "")

