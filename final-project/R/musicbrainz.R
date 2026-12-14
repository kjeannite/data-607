# Fetch public JSON. Space out every attempt, including retries.
get_json <- function(req, perform = httr2::req_perform, sleep = Sys.sleep) {
  req <- req |>
    httr2::req_user_agent("DATA607Spotify/1.0 (https://github.com/kjeannite/data-607)") |>
    httr2::req_timeout(40) |>
    httr2::req_error(is_error = function(resp) FALSE)
  delays <- c(10, 20, 40, 80, 120, 120)
  sleep(2)
  for (attempt in seq_len(length(delays) + 1L)) {
    resp <- tryCatch(perform(req), httr2_failure = function(e) e)
    failed <- inherits(resp, "error")
    if (!failed && !httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) break
    if (attempt > length(delays)) {
      message("Retries exhausted. Completed batches are saved. Resume with source('collect.R').")
      if (failed) stop(resp)
      break
    }
    reason <- if (failed) "Connection failed" else paste("HTTP", httr2::resp_status(resp))
    requested <- if (failed) NA_real_ else httr2::resp_retry_after(resp)
    wait <- max(delays[attempt], requested, na.rm = TRUE)
    message(reason, ". Retrying in ", wait, " seconds (", attempt, "/", length(delays), ").")
    sleep(wait)
  }
  httr2::resp_check_status(resp)
  httr2::resp_body_json(resp)
}

find_recordings <- function(codes, transport = NULL) {
  stopifnot(all(grepl("^[A-Z0-9]{12}$", codes)))
  query <- paste0("isrc:", codes, collapse = " OR ")
  if (is.null(transport)) {
    result <- httr2::request("https://musicbrainz.org/ws/2/recording/") |>
      httr2::req_url_query(query = query, fmt = "json", limit = 100) |>
      get_json()
  } else {
    result <- transport("musicbrainz", codes)
  }
  stopifnot(is.list(result$recordings), !is.null(result$count))
  if (result$count > length(result$recordings)) {
    if (length(codes) == 1) stop("Too many recordings for ", codes)
    return(bind_rows(lapply(split(codes, seq_along(codes) %% 2), find_recordings,
                            transport = transport)))
  }
  parse_recordings(codes, result$recordings)
}

parse_recordings <- function(codes, records) {
  bind_rows(lapply(codes, function(code) {
    hits <- Filter(function(x) code %in% unlist(x$isrcs), records)
    n <- length(hits)
    tibble(isrc = code, status = if (n == 0) "not_found" else if (n > 1) "ambiguous" else "found",
           mbid = if (n == 1) hits[[1]]$id else NA_character_,
           mb_title = if (n == 1) hits[[1]]$title else NA_character_)
  }))
}

find_listeners <- function(ids, transport = NULL) {
  if (is.null(transport)) {
    response <- httr2::request("https://api.listenbrainz.org/1/popularity/recording") |>
      httr2::req_body_json(list(recording_mbids = as.list(ids))) |>
      get_json()
  } else {
    response <- transport("listenbrainz", ids)
  }
  parse_listeners(ids, response)
}

parse_listeners <- function(ids, response) {
  stopifnot(identical(unname(vapply(response, function(x) x$recording_mbid, "")), unname(ids)))
  bind_rows(lapply(response, function(x) {
    stopifnot("total_user_count" %in% names(x))
    tibble(mbid = x$recording_mbid,
           listeners = if (is.null(x$total_user_count)) NA_real_ else as.numeric(x$total_user_count),
           collected = as.character(Sys.Date()))
  }))
}

# Save successful batches so an interrupted run can resume.
batches <- function(ids, size, fetch, prefix, folder) {
  groups <- split(ids, ceiling(seq_along(ids) / size))
  bind_rows(lapply(seq_along(groups), function(i) {
    path <- file.path(folder, paste0(prefix, i, ".rds"))
    batch <- unname(groups[[i]])
    saved <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL)
    if (identical(saved$ids, batch)) return(saved$data)
    message(prefix, " ", i, "/", length(groups))
    data <- fetch(batch)
    saveRDS(list(ids = batch, data = data), path)
    data
  }))
}

collect_tracks <- function(tracks, folder = "data", search = find_recordings, counts = find_listeners) {
  output <- file.path(folder, "musicbrainz.csv")
  if (file.exists(output)) {
    message("Using existing ", output)
    return(invisible(NULL))
  }
  progress <- file.path(folder, ".progress")
  dir.create(progress, recursive = TRUE, showWarnings = FALSE)
  recordings <- batches(unique(tracks$isrc), 15, search, "MusicBrainz", progress)
  ids <- unique(na.omit(recordings$mbid))
  if (!length(ids)) stop("No unique recording matches. Check the MusicBrainz response.")
  audience <- batches(ids, 50, counts, "ListenBrainz", progress)
  results <- tracks |>
    select(track_id, isrc) |>
    left_join(recordings, by = "isrc") |>
    left_join(audience, by = "mbid")
  stopifnot(nrow(results) == nrow(tracks), !anyNA(results$status))
  tmp <- file.path(progress, "musicbrainz.csv")
  write_csv(results, tmp, na = "")
  stopifnot(file.rename(tmp, output))
  message("Saved ", output, ". Render final-project.qmd.")
}
