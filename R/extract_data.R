if (!exists("participant_index", mode = "function")) source("R/riot_helpers.R", encoding = "UTF-8")
library(httr)
library(jsonlite)

#' Resolve a Riot API key securely without hardcoding secrets
#'
#' Resolution priority:
#' 1. Explicit `api_key` parameter
#' 2. `RIOT_API_KEY` environment variable
#' 3. Local JSON file containing `{"api_key": "..."}` (gitignored)
#' 4. Interactive prompt (`readline`) in interactive R sessions
#'
#' @param api_key Optional character string containing the Riot API key.
#' @param api_key_file Optional path to a local JSON file with an `api_key` field.
#' @return Character scalar containing the Riot API key (invisibly).
get_riot_api_key <- function(api_key = NULL, api_key_file = NULL) {
  if (!is.null(api_key) && nzchar(trimws(api_key))) {
    return(invisible(trimws(api_key)))
  }

  env_key <- Sys.getenv("RIOT_API_KEY", unset = "")
  if (nzchar(trimws(env_key))) {
    return(invisible(trimws(env_key)))
  }

  if (!is.null(api_key_file) && file.exists(api_key_file)) {
    parsed <- fromJSON(api_key_file)
    if (!is.null(parsed$api_key) && nzchar(trimws(parsed$api_key))) {
      return(invisible(trimws(parsed$api_key)))
    }
  }

  if (interactive()) {
    entered <- trimws(readline(prompt = "Enter your Riot API key (RGAPI-...): "))
    if (nzchar(entered)) {
      return(invisible(entered))
    }
  }

  stop(
    "No Riot API key found. Set RIOT_API_KEY in your environment, provide a local ",
    "(gitignored) API_key.json file, or run interactively to enter it at the prompt."
  )
}

#' Download (or incrementally update) match history for a LoL account via Riot API v5
#'
#' If `output_file` already exists and `incremental = TRUE`, already-downloaded
#' match IDs are preserved and only newly played matches are fetched from the API.
#'
#' @param game_name Riot ID game name (before '#'). If NULL in interactive mode, prompts user.
#' @param tag_line Riot ID tag line (after '#'). If NULL in interactive mode, prompts user.
#' @param max_matches Maximum number of matches to retrieve (default: 5000).
#' @param region Routing value for Riot Account & Match v5 APIs (default: "europe").
#' @param output_dir Output directory (relative to project root by default).
#' @param output_file Optional explicit output JSON file path.
#' @param api_key Optional Riot API key (prefer RIOT_API_KEY env var or interactive prompt).
#' @param api_key_file Optional path to a local JSON key file.
#' @param incremental Logical; if TRUE (default), merges new matches into existing JSON without re-downloading old ones.
#' @return Invisible path to the saved JSON file.
extract_data <- function(game_name = NULL,
                         tag_line = NULL,
                         max_matches = 5000,
                         region = "europe",
                         output_dir = "data/raw",
                         output_file = NULL,
                         api_key = NULL,
                         api_key_file = NULL,
                         incremental = TRUE,
                         selected_file = NULL) {
  if (is.null(game_name) && interactive()) {
    game_name <- trimws(readline(prompt = "Riot ID game name (before #): "))
  }
  if (is.null(tag_line) && interactive()) {
    tag_line <- trimws(readline(prompt = "Riot ID tag line (after #): "))
  }
  if (is.null(game_name) || !nzchar(game_name) || is.null(tag_line) || !nzchar(tag_line)) {
    stop("Both `game_name` and `tag_line` must be provided.")
  }

  key <- get_riot_api_key(api_key = api_key, api_key_file = api_key_file)
  headers <- add_headers("X-Riot-Token" = key)

  account_dir <- file.path(output_dir, paste0(game_name, "#", tag_line))
  if (is.null(output_file)) {
    if (!dir.exists(account_dir)) dir.create(account_dir, recursive = TRUE)
    output_file <- file.path(account_dir, paste0("matches_", game_name, ".json"))
  } else {
    parent_dir <- dirname(output_file)
    if (!dir.exists(parent_dir)) dir.create(parent_dir, recursive = TRUE)
  }

  # Load existing archive when running in incremental mode
  matches_list <- list()
  existing_ids <- character(0)
  if (isTRUE(incremental) && file.exists(output_file)) {
    message(sprintf("0. Loading existing archive (%s) for incremental sync...", basename(output_file)))
    matches_list <- fromJSON(output_file, simplifyVector = FALSE)
    existing_ids <- names(matches_list)
    message(sprintf("   Found %d already-downloaded matches.", length(existing_ids)))
  }

  # 1. Fetch PUUID from Riot Account API
  message("1. Fetching PUUID via Riot Account API...")
  url_account <- sprintf(
    "https://%s.api.riotgames.com/riot/account/v1/accounts/by-riot-id/%s/%s",
    region,
    utils::URLencode(game_name, reserved = TRUE),
    utils::URLencode(tag_line, reserved = TRUE)
  )
  res_account <- riot_get(url_account, headers)
  if (status_code(res_account) != 200) {
    stop(sprintf(
      "Riot Account API failed (HTTP %d). Check Riot ID or verify that your 24h API key is valid.",
      status_code(res_account)
    ))
  }
  puuid <- content(res_account)$puuid
  if (!one_string(puuid)) stop("No PUUID returned by Riot.")
  owner <- archive_owner(output_file)
  if (!is.null(owner) && !identical(puuid, owner)) stop("Archive belongs to a different account.")
  if (is.null(owner) && length(matches_list)) {
    belongs <- vapply(matches_list, function(m)
      any(vapply(m$info$participants, function(p) identical(p$puuid, puuid), logical(1))), logical(1))
    if (!all(belongs)) stop("Mixed local archive. Provide a separate file per account.")
  }

  # 2. Paginate through match IDs (newest -> oldest; check for missing older details too)
  message("2. Retrieving match IDs in batches of 100...")
  match_ids <- character(0)
  start_idx <- 0L

  while (length(match_ids) < max_matches) {
    batch_size <- min(100L, as.integer(max_matches - length(match_ids)))
    url_ids <- sprintf(
      "https://%s.api.riotgames.com/lol/match/v5/matches/by-puuid/%s/ids?start=%d&count=%d",
      region, puuid, start_idx, batch_size
    )
    res_ids <- riot_get(url_ids, headers)
    if (status_code(res_ids) != 200) {
      stop(sprintf("Match IDs request failed (HTTP %d).", status_code(res_ids)))
    }

    batch <- unlist(content(res_ids), use.names = FALSE)
    if (length(batch) == 0) {
      message("   Reached end of available match history.")
      break
    }

    match_ids <- unique(c(match_ids, batch))
    start_idx <- start_idx + length(batch)
    if (length(batch) < batch_size) break
    Sys.sleep(1.0)
  }

  new_ids <- setdiff(match_ids, existing_ids)

  # 3. Download full match payloads for new matches only
  message(sprintf("3. Downloading details for %d new matches (skipping %d existing)...",
                  length(new_ids), length(existing_ids)))
  for (i in seq_along(new_ids)) {
    m_id <- new_ids[[i]]
    url_detail <- sprintf("https://%s.api.riotgames.com/lol/match/v5/matches/%s", region, m_id)
    res_detail <- riot_get(url_detail, headers)
    if (status_code(res_detail) != 200)
      stop(sprintf("Match detail unavailable (HTTP %d). Archive incomplete.", status_code(res_detail)))
    matches_list[[m_id]] <- content(res_detail, as = "parsed")
    if (i %% 25 == 0 || i == length(new_ids)) {
      message(sprintf("   Progress: %d / %d new matches downloaded", i, length(new_ids)))
    }
    Sys.sleep(1.2)
  }

  write_json(matches_list, output_file, auto_unbox = TRUE, digits = NA)
  write_json(list(puuid = puuid), paste0(output_file, ".owner.json"), auto_unbox = TRUE)
  if (!is.null(selected_file)) {
    write_json(matches_list[match_ids], selected_file, auto_unbox = TRUE, digits = NA)
    write_json(list(puuid = puuid), paste0(selected_file, ".owner.json"), auto_unbox = TRUE)
  }
  if (!length(match_ids)) message("No matches found for this account and routing region.")
  message(sprintf("Done. Updated match history (%d total matches) saved to: %s",
                  length(matches_list), output_file))
  invisible(output_file)
}
