# ==============================================================================
# League of Legends Match Analysis — Reproducible Data Pipeline
# ==============================================================================
# Usage:
#   1. Copy `config/accounts.example.json` to `config/accounts.local.json`
#      (gitignored) and fill in your Riot IDs and local raw JSON paths.
#   2. (Optional) Set `DOWNLOAD_FROM_API <- TRUE` and provide your Riot API key
#      via the `RIOT_API_KEY` environment variable, a gitignored `API_key.json`,
#      or the interactive prompt.
#   3. Run `Rscript main.R` from the project root directory.
# ==============================================================================

# Use the Windows default UTF-8 locale when the shell supplies a POSIX-only locale.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ""))
}
suppressPackageStartupMessages({
  library(jsonlite)
  library(dplyr)
})

DOWNLOAD_FROM_API  <- identical(tolower(Sys.getenv("DOWNLOAD_FROM_API", "false")), "true")
FETCH_SOLO_LOBBIES <- identical(tolower(Sys.getenv("FETCH_SOLO_LOBBIES", "false")), "true")
FETCH_TIMELINES    <- identical(tolower(Sys.getenv("FETCH_TIMELINES", "false")), "true")
CONFIG_PATH        <- "config/accounts.local.json"
# Exact times stay in data/private/ (ignored by Git). publish_tables() writes the shared copies in data/.
PRIVATE_DIR        <- "data/private"
OUTPUT_CSV         <- file.path(PRIVATE_DIR, "matches_clean.csv")
OUTPUT_SOLO_CSV    <- file.path(PRIVATE_DIR, "ranked_solo_lobbies.csv")
OUTPUT_TL_CSV      <- file.path(PRIVATE_DIR, "timelines_support.csv")
OUTPUT_EV_CSV      <- file.path(PRIVATE_DIR, "map_events_support.csv")

if (!file.exists(CONFIG_PATH) && !any(DOWNLOAD_FROM_API, FETCH_SOLO_LOBBIES, FETCH_TIMELINES)) {
  required <- file.path("data", c("matches_clean.csv", "ranked_solo_lobbies.csv", "timelines_support.csv", "map_events_support.csv",
                                  "lobby_support.csv", "opponents.csv", "bans.csv", "item_dictionary.csv"))
  stopifnot(all(file.exists(required)))
  source("R/build_site.R", encoding = "UTF-8", local = new.env(parent = globalenv()))
} else {
  source("R/extract_data.R", encoding = "UTF-8")
  source("R/json_to_dataset.R", encoding = "UTF-8")
  source("R/merge_accounts.R", encoding = "UTF-8")
  source("R/ranked_mmr.R", encoding = "UTF-8")
  source("R/extract_timelines.R", encoding = "UTF-8")
  source("R/extract_lobby.R", encoding = "UTF-8")
  source("R/study_data.R", encoding = "UTF-8")
  if (!file.exists(CONFIG_PATH)) {
    stop(
      "Missing local config file: ", CONFIG_PATH, "\n",
      "Copy `config/accounts.example.json` to `config/accounts.local.json` and ",
      "configure your local account paths (kept strictly out of Git)."
    )
  }

  cfg <- fromJSON(CONFIG_PATH, simplifyVector = FALSE)
  accounts <- cfg$accounts

  if (length(accounts) == 0) {
    stop("No accounts configured in ", CONFIG_PATH)
  }

  account_dfs <- list()
  aliases <- vapply(accounts, function(a) a$alias, "")
  paths <- vapply(accounts, function(a) normalizePath(file.path(a$data_dir, a$json_file), mustWork = FALSE), "")
  if (any(!nzchar(aliases)) || anyDuplicated(aliases) || anyDuplicated(tolower(paths)))
    stop("Each account needs its own alias and archive path.")
  private_index <- new.env(parent = emptyenv())
  owners <- tags <- regions <- list()
  for (acc in accounts) {
    regions[[acc$alias]] <- if (one_string(acc$region)) tolower(acc$region) else "europe"
    tags[[acc$alias]] <- acc$tag_line
  }
  if (!all(unlist(regions) %in% c("americas", "asia", "europe", "sea"))) stop("Invalid Match-v5 region.")
  if (FETCH_TIMELINES && length(unique(unlist(regions))) != 1L)
    stop("Process timeline requests separately by Match-v5 region.")

  for (acc in accounts) {
    json_path <- file.path(acc$data_dir, acc$json_file)

    if (isTRUE(DOWNLOAD_FROM_API)) {
      extract_data(
        game_name    = acc$game_name,
        tag_line     = acc$tag_line,
        output_file  = json_path,
        region       = regions[[acc$alias]],
        api_key_file = if (one_string(acc$api_key_file)) acc$api_key_file else "API_key.json"
      )
    }

    owner <- archive_owner(json_path)
    if (is.null(owner)) owner <- acc$puuid
    if (one_string(owner) && owner %in% unlist(owners)) stop("Same PUUID configured twice.")
    owners[[acc$alias]] <- owner
    account_dfs[[acc$alias]] <- parse_matches_json(
      puuid         = owner,
      tag           = acc$tag_line,
      json_file     = json_path,
      game_name     = acc$game_name,
      account_label = acc$alias
    )
  }

  df_clean <- merge_and_enrich_accounts(
    account_dfs       = account_dfs,
    phase_gap_days    = 30,
    private_index     = private_index,
    session_gap_hours = 3
  )

  dir.create(dirname(OUTPUT_CSV), recursive = TRUE, showWarnings = FALSE)
  write.csv(df_clean, OUTPUT_CSV, row.names = FALSE, fileEncoding = "UTF-8")

  message(sprintf(
    "Pipeline complete: %d total matches (%d clean PvP Summoner's Rift) saved to %s",
    nrow(df_clean),
    sum(df_clean$is_pvp_sr, na.rm = TRUE),
    OUTPUT_CSV
  ))

  json_map <- setNames(
    vapply(accounts, function(a) file.path(a$data_dir, a$json_file), character(1)),
    vapply(accounts, function(a) a$alias, character(1))
  )
  name_map <- setNames(
    vapply(accounts, function(a) a$game_name, character(1)),
    vapply(accounts, function(a) a$alias, character(1))
  )
  others <- extract_lobby(json_map, name_map, owners, tags, df_clean)
  write.csv(others$lobby, file.path(PRIVATE_DIR, "lobby_support.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(others$opponents, file.path(PRIVATE_DIR, "opponents.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(others$bans, file.path(PRIVATE_DIR, "bans.csv"), row.names = FALSE, fileEncoding = "UTF-8")

  if (FETCH_SOLO_LOBBIES || FETCH_TIMELINES) {
    key <- get_riot_api_key(api_key_file = "API_key.json")
  }
  if (isTRUE(FETCH_SOLO_LOBBIES)) {
    df_solo <- fetch_solo_ranked_lobbies(
      owners = owners, tags = tags, api_key = key,
      json_files         = json_map,
      account_game_names = name_map
    )
    write.csv(df_solo, OUTPUT_SOLO_CSV, row.names = FALSE, fileEncoding = "UTF-8")
    message(sprintf("Ranked Solo/Duo lobby MMR table (%d matches) saved to %s", nrow(df_solo), OUTPUT_SOLO_CSV))
  }

  if (isTRUE(FETCH_TIMELINES)) {
    item_dict <- read.csv("data/item_dictionary.csv", stringsAsFactors = FALSE)
    tl_res <- fetch_support_timelines(
      owners = owners, tags = tags, api_key = key,
      private_index = private_index, region = regions[[1]],
      json_files         = json_map,
      account_game_names = name_map,
      matches_clean      = df_clean,
      item_dict          = item_dict,
      sample_per_phase   = 55L
    )
    write.csv(tl_res$summary, OUTPUT_TL_CSV, row.names = FALSE, fileEncoding = "UTF-8")
    write.csv(tl_res$events,  OUTPUT_EV_CSV, row.names = FALSE, fileEncoding = "UTF-8")
    message(sprintf("Support timelines (%d matches, %d map events) saved to %s & %s",
                    nrow(tl_res$summary), nrow(tl_res$events), OUTPUT_TL_CSV, OUTPUT_EV_CSV))
  }
  publish_tables(PRIVATE_DIR, "data")
}
