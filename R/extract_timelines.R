if (!exists("participant_index", mode = "function")) source("R/riot_helpers.R", encoding = "UTF-8")
library(httr)
library(jsonlite)
library(dplyr)

#' Extract timestamped gameplay events from Riot Match-v5 `/timeline` endpoint
#'
#' Downloads timelines for a stratified sample (or full set) of Support PvP matches,
#' caches lightweight per-match parsed summaries locally in a gitignored JSON file,
#' and outputs two strictly anonymized CSV-ready data frames:
#' 1. `summary`: exact minute of Oracle Lens (3364) swap, first completed legendary item,
#'    10m/15m gold & XP differential vs enemy Support, early/late wards.
#' 2. `events`: anonymized Summoner's Rift (x, y) coordinates of player wards and deaths.
#'
#' @param json_files Named character vector of raw match JSON paths (names = account aliases).
#' @param account_game_names Named character vector of real game_names (names = account aliases).
#' @param matches_clean Data frame loaded from `data/matches_clean.csv`.
#' @param item_dict Data frame loaded from `data/item_dictionary.csv`.
#' @param sample_per_phase Maximum Support PvP matches to sample per phase (default: 55; all Phase 3 included).
#' @param role_filter Riot role codes to keep. Each role gets its own sample in each phase. "ALL" keeps every role.
#' @param region Routing region (default: "europe").
#' @param cache_file Local gitignored cache file.
#' @param api_key Optional Riot API key (falls back to `get_riot_api_key()`).
#' @param fetch_missing Logical; if FALSE, builds outputs strictly from `cache_file`.
#' @return List with `$summary` and `$events` data frames.
fetch_support_timelines <- function(json_files,
                                    account_game_names,
                                    matches_clean,
                                    item_dict,
                                    sample_per_phase = 55L,
                                    role_filter = "UTILITY",
                                    region = "europe",
                                    cache_file = "data/cache_timelines.local.json",
                                    api_key = NULL,
                                    fetch_missing = TRUE, private_index = NULL,
                                    owners = NULL, tags = NULL, tz = "Europe/Paris") {
  # Build lookup from (account, date_heure, champion) -> (match_id, phase, win, mode_clean)
  # and match back to full Riot matchId ("EUW1_...") inside the raw JSON archives.
  clean_supp <- matches_clean %>%
    filter(is_pvp_sr)
  if (length(role_filter) && !identical(toupper(role_filter), "ALL")) {
    clean_supp <- clean_supp %>% filter(role %in% role_filter)
  }
  clean_supp <- clean_supp %>%
    mutate(key = paste(account, date_heure, champion, sep = "|"))

  # Deterministic stratified sample across all phases (balanced representation)
  set.seed(42)
  sampled_supp <- clean_supp %>%
    group_by(role, phase) %>%
    group_modify(~ {
      n_take <- min(nrow(.x), as.integer(sample_per_phase))
      idx <- sort(sample(seq_len(nrow(.x)), size = n_take))
      .x[idx, ]
    }) %>%
    ungroup()

  # Map sampled rows to raw Riot matchId & player participantId / enemy Support participantId
  target_meta <- list()
  for (alias in names(json_files)) {
    jpath <- json_files[[alias]]
    gname <- account_game_names[[alias]]
    if (!file.exists(jpath)) next
    mlist <- fromJSON(jpath, simplifyVector = FALSE)


    for (i in seq_along(mlist)) {
      m <- mlist[[i]]
      info <- m$info; ps <- info$participants
      if (is.null(info) || is.null(ps)) next
      owner <- owners[[alias]]
      if (!one_string(owner)) owner <- archive_owner(jpath)
      idx <- participant_index(ps, gname, owner, tags[[alias]])
      if (!length(idx)) next
      me <- ps[[idx]]
      if (!valid_match(info, me)) next
      if (is.environment(private_index)) {
        keys <- private_index$keys
        id <- keys$match_id[keys$account == alias & keys$raw_game_id == riot_mid(m)]
        row_hit <- which(sampled_supp$match_id %in% id)
      } else {
        dt_s <- format(as.POSIXct(info$gameCreation / 1000, origin = "1970-01-01", tz = tz), "%Y-%m-%d %H:%M:%S")
        row_hit <- which(sampled_supp$key == paste(alias, dt_s, me$championName, sep = "|"))
        if (length(row_hit) > 1L) stop("Ambiguous timeline. Provide the private match index.")
      }
      if (!length(row_hit)) next

      my_pid  <- as.integer(me$participantId)
      my_team <- as.integer(me$teamId)
      my_pos <- player_role(me)
      # Locate opposing laner of the same position for gold/XP diff at 10m & 15m
      opp_supp_pid <- NA_integer_
      for (p in ps) {
        if (!identical(as.integer(p$teamId), my_team) && identical(player_role(p), my_pos) && my_pos != "OTHER") {
          opp_supp_pid <- as.integer(p$participantId)
          break
        }
      }

      raw_mid <- riot_mid(m)
      target_meta[[sampled_supp$match_id[[row_hit]]]] <- list(
        match_id     = sampled_supp$match_id[[row_hit]],
        raw_mid      = raw_mid,
        phase        = as.character(sampled_supp$phase[[row_hit]]),
        account      = alias,
        champion     = sampled_supp$champion[[row_hit]],
        mode_clean   = sampled_supp$mode_clean[[row_hit]],
        queue_type   = sampled_supp$queue_type[[row_hit]],
        win          = as.integer(sampled_supp$win[[row_hit]]),
        duree_min    = sampled_supp$duree_min[[row_hit]],
        my_pid       = my_pid,
        my_team      = my_team,
        opp_supp_pid = opp_supp_pid
      )
    }
  }

  # Completed legendary item IDs for first-item timing
  completed_ids <- as.integer(item_dict$item_id[item_dict$is_completed])

  # Load local timeline cache (stores compact parsed summaries, NOT 750KB raw JSONs)
  tl_cache <- list()
  if (file.exists(cache_file)) {
    tl_cache <- fromJSON(cache_file, simplifyVector = FALSE)
  }

  needed_mids <- names(target_meta)
  cache_keys <- vapply(target_meta, function(x) paste("v2", x$raw_mid, x$my_pid, sep = ":"), "")
  missing_mids <- needed_mids[!cache_keys %in% names(tl_cache)]
  message(sprintf(
    "Timelines: %d sampled matches across phases (%d cached, %d to fetch)",
    length(needed_mids), length(needed_mids) - length(missing_mids), length(missing_mids)
  ))

  if (isTRUE(fetch_missing) && length(missing_mids) > 0) {
    key <- get_riot_api_key(api_key = api_key)
    headers <- add_headers("X-Riot-Token" = key)

    for (i in seq_along(missing_mids)) {
      mid <- missing_mids[[i]]
      meta <- target_meta[[mid]]
      url <- sprintf("https://%s.api.riotgames.com/lol/match/v5/matches/%s/timeline", region, meta$raw_mid)
      res <- riot_get(url, headers)
      if (status_code(res) == 200) {
        tl <- content(res, as = "parsed")
        frames <- tl$info$frames
        my_pid <- meta$my_pid
        opp_pid <- meta$opp_supp_pid
        my_key <- as.character(my_pid)
        opp_key <- if (!is.na(opp_pid)) as.character(opp_pid) else NA_character_

        # 10m and 15m participant frames (frame 1 = 0m, frame 11 = 10m, frame 16 = 15m)
        get_pf <- function(frame_idx, pkey, field) {
          if (is.na(pkey) || length(frames) < frame_idx) return(NA_real_)
          stamp <- frames[[frame_idx]]$timestamp
          if (!length(stamp) || !is.finite(stamp) || abs(stamp - (frame_idx - 1) * 60000) > 5000 ||
              meta$duree_min < frame_idx - 1) return(NA_real_)
          pf <- frames[[frame_idx]]$participantFrames[[pkey]]
          if (is.null(pf) || is.null(pf[[field]])) return(NA_real_)
          as.numeric(pf[[field]])
        }

        g10 <- get_pf(11, my_key, "totalGold");  g10_opp <- get_pf(11, opp_key, "totalGold")
        x10 <- get_pf(11, my_key, "xp");         x10_opp <- get_pf(11, opp_key, "xp")
        g15 <- get_pf(16, my_key, "totalGold");  g15_opp <- get_pf(16, opp_key, "totalGold")
        x15 <- get_pf(16, my_key, "xp");         x15_opp <- get_pf(16, opp_key, "xp")

        oracle_min <- NA_real_
        first_leg_min <- NA_real_
        first_leg_id  <- NA_integer_
        wards_early <- 0L
        wards_late  <- 0L
        wards_killed <- 0L
        events_compact <- list()

        for (fr in frames) {
          evs <- fr$events
          if (is.null(evs) || length(evs) == 0) next
          for (ev in evs) {
            etype <- ev$type
            t_min <- if (!is.null(ev$timestamp)) as.numeric(ev$timestamp) / 60000 else NA_real_

            if (identical(etype, "ITEM_PURCHASED") && identical(as.integer(ev$participantId), my_pid)) {
              iid <- as.integer(ev$itemId)
              if (identical(iid, 3364L) && is.na(oracle_min)) {
                oracle_min <- round(t_min, 2)
              }
              if ((iid %in% completed_ids) && is.na(first_leg_min)) {
                first_leg_min <- round(t_min, 2)
                first_leg_id  <- iid
              }
            } else if (identical(etype, "WARD_PLACED") && identical(as.integer(ev$creatorId), my_pid)) {
              if (!is.na(t_min)) {
                if (t_min <= 15) wards_early <- wards_early + 1L else wards_late <- wards_late + 1L
              }
              # Note: Riot WARD_PLACED events don't always carry position; capture if present
              if (!is.null(ev$position) && !is.null(ev$position$x) && !is.null(ev$position$y)) {
                events_compact[[length(events_compact) + 1L]] <- list(
                  type = "WARD_PLACED", minute = round(t_min, 1),
                  x = as.integer(ev$position$x), y = as.integer(ev$position$y)
                )
              }
            } else if (identical(etype, "WARD_KILL") && identical(as.integer(ev$killerId), my_pid)) {
              wards_killed <- wards_killed + 1L
            } else if (identical(etype, "CHAMPION_KILL") && identical(as.integer(ev$victimId), my_pid)) {
              if (!is.null(ev$position) && !is.null(ev$position$x) && !is.null(ev$position$y)) {
                events_compact[[length(events_compact) + 1L]] <- list(
                  type = "DEATH", minute = round(t_min, 1),
                  x = as.integer(ev$position$x), y = as.integer(ev$position$y)
                )
              }
            } else if (identical(etype, "CHAMPION_KILL") &&
                       (identical(as.integer(ev$killerId), my_pid) ||
                        (!is.null(ev$assistingParticipantIds) && my_pid %in% unlist(ev$assistingParticipantIds)))) {
              if (!is.null(ev$position) && !is.null(ev$position$x) && !is.null(ev$position$y)) {
                events_compact[[length(events_compact) + 1L]] <- list(
                  type = "TAKEDOWN", minute = round(t_min, 1),
                  x = as.integer(ev$position$x), y = as.integer(ev$position$y)
                )
              }
            }
          }
        }

        tl_cache[[cache_keys[[mid]]]] <- list(
          ok            = TRUE,
          oracle_min    = oracle_min,
          first_leg_min = first_leg_min,
          first_leg_id  = first_leg_id,
          gold_10m      = g10,
          gold_diff_10m = g10 - g10_opp,
          xp_diff_10m   = x10 - x10_opp,
          gold_15m      = g15,
          gold_diff_15m = g15 - g15_opp,
          xp_diff_15m   = x15 - x15_opp,
          wards_early   = wards_early,
          wards_late    = wards_late,
          wards_killed  = wards_killed,
          events        = events_compact
        )
      } else if (status_code(res) == 404L) {
        warning("Timeline unavailable. Skipped.")
      } else stop(sprintf("Timeline HTTP %d", status_code(res)))

      if (i %% 20 == 0 || i == length(missing_mids)) {
        dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
        write_json(tl_cache, cache_file, auto_unbox = TRUE, na = "null", digits = NA)
        message(sprintf("   Progress: %d / %d timelines fetched", i, length(missing_mids)))
      }
      Sys.sleep(1.2)
    }
  }

  # Assemble strictly anonymous summary & spatial event tables
  sum_rows <- list()
  ev_rows  <- list()
  num_or_na <- function(v) if (is.null(v) || length(v) == 0 || is.na(v)) NA_real_ else as.numeric(v)

  for (mid in needed_mids) {
    c_item <- tl_cache[[cache_keys[[mid]]]]
    meta <- target_meta[[mid]]
    if (is.null(c_item) || !isTRUE(c_item$ok)) next

    sum_rows[[mid]] <- data.frame(
      match_id        = mid,
      phase           = meta$phase,
      account         = meta$account,
      champion        = meta$champion,
      mode_clean      = meta$mode_clean,
      queue_type      = meta$queue_type,
      team_side       = ifelse(meta$my_team == 100L, "Blue", "Red"),
      win             = meta$win,
      duree_min       = meta$duree_min,
      oracle_swap_min = num_or_na(c_item$oracle_min),
      first_item_min  = num_or_na(c_item$first_leg_min),
      first_item_id   = as.integer(num_or_na(c_item$first_leg_id)),
      gold_10m        = num_or_na(c_item$gold_10m),
      gold_diff_10m   = num_or_na(c_item$gold_diff_10m),
      xp_diff_10m     = num_or_na(c_item$xp_diff_10m),
      gold_15m        = num_or_na(c_item$gold_15m),
      gold_diff_15m   = num_or_na(c_item$gold_diff_15m),
      xp_diff_15m     = num_or_na(c_item$xp_diff_15m),
      wards_early_15m = as.integer(num_or_na(c_item$wards_early)),
      wards_late_15m  = as.integer(num_or_na(c_item$wards_late)),
      wards_killed_tl = as.integer(num_or_na(c_item$wards_killed)),
      stringsAsFactors = FALSE
    )

    if (!is.null(c_item$events) && length(c_item$events) > 0) {
      ev_rows[[mid]] <- bind_rows(lapply(c_item$events, function(e) {
        data.frame(
          match_id   = mid,
          phase      = meta$phase,
          team_side  = ifelse(meta$my_team == 100L, "Blue", "Red"),
          win        = meta$win,
          event_type = e$type,
          minute     = as.numeric(e$minute),
          x          = as.integer(e$x),
          y          = as.integer(e$y),
          stringsAsFactors = FALSE
        )
      }))
    }
  }

  empty_summary <- tibble(match_id = character(), phase = character(), account = character(),
    champion = character(), mode_clean = character(), queue_type = character(), team_side = character(),
    win = integer(), duree_min = double(), oracle_swap_min = double(), first_item_min = double(),
    first_item_id = integer(), gold_10m = double(), gold_diff_10m = double(), xp_diff_10m = double(),
    gold_15m = double(), gold_diff_15m = double(), xp_diff_15m = double(), wards_early_15m = integer(),
    wards_late_15m = integer(), wards_killed_tl = integer())
  empty_events <- tibble(match_id = character(), phase = character(), team_side = character(),
    win = integer(), event_type = character(), minute = double(), x = integer(), y = integer())
  list(
    summary = bind_rows(empty_summary, bind_rows(sum_rows)) %>% arrange(match_id),
    events  = bind_rows(empty_events, bind_rows(ev_rows))
  )
}
