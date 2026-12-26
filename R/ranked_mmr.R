library(httr)
library(jsonlite)
library(dplyr)

#' Convert LoL Tier + Division + LP into a continuous numeric visible rank score
#'
#' Scale: 100 points per division (Iron IV = 0..99, Bronze IV = 400..499,
#' Silver IV = 800..899, Gold IV = 1200..1299, ..., Master+ = 2800 + LP).
#'
#' @param tier Character tier ("IRON", "BRONZE", "SILVER", ..., "CHALLENGER").
#' @param rank Character division ("IV", "III", "II", "I"). Ignored for Master+.
#' @param lp Numeric league points (0..100 for Iron-Diamond, unbounded for Master+).
#' @return Numeric scalar score (or NA_real_ if unranked/unknown).
rank_to_mmr_score <- function(tier, rank = "IV", lp = 0) {
  if (is.null(tier) || length(tier) == 0 || is.na(tier) || !nzchar(tier)) {
    return(NA_real_)
  }
  tier_u <- toupper(trimws(as.character(tier)))
  rank_u <- toupper(trimws(as.character(rank)))
  lp_val <- suppressWarnings(as.numeric(lp))
  if (is.na(lp_val)) lp_val <- 0

  tier_base <- c(
    "IRON" = 0, "BRONZE" = 400, "SILVER" = 800, "GOLD" = 1200,
    "PLATINUM" = 1600, "EMERALD" = 2000, "DIAMOND" = 2400,
    "MASTER" = 2800, "GRANDMASTER" = 2800, "CHALLENGER" = 2800
  )
  if (!(tier_u %in% names(tier_base))) return(NA_real_)

  if (tier_u %in% c("MASTER", "GRANDMASTER", "CHALLENGER")) {
    return(2800 + lp_val)
  }

  div_offset <- c("IV" = 0, "III" = 100, "II" = 200, "I" = 300)
  off <- if (rank_u %in% names(div_offset)) unname(div_offset[[rank_u]]) else 0
  unname(tier_base[[tier_u]]) + off + lp_val
}

#' Convert a continuous numeric visible rank score back to a readable LoL rank label
#'
#' @param score Numeric vector of scores on the `rank_to_mmr_score` scale.
#' @return Character vector (e.g., "Bronze III 59 LP").
mmr_score_to_label <- function(score) {
  tiers <- c("Iron", "Bronze", "Silver", "Gold", "Platinum", "Emerald", "Diamond")
  divs  <- c("IV", "III", "II", "I")

  vapply(score, function(s) {
    if (is.na(s)) return(NA_character_)
    s <- max(0, round(s))
    if (s >= 2800) {
      return(sprintf("Master+ %d LP", round(s - 2800)))
    }
    t_idx <- floor(s / 400) + 1
    rem   <- s %% 400
    d_idx <- floor(rem / 100) + 1
    lp    <- round(rem %% 100)
    sprintf("%s %s %d LP", tiers[t_idx], divs[d_idx], lp)
  }, character(1))
}

#' Fetch Ranked Solo/Duo (RANKED_SOLO_5x5) lobby rank averages via Riot League-v4
#'
#' Queries `league/v4/entries/by-puuid/{puuid}` for unique players appearing in
#' Ranked Solo/Duo matches (`queueId == 420`), caches results locally in a
#' gitignored JSON file, and returns strictly anonymized per-match aggregates
#' (no PUUIDs or Riot IDs in the returned data frame).
#'
#' @param json_files Named character vector of raw match JSON paths (names = account aliases).
#' @param account_game_names Named character vector of real game_names (names = account aliases).
#' @param platform Platform routing host for League-v4 (auto from Match-v5 by default).
#' @param cache_file Local gitignored cache file for PUUID -> Solo/Duo rank lookups.
#' @param api_key Optional Riot API key (falls back to `get_riot_api_key()`).
#' @return A data frame of anonymized Ranked Solo/Duo matches with observed lobby ranks.
fetch_solo_ranked_lobbies <- function(json_files,
                                      account_game_names,
                                      platform = NULL,
                                      cache_file = "data/cache_solo_ranks.local.json",
                                      api_key = NULL,
                                      fetch_missing = TRUE, owners = NULL, tags = NULL, tz = "Europe/Paris") {
  if (!exists("participant_index", mode = "function")) source("R/riot_helpers.R", encoding = "UTF-8")
  # Load local peer rank cache if available
  peer_cache <- list()
  if (file.exists(cache_file)) {
    peer_cache <- fromJSON(cache_file, simplifyVector = FALSE)
  }

  # Collect Ranked Solo/Duo (queueId == 420) matches across accounts
  solo_matches <- list()
  for (alias in names(json_files)) {
    jpath <- json_files[[alias]]
    gname <- account_game_names[[alias]]
    if (!file.exists(jpath)) next
    mlist <- fromJSON(jpath, simplifyVector = FALSE)
    for (m in mlist) {
      info <- m$info
      if (is.null(info) || is.null(info$queueId) || info$queueId != 420L) next
      ps <- info$participants
      if (is.null(ps) || length(ps) == 0) next
      owner <- owners[[alias]]
      if (!one_string(owner)) owner <- archive_owner(jpath)
      idx <- participant_index(ps, gname, owner, tags[[alias]])
      if (!length(idx)) next
      me <- ps[[idx]]
      if (!valid_match(info, me) || !one_string(me$puuid)) next
      server <- if (is.null(platform)) tolower(sub("_.*", "", riot_mid(m))) else tolower(platform)
      if (!grepl("^[a-z]{2,5}[0-9]?$", server)) stop("Invalid League-v4 platform.")
      is_remake <- isTRUE(me$gameEndedInEarlySurrender) || ((info$gameDuration / 60) < 5)
      if (is_remake) next

      all_puuids <- vapply(ps, function(p) ifelse(is.null(p$puuid), "", p$puuid), character(1))
      my_puuid   <- all_puuids[[idx]]
      my_team_id <- me$teamId
      team_puuids <- setdiff(
        vapply(Filter(function(p) identical(p$teamId, my_team_id), ps),
               function(p) ifelse(is.null(p$puuid), "", p$puuid), character(1)),
        my_puuid
      )
      peer_puuids <- setdiff(all_puuids[nzchar(all_puuids)], my_puuid)

      solo_matches[[paste0(alias, "_", riot_mid(m))]] <- list(
        platform = server,
        account     = alias,
        date_heure  = format(as.POSIXct(info$gameCreation / 1000, origin = "1970-01-01", tz = tz), "%Y-%m-%d %H:%M:%S"),
        win         = as.integer(isTRUE(me$win)),
        champion    = me$championName,
        role        = player_role(me),
        my_puuid    = my_puuid,
        team_puuids = team_puuids[nzchar(team_puuids)],
        peer_puuids = peer_puuids
      )
    }
  }

  if (length(solo_matches) == 0) {
    message("No Ranked Solo/Duo matches. Skipping League-v4.")
    return(tibble(solo_match_num = integer(), account = character(), date_heure = character(),
      win = integer(), champion = character(), role = character(), queue_context = character(),
      n_ranked_peers = integer(), lobby_mmr_mean = double(), lobby_mmr_median = double(),
      lobby_mmr_sd = double(), lobby_rank_label = character(), account_curr_score = double(),
      account_curr_label = character(), account_curr_wins = integer(), account_curr_losses = integer()))
  }

  needed_puuids <- unique(unlist(lapply(solo_matches, function(x) paste(x$platform, c(x$my_puuid, x$peer_puuids), sep = ":"))))
  missing_puuids <- setdiff(needed_puuids, names(peer_cache))
  message(sprintf(
    "Ranked Solo/Duo: %d valid matches | %d unique players (%d cached, %d to fetch)",
    length(solo_matches), length(needed_puuids), length(needed_puuids) - length(missing_puuids), length(missing_puuids)
  ))

  if (isTRUE(fetch_missing) && length(missing_puuids) > 0) {
    key <- get_riot_api_key(api_key = api_key)
    headers <- add_headers("X-Riot-Token" = key)

    for (i in seq_along(missing_puuids)) {
      p_id <- missing_puuids[[i]]
      url <- sprintf("https://%s.api.riotgames.com/lol/league/v4/entries/by-puuid/%s", sub(":.*", "", p_id), sub("^[^:]+:", "", p_id))
      res <- riot_get(url, headers)
      if (status_code(res) == 200) {
        entries <- content(res, as = "parsed")
        solo_entry <- Filter(function(e) identical(e$queueType, "RANKED_SOLO_5x5"), entries)
        if (length(solo_entry) > 0) {
          se <- solo_entry[[1]]
          peer_cache[[p_id]] <- list(
            tier   = se$tier,
            rank   = se$rank,
            lp     = se$leaguePoints,
            wins   = se$wins,
            losses = se$losses,
            score  = rank_to_mmr_score(se$tier, se$rank, se$leaguePoints)
          )
        } else {
          peer_cache[[p_id]] <- list(tier = NA_character_, rank = NA_character_, lp = NA_real_, wins = NA_integer_, losses = NA_integer_, score = NA_real_)
        }
      } else if (status_code(res) == 404L) {
        warning("Rank unavailable. Skipped.")
      } else stop(sprintf("League-v4 HTTP %d", status_code(res)))

      # Periodic cache flush so progress is never lost
      if (i %% 25 == 0 || i == length(missing_puuids)) {
        dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
        write_json(peer_cache, cache_file, auto_unbox = TRUE, na = "null", digits = NA)
        message(sprintf("   Progress: %d / %d Solo/Duo player ranks fetched", i, length(missing_puuids)))
      }
      Sys.sleep(1.2)
    }
  }

  # Detect likely DuoQ matches anonymously (teammate PUUID appearing in >= 2 matches for the same account)
  repeated_mates_by_acc <- list()
  for (alias in unique(vapply(solo_matches, function(x) x$account, character(1)))) {
    acc_ms <- Filter(function(x) identical(x$account, alias), solo_matches)
    mate_tab <- table(unlist(lapply(acc_ms, function(x) x$team_puuids)))
    repeated_mates_by_acc[[alias]] <- names(mate_tab[mate_tab >= 2])
  }

  # Aggregate strictly anonymous per-match lobby MMR scores
  rows <- lapply(solo_matches, function(m) {
    peer_scores <- vapply(m$peer_puuids, function(pid) {
      entry <- peer_cache[[paste(m$platform, pid, sep = ":")]]
      if (is.null(entry) || is.null(entry$score) || is.na(entry$score)) NA_real_ else as.numeric(entry$score)
    }, numeric(1))

    is_duo <- any(m$team_puuids %in% repeated_mates_by_acc[[m$account]])

    my_entry <- peer_cache[[paste(m$platform, m$my_puuid, sep = ":")]]
    my_curr_score <- if (!is.null(my_entry) && !is.null(my_entry$score) && !is.na(my_entry$score)) as.numeric(my_entry$score) else NA_real_
    my_curr_wins  <- if (!is.null(my_entry) && !is.null(my_entry$wins)) as.integer(my_entry$wins) else NA_integer_
    my_curr_loss  <- if (!is.null(my_entry) && !is.null(my_entry$losses)) as.integer(my_entry$losses) else NA_integer_

    valid_peers <- peer_scores[!is.na(peer_scores)]
    data.frame(
      account              = m$account,
      date_heure           = m$date_heure,
      win                  = m$win,
      champion             = m$champion,
      role                 = m$role,
      queue_context        = ifelse(is_duo, "DuoQ", "Solo pur"),
      n_ranked_peers       = length(valid_peers),
      lobby_mmr_mean       = if (length(valid_peers) > 0) round(mean(valid_peers), 1) else NA_real_,
      lobby_mmr_median     = if (length(valid_peers) > 0) round(median(valid_peers), 1) else NA_real_,
      lobby_mmr_sd         = if (length(valid_peers) > 1) round(sd(valid_peers), 1) else NA_real_,
      lobby_rank_label     = if (length(valid_peers) > 0) mmr_score_to_label(mean(valid_peers)) else NA_character_,
      account_curr_score   = my_curr_score,
      account_curr_label   = mmr_score_to_label(my_curr_score),
      account_curr_wins    = my_curr_wins,
      account_curr_losses  = my_curr_loss,
      stringsAsFactors     = FALSE
    )
  })

  df_solo <- bind_rows(rows) %>%
    arrange(as.POSIXct(date_heure, tz = tz)) %>%
    mutate(solo_match_num = row_number()) %>%
    relocate(solo_match_num)

  df_solo
}
