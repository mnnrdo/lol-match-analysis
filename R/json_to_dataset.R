if (!exists("participant_index", mode = "function")) source("R/riot_helpers.R", encoding = "UTF-8")
library(jsonlite)
library(dplyr)

#' Map Riot queueId to a readable queue label
#'
#' @param queue_id Integer vector of Riot queue IDs.
#' @return Character vector of queue labels.
map_queue_type <- function(queue_id) {
  dplyr::case_when(
    queue_id == 400 ~ "Normal Draft",
    queue_id == 420 ~ "Ranked Solo/Duo",
    queue_id == 430 ~ "Normal Blind",
    queue_id == 440 ~ "Ranked Flex",
    queue_id == 450 ~ "ARAM",
    queue_id == 480 ~ "Swiftplay",
    queue_id == 490 ~ "Quickplay",
    queue_id %in% c(830, 840, 850, 870, 880, 890) ~ "Co-op vs. AI",
    queue_id == 0 ~ "Custom",
    TRUE ~ paste0("Other (", queue_id, ")")
  )
}

#' Safely extract a numeric scalar from a list/data.frame field
safe_num <- function(x, default = NA_real_) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(default)
  as.numeric(x[[1]])
}

#' Safely extract a character scalar from a list/data.frame field
safe_chr <- function(x, default = NA_character_) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(default)
  as.character(x[[1]])
}

#' Parse a raw Riot Match-v5 JSON export into a structured, enriched data frame
#'
#' Extracts player metrics (KDA, CS, damage, gold, vision, wards, kill participation,
#' team damage share), queue metadata, remake flags, and lobby-level averages
#' (average champion level and average summoner account level across all players
#' and across the 9 other players in the lobby).
#'
#' @param json_file Path to the raw JSON file produced by `extract_data()`.
#' @param game_name Riot ID game name used to locate the player inside each match.
#' @param account_label Label written in the `account` column (use an anonymous alias such as "Account_A").
#' @param tz Timezone for match timestamps (default: "Europe/Paris").
#' @return A tibble/data.frame of parsed matches sorted chronologically.
parse_matches_json <- function(json_file,
                               game_name,
                               account_label = "Account_A",
                               tz = "Europe/Paris",
                               puuid = archive_owner(json_file), tag = NULL) {
  if (!file.exists(json_file)) {
    stop(sprintf("Raw JSON file not found: %s", json_file))
  }

  message(sprintf("[%s] Loading JSON file...", account_label))
  matches_list <- fromJSON(json_file, simplifyVector = FALSE)

  extract_one_match <- function(match) {
    info <- match$info
    participants <- info$participants
    if (is.null(info) || is.null(participants) || length(participants) == 0) {
      return(NULL)
    }

    idx <- participant_index(participants, game_name, puuid, tag)
    if (!length(idx)) return(NULL)
    me <- participants[[idx]]
    if (!valid_match(info, me)) {
      warning("Missing timestamp, duration or result. Skipping invalid match.")
      return(NULL)
    }

    # Basic match metadata
    duration_sec <- safe_num(info$gameDuration, NA_real_)
    if (is.na(duration_sec) || duration_sec <= 0) return(NULL)
    duree_min <- duration_sec / 60

    queue_id <- as.integer(safe_num(info$queueId, NA_integer_))
    early_surrender <- isTRUE(me$gameEndedInEarlySurrender)
    is_remake <- early_surrender || (duree_min < 5)

    # Role: prefer teamPosition (more reliable in Summoner's Rift), fallback to individualPosition
    role <- player_role(me)

    # Core performance metrics
    kills   <- safe_num(me$kills, 0)
    deaths  <- safe_num(me$deaths, 0)
    assists <- safe_num(me$assists, 0)
    kda     <- ifelse(deaths == 0, kills + assists, round((kills + assists) / deaths, 2))

    total_cs <- safe_num(me$totalMinionsKilled, 0) + safe_num(me$neutralMinionsKilled, 0)
    dmg      <- safe_num(me$totalDamageDealtToChampions, 0)
    gold     <- safe_num(me$goldEarned, 0)
    vision   <- safe_num(me$visionScore, 0)

    wards_placed  <- safe_num(me$wardsPlaced, 0)
    wards_killed  <- safe_num(me$wardsKilled, 0)
    control_wards <- safe_num(me$visionWardsBoughtInGame, 0)

    # Team-relative metrics (prefer Riot `challenges`, fallback to direct team computation)
    my_team_id <- safe_num(me$teamId, NA_real_)
    teammates <- Filter(function(p) identical(safe_num(p$teamId, -1), my_team_id), participants)
    team_kills <- sum(vapply(teammates, function(p) safe_num(p$kills, 0), numeric(1)), na.rm = TRUE)
    team_dmg   <- sum(vapply(teammates, function(p) safe_num(p$totalDamageDealtToChampions, 0), numeric(1)), na.rm = TRUE)

    kp_chal <- if (!is.null(me$challenges)) safe_num(me$challenges$killParticipation, NA_real_) else NA_real_
    kill_participation <- if (!is.na(kp_chal)) {
      kp_chal
    } else if (team_kills > 0) {
      (kills + assists) / team_kills
    } else {
      0
    }

    dmg_share_chal <- if (!is.null(me$challenges)) safe_num(me$challenges$teamDamagePercentage, NA_real_) else NA_real_
    team_dmg_pct <- if (!is.na(dmg_share_chal)) {
      dmg_share_chal
    } else if (team_dmg > 0) {
      dmg / team_dmg
    } else {
      0
    }

    # Lobby average level metrics (completing the unfinished Rmd analysis block)
    all_champ_lvls <- vapply(participants, function(p) safe_num(p$champLevel, NA_real_), numeric(1))
    all_acct_lvls  <- vapply(participants, function(p) safe_num(p$summonerLevel, NA_real_), numeric(1))
    peer_acct_lvls <- all_acct_lvls[-idx]

    # --- In-game phase metrics (Early Laning vs Mid/Late Teamfights vs Macro/Objectives) ---
    ch <- if (!is.null(me$challenges)) me$challenges else list()

    # Early / Laning Phase
    cs_10m              <- safe_num(ch$laneMinionsFirst10Minutes, NA_real_)
    early_lane_adv      <- safe_num(ch$earlyLaningPhaseGoldExpAdvantage, NA_real_)
    lane_gold_exp_adv   <- safe_num(ch$laningPhaseGoldExpAdvantage, NA_real_)
    max_cs_adv_opp      <- safe_num(ch$maxCsAdvantageOnLaneOpponent, NA_real_)
    max_lvl_lead_opp    <- safe_num(ch$maxLevelLeadLaneOpponent, NA_real_)
    vis_adv_lane_opp    <- safe_num(ch$visionScoreAdvantageLaneOpponent, NA_real_)
    turret_plates       <- safe_num(ch$turretPlatesTaken, 0)
    takedowns_early     <- safe_num(ch$takedownsFirstXMinutes, 0)

    # Teamfight & Utility Phase
    heal_shield_eff     <- safe_num(ch$effectiveHealAndShielding, 0)
    save_ally           <- safe_num(ch$saveAllyFromDeath, 0)
    cc_kill_ally        <- safe_num(ch$immobilizeAndKillWithAlly, 0)
    pick_kill_ally      <- safe_num(ch$pickKillWithAlly, 0)
    skillshots_hit      <- safe_num(ch$skillshotsHit, 0)
    skillshots_dodged   <- safe_num(ch$skillshotsDodged, 0)
    time_dead_sec       <- safe_num(me$totalTimeSpentDead, 0)
    pct_time_dead       <- round(min(1, time_dead_sec / duration_sec), 4)
    time_cc_others      <- safe_num(me$timeCCingOthers, 0)

    # Macro & Objectives
    dragon_takedowns    <- safe_num(ch$dragonTakedowns, 0)
    baron_takedowns     <- safe_num(ch$baronTakedowns, 0)
    turret_takedowns    <- safe_num(me$turretTakedowns, safe_num(ch$turretTakedowns, 0))
    dmg_objectives      <- safe_num(me$damageDealtToObjectives, 0)

    # Itemization & Trinket (items 0..5 + trinket item6 + keystone rune)
    item_slots <- as.integer(c(
      safe_num(me$item0, 0), safe_num(me$item1, 0), safe_num(me$item2, 0),
      safe_num(me$item3, 0), safe_num(me$item4, 0), safe_num(me$item5, 0)
    ))
    item_slots <- item_slots[!is.na(item_slots) & item_slots > 0L]
    trinket_id <- as.integer(safe_num(me$item6, 0))
    keystone_id <- NA_integer_
    if (!is.null(me$perks) && !is.null(me$perks$styles) && length(me$perks$styles) >= 1) {
      s1 <- me$perks$styles[[1]]
      if (!is.null(s1$selections) && length(s1$selections) >= 1) {
        keystone_id <- as.integer(safe_num(s1$selections[[1]]$perk, NA_integer_))
      }
    }

    data.frame(
      raw_game_id         = riot_mid(match),
      raw_utc             = as.numeric(info$gameCreation) / 1000,
      account             = account_label,
      date_heure          = format(
        as.POSIXct(safe_num(info$gameCreation, NA_real_) / 1000, origin = "1970-01-01", tz = tz),
        "%Y-%m-%d %H:%M:%S"
      ),
      queue_id            = queue_id,
      queue_type          = map_queue_type(queue_id),
      mode_jeu            = safe_chr(info$gameMode, "UNKNOWN"),
      is_remake           = is_remake,
      champion            = safe_chr(me$championName, "Unknown"),
      role                = role,
      win                 = as.integer(isTRUE(me$win)),
      resultat            = ifelse(isTRUE(me$win), "Victoire", "Défaite"),
      duree_min           = round(duree_min, 2),
      kills               = as.integer(kills),
      deaths              = as.integer(deaths),
      assists             = as.integer(assists),
      kda                 = round(kda, 2),
      deaths_min          = round(deaths / duree_min, 3),
      cs                  = as.integer(total_cs),
      cs_min              = round(total_cs / duree_min, 2),
      degats              = as.integer(dmg),
      degats_min          = round(dmg / duree_min, 1),
      gold                = as.integer(gold),
      gold_min            = round(gold / duree_min, 1),
      vision              = as.integer(vision),
      vision_min          = round(vision / duree_min, 3),
      wards_placed        = as.integer(wards_placed),
      wards_killed        = as.integer(wards_killed),
      control_wards       = as.integer(control_wards),
      wards_placed_min    = round(wards_placed / duree_min, 3),
      wards_killed_min    = round(wards_killed / duree_min, 3),
      kill_participation  = round(kill_participation, 4),
      team_dmg_pct        = round(team_dmg_pct, 4),
      avg_lobby_champ_lvl = round(mean(all_champ_lvls, na.rm = TRUE), 2),
      avg_lobby_acct_lvl  = round(mean(all_acct_lvls, na.rm = TRUE), 1),
      avg_peers_acct_lvl  = round(mean(peer_acct_lvls, na.rm = TRUE), 1),
      # In-game phase columns
      cs_10m              = round(cs_10m, 1),
      early_lane_adv      = round(early_lane_adv, 3),
      lane_gold_exp_adv   = round(lane_gold_exp_adv, 3),
      max_cs_adv_opp      = round(max_cs_adv_opp, 1),
      max_lvl_lead_opp    = round(max_lvl_lead_opp, 2),
      vis_adv_lane_opp    = round(vis_adv_lane_opp, 3),
      turret_plates       = as.integer(turret_plates),
      takedowns_early     = as.integer(takedowns_early),
      heal_shield_min     = round(heal_shield_eff / duree_min, 1),
      save_ally           = as.integer(save_ally),
      cc_kill_ally        = as.integer(cc_kill_ally),
      pick_kill_ally      = as.integer(pick_kill_ally),
      skillshots_hit_min  = round(skillshots_hit / duree_min, 2),
      skillshots_dodged_min = round(skillshots_dodged / duree_min, 2),
      pct_time_dead       = pct_time_dead,
      time_cc_min         = round(time_cc_others / duree_min, 2),
      dragon_takedowns    = as.integer(dragon_takedowns),
      baron_takedowns     = as.integer(baron_takedowns),
      turret_takedowns    = as.integer(turret_takedowns),
      dmg_objectives_min  = round(dmg_objectives / duree_min, 1),
      trinket_id          = trinket_id,
      has_oracle_lens     = (trinket_id == 3364L),
      items_ids           = paste(item_slots, collapse = "|"),
      n_items_filled      = length(item_slots),
      keystone_id         = keystone_id,
      stringsAsFactors    = FALSE
    )
  }

  message(sprintf("[%s] Extracting match statistics...", account_label))
  df <- lapply(matches_list, extract_one_match) %>%
    bind_rows()

  if (nrow(df) == 0) {
    stop(sprintf("No valid matches extracted for %s.", account_label))
  }

  df <- df %>%
    arrange(raw_utc)

  message(sprintf("[%s] Extracted %d matches.", account_label, nrow(df)))
  df
}
