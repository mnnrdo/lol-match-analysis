# The other nine players of each game, reduced to what the page needs. No name and no identifier is written.
#   lobby_support.csv : one row per Support game, my direct opponent and my bot-lane partner
#   opponents.csv     : one row per enemy champion and game
#   bans.csv          : one row per ban, by team. The API does not link a ban to a player.
if (!exists("participant_index", mode = "function")) source("R/riot_helpers.R", encoding = "UTF-8")

extract_lobby <- function(json_files, account_game_names, owners = list(), tags = list(), games) {
  val <- function(x) if (is.null(x) || length(x) != 1L) NA else x
  ids <- function(m) vapply(m$info$participants, function(p) p$puuid, "")
  lobby <- opp <- bans <- list(); champ_name <- character()
  for (alias in names(json_files)) {
    archive <- jsonlite::fromJSON(json_files[[alias]], simplifyVector = FALSE)
    seen <- table(unlist(lapply(archive, ids))) # how many games of the archive each account appears in
    mine <- games[games$account == alias, ]
    for (m in archive) for (p in m$info$participants) champ_name[as.character(p$championId)] <- p$championName
    for (m in archive) {
      ps <- m$info$participants
      when <- format(as.POSIXct(m$info$gameCreation / 1000, origin = "1970-01-01", tz = "Europe/Paris"), "%Y-%m-%d %H:%M:%S")
      row <- mine[mine$date_heure == when, ]
      if (nrow(row) != 1L) next
      i <- suppressWarnings(participant_index(ps, account_game_names[[alias]], owners[[alias]], tags[[alias]]))
      if (!length(i)) i <- suppressWarnings(participant_index(ps, account_game_names[[alias]], NULL, tags[[alias]]))
      if (!length(i)) next
      me <- ps[[i]]; role <- player_role(me)
      ally <- vapply(ps, function(p) p$teamId == me$teamId, TRUE); roles <- vapply(ps, player_role, "")
      for (p in ps[!ally]) opp[[length(opp) + 1L]] <- data.frame(match_id = row$match_id, champion = p$championName, role = player_role(p))
      for (t in m$info$teams) for (b in t$bans) if (b$championId > 0) bans[[length(bans) + 1L]] <-
        data.frame(match_id = row$match_id, my_team = t$teamId == me$teamId, champion_id = b$championId)
      if (role != "UTILITY") next
      foe <- which(!ally & roles == "UTILITY"); adc <- which(ally & roles == "BOTTOM")
      dmg <- vapply(ps, function(p) as.numeric(val(p$totalDamageDealtToChampions)), 0)
      f <- if (length(foe) == 1L) ps[[foe]] else list()
      a <- if (length(adc) == 1L) adc else NA_integer_
      lobby[[length(lobby) + 1L]] <- data.frame(match_id = row$match_id,
        opp_champion = val(f$championName), opp_level = val(f$summonerLevel), opp_vision = val(f$visionScore),
        opp_placed = val(f$wardsPlaced), opp_killed = val(f$wardsKilled), opp_control = val(f$visionWardsBoughtInGame),
        opp_deaths = val(f$deaths), my_vision = me$visionScore, my_placed = me$wardsPlaced, my_deaths = me$deaths, duration_s = m$info$gameDuration,
        adc_champion = if (is.na(a)) NA else ps[[a]]$championName,
        adc_seen_again = if (is.na(a)) NA else seen[[ps[[a]]$puuid]] > 1,
        adc_damage_share = if (is.na(a)) NA else round(dmg[a] / sum(dmg[ally]), 4),
        adc_first = if (is.na(a)) NA else dmg[a] == max(dmg[ally]))
    }
  }
  bans <- do.call(rbind, bans)
  if (!is.null(bans)) bans$champion <- unname(champ_name[as.character(bans$champion_id)])
  list(lobby = unique(do.call(rbind, lobby)), opponents = do.call(rbind, opp), bans = bans)
}
