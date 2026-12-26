# Study tables: private originals, public copies.
#
# data/private/ (ignored by Git) holds the tables written by main.R, with the exact time of every game.
# data/ holds the published copies: the same games and statistics, but each date is reduced to a month,
# an hour, a weekday and a flag for patch 26.1. Every analysis runs from the published copies.
PATCH_DATE <- "2026-01-08"

add_calendar <- function(d, tz = "Europe/Paris") {
  t <- as.POSIXct(d$date_heure, tz = tz)
  d$mois <- format(t, "%Y-%m")
  d$heure <- as.integer(format(t, "%H"))
  d$jour_semaine <- (as.POSIXlt(t)$wday + 6L) %% 7L + 1L # 1 = Monday
  d$apres_maj <- format(t, "%Y-%m-%d") >= PATCH_DATE
  d
}

# Published tables have no exact time. `date_heure` is then a stand-in that keeps the order of the games,
# their month and their side of the patch: fine for sorting and grouping, meaningless as a real time.
read_games <- function(path, tz = "Europe/Paris") {
  d <- read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  if ("date_heure" %in% names(d)) return(add_calendar(d, tz))
  day <- ifelse(d$mois == substr(PATCH_DATE, 1, 7) & d$apres_maj, "-10", "-01")
  start <- as.POSIXct(paste0(d$mois, day, " 12:00"), tz = tz)
  d$date_heure <- format(start + ave(seq_len(nrow(d)), d$mois, FUN = seq_along), "%Y-%m-%d %H:%M:%S")
  d
}

publish_tables <- function(from = "data/private", to = "data") {
  put <- function(d, f) write.csv(d, file.path(to, f), row.names = FALSE, fileEncoding = "UTF-8")
  m <- add_calendar(read.csv(file.path(from, "matches_clean.csv"), stringsAsFactors = FALSE, fileEncoding = "UTF-8"))
  m <- m[order(m$match_id), ]
  m$date_heure <- NULL
  # Gaps between games: kept where a rule needs them (session: hours, phase: more than 30 days).
  m$gap_hours_pvp <- ifelse(m$gap_hours_pvp <= 12, round(m$gap_hours_pvp, 2), NA)
  m$gap_days_all <- ifelse(m$gap_days_all > 30, floor(m$gap_days_all), NA)
  first <- c("match_id", "account", "mois", "jour_semaine", "heure", "apres_maj")
  put(m[c(first, setdiff(names(m), first))], "matches_clean.csv")

  s <- add_calendar(read.csv(file.path(from, "ranked_solo_lobbies.csv"), stringsAsFactors = FALSE, fileEncoding = "UTF-8"))
  # Division only: the exact points and the win-loss record would point to one account.
  s$account_curr_score <- 100 * floor(s$account_curr_score / 100) + 50
  s$account_curr_label <- sub(" [0-9]+ LP$", "", s$account_curr_label)
  s[c("date_heure", "jour_semaine", "heure", "account_curr_wins", "account_curr_losses")] <- NULL
  put(s, "ranked_solo_lobbies.csv")
  for (f in c("timelines_support.csv", "map_events_support.csv", "lobby_support.csv", "opponents.csv", "bans.csv"))
    if (file.exists(file.path(from, f))) file.copy(file.path(from, f), file.path(to, f), overwrite = TRUE)
  invisible(TRUE)
}
