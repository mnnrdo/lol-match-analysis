# Minute when each Support finishes the item quest, and lane minions, in my Support games.
# Run from the project root: Rscript R/extract_quest.R <archive directory>
source("R/extract_victims.R", encoding = "UTF-8")

COMPASS <- 3866L # Runic Compass. It is destroyed when it becomes Bounty of Worlds: the quest is done.

# Seconds at which the compass disappears for one player, NA if the quest is not finished.
quest_seconds <- function(events, who) {
  s <- unlist(lapply(events, function(e)
    if (e$who == who && e$type == "ITEM_DESTROYED" && e$id == COMPASS) e$s))
  if (length(s)) min(s) else NA_real_ # the item can be sold and bought again later
}

compact_quest <- function(timeline, me, opp) {
  if (is.null(timeline)) return(list(missing = TRUE))
  events <- list()
  for (frame in timeline$info$frames) for (e in frame$events) {
    who <- match(e$participantId, c(me, opp))
    if (!identical(e$type, "ITEM_DESTROYED") || !identical(as.integer(e$itemId), COMPASS) || is.na(who)) next
    events[[length(events) + 1L]] <- list(who = c("me", "opp")[who], type = e$type,
                                          s = round(e$timestamp / 1000), id = e$itemId)
  }
  list(ev = events)
}

extract_quest <- function(archives, data_dir = "data", get = httr::GET, pause = Sys.sleep) {
  games <- subset(read.csv(file.path(data_dir, "private", "matches_clean.csv")), is_pvp_sr)
  targets <- tryCatch(suppressWarnings(victim_index(archives, games)), error = function(e)
    stop("Cannot map the archives. Check the directory and private match table.", call. = FALSE))
  cache_file <- file.path(data_dir, "cache_quest.local.json")
  cache <- if (file.exists(cache_file)) fromJSON(cache_file, simplifyVector = FALSE) else list()
  save_cache <- function() write_json(cache, cache_file, auto_unbox = TRUE)
  on.exit(save_cache())
  fetch <- NULL
  rows <- list()
  value <- function(x) if (is.numeric(x) && length(x) == 1L) x else NA_real_
  for (i in which(games$role == "UTILITY")) {
    target <- targets[[i]]
    ps <- target$info$participants
    ids <- vapply(ps, function(p) p$participantId, 0)
    me <- ps[[match(target$me, ids)]]
    rival <- Filter(function(p) p$teamId != me$teamId && player_role(p) == "UTILITY", ps)
    rival <- if (length(rival) == 1L) rival[[1]] else NULL
    if (is.null(cache[[target$key]])) {
      if (is.null(fetch)) fetch <- victim_client(get, pause)
      cache[[target$key]] <- compact_quest(fetch(target$mid), target$me, value(rival$participantId))
      if (length(rows) %% 20L == 0L) save_cache()
    }
    entry <- cache[[target$key]]
    if (isTRUE(entry$missing)) next
    rows[[length(rows) + 1L]] <- data.frame(
      match_id = games$match_id[i], opponent = !is.null(rival),
      quest_s = quest_seconds(entry$ev, "me"), opp_quest_s = quest_seconds(entry$ev, "opp"),
      lane = value(me$totalMinionsKilled), opp_lane = value(rival$totalMinionsKilled),
      lane10 = value(me$challenges$laneMinionsFirst10Minutes),
      opp_lane10 = value(rival$challenges$laneMinionsFirst10Minutes),
      in_time = value(me$challenges$completeSupportQuestInTime),
      opp_in_time = value(rival$challenges$completeSupportQuestInTime))
  }
  out <- do.call(rbind, rows)
  write.csv(out, file.path(data_dir, "support_quest.csv"), row.names = FALSE, na = "")
  message(sprintf("Support games: %d. Quest finished: me %d, opponent %d.", nrow(out),
                  sum(!is.na(out$quest_s)), sum(!is.na(out$opp_quest_s))))
  invisible(out)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L) stop("Usage: Rscript R/extract_quest.R <archive directory>")
  extract_quest(args[1])
}
