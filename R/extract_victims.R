# Run from the project root: Rscript R/extract_victims.R <archive directory>
source("R/extract_data.R", encoding = "UTF-8")

victim_index <- function(archives, games) {
  paths <- list.files(archives, "^mes_matchs_.*[.]json$", full.names = TRUE, recursive = TRUE)
  paths <- paths[!endsWith(paths, ".owner.json")]
  targets <- vector("list", nrow(games))
  dates <- split(games$date_heure, games$account)
  if (!nrow(games) || !all(grepl("^M[0-9]+$", games$match_id)) || anyDuplicated(games$match_id))
    stop("Invalid anonymous match table.")

  for (path in paths) {
    archive <- fromJSON(path, simplifyVector = FALSE)
    times <- vapply(archive, function(m) m$info$gameCreation, 0)
    when <- format(as.POSIXct(times / 1000, origin = "1970-01-01", tz = "Europe/Paris"),
                   "%Y-%m-%d %H:%M:%S")
    # Match the archive to the account with the most shared start times.
    scores <- vapply(dates, function(d) sum(d %in% when), 0)
    if (!max(scores)) next
    if (sum(scores == max(scores)) != 1L) stop("Ambiguous archive.")
    mine <- which(games$account == names(which.max(scores)))
    if (anyDuplicated(games$date_heure[mine])) stop("Ambiguous match time.")
    rows <- mine[match(when, games$date_heure[mine])]
    owner <- archive_owner(path)
    name_tag <- strsplit(basename(dirname(path)), "#", fixed = TRUE)[[1]]
    for (j in which(!is.na(rows))) {
      i <- rows[j]
      m <- archive[[j]]
      ps <- m$info$participants
      idx <- suppressWarnings(participant_index(ps, name_tag[1], owner, name_tag[2]))
      if (!length(idx)) idx <- participant_index(ps, name_tag[1], NULL, name_tag[2])
      if (!length(idx)) next
      me <- ps[[idx]]
      if (!is.null(targets[[i]]) || !valid_match(m$info, me) ||
          me$championName != games$champion[i] || player_role(me) != games$role[i])
        stop("Archive and match table disagree.")
      mid <- riot_mid(m)
      if (!grepl("^[A-Za-z0-9]+_[0-9]+$", mid)) stop("Invalid match reference.")
      ids <- vapply(ps, function(p) as.character(p$participantId), "")
      champions <- setNames(lapply(ps, function(p) p$championName), ids)
      # Anonymous match numbers can change when the table is rebuilt.
      key <- as.character(openssl::sha256(charToRaw(paste(mid, me$participantId))))
      targets[[i]] <- list(mid = mid, key = key, me = me$participantId, champions = champions,
                           info = m$info)
    }
  }
  missing <- sum(vapply(targets, is.null, TRUE))
  if (missing) stop(sprintf("Cannot match %d games to the archives.", missing))
  targets
}

victim_client <- function(get, pause) {
  path <- Sys.getenv("RIOT_API_KEY_FILE")
  key <- tryCatch(suppressWarnings({
    if (!nzchar(path)) get_riot_api_key() else {
      if (!file.exists(path)) stop("Missing key file.")
      value <- trimws(paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
      if (startsWith(value, "{")) parse_json(value)$api_key else value
    }
  }), error = function(e) NULL)
  if (!one_string(key) || grepl("[[:space:]]", key))
    stop("Missing or invalid Riot key. Check RIOT_API_KEY_FILE.", call. = FALSE)
  config <- c(add_headers("X-Riot-Token" = key), httr::config(followlocation = 0L, verbose = FALSE))

  # Keep the shared retry logic and pace every GET, including retries.
  source("R/riot_helpers.R", local = TRUE, encoding = "UTF-8")
  Sys.sleep <- pause
  GET <- function(...) {
    pause(1.2)
    get(...)
  }
  function(mid) {
    url <- sprintf("https://europe.api.riotgames.com/lol/match/v5/matches/%s/timeline", mid)
    for (attempt in 1:3) {
      res <- tryCatch(suppressWarnings(riot_get(url, config)), error = function(e)
        stop("Riot request failed. Check the connection or retry later.", call. = FALSE))
      code <- status_code(res)
      if (code %in% c(401L, 403L))
        stop(sprintf("Riot HTTP %d. Check or renew the API key.", code), call. = FALSE)
      if (code == 404L) return(NULL)
      if (code == 200L) {
        # JSON parser errors may quote private response data.
        timeline <- tryCatch(suppressWarnings(parse_json(rawToChar(res$content))), error = function(e) NULL)
        if (!is.list(timeline) || !length(timeline$info$frames)) stop("Invalid timeline.", call. = FALSE)
        return(timeline)
      }
      # Other 5xx codes are not retried by riot_get.
      if (code < 500L || code >= 600L || attempt == 3L) stop(sprintf("Riot HTTP %d.", code))
      pause(2^attempt)
    }
  }
}

compact_kills <- function(timeline, target) {
  if (is.null(timeline)) return(list(missing = TRUE))
  events <- list()
  for (frame in timeline$info$frames) for (e in frame$events) {
    if (!identical(e$type, "CHAMPION_KILL")) next
    helpers <- unlist(e$assistingParticipantIds)
    ids <- names(target$champions)
    if (length(e$timestamp) != 1L || length(e$killerId) != 1L || length(e$victimId) != 1L ||
        !e$killerId %in% c("0", ids) || !all(c(e$victimId, helpers) %in% ids))
      stop("Invalid kill event.")
    if (!target$me %in% c(e$killerId, e$victimId, helpers)) next
    # Each row holds minute, killer, victim and zero or more helpers.
    events[[length(events) + 1L]] <- c(floor(e$timestamp / 60000), e$killerId, e$victimId, helpers)
  }
  list(champions = target$champions, events = events)
}

victim_duels <- function(entry, me, game) {
  opponents <- unique(c(unlist(entry$champions), "Autre"))
  counts <- matrix(0L, length(opponents), 4L,
                   dimnames = list(opponents, c("kills", "assists", "deaths", "deaths_assist")))
  for (event in entry$events) {
    e <- unlist(event)
    killer <- e[2]
    victim <- e[3]
    helpers <- unique(e[-(1:3)])
    if (victim == me) {
      foe <- if (killer == 0) "Autre" else entry$champions[[as.character(killer)]]
      counts[foe, 3] <- counts[foe, 3] + 1L
      for (id in helpers) {
        foe <- entry$champions[[as.character(id)]]
        counts[foe, 4] <- counts[foe, 4] + 1L
      }
    } else {
      foe <- entry$champions[[as.character(victim)]]
      col <- if (killer == me) 1L else 2L
      counts[foe, col] <- counts[foe, col] + 1L
    }
  }
  rows <- data.frame(game[c("match_id", "champion", "role")], opponent = opponents,
                     counts, row.names = NULL)
  rows[rowSums(counts) > 0, ]
}

extract_victims <- function(archives, data_dir = "data", get = httr::GET, pause = Sys.sleep) {
  private <- file.path(data_dir, "private")
  games <- subset(read.csv(file.path(private, "matches_clean.csv")), is_pvp_sr)
  targets <- tryCatch(suppressWarnings(victim_index(archives, games)), error = function(e)
    stop("Cannot map the archives. Check the directory and private match table.", call. = FALSE))
  cache_file <- file.path(data_dir, "cache_kills.local.json")
  cache <- if (file.exists(cache_file)) fromJSON(cache_file, simplifyVector = FALSE) else list()
  pending <- 0L
  save_cache <- function() {
    tmp <- tempfile("cache_kills_", tmpdir = data_dir)
    on.exit(unlink(tmp))
    write_json(cache, tmp, auto_unbox = TRUE)
    if (!file.rename(tmp, cache_file)) stop("Cannot replace the local cache.")
  }
  on.exit(if (pending > 0L) save_cache())
  fetch <- NULL
  rows <- list()
  mismatches <- 0L
  stats <- c("kills", "assists", "deaths")
  for (i in seq_along(targets)) {
    target <- targets[[i]]
    if (is.null(cache[[target$key]])) {
      if (is.null(fetch)) fetch <- victim_client(get, pause)
      cache[[target$key]] <- compact_kills(fetch(target$mid), target)
      pending <- pending + 1L
      if (pending == 20L) {
        save_cache()
        pending <- 0L
        message(sprintf("Timelines checked: %d / %d", i, nrow(games)))
      }
    }
    entry <- cache[[target$key]]
    if (isTRUE(entry$missing)) next
    duels <- victim_duels(entry, target$me, games[i, ])
    rows[[length(rows) + 1L]] <- duels
    mismatches <- mismatches + any(colSums(duels[stats]) != unlist(games[i, stats]))
  }
  if (pending > 0L) save_cache()
  pending <- 0L
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(match_id = character(), champion = character(), role = character(), opponent = character(),
               kills = integer(), assists = integer(), deaths = integer(), deaths_assist = integer())
  csv <- file.path(private, "duels.csv")
  write.csv(out, csv, row.names = FALSE)
  if (!file.copy(csv, data_dir, overwrite = TRUE)) stop("Cannot copy duels.csv.")
  message(sprintf("Covered: %d / %d games. Missing (404): %d. Games with KDA differences: %d.",
                  length(rows), nrow(games), nrow(games) - length(rows), mismatches))
  invisible(out)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L) stop("Usage: Rscript R/extract_victims.R <archive directory>")
  extract_victims(args[1])
}
