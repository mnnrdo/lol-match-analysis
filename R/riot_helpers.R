# Helpers shared by the local archives, the account endpoint, Match-v5 and League-v4.
riot_get <- function(url, headers_api, attempts = 5L) {
  for (i in seq_len(attempts)) {
    res <- GET(url, headers_api, httr::timeout(30))
    code <- status_code(res)
    if (!code %in% c(429L, 500L, 502L, 503L, 504L)) return(res)
    if (i == attempts) stop(sprintf("Riot HTTP %d after %d attempts. Retry later.", code, i))
    delay <- suppressWarnings(as.numeric(headers(res)[["retry-after"]]))
    if (length(delay) != 1L || !is.finite(delay) || delay < 0) delay <- max(10, 2^i)
    Sys.sleep(delay + 1)
  }
}

one_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)

archive_owner <- function(path) {
  owner_path <- paste0(path, ".owner.json")
  if (!file.exists(owner_path)) return(NULL)
  id <- jsonlite::fromJSON(owner_path)$puuid
  if (!one_string(id)) stop("Invalid local archive identity.")
  id
}

participant_index <- function(ps, name, puuid = NULL, tag = NULL) {
  field <- function(key) vapply(ps, function(p) if (one_string(p[[key]])) p[[key]] else "", "")
  if (one_string(puuid)) {
    idx <- which(field("puuid") == puuid)
  } else {
    idx <- which(tolower(field("riotIdGameName")) == tolower(name))
    if (one_string(tag)) idx <- idx[tolower(field("riotIdTagline")[idx]) == tolower(tag)]
  }
  if (length(idx) != 1L) {
    warning("Player missing or ambiguous. Match skipped. Configure a PUUID or refresh the archive.")
    return(integer())
  }
  idx
}

riot_mid <- function(m) {
  if (one_string(m$metadata$matchId)) return(m$metadata$matchId)
  if (one_string(m$info$platformId) && length(m$info$gameId) == 1L)
    return(paste0(toupper(m$info$platformId), "_", m$info$gameId))
  stop("Missing platform or Riot match ID.")
}

player_role <- function(p) {
  valid <- c("TOP", "JUNGLE", "MIDDLE", "BOTTOM", "UTILITY")
  for (role in list(p$teamPosition, p$individualPosition))
    if (one_string(role) && role %in% valid) return(role)
  "OTHER"
}

valid_match <- function(info, me) {
  is.numeric(info$gameCreation) && length(info$gameCreation) == 1L && is.finite(info$gameCreation) &&
  is.numeric(info$gameDuration) && length(info$gameDuration) == 1L && is.finite(info$gameDuration) &&
  info$gameDuration > 0 && is.logical(me$win) && length(me$win) == 1L && !is.na(me$win)
}
