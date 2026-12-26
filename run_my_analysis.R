#!/usr/bin/env Rscript
# ==============================================================================
# run_my_analysis.R — Générateur personnel de tableau de bord League of Legends
# ==============================================================================
# Permet à n'importe quel joueur de réunir autant de comptes Riot qu'il le
# souhaite (1, 2, 5, 10+ comptes, sans anonymisation obligatoire), télécharger
# son historique via l'API Riot Match-v5 et générer son propre dashboard HTML
# interactif 100 % autonome (carte 2D, matrice de roam, duel Top-5 champions,
# validation temporelle & verdicts auto). Chaque rôle joué au moins 20 fois a sa
# propre analyse : un sélecteur en haut de la page permet de passer de l'un à l'autre.
#
# Utilisation :
#   Rscript run_my_analysis.R
#
# Prérequis :
#   - Une clé API Riot gratuite (valable 24h) sur https://developer.riotgames.com/
#   - Tous vos fichiers locaux sont enregistrés dans `output/` (ignoré par Git).
# ==============================================================================

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) invisible(Sys.setlocale("LC_CTYPE", ""))
suppressPackageStartupMessages({
  library(jsonlite)
  library(dplyr)
})

source("R/extract_data.R", encoding = "UTF-8")
source("R/json_to_dataset.R", encoding = "UTF-8")
source("R/merge_accounts.R", encoding = "UTF-8")
source("R/ranked_mmr.R", encoding = "UTF-8")
source("R/extract_timelines.R", encoding = "UTF-8")
source("R/build_dashboard.R", encoding = "UTF-8")

ask_line <- function(prompt, default = "") {
  cat(prompt)
  con <- if (interactive()) stdin() else file("stdin")
  ans <- tryCatch(readLines(con, n = 1, warn = FALSE), error = function(e) "")
  if (!interactive()) close(con)
  if (!length(ans)) stop("Fin de saisie inattendue.")
  ans <- trimws(paste(ans, collapse = ""))
  if (!nzchar(ans)) default else ans
}

cat("\n====================================================================\n")
cat("  LoL Data Science — Générateur de Tableau de Bord Personnel\n")
cat("====================================================================\n\n")

# 1. Clé API Riot (variable d'env RIOT_API_KEY, API_key.json, ou saisie directe)
api_key <- Sys.getenv("RIOT_API_KEY", unset = "")
if (!nzchar(trimws(api_key)) && file.exists("API_key.json")) {
  api_key <- tryCatch(fromJSON("API_key.json")$api_key, error = function(e) "")
}
if (!nzchar(trimws(api_key))) {
  cat("Récupérez votre clé gratuite (24h) sur : https://developer.riotgames.com/\n")
  api_key <- ask_line("Clé API Riot (RGAPI-...) : ")
}
if (!nzchar(api_key)) stop("Aucune clé API Riot fournie. Abandon.")

# 2. Région de routage Riot
region <- tolower(ask_line("Région Riot [europe / americas / asia / sea] (défaut: europe) : ", "europe"))
if (!(region %in% c("europe", "americas", "asia", "sea"))) region <- "europe"

# 3. Nombre illimité de comptes Riot
cat("\nEntrez vos comptes Riot au format Pseudo#Tag (autant que vous voulez).\n")
cat("Appuyez simplement sur Entrée sans rien taper quand la liste est terminée.\n\n")

accounts <- list()
repeat {
  idx <- length(accounts) + 1L
  raw_id <- ask_line(sprintf("  Compte #%d (ex. Faker#KR1, ou Entrée pour finir) : ", idx))
  if (!nzchar(raw_id)) {
    if (length(accounts) == 0L) {
      cat("  -> Veuillez entrer au moins un compte Riot.\n")
      next
    }
    break
  }
  if (!grepl("#", raw_id, fixed = TRUE)) {
    cat("  -> Format invalide : incluez bien le '#' (ex. MonPseudo#EUW).\n")
    next
  }
  parts <- strsplit(raw_id, "#", fixed = TRUE)[[1]]
  gname <- trimws(parts[1])
  tline <- trimws(paste(parts[-1], collapse = "#"))
  if (!nzchar(gname) || !nzchar(tline)) {
    cat("  -> Pseudo ou Tag vide, réessayez.\n")
    next
  }
  if (tolower(paste0(gname, "#", tline)) %in% tolower(vapply(accounts, function(x) x$raw_id, ""))) {
    message("Compte déjà saisi, ignoré.")
    next
  }
  accounts[[idx]] <- list(game_name = gname, tag_line = tline, raw_id = paste0(gname, "#", tline))
}

# 4. Anonymisation optionnelle (FALSE par défaut pour usage personnel)
anon_ans <- tolower(ask_line("\nAnonymiser les noms de comptes (Account_1, Account_2...) ? [o/N] : ", "n"))
anonymize <- anon_ans %in% c("o", "oui", "y", "yes")

# 5. Limite de parties par compte & options avancées
max_m <- suppressWarnings(as.integer(ask_line("Nombre max de parties par compte (défaut: 1000) : ", "1000")))
if (is.na(max_m) || max_m < 1L) max_m <- 1000L

do_tl <- tolower(ask_line("Télécharger les Timelines pour la carte 2D & matrice de Roam (quelques minutes par rôle) ? [O/n] : ", "o")) %in% c("o", "oui", "y", "yes", "")
do_rk <- tolower(ask_line("Consulter le rang visible des autres joueurs en Ranked Solo/Duo (League-v4) ? [o/N] : ", "n")) %in% c("o", "oui", "y", "yes")

# Dossier local gitignoré pour ce joueur
out_root   <- "output/my_analysis"
raw_dir    <- file.path(out_root, "raw")
data_dir   <- file.path(out_root, "data")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

# 6. Téléchargement incrémental & parsing de tous les comptes
account_dfs <- list()
json_map    <- character(0)
seen_owners <- character(0)
private_index <- new.env(parent = emptyenv())
name_map    <- character(0)

cat(sprintf("\n--- Étape 1/4 : Extraction de %d compte(s) via Riot Match-v5 ---\n", length(accounts)))
for (i in seq_along(accounts)) {
  acc <- accounts[[i]]
  label <- if (anonymize) sprintf("Account_%d", i) else acc$raw_id
  safe_fname <- paste0(paste(sprintf("%02x", as.integer(charToRaw(enc2utf8(tolower(acc$raw_id))))), collapse = ""), ".json")
  archive_path <- file.path(raw_dir, safe_fname)
  jpath <- file.path(raw_dir, paste0("selection-", safe_fname))

  message(sprintf("[%d/%d] Synchronisation de %s...", i, length(accounts), label))
  extract_data(
    game_name   = acc$game_name,
    tag_line    = acc$tag_line,
    max_matches = max_m,
    region      = region,
    output_file = archive_path,
    selected_file = jpath,
    api_key     = api_key,
    incremental = TRUE
  )

  owner <- archive_owner(jpath)
  if (owner %in% seen_owners) {
    message("Compte déjà analysé, ignoré.")
    next
  }
  if (!length(fromJSON(jpath, simplifyVector = FALSE))) {
    message("Aucune partie disponible pour ce compte dans cette région.")
    next
  }
  seen_owners <- c(seen_owners, owner)
  account_dfs[[label]] <- parse_matches_json(
    json_file     = jpath,
    game_name     = acc$game_name,
    account_label = label
  )
  json_map[label] <- jpath
  name_map[label] <- acc$game_name
}

if (!length(account_dfs)) stop("Aucune partie trouvée. Vérifiez la région de routage.")
# 7. Fusion multi-comptes & découpage temporel sans biais (pauses >30j -> Splits LoL -> mois)
cat("\n--- Étape 2/4 : Nettoyage, déduplication & périodes automatiques ---\n")
df_clean <- merge_and_enrich_accounts(
  account_dfs       = account_dfs,
  phase_gap_days    = 30,
  phase_strategy    = "auto",
  private_index     = private_index,
  session_gap_hours = 3
)
phase_method <- attr(df_clean, "phase_method")
phase_method_lbl <- dplyr::recode(
  ifelse(is.null(phase_method), "auto", phase_method),
  "pauses" = "Pauses naturelles (> 30 j)",
  "splits" = "Périodes de quatre mois",
  "months" = "Mois calendaires",
  "single" = "Période unique"
)

write.csv(df_clean, file.path(data_dir, "matches_clean.csv"), row.names = FALSE, fileEncoding = "UTF-8")
pvp_only <- df_clean %>% filter(is_pvp_sr)
if (!nrow(pvp_only)) stop("Aucune partie PvP compatible dans la sélection.")
roles <- analysed_roles(df_clean)
if (!length(roles)) roles <- "ALL"
role_games <- vapply(roles, function(r) if (r == "ALL") nrow(pvp_only) else sum(pvp_only$role == r), 0L)
message(sprintf("Dataset prêt : %d parties totales (%d PvP) | Découpage : %s | Rôles analysés : %s",
                nrow(df_clean), nrow(pvp_only), phase_method_lbl,
                paste0(ROLE_LABELS[roles], " (", role_games, ")", collapse = ", ")))

# 8. Timelines & Ranked optionnels
cat("\n--- Étape 3/4 : Modules optionnels (Timelines & Ranked) ---\n")
if (isTRUE(do_tl) && nrow(pvp_only) >= 10) {
  item_dict <- read.csv("data/item_dictionary.csv", stringsAsFactors = FALSE)
  tl_res <- fetch_support_timelines(
    json_files         = json_map,
    account_game_names = name_map,
    matches_clean      = df_clean,
    private_index      = private_index,
    item_dict          = item_dict,
    sample_per_phase   = 45L,
    role_filter        = roles,
    region             = region,
    cache_file         = file.path(data_dir, "cache_timelines.local.json"),
    api_key            = api_key,
    fetch_missing      = TRUE
  )
  write.csv(tl_res$summary, file.path(data_dir, "timelines_support.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(tl_res$events,  file.path(data_dir, "map_events_support.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

if (isTRUE(do_rk)) {
  df_solo <- fetch_solo_ranked_lobbies(
    json_files         = json_map,
    account_game_names = name_map,
    cache_file         = file.path(data_dir, "cache_solo_ranks.local.json"),
    api_key            = api_key
  )
  write.csv(df_solo, file.path(data_dir, "ranked_solo_lobbies.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

# 9. Génération du dashboard HTML autonome
cat("\n--- Étape 4/4 : Construction du tableau de bord interactif HTML ---\n")
player_title <- if (anonymize) {
  sprintf("Analyse LoL (%d compte%s)", length(account_dfs), ifelse(length(account_dfs) > 1, "s", ""))
} else if (length(accounts) == 1L) {
  accounts[[1]]$game_name
} else {
  paste0(accounts[[1]]$game_name, sprintf(" (+%d)", length(accounts) - 1L))
}

out_html <- file.path("output", "my_lol_dashboard.html")
build_dashboard(
  mode               = "player",
  data_dir           = data_dir,
  out_html           = out_html,
  template_html      = "analysis/dashboard_template.html",
  map11_png          = "assets/map11.png",
  player_title       = player_title,
  phase_method_label = phase_method_lbl,
  read_timelines     = do_tl && nrow(pvp_only) >= 10,
  read_ranked        = do_rk,
  inline_figures     = FALSE
)

full_out <- normalizePath(out_html, winslash = "/")
cat("\n====================================================================\n")
cat("  TERMINÉ ! Votre tableau de bord interactif est prêt :\n")
cat("  ->", full_out, "\n")
cat("====================================================================\n\n")

if (interactive()) {
  try(utils::browseURL(full_out), silent = TRUE)
}
