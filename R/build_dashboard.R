#!/usr/bin/env Rscript
# ==============================================================================
# R/build_dashboard.R
# Unified interactive HTML dashboard builder for:
#   1. mode = "case_study" -> builds the legacy dashboard (`output/dashboard.html`)
#      with all 21 ggplot2 figures inlined + calibrated map11 + full editorial case study.
#   2. mode = "player"     -> builds a personalized standalone HTML dashboard for ANY
#      LoL player (unlimited accounts, one full analysis per role, auto phases
#      via real pauses / LoL Splits / calendar months, dynamic Top-5 champions, and
#      data-driven statistical verdicts computed strictly from R).
# ==============================================================================

# Use the Windows default UTF-8 locale when the shell supplies a POSIX-only locale.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ""))
}
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(splines)
  library(jsonlite)
})

# --- Statistical helpers (shared with analysis/lol_analysis.Rmd) ---
wilson_ci <- function(k, n, z = 1.96) {
  if (length(n) == 0 || all(is.na(n)) || all(n == 0)) return(list(low = 0, high = 0))
  p <- k / n
  denom <- 1 + z^2 / n
  center <- (p + z^2 / (2 * n)) / denom
  half <- (z * sqrt((p * (1 - p) + z^2 / (4 * n)) / n)) / denom
  list(low = pmax(0, center - half), high = pmin(1, center + half))
}

calc_auc <- function(y, prob) {
  ok <- !is.na(y) & !is.na(prob)
  y <- y[ok]; prob <- prob[ok]
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(prob)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

fmt_p <- function(p) {
  vapply(p, function(x) {
    if (is.na(x)) return("NA")
    if (x < 0.001) formatC(x, format = "e", digits = 2) else sprintf("%.4f", x)
  }, character(1))
}

cluster_tidy <- function(fit, cluster, exponentiate = FALSE) {
  X <- model.matrix(fit)
  n <- nrow(X); k <- ncol(X)
  if (length(cluster) != n && length(fit$na.action)) cluster <- cluster[-as.integer(fit$na.action)]
  if (length(cluster) != n || anyNA(cluster)) stop("Cluster IDs do not align with fitted rows.")
  cl <- as.factor(cluster)
  G <- nlevels(cl)
  est <- coef(fit)
  if (G < 3 || n <= k + 1) {
    sm <- summary(fit)$coefficients
    se <- rep(NA_real_, length(est)); names(se) <- names(est)
    pv <- rep(NA_real_, length(est)); names(pv) <- names(est)
    common <- intersect(names(est), rownames(sm))
    se[common] <- sm[common, 2]
    pv[common] <- sm[common, 4]
    stat <- est / se
    crit <- 1.96
    lo <- est - crit * se; hi <- est + crit * se
    if (isTRUE(exponentiate)) { est <- exp(est); lo <- exp(lo); hi <- exp(hi) }
    return(tibble(term = names(est), estimate = as.numeric(est), std.error = as.numeric(se),
                  statistic = as.numeric(stat), p.value = as.numeric(pv),
                  conf.low = as.numeric(lo), conf.high = as.numeric(hi)))
  }
  if (inherits(fit, "glm")) {
    w <- fit$weights
    u <- X * (w * residuals(fit, type = "working"))
  } else {
    u <- X * residuals(fit)
  }
  bread <- summary(fit)$cov.unscaled
  keep <- colnames(bread)
  u <- u[, keep, drop = FALSE]
  est_k <- est[keep]
  adj <- (G / (G - 1)) * ((n - 1) / max(1, n - ncol(bread)))
  S_g <- rowsum(u, cl, reorder = FALSE)
  V <- adj * (bread %*% crossprod(S_g) %*% bread)
  se <- sqrt(pmax(0, diag(V)))
  stat <- est_k / se
  pval <- if (inherits(fit, "glm")) 2 * pnorm(-abs(stat)) else 2 * pt(-abs(stat), df = G - 1)
  crit <- if (inherits(fit, "glm")) qnorm(0.975) else qt(0.975, df = G - 1)
  lo <- est_k - crit * se
  hi <- est_k + crit * se
  if (isTRUE(exponentiate)) {
    est_k <- exp(est_k); lo <- exp(lo); hi <- exp(hi)
  }
  tibble(
    term      = names(est_k),
    estimate  = as.numeric(est_k),
    std.error = as.numeric(se),
    statistic = as.numeric(stat),
    p.value   = as.numeric(pval),
    conf.low  = as.numeric(lo),
    conf.high = as.numeric(hi)
  )
}

z_cap <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  pmax(-3, pmin(3, (x - mean(x, na.rm = TRUE)) / s))
}

if (!exists("mmr_score_to_label", mode = "function")) source("R/ranked_mmr.R", encoding = "UTF-8")
if (!exists("read_games", mode = "function")) source("R/study_data.R", encoding = "UTF-8")

# Build safe formula dropping 1-level factor covariates automatically
safe_rhs <- function(df, terms) {
  keep <- character(0)
  for (tm in terms) {
    v <- gsub("^ns\\(([^,]+),.*\\)$", "\\1", tm)
    if (!(v %in% names(df))) next
    vals <- df[[v]][!is.na(df[[v]])]
    if (length(unique(vals)) >= 2) keep <- c(keep, tm)
  }
  if (length(keep) == 0) "1" else paste(keep, collapse = " + ")
}

ROLE_LABELS <- c(UTILITY = "Support", BOTTOM = "ADC (Bot)", MIDDLE = "Mid", TOP = "Top", JUNGLE = "Jungle", ALL = "Tous les rôles")
ROLE_MIN_GAMES <- 20L

# Roles that get their own analysis: the most played one, then every other role with enough games.
analysed_roles <- function(games, min_games = ROLE_MIN_GAMES) {
  n <- sort(table(games$role[games$is_pvp_sr & games$role %in% setdiff(names(ROLE_LABELS), "ALL")]), decreasing = TRUE)
  names(n)[seq_along(n) == 1L | n >= min_games]
}

# Build unified interactive HTML dashboard.
# In player mode, `role` limits the analysis to one role ("ALL" keeps every game).
# With role = NULL, the page holds one analysis per role and a selector to switch between them.
build_dashboard <- function(mode = c("case_study", "player"),
                            data_dir = "data",
                            out_html = "output/dashboard.html",
                            template_html = "analysis/dashboard_template.html",
                            figures_dir = "reports/figures",
                            map11_png = "assets/map11.png",
                            player_title = NULL,
                            phase_method_label = NULL,
                            inline_figures = TRUE,
                            payload_only = FALSE,
                            read_ranked = TRUE, read_timelines = TRUE, role = NULL) {
  mode <- match.arg(mode)
  view_role <- role
  if (mode == "case_study") view_role <- "UTILITY"

  matches_csv <- file.path(data_dir, "matches_clean.csv")
  if (!file.exists(matches_csv)) stop("Missing dataset: ", matches_csv)
  if (!file.exists(template_html)) stop("Missing HTML template: ", template_html)

  df_all <- read_games(matches_csv) %>%
    mutate(dt = as.POSIXct(date_heure, tz = "Europe/Paris"))

  if (!any(df_all$is_pvp_sr)) stop("No eligible PvP matches.")
  if (anyDuplicated(df_all$match_id)) stop("Duplicate anonymous match ID.")
  if (is.null(view_role)) {
    roles <- analysed_roles(df_all)
    if (!length(roles) || n_distinct(df_all$role[df_all$is_pvp_sr]) > 1L) roles <- c(roles, "ALL")
    counts <- vapply(roles, function(r) sum(df_all$is_pvp_sr & (r == "ALL" | df_all$role == r)), 0L)
    args <- list(mode = mode, data_dir = data_dir, template_html = template_html, player_title = player_title,
                 phase_method_label = phase_method_label, read_ranked = read_ranked, read_timelines = read_timelines,
                 map11_png = NULL, payload_only = "json")
    views <- vapply(roles, function(r) as.character(do.call(build_dashboard, c(args, role = r))), "")
    shared <- list(roles = data.frame(code = roles, label = ROLE_LABELS[roles], n = counts,
                                      pct = round(100 * counts / sum(df_all$is_pvp_sr), 1), row.names = NULL),
                   map11_b64 = image_uri(map11_png))
    json_str <- paste0(sub("}$", "", toJSON(shared, auto_unbox = TRUE, digits = 4)), ',"views":{',
                       paste0('"', roles, '":', views, collapse = ","), "}}")
    if (!isFALSE(payload_only)) return(fromJSON(json_str, simplifyVector = FALSE))
    write_dashboard(json_str, mode, template_html, out_html)
    message(sprintf("Dashboard [player] built: %s (%.1f KB | %s)", out_html, file.info(out_html)$size / 1024,
                    paste(ROLE_LABELS[roles], counts, collapse = ", ")))
    return(invisible(out_html))
  }
  if (mode == "player" && view_role != "ALL") df_all <- df_all[df_all$role == view_role, ]
  if (!any(df_all$is_pvp_sr)) stop("No eligible PvP matches for this role.")
  # Chronological ordering of unique periods/phases (supports Phase 1..N, LoL Splits, YYYY-MM, or single)
  phase_levels <- (if (mode == "player") filter(df_all, is_pvp_sr) else df_all) %>%
    group_by(phase) %>%
    summarise(first_dt = min(dt, na.rm = TRUE), .groups = "drop") %>%
    arrange(first_dt) %>%
    pull(phase)
  n_phases <- length(phase_levels)
  first_phase <- phase_levels[1]
  last_phase  <- phase_levels[n_phases]
  last_phase_term <- paste0("phase", last_phase)

  df_all <- df_all %>% mutate(phase = factor(phase, levels = phase_levels))

  # Normalize available queues and roles cleanly
  pvp <- df_all %>%
    filter(is_pvp_sr) %>%
    arrange(as.numeric(sub("^M", "", match_id))) %>%
    mutate(
      game_num   = row_number(),
      phase_idx  = as.integer(phase),
      mode_clean = factor(mode_clean),
      queue_f    = factor(queue_type),
      role_grp   = factor(
        dplyr::case_when(
          role == "UTILITY" ~ "Support",
          role == "BOTTOM"  ~ "Bot (ADC)",
          role == "MIDDLE"  ~ "Mid",
          role == "TOP"     ~ "Top",
          role == "JUNGLE"  ~ "Jungle",
          TRUE              ~ "Other"
        )
      ),
      resultat = factor(resultat, levels = c("Défaite", "Victoire"))
    )

  if (mode == "case_study") {
    pvp <- pvp %>%
      mutate(
        mode_clean = factor(as.character(mode_clean), levels = c("Swiftplay", "Classic (Draft/Ranked)")),
        queue_f    = factor(as.character(queue_type), levels = c("Normal Draft", "Swiftplay", "Ranked Flex", "Ranked Solo/Duo")),
        role_grp   = factor(
          dplyr::case_when(role == "UTILITY" ~ "Support", role == "BOTTOM" ~ "Bot (ADC)", TRUE ~ "Other"),
          levels = c("Support", "Bot (ADC)", "Other")
        )
      )
  }

  # Role on display & its home lane for the roam calculation (no single home lane when roles are mixed)
  main_role_code <- view_role
  in_role <- function(d) if (main_role_code == "ALL") d else filter(d, role == main_role_code)
  roam_home_map  <- c(UTILITY = "Botlane", BOTTOM = "Botlane", MIDDLE = "Midlane", TOP = "Toplane", JUNGLE = "Jungle alliée")
  main_role_label <- ROLE_LABELS[[main_role_code]]
  role_phrase     <- if (main_role_code == "ALL") "tous rôles confondus" else paste("en", main_role_label)
  roam_home_zone  <- if (main_role_code == "ALL") NA_character_ else roam_home_map[[main_role_code]]
  n_accounts      <- n_distinct(df_all$account)

  # Optional dictionaries & supplementary CSVs
  dict_path <- if (file.exists(file.path(data_dir, "item_dictionary.csv"))) {
    file.path(data_dir, "item_dictionary.csv")
  } else "data/item_dictionary.csv"
  item_dict <- if (file.exists(dict_path)) {
    read.csv(dict_path, stringsAsFactors = FALSE, encoding = "UTF-8") %>% mutate(item_id = as.character(item_id))
  } else {
    tibble(item_id = character(), name_fr = character(), is_completed = logical(), is_boots = logical())
  }

  solo_path <- file.path(data_dir, "ranked_solo_lobbies.csv")
  solo_raw <- if (read_ranked && file.exists(solo_path)) {
    read_games(solo_path) %>%
      mutate(dt = as.POSIXct(date_heure, tz = "Europe/Paris"))
  } else tibble()

  tl_path <- file.path(data_dir, "timelines_support.csv")
  tl <- if (read_timelines && file.exists(tl_path)) {
    read.csv(tl_path, stringsAsFactors = FALSE, encoding = "UTF-8") %>%
      filter(mode == "case_study" | main_role_code == "ALL" | match_id %in% pvp$match_id) %>%
      mutate(phase = factor(phase, levels = phase_levels)) %>%
      left_join(pvp %>% select(match_id, vision_min, wards_killed_min, session_id), by = "match_id")
  } else tibble()

  ev_path <- file.path(data_dir, "map_events_support.csv")
  ev_raw <- if (read_timelines && file.exists(ev_path)) {
    read.csv(ev_path, stringsAsFactors = FALSE, encoding = "UTF-8") %>%
      filter(mode == "case_study" | main_role_code == "ALL" | match_id %in% pvp$match_id)
  } else tibble()

  if (nrow(tl) && (anyDuplicated(tl$match_id) ||
      nrow(anti_join(tl, pvp, by = c("match_id", "account", "champion", "win", "duree_min"))))) {
    stop("Timeline summary does not match the selected games.")
  }
  if (nrow(ev_raw)) {
    ev_raw <- filter(ev_raw, event_type %in% c("DEATH", "TAKEDOWN"))
    if (!nrow(tl) || nrow(anti_join(ev_raw, tl, by = c("match_id", "team_side", "win"))))
      stop("Map events do not match the selected timelines.")
  }

  # --- Meta & Audit ---
  n_all     <- nrow(df_all)
  n_pvp     <- nrow(pvp)
  n_sess    <- n_distinct(pvp$session_id)
  n_bots    <- sum(df_all$mode_clean == "Co-op vs. AI")
  n_remakes <- sum(df_all$is_remake)
  n_aram    <- sum(df_all$mode_clean == "ARAM" & !df_all$is_remake)
  span_mo   <- max(1, round(as.numeric(difftime(max(pvp$dt), min(pvp$dt), units = "days")) / 30.4, 0))

  audit_cats <- df_all %>%
    group_by(mode = mode_clean, remake = is_remake, included = is_pvp_sr) %>%
    summarise(n = n(), wr = round(mean(win) * 100, 1), dur_med = round(median(duree_min), 1), .groups = "drop") %>%
    mutate(label = paste0(mode, ifelse(remake, " (Remake)", ""))) %>%
    arrange(desc(included), desc(n))

  phase_drift <- pvp %>%
    count(phase, queue_f) %>%
    group_by(phase) %>%
    mutate(pct = round(n / sum(n) * 100, 1)) %>%
    ungroup()

  phase_summary <- pvp %>%
    group_by(phase) %>%
    summarise(
      n = n(),
      start_ym = format(min(dt), "%m/%Y"),
      end_ym   = format(max(dt), "%m/%Y"),
      wr = round(mean(win) * 100, 1),
      wr_lo = round(wilson_ci(sum(win), n())$low * 100, 4),
      wr_hi = round(wilson_ci(sum(win), n())$high * 100, 4),
      vis_med = round(median(vision_min, na.rm = TRUE), 2),
      kda_med = round(median(kda, na.rm = TRUE), 2),
      dmg_med = round(median(degats_min, na.rm = TRUE), 0),
      peers_med = round(median(avg_peers_acct_lvl, na.rm = TRUE), 0),
      draft_pct = round(mean(queue_type == "Normal Draft") * 100, 1),
      flex_n = sum(queue_type == "Ranked Flex"),
      .groups = "drop"
    )

  # --- Axe 1 : Progression Vision, Lobby Sensitivity & Champion vs General ---
  pvp_sd <- if (mode == "case_study") {
    pvp %>% filter(role == "UTILITY", queue_type == "Normal Draft")
  } else {
    in_role(pvp)
  }

  vis_sd_est <- 0; vis_sd_p <- NA_real_
  if (nrow(pvp_sd) >= 25 && n_phases >= 2 && n_distinct(pvp_sd$session_id) >= 3 &&
      all(c(first_phase, last_phase) %in% pvp_sd$phase)) {
    rhs <- safe_rhs(pvp_sd, c("phase", "role_grp", "account", "queue_f", "ns(duree_min, 3)"))
    if (mode == "case_study") rhs <- "phase + account + ns(duree_min, 3)"
    fit_v <- tryCatch(lm(as.formula(paste("vision_min ~", rhs)), data = pvp_sd), error = function(e) NULL)
    if (!is.null(fit_v)) {
      row_v <- cluster_tidy(fit_v, pvp_sd$session_id) %>% filter(term == last_phase_term)
      if (nrow(row_v) == 1) { vis_sd_est <- row_v$estimate; vis_sd_p <- row_v$p.value }
    }
  }

  step_roll <- max(1L, floor(nrow(pvp) / 240))
  pvp_roll <- pvp %>%
    mutate(
      roll_vis = sapply(seq_len(n()), function(i) {
        idx <- max(1, i - 14):min(n(), i + 14)
        round(mean(vision_min[idx], na.rm = TRUE), 3)
      }),
      roll_peers = sapply(seq_len(n()), function(i) {
        idx <- max(1, i - 14):min(n(), i + 14)
        round(mean(avg_peers_acct_lvl[idx], na.rm = TRUE), 1)
      })
    ) %>%
    filter((game_num - 1L) %% step_roll == 0L | game_num == n()) %>%
    transmute(g = game_num, p = phase_idx, vis = roll_vis, peers = roll_peers)

  lobby_sens <- tibble(spec = character(), note = character(), est = numeric(), lo = numeric(), hi = numeric(), p = character(), sig = logical())
  flex_est <- 0
  if (n_phases >= 2 && sum(!is.na(pvp$avg_peers_acct_lvl)) >= 30) {
    fit_spec <- function(df_sub, terms, spec_lbl, note_lbl) {
      if (nrow(df_sub) < 20 || length(unique(df_sub$phase)) < 2) return(NULL)
      rhs <- safe_rhs(df_sub, terms)
      if (!grepl("phase", rhs)) return(NULL)
      f <- tryCatch(lm(as.formula(paste("avg_peers_acct_lvl ~", rhs)), data = df_sub), error = function(e) NULL)
      if (is.null(f)) return(NULL)
      ct <- cluster_tidy(f, df_sub$session_id) %>% filter(term == last_phase_term)
      if (nrow(ct) != 1) return(NULL)
      ct %>% transmute(spec = spec_lbl, note = note_lbl, est = round(estimate, 1),
                       lo = round(conf.low, 1), hi = round(conf.high, 1),
                       p = fmt_p(p.value), sig = !is.na(p.value) & p.value < 0.05)
    }
    pvp_draft <- pvp %>% filter(queue_type == "Normal Draft")
    lobby_sens <- bind_rows(
      fit_spec(pvp, c("phase", "mode_clean", "role_grp"), "1. Mode simplifié + rôle", "Sans détail des files"),
      fit_spec(pvp, c("phase", "queue_f", "role_grp"), "2. File exacte + rôle", "Draft / Swift / Flex / Solo"),
      fit_spec(pvp, c("phase", "queue_f", "role_grp", "account"), "3. File exacte + rôle + compte", "Modèle complet CR1"),
      fit_spec(pvp_draft, c("phase", "role_grp", "account"), sprintf("4. Normal Draft seule (n=%d)", nrow(pvp_draft)), "Sous-échantillon homogène")
    )
    f3 <- tryCatch(lm(as.formula(paste("avg_peers_acct_lvl ~", safe_rhs(pvp, c("phase", "queue_f", "role_grp", "account")))), data = pvp), error = function(e) NULL)
    if (!is.null(f3)) {
      fe <- cluster_tidy(f3, pvp$session_id) %>% filter(term == "queue_fRanked Flex")
      if (nrow(fe) == 1) flex_est <- round(fe$estimate, 0)
    }
  }

  champ_vs_gen <- tibble(label = character(), est = numeric(), lo = numeric(), hi = numeric(), p = character(), sig = logical())
  top_supp_ch <- in_role(pvp) %>% count(champion) %>% filter(n >= if (mode == "case_study") 30L else 15L) %>% pull(champion)
  supp_ch <- in_role(pvp) %>%
    filter(champion %in% top_supp_ch) %>%
    arrange(game_num) %>%
    group_by(champion) %>%
    mutate(champ_exp = row_number(), log2_exp = log2(champ_exp)) %>%
    ungroup() %>%
    mutate(game_in_phase_100 = game_in_phase / 100)
  if (nrow(supp_ch) >= 40 && n_distinct(supp_ch$session_id) >= 3) {
    rhs1 <- safe_rhs(supp_ch, c("log2_exp", "champion", "role_grp", "account", "phase", "queue_f", "ns(duree_min, 3)"))
    rhs2 <- safe_rhs(supp_ch, c("log2_exp", "game_in_phase_100", "champion", "role_grp", "account", "phase", "queue_f", "ns(duree_min, 3)"))
    m1 <- tryCatch(lm(as.formula(paste("vision_min ~", rhs1)), data = supp_ch), error = function(e) NULL)
    m2 <- tryCatch(lm(as.formula(paste("vision_min ~", rhs2)), data = supp_ch), error = function(e) NULL)
    if (!is.null(m1) && !is.null(m2)) {
      c1 <- cluster_tidy(m1, supp_ch$session_id) %>% filter(term == "log2_exp")
      c2 <- cluster_tidy(m2, supp_ch$session_id) %>% filter(term %in% c("log2_exp", "game_in_phase_100"))
      if (nrow(c1) == 1 && nrow(c2) == 2) {
        champ_vs_gen <- tibble(
          label = c("Exp. champion (×2) — SANS contrôle temps", "Exp. champion (×2) — AVEC contrôle temps", "Apprentissage général (+100 parties)"),
          est = round(c(c1$estimate, c2$estimate[1], c2$estimate[2]), 3),
          lo  = round(c(c1$conf.low, c2$conf.low[1], c2$conf.low[2]), 3),
          hi  = round(c(c1$conf.high, c2$conf.high[1], c2$conf.high[2]), 3),
          p   = fmt_p(c(c1$p.value, c2$p.value[1], c2$p.value[2])),
          sig = c(c1$p.value < 0.05, c2$p.value[1] < 0.05, c2$p.value[2] < 0.05)
        )
      }
    }
  }

  # Dumbbell First -> Last Phase
  metric_specs <- list(
    list(var = "vision_min",         lbl = "Vision / min",                 pil = "Macro (Vision)",    inv = FALSE, fmt = "%.2f"),
    list(var = "wards_placed_min",   lbl = "Wards posées / min",           pil = "Macro (Vision)",    inv = FALSE, fmt = "%.2f"),
    list(var = "vis_adv_lane_opp",   lbl = "Avance vision vs vis-à-vis",   pil = "Phase de Lane",     inv = FALSE, fmt = "%+.2f"),
    list(var = "skillshots_hit_min", lbl = "Skillshots touchés / min",     pil = "Teamfight",         inv = FALSE, fmt = "%.2f"),
    list(var = "pct_time_dead",      lbl = "Temps passé vivant (%)",       pil = "Teamfight",         inv = TRUE,  fmt = "%.1f%%"),
    list(var = "takedowns_early",    lbl = "Takedowns précoces",           pil = "Phase de Lane",     inv = FALSE, fmt = "%.1f"),
    list(var = "dragon_takedowns",   lbl = "Dragons participés / partie",  pil = "Macro (Objectifs)", inv = FALSE, fmt = "%.2f")
  )
  dumbbell <- bind_rows(lapply(metric_specs, function(ms) {
    x <- pvp[[ms$var]]
    if (is.null(x) || all(is.na(x))) return(NULL)
    if (isTRUE(ms$inv)) x <- (1 - x) * 100
    z <- if (isTRUE(sd(x, na.rm = TRUE) > 0)) as.numeric(scale(x)) else rep(0, length(x))
    i1 <- pvp$phase == first_phase
    i4 <- pvp$phase == last_phase
    tibble(
      metric = ms$lbl, pillar = ms$pil,
      z1 = round(mean(z[i1], na.rm = TRUE), 3),
      z4 = round(mean(z[i4], na.rm = TRUE), 3),
      delta = round(mean(z[i4], na.rm = TRUE) - mean(z[i1], na.rm = TRUE), 3),
      m1 = sprintf(ms$fmt, mean(x[i1], na.rm = TRUE)),
      m4 = sprintf(ms$fmt, mean(x[i4], na.rm = TRUE))
    )
  })) %>% arrange(desc(delta))

  # --- Axe 2 : Tilt ---
  m2 <- pvp %>% filter(!is.na(prev_win), !is.na(prev_win_2)) %>%
    mutate(state = dplyr::case_when(
      prev_win_2 == 0 & prev_win == 0 ~ "L → L",
      prev_win_2 == 0 & prev_win == 1 ~ "L → W",
      prev_win_2 == 1 & prev_win == 0 ~ "W → L",
      TRUE                            ~ "W → W"
    ))
  chi_m2_p <- tryCatch(chisq.test(table(m2$state, m2$win))$p.value, error = function(e) NA_real_)
  tilt_markov <- m2 %>%
    group_by(state) %>%
    summarise(n = n(), wr = round(mean(win) * 100, 1),
              lo = round(wilson_ci(sum(win), n())$low * 100, 4),
              hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop") %>%
    mutate(order = match(state, c("L → L", "L → W", "W → L", "W → W"))) %>%
    arrange(order)

  tilt_session <- pvp %>%
    mutate(bucket = dplyr::case_when(
      sess_loss_streak == 0 ~ "0 défaite (début / après W)",
      sess_loss_streak == 1 ~ "1 défaite en session",
      TRUE                  ~ "≥ 2 défaites en session"
    )) %>%
    group_by(bucket) %>%
    summarise(n = n(), wins = sum(win), wr = round(mean(win) * 100, 1),
              lo = round(wilson_ci(sum(win), n())$low * 100, 4),
              hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop") %>%
    mutate(order = match(bucket, c("0 défaite (début / après W)", "1 défaite en session", "≥ 2 défaites en session"))) %>%
    arrange(order)

  fish_s_p <- tryCatch(fisher.test(table(pvp$sess_loss_streak >= 2, pvp$win))$p.value, error = function(e) NA_real_)
  pvp_g3 <- pvp %>% filter(game_in_session >= 3, !is.na(sess_loss_streak)) %>%
    mutate(after_losses = sess_loss_streak >= 2)
  or_tilt_est <- or_tilt_lo <- or_tilt_hi <- or_tilt_p <- NA_real_
  if (nrow(pvp_g3) >= 25 && n_distinct(pvp_g3$session_id) >= 3 && n_distinct(pvp_g3$after_losses) == 2 && n_distinct(pvp_g3$win) == 2) {
    rhs_t <- safe_rhs(pvp_g3, c("after_losses", "game_in_session", "queue_f", "phase", "role_grp", "account"))
    mt <- tryCatch(glm(as.formula(paste("win ~", rhs_t)), data = pvp_g3, family = binomial()), error = function(e) NULL)
    if (!is.null(mt) && mt$converged && !mt$boundary && nobs(mt) == nrow(pvp_g3)) {
      rt <- cluster_tidy(mt, pvp_g3$session_id, exponentiate = TRUE) %>%
        filter(term == "after_lossesTRUE", is.finite(conf.high), is.finite(p.value))
      if (nrow(rt) == 1) { or_tilt_est <- rt$estimate; or_tilt_lo <- rt$conf.low; or_tilt_hi <- rt$conf.high; or_tilt_p <- rt$p.value }
    }
  }

  # --- Axe 3 : Simpson Gold & Temporal Validation ---
  calc_gold_group <- function(df, name) {
    if (nrow(df) < 10 || length(unique(df$win)) < 2) {
      return(list(name = name, n = nrow(df), wr = ifelse(nrow(df) > 0, round(mean(df$win) * 100, 1), 0),
                  med_win = 0, med_loss = 0, delta_med = 0, q25_win = 0, q75_win = 0, q25_loss = 0, q75_loss = 0, or10 = 1, p = "NA"))
    }
    mg <- tryCatch(glm(win ~ I(gold_min / 10), data = df, family = binomial()), error = function(e) NULL)
    or_row <- if (!is.null(mg)) cluster_tidy(mg, df$session_id, exponentiate = TRUE) %>% slice(2) else tibble(estimate = 1, p.value = NA_real_)
    w <- df$gold_min[df$win == 1]; l <- df$gold_min[df$win == 0]
    list(
      name = name, n = nrow(df), wr = round(mean(df$win) * 100, 1),
      med_win = round(median(w), 1), med_loss = round(median(l), 1),
      delta_med = round(median(w) - median(l), 1),
      q25_win = round(quantile(w, 0.25), 0), q75_win = round(quantile(w, 0.75), 0),
      q25_loss = round(quantile(l, 0.25), 0), q75_loss = round(quantile(l, 0.75), 0),
      or10 = round(or_row$estimate, 3), p = fmt_p(or_row$p.value)
    )
  }

  simpson_gold <- list(
    aggregated = calc_gold_group(pvp, "Agrégé (Tous modes)"),
    classic    = calc_gold_group(pvp %>% filter(mode_clean == "Classic (Draft/Ranked)"), "Classic (Draft & Ranked)"),
    swiftplay  = calc_gold_group(pvp %>% filter(mode_clean == "Swiftplay"), "Swiftplay (Économie accélérée)")
  )

  # Temporal validation (Train earlier phases -> Test last phase; or 75%/25% chronological if 1 phase)
  cont_cols <- c("vision_min", "log_kda", "degats_min", "cs_min", "gold_min", "duree_min")
  pvp_base <- pvp %>% mutate(log_kda = log1p(kda))
  if (n_phases >= 2 && sum(pvp_base$phase == last_phase) >= 25 && sum(pvp_base$phase != last_phase) >= 40) {
    tr_t <- pvp_base %>% filter(phase != last_phase)
    te_t <- pvp_base %>% filter(phase == last_phase)
  } else {
    cut_i <- floor(nrow(pvp_base) * 0.75)
    tr_t <- head(pvp_base, cut_i)
    te_t <- tail(pvp_base, nrow(pvp_base) - cut_i)
  }
  # A shared session or a new role/queue changes the evaluation population.
  # Keep the whole history for descriptive charts and suppress unavailable estimates.
  if (mode == "player") {
    tr_t <- filter(tr_t, !session_id %in% te_t$session_id)
  }
  temporal_ok <- nrow(tr_t) >= 40 && nrow(te_t) >= 10 &&
    n_distinct(tr_t$win) == 2 && n_distinct(te_t$win) == 2 &&
    n_distinct(te_t$session_id) >= 3 &&
    all(te_t$mode_clean %in% tr_t$mode_clean) && all(te_t$role_grp %in% tr_t$role_grp)
  if (temporal_ok) {
    for (cc in cont_cols) {
      mu <- mean(tr_t[[cc]], na.rm = TRUE); s <- sd(tr_t[[cc]], na.rm = TRUE)
      if (is.na(s) || s == 0) s <- 1
      tr_t[[cc]] <- (tr_t[[cc]] - mu) / s
      te_t[[cc]] <- (te_t[[cc]] - mu) / s
    }
    rhs_a <- safe_rhs(tr_t, c("vision_min", "duree_min", "mode_clean", "role_grp"))
    rhs_b <- safe_rhs(tr_t, c("vision_min", "log_kda", "degats_min", "cs_min", "gold_min", "duree_min", "mode_clean", "role_grp"))
    mt_a <- glm(as.formula(paste("win ~", rhs_a)), data = tr_t, family = binomial())
    mt_b <- glm(as.formula(paste("win ~", rhs_b)), data = tr_t, family = binomial())
    te_t$prob_a <- predict(mt_a, newdata = te_t, type = "response")
    te_t$prob_b <- predict(mt_b, newdata = te_t, type = "response")
    auc_t_a <- calc_auc(te_t$win, te_t$prob_a)
    auc_t_b <- calc_auc(te_t$win, te_t$prob_b)
    brier_a <- mean((te_t$prob_a - te_t$win)^2)
    brier_b <- mean((te_t$prob_b - te_t$win)^2)
    te_t$brier_diff <- (te_t$prob_b - te_t$win)^2 - (te_t$prob_a - te_t$win)^2
    brier_test <- cluster_tidy(lm(brier_diff ~ 1, data = te_t), te_t$session_id)
    te_t$lp_b <- qlogis(pmin(pmax(te_t$prob_b, 1e-5), 1 - 1e-5))
    cal_fit <- glm(win ~ lp_b, data = te_t, family = binomial())
    cal_slope <- cluster_tidy(cal_fit, te_t$session_id) %>% filter(term == "lp_b")
    temporal_ok <- mt_a$converged && mt_b$converged && cal_fit$converged && !mt_b$boundary &&
      nrow(cal_slope) == 1 && is.finite(cal_slope$estimate) && is.finite(cal_slope$std.error)
    p_slope_vs_1 <- 2 * pnorm(-abs((cal_slope$estimate - 1) / cal_slope$std.error))

    cal_bins <- te_t %>%
      mutate(bin = cut(prob_b, breaks = seq(0, 1, by = 0.2), include.lowest = TRUE)) %>%
      group_by(bin) %>%
      summarise(n = n(), pred = round(mean(prob_b) * 100, 1), obs = round(mean(win) * 100, 1),
                lo = round(wilson_ci(sum(win), n())$low * 100, 4),
                hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop")

  }
  if (!temporal_ok) {
    auc_t_a <- auc_t_b <- brier_a <- brier_b <- p_slope_vs_1 <- NA_real_
    brier_test <- list(p.value = NA_real_)
    cal_slope <- list(estimate = NA_real_)
    cal_bins <- list()
    te_t <- head(te_t, 0)
    tr_t <- head(tr_t, 0)
  }

  descriptive_only <- nrow(pvp) < 40 || n_distinct(pvp$win) < 2 || n_distinct(pvp$session_id) < 3
  forest_b <- or_decomp <- vis_dur <- list()
  if (!descriptive_only) {
    pvp_std <- pvp %>%
      mutate(
        log_kda = log1p(kda),
        z_vis = as.numeric(scale(vision_min)), z_lkda = as.numeric(scale(log_kda)),
        z_dmg = as.numeric(scale(degats_min)), z_cs = as.numeric(scale(cs_min)),
        z_gold = as.numeric(scale(gold_min)),  z_dur = as.numeric(scale(duree_min))
      )
    mod_b <- glm(as.formula(paste("win ~", safe_rhs(pvp_std, c("z_vis", "z_lkda", "z_dmg", "z_cs", "z_gold", "z_dur", "mode_clean", "role_grp", "phase")))),
                 data = pvp_std, family = binomial())
    forest_b <- cluster_tidy(mod_b, pvp_std$session_id, exponentiate = TRUE) %>%
      filter(term %in% c("z_lkda", "z_gold", "z_dmg", "z_vis", "z_cs", "z_dur")) %>%
      mutate(label = dplyr::recode(term,
        "z_lkda" = "log(1 + KDA)", "z_gold" = "Or / min", "z_dmg" = "Dégâts / min",
        "z_vis"  = "Vision / min", "z_cs"   = "CS / min", "z_dur" = "Durée de partie"
      )) %>%
      arrange(desc(estimate)) %>%
      transmute(label, or = round(estimate, 2), lo = round(conf.low, 2), hi = round(conf.high, 2),
                p = fmt_p(p.value), sig = !is.na(p.value) & p.value < 0.05)

    # --- Axe 4 : Macro Split & Snowball x Duration ---
    pvp_ig <- pvp %>%
      group_by(role_grp) %>%
      mutate(
        score_lane_raw = (z_cap(coalesce(lane_gold_exp_adv, early_lane_adv, 0)) + z_cap(coalesce(max_lvl_lead_opp, 0)) + z_cap(coalesce(vis_adv_lane_opp, 0)) + z_cap(turret_plates) + z_cap(takedowns_early)) / 5,
        score_tf_raw   = (z_cap(kill_participation) - z_cap(pct_time_dead) + (z_cap(heal_shield_min) + z_cap(save_ally)) / 2 + z_cap(cc_kill_ally + pick_kill_ally) + (z_cap(skillshots_hit_min) + z_cap(skillshots_dodged_min)) / 2) / 5,
        sub_vis_raw    = (z_cap(vision_min) + z_cap(wards_placed_min)) / 2,
        sub_obj_raw    = (z_cap(dragon_takedowns + 2 * baron_takedowns) + z_cap(turret_takedowns) + z_cap(dmg_objectives_min)) / 3
      ) %>%
      ungroup() %>%
      mutate(
        score_lane_z = as.numeric(scale(score_lane_raw)),
        score_tf_z   = as.numeric(scale(score_tf_raw)),
        sub_vis_z    = as.numeric(scale(sub_vis_raw)),
        sub_obj_z    = as.numeric(scale(sub_obj_raw))
      )

    safe_cor <- function(...) tryCatch(cor.test(...), error = function(e) list(estimate = NA_real_))
    sp_vis <- safe_cor(pvp_ig$game_num, pvp_ig$sub_vis_z, method = "spearman", exact = FALSE)
    sp_obj <- safe_cor(pvp_ig$game_num, pvp_ig$sub_obj_z, method = "spearman", exact = FALSE)
    m_decomp <- glm(as.formula(paste("win ~", safe_rhs(pvp_ig, c("score_lane_z", "score_tf_z", "sub_vis_z", "sub_obj_z", "queue_f", "role_grp", "phase", "account")))),
                    data = pvp_ig, family = binomial())
    or_decomp <- cluster_tidy(m_decomp, pvp_ig$session_id, exponentiate = TRUE) %>%
      filter(term %in% c("sub_obj_z", "score_lane_z", "score_tf_z", "sub_vis_z", last_phase_term)) %>%
      mutate(label = case_when(
        term == "sub_obj_z"       ~ "Objectifs (Dragons/Barons/Tours)",
        term == "score_lane_z"    ~ "Phase de Lane (Early)",
        term == "score_tf_z"      ~ "Teamfight & Utility",
        term == "sub_vis_z"       ~ "Vision & Wards",
        term == last_phase_term   ~ paste("Effet résiduel", last_phase),
        TRUE                      ~ term
      )) %>%
      arrange(desc(estimate)) %>%
      transmute(label, or = round(estimate, 2), lo = round(conf.low, 2), hi = round(conf.high, 2),
                p = fmt_p(p.value), sig = !is.na(p.value) & p.value < 0.05)

    # The vision score follows the length of the game: same model with the length added.
    m_dur <- tryCatch(update(m_decomp, . ~ . + splines::ns(duree_min, 3)), error = function(e) NULL)
    if (!is.null(m_dur)) vis_dur <- cluster_tidy(m_dur, pvp_ig$session_id, exponentiate = TRUE) %>%
      filter(term == "sub_vis_z") %>% transmute(or = estimate, lo = conf.low, hi = conf.high, p = p.value)

  } else {
    sp_vis <- sp_obj <- list(estimate = NA_real_)
  }

  pvp15 <- pvp %>%
    filter(duree_min >= 15) %>%
    mutate(
      early_grp = ifelse(takedowns_early >= 4, "high", "low"),
      dur_bin   = cut(duree_min, breaks = c(15, 20, 25, 30, 35, Inf), right = FALSE,
                      labels = c("15–20 min", "20–25 min", "25–30 min", "30–35 min", "> 35 min")),
      dur_10    = duree_min / 10
    )
  snow_ok <- !descriptive_only && nrow(pvp15) >= 25 && n_distinct(pvp15$win) == 2 &&
    n_distinct(pvp15$takedowns_early) > 1 && n_distinct(pvp15$dur_10) > 1
  if (snow_ok) {
    rhs_snow <- safe_rhs(pvp15, c("phase", "account", "role_grp", "queue_f"))
    snow_fml <- if (rhs_snow == "1") win ~ takedowns_early * dur_10 else as.formula(paste("win ~ takedowns_early * dur_10 +", rhs_snow))
    m_snow <- glm(snow_fml, data = pvp15, family = binomial())
    snow_int <- cluster_tidy(m_snow, pvp15$session_id, exponentiate = TRUE) %>% filter(term == "takedowns_early:dur_10")
    cf_s <- coef(m_snow)
    X_s  <- model.matrix(m_snow)
    cov_terms <- intersect(setdiff(colnames(X_s), c("takedowns_early", "dur_10", "takedowns_early:dur_10")), names(cf_s)[!is.na(cf_s)])
    base_offset <- mean(as.numeric(X_s[, cov_terms, drop = FALSE] %*% cf_s[cov_terms]))

    snow_ok <- m_snow$converged && !m_snow$boundary && nrow(snow_int) == 1 && is.finite(snow_int$estimate)
  }
  if (!snow_ok) {
    cf_s <- numeric()
    snow_int <- tibble()
    base_offset <- NA_real_
  }

  snow_buckets <- pvp15 %>%
    group_by(dur_bin, early_grp) %>%
    summarise(n = n(), wr = round(mean(win) * 100, 1),
              lo = round(wilson_ci(sum(win), n())$low * 100, 4),
              hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop")

  # --- Axe 5 : Ranked Solo/Duo ---
  ranked_data <- list(
    visible_score = 559, visible_label = "Non classé",
    p4_all_mean = 559, p4_all_label = "Non classé", p4_all_p = "NA",
    pure_n = 0, pure_mean = 559, pure_label = "Non classé", pure_p = "NA",
    duo_n = 0, duo_mean = 559, duo_label = "Non classé", duo_delta = 0,
    duo_welch_p = "NA", duo_wilcox_p = "NA", games = list()
  )
  if (nrow(solo_raw) > 0 && sum(!is.na(solo_raw$lobby_mmr_mean)) > 0) {
    solo_b <- if (mode == "case_study") {
      solo_raw %>% filter(account == "Account_B", !is.na(lobby_mmr_mean))
    } else {
      solo_raw %>% filter(!is.na(lobby_mmr_mean)) %>%
        inner_join(select(pvp, account, date_heure, champion, win, phase),
                   by = c("account", "date_heure", "champion", "win"), relationship = "many-to-one")
    }
    if (nrow(solo_b) > 0) {
      solo_b <- solo_b %>%
        arrange(dt) %>%
        mutate(
          idx = row_number(),
          periode = if (mode == "case_study") ifelse(dt >= as.POSIXct("2026-08-01", tz = "Europe/Paris"), "Phase 4", "Phase 3") else as.character(phase)
        )
      visible_b <- unique(na.omit(solo_b$account_curr_score))[1]
      if (mode == "player" && n_distinct(solo_b$account) > 1) visible_b <- NA_real_
      p4_solo <- if (mode == "case_study") solo_b %>% filter(periode == "Phase 4") else solo_b
      p4_pure <- p4_solo %>% filter(queue_context == "Solo pur")
      p4_duo  <- p4_solo %>% filter(queue_context == "DuoQ")
      t_all_p  <- tryCatch(t.test(p4_solo$lobby_mmr_mean, mu = visible_b)$p.value, error = function(e) NA_real_)
      t_pure_p <- tryCatch(t.test(p4_pure$lobby_mmr_mean, mu = visible_b)$p.value, error = function(e) NA_real_)
      t_diff_p <- tryCatch(t.test(p4_duo$lobby_mmr_mean, p4_pure$lobby_mmr_mean)$p.value, error = function(e) NA_real_)
      w_diff_p <- tryCatch(wilcox.test(p4_duo$lobby_mmr_mean, p4_pure$lobby_mmr_mean)$p.value, error = function(e) NA_real_)
      ranked_data <- list(
        visible_score = visible_b, visible_label = mmr_score_to_label(visible_b),
        p4_all_mean = round(mean(p4_solo$lobby_mmr_mean), 0), p4_all_label = mmr_score_to_label(mean(p4_solo$lobby_mmr_mean)),
        p4_all_p = fmt_p(t_all_p),
        pure_n = nrow(p4_pure),
        pure_mean = ifelse(nrow(p4_pure) > 0, round(mean(p4_pure$lobby_mmr_mean), 0), visible_b),
        pure_label = ifelse(nrow(p4_pure) > 0, mmr_score_to_label(mean(p4_pure$lobby_mmr_mean)), "N/A"),
        pure_p = fmt_p(t_pure_p),
        duo_n = nrow(p4_duo),
        duo_mean = ifelse(nrow(p4_duo) > 0, round(mean(p4_duo$lobby_mmr_mean), 0), visible_b),
        duo_label = ifelse(nrow(p4_duo) > 0, mmr_score_to_label(mean(p4_duo$lobby_mmr_mean)), "N/A"),
        duo_delta = ifelse(nrow(p4_duo) > 0 && nrow(p4_pure) > 0, round(mean(p4_duo$lobby_mmr_mean) - mean(p4_pure$lobby_mmr_mean), 0), 0),
        duo_welch_p = fmt_p(t_diff_p), duo_wilcox_p = fmt_p(w_diff_p),
        games = solo_b %>% transmute(
          idx, date = format(dt, "%d/%m/%Y"), periode, champion, win = as.integer(win),
          ctx = queue_context, peers = n_ranked_peers,
          mean = round(lobby_mmr_mean, 1), sd = round(lobby_mmr_sd, 1),
          label = lobby_rank_label
        )
      )
    }
  }

  # --- Axe 6 : Top 5 Champions (100% dynamic!) ---
  top5_tbl <- pvp %>% count(champion, sort = TRUE) %>% slice_head(n = 5)
  top5_names <- top5_tbl$champion
  pvp_c5 <- pvp %>%
    filter(champion %in% top5_names) %>%
    mutate(
      champion = factor(champion, levels = top5_names),
      dur_band = cut(duree_min, breaks = c(0, 25, 32, Inf), right = FALSE,
                     labels = c("< 25 min", "25–32 min", "≥ 32 min"))
    )

  adj_wr <- setNames(rep(NA_real_, length(top5_names)), top5_names)
  if (length(top5_names) >= 2 && nrow(pvp_c5) >= 25 && n_distinct(pvp_c5$win) == 2) {
    rhs_c5 <- safe_rhs(pvp_c5, c("champion", "phase", "queue_f", "role_grp", "account"))
    m_c5 <- tryCatch(glm(as.formula(paste("win ~", rhs_c5)), data = pvp_c5, family = binomial()), error = function(e) NULL)
    if (!is.null(m_c5) && m_c5$converged && !m_c5$boundary && !anyNA(coef(m_c5))) {
      adj_wr <- vapply(levels(pvp_c5$champion), function(ch) {
        nd <- pvp_c5 %>% mutate(champion = factor(ch, levels = levels(pvp_c5$champion)))
        mean(predict(m_c5, newdata = nd, type = "response")) * 100
      }, numeric(1))
    }
  }

  items_long <- pvp_c5 %>%
    select(match_id, champion, phase, queue_f, mode_clean, role, win, duree_min, session_id, items_ids) %>%
    mutate(items_ids = as.character(items_ids)) %>%
    separate_rows(items_ids, sep = "\\|") %>%
    rename(item_id = items_ids) %>%
    filter(nzchar(item_id)) %>%
    left_join(item_dict, by = "item_id") %>%
    distinct(match_id, name_fr, .keep_all = TRUE)

  min_item_n <- ifelse(mode == "case_study", 10L, 3L)
  top_items_ch <- items_long %>%
    filter(is_completed) %>%
    group_by(champion, name_fr) %>%
    summarise(n = n(), wr = round(mean(win) * 100, 1),
              lo = round(wilson_ci(sum(win), n())$low * 100, 4),
              hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop") %>%
    left_join(pvp_c5 %>% count(champion, name = "n_ch"), by = "champion") %>%
    mutate(pick_pct = round(n / n_ch * 100, 0)) %>%
    filter(n >= min_item_n) %>%
    group_by(champion) %>%
    slice_max(n, n = 3, with_ties = FALSE) %>%
    ungroup()

  c5_metrics_raw <- pvp_c5 %>%
    group_by(champion) %>%
    summarise(
      n = n(),
      wr_raw = round(mean(win) * 100, 1),
      wr_lo  = round(wilson_ci(sum(win), n())$low * 100, 4),
      wr_hi  = round(wilson_ci(sum(win), n())$high * 100, 4),
      role_supp_pct = round(mean(role == "UTILITY") * 100, 0),
      kda_med = round(median(kda, na.rm = TRUE), 2),
      m_wr      = round(mean(win) * 100, 1),
      m_surv    = round(median(1 - pct_time_dead, na.rm = TRUE) * 100, 4),
      m_early   = round(mean(takedowns_early, na.rm = TRUE), 2),
      m_kp      = round(median(kill_participation, na.rm = TRUE) * 100, 1),
      m_dmg     = round(median(degats_min, na.rm = TRUE), 0),
      m_heal    = round(median(heal_shield_min, na.rm = TRUE), 0),
      m_cc      = round(mean(cc_kill_ally, na.rm = TRUE), 2),
      m_vis     = round(median(vision_min, na.rm = TRUE), 2),
      m_vis_adv = round(median(vis_adv_lane_opp, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(wr_adj = round(ifelse(is.na(adj_wr[as.character(champion)]), wr_raw, adj_wr[as.character(champion)]), 1))

  ahri_late_p <- "NA"
  if ("Ahri" %in% top5_names) {
    ahri_df <- pvp_c5 %>% filter(champion == "Ahri") %>% mutate(is_late = duree_min >= 32)
    if (length(unique(ahri_df$is_late)) == 2 && length(unique(ahri_df$win)) == 2) {
      ahri_late_p <- fmt_p(fisher.test(table(ahri_df$is_late, ahri_df$win))$p.value)
    }
  }

  default_palette <- c("#10B981", "#8B5CF6", "#0EA5E9", "#F97316", "#EC4899")
  champ_blurbs_case <- list(
    Milio = list(tag = "Pilier Late Game & Survie d'élite", color = "#10B981", note = "Hyper-scaling exceptionnel (63,8 % WR ≥ 32 min), survie n°1 (96,5 % vivant) et utility maximale (490 soins+boucliers/min)."),
    Mel   = list(tag = "Polyvalence & Pression de Phase 4", color = "#8B5CF6", note = "58,3 % WR en Phase 4 · N°1 dégâts (506/min) et picks/CC avec alliés (5,0/partie), solide Early comme Late."),
    Nami  = list(tag = "Impact Early Game & Efficacité ajustée", color = "#0EA5E9", note = "N°1 impact Early (4,6 takedowns précoces) et soins fiables (381/min). Sa vision brute basse reflète son usage en Phase 1 (63 %)."),
    Brand = list(tag = "Gros Dégâts, Survie Fragile", color = "#F97316", note = "Dégâts constants (472/min) et WR stable ~50 % quelle que soit la durée, mais temps passé mort élevé (8,5 %) et 39 % joué Bot."),
    Ahri  = list(tag = "Excellente Vision, Décrochage Late Game", color = "#EC4899", note = "Top vision (1,60/min) et 72,7 % WR avant 25 min, mais chute nette à 15,0 % WR ≥ 32 min (Fisher p = 0,0016 · n = 43).")
  )

  champions_list <- lapply(seq_along(top5_names), function(idx) {
    ch <- as.character(top5_names[idx])
    row <- c5_metrics_raw %>% filter(champion == ch)
    sc <- pvp_c5 %>%
      filter(champion == ch) %>%
      group_by(dur_band) %>%
      summarise(n = n(), wr = round(mean(win) * 100, 1),
                lo = round(wilson_ci(sum(win), n())$low * 100, 4),
                hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop")
    its <- top_items_ch %>% filter(champion == ch) %>% transmute(name = name_fr, pick_pct, n, wr, lo, hi)
    use_case_blurb <- (mode == "case_study" && ch %in% names(champ_blurbs_case))
    auto_note <- sprintf("WR brut %.1f %% (ajusté %.1f %%) sur %d parties · KDA médian %.2f · Dégâts %d/min · Vision %.2f/min.",
                         row$wr_raw, row$wr_adj, row$n, row$kda_med, row$m_dmg, row$m_vis)
    if (is.na(adj_wr[[ch]])) auto_note <- sprintf("WR brut %.1f %% sur %d parties. Ajustement indisponible.", row$wr_raw, row$n)
    list(
      name = ch, n = row$n, small_sample = row$n < 30,
      tag   = if (use_case_blurb) champ_blurbs_case[[ch]]$tag else sprintf("Top #%d joué (%d parties)", idx, row$n),
      color = if (use_case_blurb) champ_blurbs_case[[ch]]$color else default_palette[((idx - 1) %% 5) + 1],
      note  = if (use_case_blurb) champ_blurbs_case[[ch]]$note else auto_note,
      role_supp_pct = row$role_supp_pct, kda_med = row$kda_med,
      wr_raw = row$wr_raw, wr_lo = row$wr_lo, wr_hi = row$wr_hi, wr_adj = if (is.na(adj_wr[[ch]])) NA_real_ else row$wr_adj,
      metrics = list(
        wr = row$m_wr, surv = row$m_surv, early = row$m_early, kp = row$m_kp,
        dmg = row$m_dmg, heal = row$m_heal, cc = row$m_cc, vis = row$m_vis, vis_adv = row$m_vis_adv
      ),
      scaling = sc, items = its
    )
  })
  names(champions_list) <- top5_names

  # --- Axe 7 : Oracle Lens, Causality & Map Events ---
  supp_tr <- if (mode == "case_study") pvp %>% filter(role == "UTILITY") else in_role(pvp)
  oracle_by_phase <- supp_tr %>%
    group_by(phase) %>%
    summarise(n = n(), pct = round(mean(has_oracle_lens) * 100, 1),
              lo = round(wilson_ci(sum(has_oracle_lens), n())$low * 100, 4),
              hi = round(wilson_ci(sum(has_oracle_lens), n())$high * 100, 4), .groups = "drop")

  or_vis_est <- 0; or_vis_p <- NA_real_
  if (nrow(supp_tr) >= 25 && n_distinct(supp_tr$session_id) >= 3 && length(unique(supp_tr$has_oracle_lens)) == 2) {
    rhs_o <- safe_rhs(supp_tr, c("has_oracle_lens", "phase", "role_grp", "queue_f", "account", "duree_min"))
    mo <- tryCatch(lm(as.formula(paste("vision_min ~", rhs_o)), data = supp_tr), error = function(e) NULL)
    if (!is.null(mo)) {
      ro <- cluster_tidy(mo, supp_tr$session_id) %>% filter(term == "has_oracle_lensTRUE")
      if (nrow(ro) == 1) { or_vis_est <- ro$estimate; or_vis_p <- ro$p.value }
    }
  }

  oracle_timing_phase <- tibble(phase = character(), n = integer(), med = numeric(), pct12 = numeric())
  oracle_scatter <- list(); kw_or_p <- "NA"; cor_wk_est <- 0; cor_wk_p <- "NA"
  if (nrow(tl) > 0 && "oracle_swap_min" %in% names(tl)) {
    tl_or <- tl %>% filter(!is.na(oracle_swap_min))
    if (nrow(tl_or) >= 5) {
      if (length(unique(tl_or$phase)) >= 2) kw_or_p <- fmt_p(tryCatch(kruskal.test(oracle_swap_min ~ phase, data = tl_or)$p.value, error = function(e) NA_real_))
      ct_wk <- tryCatch(cor.test(tl_or$oracle_swap_min, tl_or$wards_killed_min, method = "spearman", exact = FALSE), error = function(e) NULL)
      if (!is.null(ct_wk)) { cor_wk_est <- round(as.numeric(ct_wk$estimate), 3); cor_wk_p <- fmt_p(ct_wk$p.value) }
      oracle_timing_phase <- tl_or %>%
        group_by(phase) %>%
        summarise(n = n(), med = round(median(oracle_swap_min), 1), pct12 = round(mean(oracle_swap_min <= 12) * 100, 0), .groups = "drop")
      oracle_scatter <- unname(lapply(seq_len(nrow(tl_or)), function(i) {
        c(round(tl_or$oracle_swap_min[i], 1), round(tl_or$wards_killed_min[i], 3), as.integer(tl_or$phase[i]))
      }))
    }
  }

  # Nami vs Milio causality panel (or Top-2 champion item winrate bars in Player mode)
  nami_or_est <- 1; nami_or_p <- "NA"
  nami_summary <- tibble(choice = character(), n = integer(), wr = numeric(), lo = numeric(), hi = numeric())
  milio_boots  <- tibble(choice = character(), n = integer(), wr = numeric(), lo = numeric(), hi = numeric())
  if (mode == "case_study") {
    nami_sq <- pvp_c5 %>%
      filter(champion == "Nami") %>%
      arrange(dt) %>%
      mutate(nami_num = row_number(),
             sq = dplyr::case_when(grepl("3870", items_ids) ~ "Rêve éveillé", grepl("3871", items_ids) ~ "Zaz'Zak", TRUE ~ NA_character_)) %>%
      filter(!is.na(sq))
    fit_nami_sq <- glm(win ~ I(sq == "Rêve éveillé") + nami_num + phase + mode_clean + duree_min, data = nami_sq, family = binomial())
    or_nami_sq <- cluster_tidy(fit_nami_sq, nami_sq$session_id, exponentiate = TRUE) %>% filter(term == "I(sq == \"Rêve éveillé\")TRUE")
    nami_or_est <- round(or_nami_sq$estimate, 2); nami_or_p <- fmt_p(or_nami_sq$p.value)
    nami_summary <- nami_sq %>%
      group_by(choice = sq) %>%
      summarise(n = n(), wr = round(mean(win) * 100, 1),
                lo = round(wilson_ci(sum(win), n())$low * 100, 4),
                hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop")
    milio_boots <- items_long %>%
      filter(champion == "Milio", is_boots, name_fr %in% c("Lucidité pourpre", "Bottes de lucidité", "Bottes")) %>%
      mutate(choice = dplyr::recode(name_fr,
        "Lucidité pourpre" = "Lucidité pourpre (T3*)",
        "Bottes de lucidité" = "Bottes lucidité (T2)",
        "Bottes" = "Bottes T1 non finies"
      )) %>%
      group_by(choice) %>%
      summarise(n = n(), wr = round(mean(win) * 100, 1),
                lo = round(wilson_ci(sum(win), n())$low * 100, 4),
                hi = round(wilson_ci(sum(win), n())$high * 100, 4), .groups = "drop")
  } else if (nrow(top_items_ch) > 0) {
    nami_summary <- top_items_ch %>% filter(champion == top5_names[1]) %>%
      transmute(choice = paste0(champion, " · ", name_fr), n, wr, lo, hi)
    if (length(top5_names) >= 2) {
      milio_boots <- top_items_ch %>% filter(champion == top5_names[2]) %>%
        transmute(choice = paste0(champion, " · ", name_fr), n, wr, lo, hi)
    }
  }

  # Compact 2D spatial events matrix [x, y, type(0=DEATH,1=TD), phase_idx(1..K), win(0/1), stage(0..2), champ(0..5), mode(0=Classic,1=Swiftplay)]
  map_champ_levels <- c(as.character(top5_names), "Autres")
  map_events_mat <- list()
  if (nrow(ev_raw) > 0 && nrow(tl) > 0) {
    ev <- ev_raw %>%
      left_join(tl %>% select(match_id, champion, mode_clean), by = "match_id") %>%
      mutate(
        x_norm  = round(ifelse(team_side == "Red", 14870 - y, x)),
        y_norm  = round(ifelse(team_side == "Red", 14870 - x, y)),
        p_idx   = as.integer(factor(phase, levels = phase_levels)),
        p_idx   = ifelse(is.na(p_idx), 1L, p_idx),
        t_idx   = ifelse(event_type == "DEATH", 0L, 1L),
        win_i   = as.integer(win),
        stage_i = ifelse(minute < 15, 0L, ifelse(minute < 25, 1L, 2L)),
        champ_g = ifelse(champion %in% as.character(top5_names), champion, "Autres"),
        champ_i = as.integer(match(champ_g, map_champ_levels) - 1L),
        mode_i  = ifelse(!is.na(mode_clean) & mode_clean == "Swiftplay", 1L, 0L)
      )
    map_events_mat <- unname(lapply(seq_len(nrow(ev)), function(i) {
      c(ev$x_norm[i], ev$y_norm[i], ev$t_idx[i], ev$p_idx[i], ev$win_i[i], ev$stage_i[i], ev$champ_i[i], ev$mode_i[i])
    }))
  }

  # Compact match explorer array (preserves exact account names in player mode; A/B in case study)
  matches_compact <- pvp %>%
    arrange(desc(game_num)) %>%
    transmute(
      id  = match_id,
      dt  = format(dt, "%Y-%m-%d"),
      p   = phase_idx,
      a   = if (mode == "case_study") ifelse(account == "Account_A", "A", "B") else as.character(account),
      c   = champion,
      r   = as.character(role_grp),
      q   = queue_type,
      w   = as.integer(win),
      d   = round(duree_min, 1),
      k   = as.integer(kills),
      de  = as.integer(deaths),
      as  = as.integer(assists),
      kda = round(kda, 2),
      vis = round(vision_min, 2),
      dmg = round(degats_min, 0),
      gld = round(gold_min, 0),
      kp  = round(kill_participation * 100, 0),
      or  = as.integer(has_oracle_lens),
      etd = as.integer(takedowns_early)
    )

  # --- Auto-generated statistical verdicts (used in Player Mode!) ---
  best_wr_ch <- c5_metrics_raw %>% filter(n >= 10, !is.na(adj_wr[as.character(champion)])) %>% arrange(desc(wr_adj)) %>% slice_head(n = 1)
  verdicts <- list(
    list(
      title = "Progression (Vision / min)",
      text = if (is.na(vis_sd_p)) {
        sprintf("Une seule période détectée ou effectif trop faible %s (n = %d).", role_phrase, nrow(pvp_sd))
      } else if (vis_sd_p < 0.05) {
        sprintf("Évolution statistiquement significative entre %s et %s, %s : %+.2f vis/min (p CR1 = %s).",
                first_phase, last_phase, role_phrase, vis_sd_est, fmt_p(vis_sd_p))
      } else {
        sprintf("Pas d’évolution statistiquement détectable entre %s et %s (%+.2f vis/min, p = %s).",
                first_phase, last_phase, vis_sd_est, fmt_p(vis_sd_p))
      }
    ),
    list(
      title = "Effet Tilt en session",
      text = if (is.na(or_tilt_p)) {
        "Effectif insuffisant sur les séries de ≥ 2 défaites en session pour estimer un effet tilt."
      } else if (or_tilt_p < 0.05) {
        sprintf("Après au moins deux défaites, les chances de victoire sont %s parmi les parties rejouées (OR = %.2f, p = %s).",
                ifelse(or_tilt_est < 1, "plus faibles", "plus élevées"), or_tilt_est, fmt_p(or_tilt_p))
      } else {
        sprintf("Aucun effet tilt détectable sur le winrate après ≥ 2 défaites (OR = %.2f, p = %s).",
                or_tilt_est, fmt_p(or_tilt_p))
      }
    ),
    list(
      title = if (nrow(best_wr_ch)) "Meilleur Champion (ajusté)" else "Champions",
      text = if (nrow(best_wr_ch) == 1) {
        sprintf("%s domine votre pool avec %.1f %% de winrate ajusté (%.1f %% brut sur %d parties, KDA %.2f).",
                best_wr_ch$champion, best_wr_ch$wr_adj, best_wr_ch$wr_raw, best_wr_ch$n, best_wr_ch$kda_med)
      } else "Comparaison ajustée indisponible. Les taux bruts restent descriptifs."
    ),
    list(
      title = "Validation temporelle (Modèle B)",
      text = if (!temporal_ok) "Validation indisponible pour cet historique (taille, sessions, résultats ou rôles)." else sprintf("Sur les %d dernières parties hors échantillon : AUC = %.3f, score de Brier = %.3f (pente de calibration = %.2f).",
                     nrow(te_t), auc_t_b, brier_b, cal_slope$estimate)
    )
  )

  # Assemble JSON payload
  payload <- list(
    app_mode = mode,
    player_title = ifelse(is.null(player_title), "LoL · Étude de Cas", player_title),
    n_accounts = n_accounts,
    main_role_code = main_role_code,
    main_role_label = main_role_label,
    roam_home_zone = roam_home_zone,
    phase_labels = I(as.character(phase_levels)),
    phase_method_label = ifelse(is.null(phase_method_label), "Pauses > 30 jours", phase_method_label),
    verdicts = verdicts,
    meta = list(
      n_all = n_all, n_pvp = n_pvp, n_sess = n_sess,
      n_bots = n_bots, n_remakes = n_remakes, n_aram = n_aram,
      span_mo = span_mo, wr_global = round(mean(pvp$win) * 100, 1),
      supp_pct = round(nrow(in_role(pvp)) / nrow(pvp) * 100, 1),
      n_timelines = nrow(tl), n_map_events = length(map_events_mat),
      vis_sd_gain = round(vis_sd_est, 3),
      vis_sd_p = fmt_p(vis_sd_p),
      vis_sd_n = nrow(pvp_sd)
    ),
    audit = list(cats = audit_cats, drift = phase_drift, phases = phase_summary),
    progression = list(
      rolling = pvp_roll,
      lobby_sens = lobby_sens,
      flex_eff = flex_est,
      champ_vs_gen = champ_vs_gen,
      dumbbell = dumbbell
    ),
    tilt = list(
      wr_global = round(mean(pvp$win) * 100, 1),
      markov = tilt_markov,
      chi_m2_p = fmt_p(chi_m2_p),
      session = tilt_session,
      fisher_p = fmt_p(fish_s_p),
      or_g3 = or_tilt_est,
      or_g3_lo = or_tilt_lo,
      or_g3_hi = or_tilt_hi,
      eligible = pvp_g3 %>% group_by(after_losses) %>%
        summarise(n = n(), wins = sum(win), .groups = "drop"),
      or_g3_p = fmt_p(or_tilt_p),
      n_g3 = nrow(pvp_g3)
    ),
    simpson = simpson_gold,
    macro = list(
      sp_vis = round(as.numeric(sp_vis$estimate), 3),
      sp_obj = round(as.numeric(sp_obj$estimate), 3),
      ors = or_decomp,
      vis_dur = vis_dur
    ),
    snowball = list(
      n = nrow(pvp15),
      b_td = ifelse(is.na(cf_s["takedowns_early"]), 0, as.numeric(cf_s["takedowns_early"])),
      b_dur10 = ifelse(is.na(cf_s["dur_10"]), 0, as.numeric(cf_s["dur_10"])),
      b_int = ifelse(is.na(cf_s["takedowns_early:dur_10"]), 0, as.numeric(cf_s["takedowns_early:dur_10"])),
      base_offset = base_offset,
      int_or = ifelse(nrow(snow_int) == 1, round(snow_int$estimate, 3), 1),
      int_lo = ifelse(nrow(snow_int) == 1, round(snow_int$conf.low, 3), 1),
      int_hi = ifelse(nrow(snow_int) == 1, round(snow_int$conf.high, 3), 1),
      int_p  = ifelse(nrow(snow_int) == 1, fmt_p(snow_int$p.value), "NA"),
      buckets = snow_buckets
    ),
    temporal = list(
      n_train = nrow(tr_t), n_test = nrow(te_t),
      auc_a = round(auc_t_a, 3), auc_b = round(auc_t_b, 3),
      brier_a = round(brier_a, 3), brier_b = round(brier_b, 3),
      brier_p = fmt_p(brier_test$p.value),
      cal_slope = round(cal_slope$estimate, 2),
      cal_p = round(p_slope_vs_1, 2),
      bins = cal_bins,
      forest = forest_b,
      preds = unname(lapply(seq_len(nrow(te_t)), function(i) c(round(te_t$prob_b[i] * 100, 1), as.integer(te_t$win[i]))))
    ),
    ranked = ranked_data,
    champions = list(
      order = I(as.character(top5_names)),
      share_pct = round(nrow(pvp_c5) / nrow(pvp) * 100, 1),
      ahri_late_p = ahri_late_p,
      profiles = champions_list
    ),
    items = list(
      oracle_phase = oracle_by_phase,
      oracle_gain_vis = round(or_vis_est, 2),
      oracle_gain_p = fmt_p(or_vis_p),
      oracle_timing = oracle_timing_phase,
      oracle_scatter = oracle_scatter,
      oracle_kw_p = kw_or_p,
      oracle_cor_wk = cor_wk_est,
      oracle_cor_p = cor_wk_p,
      nami = list(or = nami_or_est, p = nami_or_p, bars = nami_summary),
      milio_boots = milio_boots
    ),
    map_events = map_events_mat,
    map_champs = map_champ_levels,
    map11_b64 = image_uri(map11_png),
    matches = matches_compact
  )

  if (mode == "player") {
    payload$snowball$available <- snow_ok
    payload$temporal$available <- temporal_ok
  }
  json_str <- toJSON(payload, auto_unbox = TRUE, digits = 4, na = "null")
  if (identical(payload_only, "json")) return(json_str)
  if (payload_only) return(fromJSON(json_str, simplifyVector = FALSE))
  n_inlined <- write_dashboard(json_str, mode, template_html, out_html, figures_dir, inline_figures)
  message(sprintf(
    "Dashboard [%s] built: %s (%.1f KB | %d PvP | %d periods | %d figures inlined)",
    mode, out_html, file.info(out_html)$size / 1024, n_pvp, n_phases, n_inlined
  ))
  invisible(out_html)
}

# Embed the official Riot map as base64
image_uri <- function(path) {
  if (is.null(path) || !file.exists(path)) return("")
  paste0("data:image/png;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(readBin(path, "raw", file.info(path)$size))))
}

# Put the data in the page template and write one standalone file
write_dashboard <- function(json_str, mode, template_html, out_html, figures_dir = NULL, inline_figures = FALSE) {
  json_str <- gsub("</", "<\\/", json_str, fixed = TRUE)

  tpl <- paste(readLines(template_html, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  out <- sub("__LOL_DATA_JSON__", json_str, tpl, fixed = TRUE)

  # Inline static R figures (only needed in case_study mode; stripped cleanly in player mode)
  n_inlined <- 0L
  if (mode == "case_study" && isTRUE(inline_figures) && dir.exists(figures_dir)) {
    m_all <- gregexpr('src="\\.\\./reports/figures/([^"]+\\.png)"', out, perl = TRUE)
    matches_str <- unique(unlist(regmatches(out, m_all)))
    for (ms in matches_str) {
      fname <- sub('^src="\\.\\./reports/figures/([^"]+\\.png)"$', '\\1', ms, perl = TRUE)
      fpath <- file.path(figures_dir, fname)
      if (file.exists(fpath)) {
        b64 <- gsub("[\r\n]", "", jsonlite::base64_enc(readBin(fpath, "raw", file.info(fpath)$size)))
        out <- gsub(ms, paste0('src="data:image/png;base64,', b64, '"'), out, fixed = TRUE)
        n_inlined <- n_inlined + 1L
      }
    }
    out <- gsub('data-lightbox="\\.\\./reports/figures/[^"]+\\.png"', 'data-lightbox="1"', out, perl = TRUE)
  } else if (mode == "player") {
    # Remove case-study figure image references so player HTML is lightweight (~350 KB) and 100% standalone
    out <- gsub('src="\\.\\./reports/figures/[^"]+\\.png"', 'src=""', out, perl = TRUE)
    out <- gsub('data-lightbox="\\.\\./reports/figures/[^"]+\\.png"', 'data-lightbox="1"', out, perl = TRUE)
  }

  dir.create(dirname(out_html), recursive = TRUE, showWarnings = FALSE)
  con <- file(out_html, open = "wb")
  writeBin(charToRaw(enc2utf8(out)), con)
  close(con)
  n_inlined
}

# Run directly when invoked via `Rscript R/build_dashboard.R`
if (sys.nframe() == 0L) {
  # The Pages destination can already contain the new site.
  build_dashboard(mode = "case_study", out_html = "output/dashboard.html")
}
