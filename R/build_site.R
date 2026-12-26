# Build the single-page case study (analysis/site_template.html + analysis/site.js -> output/site.html).
# Uses only the anonymised CSV files. Run from the repository root:
#   Rscript R/build_site.R
# Use the Windows default UTF-8 locale when the shell supplies a POSIX-only locale.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ""))
}
source("R/build_dashboard.R", encoding = "UTF-8")
source("R/build_matchups.R", encoding = "UTF-8")
source("R/build_quest.R", encoding = "UTF-8")
base <- build_dashboard(mode = "case_study", payload_only = TRUE)
set.seed(42)

df <- read_games("data/matches_clean.csv")
pvp <- subset(df, is_pvp_sr)
pvp <- pvp[order(pvp$date_heure), ]
pvp$queue_f <- factor(pvp$queue_type, levels = c("Normal Draft", "Swiftplay", "Ranked Flex", "Ranked Solo/Duo"))
pvp$role_grp <- factor(ifelse(pvp$role == "UTILITY", "Support", ifelse(pvp$role == "BOTTOM", "Bot", "Autre")),
                       levels = c("Support", "Bot", "Autre"))
supp <- subset(pvp, role == "UTILITY")
draft <- subset(supp, queue_type == "Normal Draft")
stopifnot(nrow(pvp) == 723, nrow(supp) == 604, nrow(draft) == 338)

est <- function(fit, d, term, exponentiate = FALSE) {
  r <- cluster_tidy(fit, d$session_id, exponentiate = exponentiate)
  r <- r[r$term == term, ]
  stopifnot(nrow(r) == 1)
  list(est = r$estimate, lo = r$conf.low, hi = r$conf.high, p = r$p.value)
}
rate <- function(y) {
  w <- wilson_ci(sum(y), length(y))
  list(n = length(y), wins = sum(y), val = 100 * mean(y), lo = 100 * w$low, hi = 100 * w$high)
}
by_group <- function(d, g, f) unname(lapply(split(d, g, drop = TRUE), f))

# --- Progression -------------------------------------------------------------
# Patch 26.1 (cutoff: 8 January 2026) adds faelights, which raise the vision score of a ward.
# It falls inside phase 2, so the main comparison is split there.
pvp$post <- pvp$apres_maj; supp$post <- supp$apres_maj; draft$post <- draft$apres_maj
draft$period <- factor(ifelse(draft$phase == "Phase 2", ifelse(draft$post, "2b", "2a"), sub("Phase ", "", draft$phase)),
                       levels = c("1", "2a", "2b", "3", "4"))
draft$placed30 <- 30 * draft$wards_placed_min
draft$killed30 <- 30 * draft$wards_killed_min
cr_mean <- function(x, y) {
  r <- cluster_tidy(lm(reformulate("1", y), x), x$session_id)
  list(n = nrow(x), val = r$estimate, lo = r$conf.low, hi = r$conf.high)
}
vision <- by_group(draft, draft$period, function(x) {
  adv <- x$vis_adv_lane_opp[!is.na(x$vis_adv_lane_opp)]
  list(values = sort(round(x$vision_min, 3)), mean = mean(x$vision_min), median = median(x$vision_min),
       sd = sd(x$vision_min), iqr = IQR(x$vision_min), duration = mean(x$duree_min),
       dur_q1 = unname(quantile(x$duree_min, .25)), dur_q3 = unname(quantile(x$duree_min, .75)),
       ahead = rate(as.integer(adv > 0)), placed = cr_mean(x, "placed30"), killed = cr_mean(x, "killed30"))
})
known <- transform(subset(draft, !is.na(vis_adv_lane_opp)), ahead = 100 * (vis_adv_lane_opp > 0))
gain <- list(
  raw      = est(lm(vision_min ~ phase, draft), draft, "phasePhase 4"),
  account  = est(lm(vision_min ~ phase + account, draft), draft, "phasePhase 4"),
  duration = est(lm(vision_min ~ phase + account + ns(duree_min, 3), draft), draft, "phasePhase 4"),
  ahead    = est(lm(ahead ~ phase + account, known), known, "phasePhase 4"),
  patch    = est(lm(vision_min ~ phase + account + post, draft), draft, "phasePhase 4"),
  jump     = est(lm(vision_min ~ post + account, subset(draft, phase == "Phase 2")), subset(draft, phase == "Phase 2"), "postTRUE"),
  before   = est(lm(vision_min ~ phase + account, subset(draft, !post)), subset(draft, !post), "phasePhase 2"),
  placed   = est(lm(placed30 ~ phase + account, draft), draft, "phasePhase 4"),
  placed_patch = est(lm(placed30 ~ phase + account + post, draft), draft, "phasePhase 4"),
  killed   = est(lm(killed30 ~ phase + account, draft), draft, "phasePhase 4"),
  killed_patch = est(lm(killed30 ~ phase + account + post, draft), draft, "phasePhase 4"))
# Indicators on the same 338 games, so that they can be read next to the vision score.
ind <- list(c("vision_min", "Score de vision par minute", 2, 1), c("placed30", "Balises posées en 30 min", 1, 1),
            c("killed30", "Balises détruites en 30 min", 1, 1), c("alive", "Temps passé en vie", 1, 1),
            c("kp100", "Participation aux éliminations", 0, 1),
            c("takedowns_early", "Éliminations et aides en début de partie", 1, 1))
draft$alive <- 100 - draft$pct_time_dead * ifelse(max(draft$pct_time_dead, na.rm = TRUE) <= 1, 100, 1)
draft$kp100 <- 100 * draft$kill_participation
indic <- lapply(ind, function(k) {
  v <- draft[[k[1]]]; a <- mean(v[draft$phase == "Phase 1"], na.rm = TRUE); b <- mean(v[draft$phase == "Phase 4"], na.rm = TRUE)
  list(name = k[2], dec = as.integer(k[3]), m1 = a, m4 = b, z1 = (a - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE),
       z4 = (b - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE), missing = sum(is.na(v)))
})
# General experience against champion experience, with and without the patch.
top5s <- names(which(table(supp$champion) >= 30))
sc <- subset(supp, champion %in% top5s)
sc <- sc[order(sc$date_heure), ]
sc$log2_exp <- log2(ave(seq_len(nrow(sc)), sc$champion, FUN = seq_along))
sc$rank100 <- sc$game_in_phase / 100
learn <- lapply(list(vision = "vision_min", placed = "wards_placed_min"), function(y) {
  m <- function(rhs) lm(as.formula(paste(y, "~", rhs, "+ champion + account + phase + queue_f + ns(duree_min, 3)")), sc)
  a <- m("log2_exp"); b <- m("log2_exp + rank100"); d <- m("log2_exp + rank100 + post")
  list(alone = est(a, sc, "log2_exp"), exp = est(b, sc, "log2_exp"), rank = est(b, sc, "rank100"),
       exp_patch = est(d, sc, "log2_exp"), rank_patch = est(d, sc, "rank100"))
})

# --- Oracle Lens -------------------------------------------------------------
oracle <- list(
  without = est(lm(vision_min ~ has_oracle_lens + phase + queue_f + account, supp), supp, "has_oracle_lensTRUE"),
  with    = est(lm(vision_min ~ has_oracle_lens + phase + queue_f + account + duree_min, supp), supp, "has_oracle_lensTRUE"))

adopt_draft <- by_group(draft, draft$phase, function(x) rate(as.integer(x$has_oracle_lens)))
tl <- merge(read.csv("data/timelines_support.csv", fileEncoding = "UTF-8")[, c("match_id", "queue_type", "oracle_swap_min", "gold_diff_15m")],
            pvp[, c("match_id", "phase", "session_id", "win", "duree_min", "mode_clean", "wards_killed_min")], by = "match_id")
swap <- function(x) by_group(x, x$phase, function(d) {
  v <- d$oracle_swap_min[!is.na(d$oracle_swap_min)]
  list(n = nrow(d), known = length(v), med = if (length(v)) median(v) else NA, early = sum(v <= 12))
})
oracle$swap_all <- swap(tl); oracle$swap_draft <- swap(subset(tl, queue_type == "Normal Draft"))
# First death before 10 minutes and gold lead over the opposing support at 15 minutes.
ev0 <- read.csv("data/map_events_support.csv", fileEncoding = "UTF-8")
tl$early_death <- tl$match_id %in% ev0$match_id[ev0$event_type == "DEATH" & ev0$minute < 10]
td <- subset(tl, queue_type == "Normal Draft" & !is.na(gold_diff_15m) & duree_min >= 15)
td$lead <- 100 * (td$gold_diff_15m > 0)
death <- list(groups = by_group(td, td$early_death, function(x) rate(as.integer(x$gold_diff_15m > 0))),
              wins = by_group(td, td$early_death, function(x) rate(x$win)),
              gap = est(lm(lead ~ early_death, td), td, "early_deathTRUE"))

# --- Losing streaks and session length ----------------------------------------
g3 <- transform(subset(pvp, game_in_session >= 3), after = sess_loss_streak >= 2)
tilt <- list(
  groups = by_group(g3, g3$after, function(x) rate(x$win)),
  or = est(glm(win ~ after + game_in_session + queue_f + phase + role_grp + account, binomial(), g3), g3, "afterTRUE", TRUE),
  streaks = by_group(pvp, pmin(pvp$sess_loss_streak, 2), function(x) rate(x$win)))
rank_bin <- pmin(pvp$game_in_session, 5)
tilt$rank <- by_group(pvp, rank_bin, function(x) rate(x$win))
tilt$rank_or <- est(glm(win ~ game_in_session + queue_f + phase + role_grp + account, binomial(), pvp), pvp, "game_in_session", TRUE)
tilt$rank_vision <- est(lm(vision_min ~ game_in_session + queue_f + phase + account, supp), supp, "game_in_session")
# The session rule (3 h between two starts) is a choice: check how much the vision result depends on it.
gap_h <- ifelse(is.na(pvp$gap_hours_pvp), Inf, pvp$gap_hours_pvp)
tilt$rule <- lapply(c(2, 3, 4), function(h) {
  d <- pvp; d$session_id <- cumsum(gap_h > h); d$r <- ave(d$session_id, d$session_id, FUN = seq_along)
  d <- subset(d, role == "UTILITY")
  c(list(h = h), est(lm(vision_min ~ r + queue_f + phase + account, d), d, "r"))
})
# Smallest drop detectable with 80 % power, ignoring clustering (optimistic bound).
n2 <- sum(g3$after); n1 <- sum(!g3$after); p1 <- mean(g3$win[!g3$after])
power_at <- function(drop) {
  p2 <- p1 - drop; pb <- (n1 * p1 + n2 * p2) / (n1 + n2)
  pnorm((drop - 1.96 * sqrt(pb * (1 - pb) * (1 / n1 + 1 / n2))) / sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2))
}
tilt$mde <- 100 * uniroot(function(d) power_at(d) - .8, c(.01, .45))$root
r <- 1 + sum(diff(pvp$win) != 0); w <- sum(pvp$win); l <- sum(1 - pvp$win); nt <- w + l
mu <- 1 + 2 * w * l / nt; s <- sqrt(2 * w * l * (2 * w * l - nt) / (nt^2 * (nt - 1)))
tilt$runs <- list(obs = r, exp = mu, p = 2 * pnorm(-abs((r - mu) / s)))

# --- Gold --------------------------------------------------------------------
sessions <- split(seq_len(nrow(pvp)), pvp$session_id)
boot_sessions <- function(d, stat, B = 2000) {
  idx <- split(seq_len(nrow(d)), d$session_id)
  v <- replicate(B, stat(d[unlist(idx[sample(length(idx), replace = TRUE)], use.names = FALSE), ]))
  unname(quantile(v, c(.025, .975), na.rm = TRUE))
}
gap <- function(x) median(x$gold_min[x$win == 1]) - median(x$gold_min[x$win == 0])
gold <- lapply(list(pvp, subset(pvp, mode_clean != "Swiftplay"), subset(pvp, mode_clean == "Swiftplay")), function(x) {
  q <- function(v) unname(quantile(v, c(.25, .5, .75)))
  ci <- boot_sessions(x, gap)
  list(n = nrow(x), win = q(x$gold_min[x$win == 1]), loss = q(x$gold_min[x$win == 0]), gap = gap(x), lo = ci[1], hi = ci[2])
})
gold_mix <- lapply(c(1, 0), function(k) { x <- subset(pvp, win == k); c(sum(x$mode_clean == "Swiftplay"), nrow(x)) })

# --- Early lead --------------------------------------------------------------
long <- transform(subset(pvp, duree_min >= 15), dur_10 = duree_min / 10)
snow <- list(int = est(glm(win ~ takedowns_early * dur_10 + phase + account + role_grp + queue_f, binomial(), long),
                       long, "takedowns_early:dur_10", TRUE))

# Odds ratio of one more early takedown, at several game lengths.
snow$at <- lapply(seq(15, 40, 5), function(m) {
  d <- long; d$dur_10 <- (d$duree_min - m) / 10
  c(list(min = m), est(glm(win ~ takedowns_early * dur_10 + phase + account + role_grp + queue_f, binomial(), d), d, "takedowns_early", TRUE))
})

# --- Classification -------------------------------------------------------------
cont <- c("vision_min", "log_kda", "degats_min", "cs_min", "gold_min", "duree_min")
pvp$log_kda <- log1p(pvp$kda)
fit_predict <- function(tr, te, vars) {
  for (cc in intersect(vars, cont)) {
    m <- mean(tr[[cc]]); s <- sd(tr[[cc]]); tr[[cc]] <- (tr[[cc]] - m) / s; te[[cc]] <- (te[[cc]] - m) / s
  }
  predict(glm(reformulate(vars, "win"), binomial(), tr), te, type = "response")
}
vars_b <- c(cont, "mode_clean", "role_grp")
tr <- subset(pvp, phase != "Phase 4"); te <- subset(pvp, phase == "Phase 4")
te$prob <- fit_predict(tr, te, vars_b)
te$prob_nd <- fit_predict(tr, te, setdiff(vars_b, "duree_min"))
# Coefficients of the model that is really tested, on the 564 training games.
trz <- tr; trz[cont] <- lapply(tr[cont], function(v) (v - mean(v)) / sd(v))
fit_tr <- glm(reformulate(vars_b, "win"), binomial(), trz)
coefs <- lapply(cont, function(k) c(list(var = k), est(fit_tr, trz, k, TRUE)))
hit <- function(p) sum((p >= .5) == (te$win == 1))
te$prob_k <- fit_predict(tr, te, "log_kda")
folds <- sample(rep(1:10, length.out = length(sessions))); names(folds) <- names(sessions)
fold <- folds[as.character(pvp$session_id)]
cv <- numeric(nrow(pvp))
for (k in 1:10) cv[fold == k] <- fit_predict(pvp[fold != k, ], pvp[fold == k, ], vars_b)
lp <- data.frame(win = te$win, lp = qlogis(te$prob), session_id = te$session_id)
model <- list(
  auc = calc_auc(te$win, te$prob), auc_ci = boot_sessions(te, function(d) calc_auc(d$win, d$prob)),
  auc_nodur = calc_auc(te$win, te$prob_nd), auc_cv = calc_auc(pvp$win, cv),
  slope = est(glm(win ~ lp, binomial(), lp), lp, "lp"),
  mean_pred = 100 * mean(te$prob), mean_obs = 100 * mean(te$win),
  coefs = coefs, auc_kda = calc_auc(te$win, te$kda), kda_gap = c(calc_auc(te$win, te$prob) - calc_auc(te$win, te$kda)),
  hits = hit(te$prob), hits_kda = hit(te$prob_k), n_test = nrow(te),
  preds = lapply(order(te$prob), function(i) c(round(100 * te$prob[i], 4), te$win[i])),
  brier = mean((te$prob - te$win)^2), brier_kda = mean((te$prob_k - te$win)^2), n_sess_shared = length(intersect(tr$session_id, te$session_id)))
model$kda_gap <- c(model$kda_gap, boot_sessions(te, function(d) calc_auc(d$win, d$prob) - calc_auc(d$win, d$kda)))
# Difference between the two gaps: is the gold gap really larger in Swiftplay?
gold_dd <- { g2 <- function(x) gap(subset(x, mode_clean == "Swiftplay")) - gap(subset(x, mode_clean != "Swiftplay"))
  q <- boot_sessions(pvp, g2); list(est = g2(pvp), lo = q[1], hi = q[2]) }

# --- Me and the opposing support ------------------------------------------------
# Same game, same length, same rules: what changes for both of us is not my own progress.
lobby <- read.csv("data/lobby_support.csv", fileEncoding = "UTF-8")
duel <- merge(draft, lobby, by = "match_id")
duel <- duel[!is.na(duel$opp_vision), ]
len <- duel$duration_s / 60
duel$me_vis <- duel$my_vision / len; duel$ad_vis <- duel$opp_vision / len
duel$me_placed <- 30 * duel$my_placed / len; duel$ad_placed <- 30 * duel$opp_placed / len
duel$me_control <- 100 * (duel$control_wards > 0); duel$ad_control <- 100 * (duel$opp_control > 0)
duel$lead <- duel$me_vis - duel$ad_vis; duel$lead_placed <- duel$me_placed - duel$ad_placed
duel_by <- by_group(duel, duel$period, function(x) {
  k <- c("me_vis", "ad_vis", "me_placed", "ad_placed", "me_control", "ad_control", "lead", "lead_placed")
  setNames(lapply(k, function(v) cr_mean(x, v)), k)
})
lead <- function(y, rhs) est(lm(as.formula(paste(y, "~", rhs)), duel), duel, "phasePhase 4")
versus <- list(by = duel_by, n = nrow(duel), raw = lead("lead", "phase"), account = lead("lead", "phase + account"),
               patch = lead("lead", "phase + account + post"), placed = lead("lead_placed", "phase + account"),
               placed_patch = lead("lead_placed", "phase + account + post"))

# --- Other cut-off dates for the vision model (published tables only keep the month) ---
cuts <- list("1er décembre 2025" = draft$mois >= "2025-12", "8 janvier 2026" = draft$post,
             "1er février 2026" = draft$mois >= "2026-02", "1er mars 2026" = draft$mois >= "2026-03")
cutoffs <- lapply(names(cuts), function(n) {
  d <- draft; d$cut <- cuts[[n]]
  c(list(name = n, before = sum(!d$cut & d$phase == "Phase 2"), after = sum(d$cut & d$phase == "Phase 2")),
    vision = list(est(lm(vision_min ~ phase + account + cut, d), d, "phasePhase 4")),
    placed = list(est(lm(placed30 ~ phase + account + cut, d), d, "phasePhase 4")))
})
milio <- subset(draft, champion == "Milio")
milio <- c(list(n = nrow(milio)), est(lm(placed30 ~ phase + account, milio), milio, "phasePhase 4"))

# --- Choices tested again: session rule for losing streaks, weight of Swiftplay for gold ---
tilt$rule_or <- lapply(c(2, 3, 4), function(h) {
  d <- pvp; d$session_id <- cumsum(gap_h > h); d$r <- ave(d$session_id, d$session_id, FUN = seq_along)
  d$streak <- unlist(lapply(split(d$win, d$session_id), function(w) { s <- 0; vapply(w, function(v) { o <- s; s <<- if (v) 0 else s + 1; o }, 0) }), use.names = FALSE)
  d <- subset(d, r >= 3); d$after <- d$streak >= 2
  c(list(h = h, n = nrow(d)), est(glm(win ~ after + r + queue_f + phase + role_grp + account, binomial(), d), d, "afterTRUE", TRUE))
})
# Times when a streak reached two losses or more, and whether I queued again within the session.
nx <- c(pvp$session_id[-1], NA) == pvp$session_id
streak_end <- ifelse(pvp$win == 1, 0, pvp$sess_loss_streak + 1)
again <- streak_end >= 2 & nx %in% TRUE
tilt$choice <- list(n = sum(streak_end >= 2), again = sum(again), won = sum(c(pvp$win[-1], NA)[again]))
gold_same <- { share <- mean(pvp$mode_clean == "Swiftplay")
  wmed <- function(x) { w <- ifelse(x$mode_clean == "Swiftplay", share / mean(x$mode_clean == "Swiftplay"), (1 - share) / mean(x$mode_clean != "Swiftplay"))
    o <- order(x$gold_min); x$gold_min[o][which(cumsum(w[o]) >= sum(w) / 2)[1]] }
  g <- function(d) wmed(d[d$win == 1, ]) - wmed(d[d$win == 0, ])
  q <- boot_sessions(pvp, g); list(est = g(pvp), lo = q[1], hi = q[2]) }

# --- Hours and weekdays ----------------------------------------------------------
hours <- list(count = as.integer(table(factor(pvp$heure, 0:23))), days = by_group(pvp, pvp$jour_semaine, function(x) rate(x$win)))
slot2 <- cut(pvp$heure, c(-1, 5, 11, 13, 15, 17, 19, 21, 23), labels = c("0 h à 6 h", "6 h à 12 h", "12 h à 14 h", "14 h à 16 h", "16 h à 18 h", "18 h à 20 h", "20 h à 22 h", "22 h à minuit"))
slot4 <- factor(ifelse(pvp$heure < 6 | pvp$heure >= 22, "Nuit", ifelse(pvp$heure < 12, "Matin", ifelse(pvp$heure < 18, "Après-midi", "Soir"))),
                levels = c("Matin", "Après-midi", "Soir", "Nuit"))
# Joint Wald test of all slots, clustered by session.
wald <- function(g) {
  d <- transform(pvp, g = g); m <- glm(win ~ g + phase + queue_f + role_grp + account, binomial(), d)
  X <- model.matrix(m); u <- rowsum(X * residuals(m, "response"), d$session_id); G <- nrow(u); n <- nrow(X); p <- fitted(m)
  A <- solve(crossprod(X * sqrt(p * (1 - p)))); V <- A %*% crossprod(u) %*% A * G / (G - 1) * (n - 1) / (n - ncol(X))
  i <- grep("^g", colnames(X)); s <- drop(t(coef(m)[i]) %*% solve(V[i, i]) %*% coef(m)[i]); pchisq(s, length(i), lower.tail = FALSE)
}
hours$slot2 <- Map(function(n, r) c(list(name = n), r), levels(slot2), by_group(pvp, slot2, function(x) rate(x$win)))
hours$slot4 <- Map(function(n, r) c(list(name = n), r), levels(slot4), by_group(pvp, slot4, function(x) rate(x$win)))
names(hours$slot2) <- names(hours$slot4) <- NULL
hours$p2 <- wald(slot2); hours$p4 <- wald(slot4); hours$pday <- wald(factor(pvp$jour_semaine))
# How large a gap between slots does chance alone give? Shuffle whole sessions along the calendar.
idx <- split(seq_len(nrow(pvp)), pvp$session_id); big <- table(slot2)[slot2] >= 60
spread <- function(w) diff(range(tapply(w[big], droplevels(slot2[big]), mean)))
hours$spread <- 100 * spread(pvp$win)
hours$chance <- mean(replicate(4000, spread(pvp$win[unlist(sample(idx), use.names = FALSE)])) >= spread(pvp$win))

# --- Bans ------------------------------------------------------------------------
# A ban is not linked to a player. The opposing team, in the same games, tells what is usual.
bans <- merge(read.csv("data/bans.csv", fileEncoding = "UTF-8"), pvp[, c("match_id", "phase", "session_id")], by = "match_id")
ban_games <- length(unique(bans$match_id))
ban_n <- function(d) { t <- table(factor(d$champion), factor(d$my_team, c(TRUE, FALSE))); data.frame(name = rownames(t), mine = t[, 1], adv = t[, 2]) }
ban <- ban_n(bans)
mcnemar <- function(n) { d <- bans[bans$champion == n, ]; a <- unique(d$match_id[d$my_team]); b <- unique(d$match_id[!d$my_team])
  k <- c(length(setdiff(a, b)), length(setdiff(b, a))); if (sum(k)) binom.test(k[1], sum(k))$p.value else 1 }
ban$holm <- p.adjust(vapply(ban$name, mcnemar, 0), "holm")
ban <- ban[order(-(ban$mine - ban$adv)), ]
per_phase <- function(n) lapply(paste("Phase", 1:4), function(p) { d <- bans[bans$phase == p, ]; k <- d$champion == n
  list(games = length(unique(d$match_id)), mine = sum(k & d$my_team), adv = sum(k & !d$my_team)) })
rows <- function(d) lapply(seq_len(nrow(d)), function(i) c(as.list(d[i, c("name", "mine", "adv", "holm")]), list(phases = per_phase(d$name[i]))))
ban <- list(games = ban_games, more = rows(head(ban, 6)), less = rows(head(ban[order(ban$mine - ban$adv), ], 4)))

# --- Bot-lane partner -------------------------------------------------------------
part <- merge(supp, lobby[!is.na(lobby$adc_champion), c("match_id", "adc_champion", "adc_seen_again", "adc_damage_share", "adc_first")], by = "match_id")
part$share <- 100 * part$adc_damage_share; part$pair <- paste(part$champion, part$adc_champion)
both <- tapply(part$adc_seen_again, part$pair, function(v) length(unique(v)) == 2)
same <- subset(part, pair %in% names(both)[both])
partner <- list(groups = by_group(part, !part$adc_seen_again, function(x) list(first = rate(x$adc_first), win = rate(x$win), share = mean(x$share, na.rm = TRUE))),
                same_n = nrow(same), share = est(lm(share ~ adc_seen_again, part), part, "adc_seen_againTRUE"),
                share_same = est(lm(share ~ adc_seen_again + pair + phase + queue_f + account, same), same, "adc_seen_againTRUE"),
                win = local({ part$w <- 100 * part$win; est(lm(w ~ adc_seen_again, part), part, "adc_seen_againTRUE") }))

# --- Published medians by rank -------------------------------------------------------
# Fogbreak, CC BY 4.0: Support, Solo/Duo, 15 min or more, six servers, patch 26.24 (December 2026).
ref <- list(rank = c("Fer", "Bronze", "Argent", "Or", "Platine", "Émeraude", "Diamant", "Master et plus"),
            med = c(1.78, 1.99, 2.23, 2.40, 2.52, 2.63, 2.73, 2.90),
            me = lapply(c("Normal Draft", "Ranked Flex", "Ranked Solo/Duo"), function(q) {
              v <- merge(subset(supp, phase == "Phase 4" & queue_type == q & duree_min >= 15), lobby[, c("match_id", "opp_vision", "duration_s")], by = "match_id")
              list(name = q, n = nrow(v), med = median(v$vision_min), adv = median(60 * v$opp_vision / v$duration_s, na.rm = TRUE)) }))

stopifnot(abs(model$auc - base$temporal$auc_b) < .001, model$n_sess_shared == 0,
          abs(tilt$or$est - base$tilt$or_g3) < .001, abs(gain$duration$est - base$meta$vis_sd_gain) < .001)

keep <- c("meta", "audit", "progression", "tilt", "macro", "snowball", "temporal", "champions", "items",
          "map_events", "map_champs", "matches")
data <- c(base[keep], list(x = list(vision = vision, gain = gain, oracle = oracle, tilt = tilt, gold = gold,
                                   gold_mix = gold_mix, gold_dd = gold_dd, snow = snow, indic = indic, learn = learn,
                                   adopt_draft = adopt_draft, death = death, model = model,
                                   versus = versus, cutoffs = cutoffs, milio = milio, gold_same = gold_same, hours = hours, ban = ban,
                                   partner = partner, ref = ref)))
data$mu <- build_matchups()
data$du <- build_duels(data$mu$champions) # NULL until R/extract_victims.R has been run
data$x$quest <- build_quest(draft, supp, unlist(base$champions$order), cr_mean) # NULL until R/extract_quest.R has been run
# The page shows the month of each game, never a day.
data$matches <- lapply(data$matches, function(m) { m$post <- as.integer(m$dt >= PATCH_DATE); m$dt <- substr(m$dt, 1, 7)
  g <- pvp[pvp$match_id == m$id, ]; m$d <- g$duree_min; m$vis <- g$vision_min; m$gld <- g$gold_min; m }) # rounded once, on display

# Figure 14 reports observed Solo/Duo ranks, outside the eleven questions on this page.
figs <- sort(list.files("reports/figures", pattern = "^fig[0-9]+.*png$", full.names = TRUE))
figs <- figs[!grepl("fig14", figs)]
stopifnot(length(figs) == 20)
b64 <- vapply(figs, function(f) paste0("data:image/png;base64,", gsub("\n", "", base64_enc(readBin(f, "raw", file.size(f))))), "")
names(b64) <- sub("^(fig[0-9]+).*", "\\1", basename(figs))

fill <- function(txt, key, value) {
  parts <- strsplit(txt, key, fixed = TRUE)[[1]]
  stopifnot(length(parts) == 2)
  paste0(parts[1], value, parts[2])
}
site <- paste(readLines("analysis/site_template.html", encoding = "UTF-8", warn = FALSE), collapse = "\n")
site <- fill(site, "__SCRIPT__", paste(unlist(lapply(
  c("site_charts.js", "site_content.js", "site_matchups.js", "site_duels.js", "site.js"),
  function(f) readLines(file.path("analysis", f), encoding = "UTF-8", warn = FALSE))), collapse = "\n"))
site <- fill(site, "__CSS__", paste(readLines("analysis/site_matchups.css", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
site <- fill(site, "__DATA__", gsub("<", "\\\\u003c", toJSON(data, auto_unbox = TRUE, digits = 6, null = "null")))
site <- fill(site, "__MAP__", base$map11_b64)
# Two builds: one self-contained file to open or send, one light page with the figures beside it.
save_page <- function(f, sources) {
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  writeLines(enc2utf8(fill(site, "__FIGS__", toJSON(as.list(sources), auto_unbox = TRUE))), f, useBytes = TRUE)
  message(f, " (", round(file.size(f) / 1024), " KB)")
}
save_page("output/site.html", b64)
dir.create("output/web/figures", showWarnings = FALSE, recursive = TRUE)
file.copy(c(figs, "assets/apercu.png"), "output/web/figures", overwrite = TRUE) # apercu.png: link preview
save_page("output/web/index.html", setNames(paste0("figures/", basename(figs)), names(b64)))
if (nzchar(Sys.getenv("SITE_DEBUG"))) {
  dbg <- data$x; dbg$model$preds <- NULL; for (i in seq_along(dbg$vision)) dbg$vision[[i]]$values <- NULL
  cat(toJSON(dbg, auto_unbox = TRUE, digits = 4, pretty = FALSE))
}
