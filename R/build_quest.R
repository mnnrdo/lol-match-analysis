# Support item quest and lane minions, from data/support_quest.csv (optional).
# A quest still open when the game ends is censored, so shares use the Kaplan-Meier estimator.

# Estimated share of quests finished at each time in `at` (minutes).
km_share <- function(time, done, at) {
  o <- order(time, -done)
  time <- time[o]; done <- done[o]
  n <- length(time)
  s <- cumprod(1 - done / (n - seq_len(n) + 1))
  1 - c(1, s)[findInterval(at, time) + 1L]
}
# First observed time when the estimated share reaches one half.
km_median <- function(time, done) {
  t <- sort(unique(time[done]))
  t[which(km_share(time, done, t) >= .5)[1]]
}

build_quest <- function(draft, supp, champions, cr_mean, path = "data/support_quest.csv", draws = 2000) {
  if (!file.exists(path)) return(NULL)
  q <- read.csv(path)
  stopifnot(nrow(q) == nrow(supp), setequal(q$match_id, supp$match_id), !anyDuplicated(q$match_id))
  add <- function(d) cbind(d, q[match(d$match_id, q$match_id), -1])
  timed <- function(d, col) {
    end <- d$duree_min; s <- d[[col]] / 60
    data.frame(time = pmin(ifelse(is.na(s), end, s), end), done = !is.na(s))
  }
  d <- subset(add(draft), opponent)
  me <- timed(d, "quest_s"); opp <- timed(d, "opp_quest_s")
  rows <- split(seq_len(nrow(d)), d$session_id)
  med <- function(i) c(me = km_median(me$time[i], me$done[i]), opp = km_median(opp$time[i], opp$done[i]))
  # One bootstrap of whole sessions for both players, so the gap keeps the pairing.
  summary_of <- function(keep) {
    pool <- Filter(length, lapply(rows, intersect, which(keep)))
    m <- med(unlist(pool))
    b <- replicate(draws, med(unlist(sample(pool, replace = TRUE))))
    ci <- function(x) unname(quantile(x, c(.025, .975), na.rm = TRUE))
    one <- function(v, x) list(n = sum(keep), val = unname(v), lo = ci(x)[1], hi = ci(x)[2])
    list(me = one(m[1], b[1, ]), opp = one(m[2], b[2, ]), gap = one(m[1] - m[2], b[1, ] - b[2, ]))
  }
  # One summary per period, reused by the curves, so that a median always comes with the same interval.
  periods <- lapply(setNames(nm = levels(d$period)), function(p) summary_of(d$period == p))
  i <- d$period %in% c("1", "4")
  seen <- c(me$time[i & me$done], opp$time[i & opp$done]) # the curves step exactly when a quest ends
  at <- sort(unique(c(seq(6, 24, 1), seen[seen >= 6 & seen <= 24])))
  curve <- function(p) {
    i <- d$period == p
    c(periods[[p]], list(n = sum(i), done = c(sum(me$done[i]), sum(opp$done[i])),
      share_me = round(100 * km_share(me$time[i], me$done[i], at), 1),
      share_opp = round(100 * km_share(opp$time[i], opp$done[i], at), 1)))
  }
  s <- subset(add(supp), opponent)
  s$cs <- s$lane / s$duree_min; s$cs_opp <- s$opp_lane / s$duree_min; s$cs_gap <- s$cs - s$cs_opp
  farm <- function(x) list(me = cr_mean(x, "cs"), opp = cr_mean(x, "cs_opp"), gap = cr_mean(x, "cs_gap"))
  # Change from phase 1 to phase 4 in what separates me from the opponent, before and after holding the champion constant.
  # An unfinished quest counts until the end of the game, the same minute for both players.
  d$quest_gap <- me$time - opp$time
  d$cs_gap <- (d$lane - d$opp_lane) / d$duree_min
  change <- function(y, controls = character(), x = d) {
    r <- cluster_tidy(lm(reformulate(c("phase", controls), y), x), x$session_id)
    r <- r[r$term == "phasePhase 4", ]
    list(n = nrow(x), est = r$estimate, lo = r$conf.low, hi = r$conf.high)
  }
  same <- c("champion", "account")
  # Champions I played in both phases: no extrapolation from one phase to the other.
  ends <- subset(d, period %in% c("1", "4"))
  shared <- subset(ends, champion %in% intersect(champion[period == "1"], champion[period == "4"]))
  # Early minions and quest speed, in games where both Supports finish: is a lead at 10 minutes tied to an earlier quest?
  early <- subset(d, me$done & opp$done & duree_min >= 10)
  early$lead10 <- early$lane10 - early$opp_lane10
  rho <- function(i) cor(early$lead10[i], early$quest_gap[i], method = "spearman")
  pool <- split(seq_len(nrow(early)), early$session_id)
  slope <- function(controls = character()) {
    r <- cluster_tidy(lm(reformulate(c("lead10", controls), "quest_gap"), early), early$session_id)
    r <- r[r$term == "lead10", ]
    list(est = 10 * r$estimate, lo = 10 * r$conf.low, hi = 10 * r$conf.high)
  }
  minions <- list(n = nrow(early), rho = rho(seq_len(nrow(early))),
    ci = unname(quantile(replicate(draws, rho(unlist(sample(pool, replace = TRUE)))), c(.025, .975))),
    line = unname(coef(lm(quest_gap ~ lead10, early))), ten = slope(), ten_same = slope(c("phase", same)),
    phase_same = change("quest_gap", same, early), phase_minions = change("quest_gap", c(same, "lead10"), early),
    pts = lapply(seq_len(nrow(early)), function(i) c(early$lead10[i], round(early$quest_gap[i], 2), as.integer(early$period[i]))))
  # Quests finished before 14 minutes, in games that last at least 14 minutes.
  t14 <- function(p) with(subset(d, period == p & duree_min >= 14), list(n = length(in_time), me = sum(in_time), opp = sum(opp_in_time)))
  list(at = at, first = curve("1"), last = curve("4"),
       periods = unname(periods),
       farm_all = farm(s), farm_champ = lapply(champions, function(ch) c(name = ch, farm(subset(s, champion == ch)))),
       farm_period = unname(lapply(levels(d$period), function(p) farm(subset(s, match_id %in% d$match_id[d$period == p])))),
       change = list(quest = change("quest_gap"), quest_same = change("quest_gap", same),
                     quest_shared = change("quest_gap", same, shared),
                     farm = change("cs_gap"), farm_same = change("cs_gap", same)),
       minions = minions,
       t14 = list(first = t14("1"), last = t14("4")))
}
