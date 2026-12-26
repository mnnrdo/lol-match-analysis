# Support item quest and lane minions, from data/support_quest.csv (optional).
# A quest still open when the game ends is censored, so shares use the Kaplan-Meier estimator.

# Share of quests finished at each time in `at` (minutes).
km_share <- function(time, done, at) {
  o <- order(time, -done)
  time <- time[o]; done <- done[o]
  n <- length(time)
  s <- cumprod(1 - done / (n - seq_len(n) + 1))
  1 - c(1, s)[findInterval(at, time) + 1L]
}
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
  at <- seq(6, 24, .25)
  curve <- function(keep) c(summary_of(keep), list(
    n = sum(keep), done = c(sum(me$done[keep]), sum(opp$done[keep])),
    share_me = round(100 * km_share(me$time[keep], me$done[keep], at), 1),
    share_opp = round(100 * km_share(opp$time[keep], opp$done[keep], at), 1)))
  s <- subset(add(supp), opponent)
  s$cs <- s$lane / s$duree_min; s$cs_opp <- s$opp_lane / s$duree_min; s$cs_gap <- s$cs - s$cs_opp
  farm <- function(x) list(me = cr_mean(x, "cs"), opp = cr_mean(x, "cs_opp"), gap = cr_mean(x, "cs_gap"))
  # Change from phase 1 to phase 4 in what separates me from the opponent, before and after holding the champion constant.
  # An unfinished quest counts until the end of the game, the same minute for both players.
  d$quest_gap <- me$time - opp$time
  d$cs_gap <- (d$lane - d$opp_lane) / d$duree_min
  d$pick <- ifelse(d$champion %in% champions, d$champion, "other")
  change <- function(y, controls = character()) {
    r <- cluster_tidy(lm(reformulate(c("phase", controls), y), d), d$session_id)
    r <- r[r$term == "phasePhase 4", ]
    list(est = r$estimate, lo = r$conf.low, hi = r$conf.high)
  }
  same <- c("pick", "account")
  # Quests finished before 14 minutes, in games that last at least 14 minutes.
  t14 <- function(p) with(subset(d, period == p & duree_min >= 14), list(n = length(in_time), me = sum(in_time), opp = sum(opp_in_time)))
  list(at = at, first = curve(d$period == "1"), last = curve(d$period == "4"),
       periods = unname(lapply(levels(d$period), function(p) summary_of(d$period == p))),
       farm_all = farm(s), farm_champ = lapply(champions, function(ch) c(name = ch, farm(subset(s, champion == ch)))),
       farm_period = unname(lapply(levels(d$period), function(p) farm(subset(s, match_id %in% d$match_id[d$period == p])))),
       change = list(quest = change("quest_gap"), quest_same = change("quest_gap", same),
                     farm = change("cs_gap"), farm_same = change("cs_gap", same)),
       t14 = list(first = t14("1"), last = t14("4")))
}
