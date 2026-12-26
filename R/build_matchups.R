# Compact session counts for the two views of "Mes adversaires".
if (!exists("read_games", mode = "function")) source("R/study_data.R", encoding = "UTF-8")

build_matchups <- function() {
  if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
    old <- Sys.getlocale("LC_CTYPE")
    on.exit(Sys.setlocale("LC_CTYPE", old))
    invisible(Sys.setlocale("LC_CTYPE", ""))
  }
  games <- subset(read_games("data/matches_clean.csv"), is_pvp_sr)
  team <- read.csv("data/opponents.csv", fileEncoding = "UTF-8")
  team <- team[team$match_id %in% games$match_id, ]
  lane <- read.csv("data/lobby_support.csv", fileEncoding = "UTF-8")
  lane <- lane[lane$match_id %in% games$match_id[games$role == "UTILITY"], ]
  lane <- subset(lane, !is.na(opp_champion) & nzchar(opp_champion))
  lane$champion <- lane$opp_champion
  stopifnot(!anyDuplicated(games$match_id), !anyNA(games$session_id),
            all(tabulate(match(team$match_id, games$match_id), nrow(games)) == 5L),
            !anyDuplicated(team[c("match_id", "champion")]), !anyDuplicated(lane$match_id),
            all(paste(lane$match_id, lane$champion) %in%
                with(subset(team, role == "UTILITY"), paste(match_id, champion))))

  # One editorial group per champion, independent of the position played.
  classes <- list(
    Mage = "Ahri Anivia Annie AurelionSol Aurora Azir Brand Cassiopeia FiddleSticks Heimerdinger Hwei Karthus Kennen Leblanc Lissandra Lux Malzahar Mel Morgana Neeko Orianna Ryze Seraphine Swain Syndra Taliyah Teemo TwistedFate Veigar Velkoz Vex Viktor Vladimir Xerath Ziggs Zoe Zyra",
    Tireur = "Akshan Aphelios Ashe Caitlyn Corki Draven Ezreal Graves Jhin Jinx Kaisa Kalista Kindred KogMaw Lucian MissFortune Nilah Quinn Samira Senna Sivir Smolder Tristana Twitch Varus Vayne Xayah Yunara Zeri",
    Enchanteur = "Ivern Janna Karma Lulu Milio Nami Renata Sona Soraka Yuumi Zilean",
    Tank = "Alistar Amumu Blitzcrank Braum Chogath Galio Gragas KSante Leona Malphite Maokai Nautilus Nunu Ornn Poppy Rammus Rell Sejuani Shen Sion Skarner TahmKench Taric Thresh Zac",
    Assassin = "Akali Diana Ekko Elise Evelynn Fizz Kassadin Katarina Khazix Naafiri Nidalee Nocturne Pyke Qiyana Rengar Shaco Talon Zed",
    Combattant = "Aatrox Ambessa Belveth Briar Camille Darius DrMundo Fiora Gangplank Garen Gnar Gwen Hecarim Illaoi Irelia JarvanIV Jax Jayce Kayle Kayn Kled LeeSin Lillia MasterYi MonkeyKing Mordekaiser Nasus Olaf Pantheon RekSai Renekton Riven Rumble Sett Shyvana Singed Sylas Trundle Tryndamere Udyr Urgot Vi Viego Volibear Warwick XinZhao Yasuo Yone Yorick Zaahen",
    Autre = "Bard Locke Rakan"
  )
  key <- stack(strsplit(unlist(classes), " "))
  group <- setNames(match(key$ind, names(classes)), key$values)
  stopifnot(!anyDuplicated(names(group)), all(team$champion %in% names(group)))
  champions <- sort(unique(c(team$champion, games$champion)), method = "radix")

  # Each row starts with my champion, queue and session, followed by (target, games, wins)
  # triples. Target 0 counts each game once, positive codes are champions, negative codes
  # are classes. Count each class once per game before aggregating by session.
  counts <- function(enemies) {
    id <- match(enemies$match_id, games$match_id)
    targets <- data.frame(id = rep(id, 3L), target = c(rep(0L, length(id)),
      match(enemies$champion, champions), -group[enemies$champion]))
    targets <- unique(targets)
    g <- games[targets$id, ]
    x <- data.frame(me = match(g$champion, champions), queue = g$queue_id,
                    session = g$session_id, target = targets$target, n = 1L, v = as.integer(g$win))
    totals <- aggregate(cbind(n, v) ~ me + queue + session + target, x, sum)
    blocks <- split(totals, interaction(totals$me, totals$queue, totals$session, drop = TRUE))
    unname(lapply(blocks, function(b)
      c(b$me[1], b$queue[1], b$session[1], as.vector(t(b[c("target", "n", "v")])))))
  }
  # Exact tests on every opponent met often enough, in both views, with Holm over the whole family.
  tests <- function(enemies, least) {
    g <- games[match(enemies$match_id, games$match_id), ]
    each <- split(g, enemies$champion)
    each <- each[vapply(each, function(x) nrow(x) >= least && length(unique(x$session_id)) >= 10L, NA)]
    all <- unique(g[c("match_id", "win")])
    do.call(rbind, lapply(names(each), function(o) {
      v <- sum(each[[o]]$win); n <- nrow(each[[o]]); V <- sum(all$win); N <- nrow(all)
      data.frame(name = o, v = v, games = n, p = fisher.test(matrix(c(v, n - v, V - v, N - n - V + v), 2))$p.value)
    }))
  }
  a <- tests(team, 20L); b <- tests(lane, 10L)
  b$holm_view <- p.adjust(b$p, "holm"); a$holm_view <- p.adjust(a$p, "holm")
  test <- rbind(a, b); test$holm <- p.adjust(test$p, "holm"); test$n <- nrow(test)
  test <- as.list(test[which.min(test$p), ]); test$id <- match(test$name, champions)
  # Smoothing weights chosen by leave-one-session-out validation on each full view.
  list(champions = champions, classes = names(classes), seuils = c(20L, 10L),
       sessions = 10L, k = c(160L, 80L), test = test,
       phases = as.integer(sub("Phase ", "", games$phase[match(seq_len(max(games$session_id)), games$session_id)])),
       vues = list(counts(team), counts(lane)))
}

# Kills, assists and deaths against each opponent, from data/duels.csv (optional).
build_duels <- function(champions, path = "data/duels.csv") {
  if (!file.exists(path)) return(NULL)
  games <- subset(read_games("data/matches_clean.csv"), is_pvp_sr)
  duels <- read.csv(path, fileEncoding = "UTF-8")
  # "Autre" holds deaths to turrets or monsters, without an opposing champion.
  duels <- duels[duels$match_id %in% games$match_id & duels$opponent != "Autre", ]
  stopifnot(all(c(duels$champion, duels$opponent) %in% champions), !anyDuplicated(duels[c("match_id", "opponent")]))
  # duels.csv only lists opponents I fought. Count every game where I faced them.
  faced <- read.csv("data/opponents.csv", fileEncoding = "UTF-8")
  faced <- data.frame(match_id = faced$match_id, opponent = faced$champion,
                      champion = games$champion[match(faced$match_id, games$match_id)],
                      phase = games$phase[match(faced$match_id, games$match_id)], n = 1L)
  x <- merge(faced[!is.na(faced$champion), ], duels[c("match_id", "opponent", "kills", "assists", "deaths")], all.x = TRUE)
  x[is.na(x)] <- 0L
  stopifnot(sum(x$kills) == sum(duels$kills), sum(x$deaths) == sum(duels$deaths))
  x <- aggregate(cbind(n, kills, assists, deaths) ~ champion + phase + opponent, x, sum)
  played <- table(factor(games$champion, champions))
  list(games = as.integer(played), collected = length(unique(duels$match_id)),
       rows = unname(Map(function(...) c(...), match(x$champion, champions), as.integer(sub("Phase ", "", x$phase)), match(x$opponent, champions),
                         x$n, x$kills, x$assists, x$deaths)))
}
