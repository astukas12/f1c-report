# Week preview sim — projected finish order and odds off ETR's full-week projections.
#
# ETR's page is paywalled, so the CSV has to be downloaded by hand from
# establishtherun.com/fantasy-point-projections/ ("Download CSV"). We take the
# newest "NFL Weekly Projections*.csv" sitting in ~/Downloads.
#
# Games already played are locked to their actual MFL scores; everything else is
# simulated lognormal with median = ETR projection and 90th pct = ETR ceiling.
# Players are independent, so stacked lineups are slightly understated.

suppressPackageStartupMessages({library(dplyr); library(stringr); library(tidyr)})
if (!exists("mfl_getendpoint")) source("R/mfl_api.R")   # not ffscrapr: checkmate.dll is blocked (25 Nov 2026)

SIM_N    <- 50000
SIM_SLOTS <- list(c("QB", 1), c("RB", 2), c("WR", 3), c("TE", 1))
SIM_FLEX <- 2
SKILL    <- c("QB", "RB", "WR", "TE")
Z90      <- 1.2816
SIG_DEF  <- 0.6
F1_WEEK  <- c(15, 10, 7, 4, 2, 1, rep(0, 6))

# MFL nicknames vs ETR's listing: exact name first, then last name + pos + NFL team.
# Without the fallback, Kenny/Kenneth Gainwell and Chig/Chigoziem Okonkwo look unrostered.
sim_key <- function(x) {
  x <- gsub(" Jr[.]?$| Sr[.]?$| II$| III$| IV$| V$", "", x, ignore.case = TRUE)
  trimws(tolower(gsub("[^A-Za-z ]", "", x)))
}

# The last-name fallback must not match teammates: Brian Robinson got Bijan's projection, Raheim Sanders got Shedeur's sims.
same_first <- function(a, b) {
  nick <- function(x) sub("^hollywood ", "marquise ", x)
  substr(nick(a), 1, 3) == substr(nick(b), 1, 3)   # Kenny/Kenneth, Chig/Chigoziem pass; Brian/Bijan don't
}

newest_etr <- function() {
  f <- list.files(file.path(Sys.getenv("USERPROFILE"), "Downloads"),
                  "^NFL Weekly Projections.*\\.csv$", full.names = TRUE)
  if (!length(f)) stop("No 'NFL Weekly Projections*.csv' in Downloads — download it from ETR first.")
  f[which.max(file.mtime(f))]
}

read_etr <- function(path = NULL) {
  path <- path %||% newest_etr()
  p <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE) %>%
    filter(Pos %in% SKILL) %>%
    transmute(Player, pos = Pos, nfl = norm_team(Team), Opp, slate = Slate,
              med = as.numeric(`Full PPR Proj`),
              dk  = as.numeric(`DK Proj`),
              dkc = as.numeric(`DK Ceiling`)) %>%
    # ETR publishes only a DK ceiling; rescale it to the league's PPR line
    mutate(ceil = ifelse(dk > 0, round(dkc * med / dk, 1), 0),
           k = sim_key(Player), lk = sim_key(word(Player, -1)))
  attr(p, "file") <- path
  attr(p, "updated") <- file.mtime(path)
  p
}

# Best-ball optimal lineup: returns the slot each player fills, NA for bench.
sim_fill <- function(v, pos) {
  o <- order(-v); used <- rep(FALSE, length(v)); slot <- rep(NA_character_, length(v))
  for (s in SIM_SLOTS) {
    i <- o[pos[o] == s[1] & !used[o]][seq_len(as.integer(s[2]))]
    i <- i[!is.na(i)]; used[i] <- TRUE; slot[i] <- s[1]
  }
  i <- o[pos[o] %in% c("RB", "WR", "TE") & !used[o]][seq_len(SIM_FLEX)]
  i <- i[!is.na(i)]; used[i] <- TRUE; slot[i] <- "FLEX"
  slot
}

# GTS sims (make_gts.R): every simulated F1C points line for each player in the games GTS covers.
load_gts <- function(week) {
  f <- sprintf("data/gts/week-%02d-gts.rds", week)
  if (!file.exists(f)) return(NULL)
  g <- readRDS(f)
  g$team <- norm_team(g$team)
  g
}

# Rosters joined to projections, with actual scores locked in for finished games.
# Source per player: actual (game final) > GTS draws (games GTS covers) > ETR lognormal.
sim_board <- function(lg, week, proj = NULL, gts = NULL, final = character()) {
  proj <- proj %||% read_etr()
  ros <- ff_rosters(lg$conn) %>% filter(pos %in% SKILL) %>%
    mutate(ln = str_trim(str_extract(player_name, "^[^,]+")),
           fn = str_trim(str_extract(player_name, "(?<=,).*")),
           Player = if_else(is.na(fn), player_name, paste(fn, ln)),
           player_id = as.character(player_id),
           k = sim_key(Player), lk = sim_key(word(ln, -1)), nfl = norm_team(team))

  # Actuals from liveScoring (playerScores stays empty until the week closes). A team's game is final
  # once its players show 0 seconds left and some nonzero score (bye teams show 0 seconds and no scores).
  fr <- mfl_getendpoint(lg$conn, "liveScoring", W = week, DETAILS = 1)$content$liveScoring$franchise
  act <- bind_rows(lapply(fr, function(f) bind_rows(lapply(f$players$player, function(z)
    tibble(player_id = as.character(z$id), actual = as.numeric(z$score), sec = as.numeric(z$gameSecondsRemaining))))))
  act <- if (nrow(act)) distinct(act, player_id, .keep_all = TRUE) else tibble(player_id = character(), actual = numeric(), sec = numeric())
  played <- act %>% left_join(lg$players %>% select(player_id, nfl), by = "player_id") %>% filter(!is.na(nfl)) %>%
    group_by(nfl) %>% filter(all(sec == 0), any(actual != 0)) %>% pull(nfl) %>% unique()
  played <- union(played, final)   # --final: games known to be over before MFL's clock says so
  act <- act %>% select(player_id, actual)

  ex <- ros %>% inner_join(proj %>% select(k, pos, med, ceil, slate, Opp), by = c("k", "pos"))
  fb <- ros %>% filter(!player_id %in% ex$player_id) %>%
    inner_join(proj %>% transmute(lk, pos, nfl, med, ceil, slate, Opp, pk = k), by = c("lk", "pos", "nfl")) %>%
    filter(same_first(k, pk)) %>% select(-pk) %>%
    group_by(player_id) %>% filter(n() == 1) %>% ungroup()
  miss <- ros %>% filter(!player_id %in% c(ex$player_id, fb$player_id)) %>%
    mutate(med = 0, ceil = 0, slate = "OUT", Opp = "")

  b <- bind_rows(ex, fb, miss) %>% mutate(gkey = NA_character_, gmean = NA_real_)
  if (!is.null(gts)) {
    gp <- gts %>% group_by(player, team, game) %>% summarise(gmean = round(mean(pts), 1), .groups = "drop") %>%
      mutate(k = sim_key(player), lk = sim_key(word(player, -1)), gkey = paste(player, team, sep = "|"))
    gteams <- unique(gp$team)
    m1 <- b %>% select(player_id, k, nfl) %>% inner_join(gp %>% select(k, nfl = team, gkey, gmean), by = c("k", "nfl")) %>%
      group_by(player_id) %>% filter(n() == 1) %>% ungroup()
    m2 <- b %>% filter(!player_id %in% m1$player_id) %>% select(player_id, lk, nfl, k) %>%
      inner_join(gp %>% transmute(lk, nfl = team, gkey, gmean, pk = k), by = c("lk", "nfl")) %>%
      filter(same_first(k, pk)) %>%
      group_by(player_id) %>% filter(n() == 1) %>% ungroup()
    m <- bind_rows(m1, m2) %>% select(player_id, gkey, gmean)
    b <- b %>% select(-gkey, -gmean) %>% left_join(m, by = "player_id") %>%
      mutate(gts_team = nfl %in% gteams)
  } else b$gts_team <- FALSE

  b %>%
    left_join(act, by = "player_id") %>%
    mutate(done   = nfl %in% played,
           src    = ifelse(done, "actual", ifelse(gts_team, "gts", "etr")),
           actual = ifelse(done, coalesce(actual, 0), NA_real_),
           value  = ifelse(done, actual, ifelse(src == "gts", coalesce(gmean, 0), med)),
           sigma  = ifelse(med > 0 & ceil > med, log(ceil / med) / Z90, SIG_DEF)) %>%
    group_by(franchise_id) %>% mutate(slot = sim_fill(value, pos)) %>% ungroup() %>%
    left_join(lg$teams, by = "franchise_id")
}

# keep > 0: also return the first `keep` draws per board row (attr "draws": matrix rows = board rows, before
# finished games are locked to actuals) and the GTS SimIDs they came from (attr "pick"), so the live page ships a
# subsample of THIS run instead of re-simming (19 Nov 2026: Sim Center and live page are one sim).
# ETR-only players (games without a GTS sheet): the standard normals behind their lognormal draws, correlated within
# each NFL game by role -- QB, RB1-2, WR1-3, TE1 for both teams -- from the copula fitted on GTS sims
# (R/copula_fit.R -> data/cache/etr_copula.rds). Other players, or no copula file, stay independent. (23 Nov 2026)
etr_normals <- function(b, n) {
  Z <- matrix(rnorm(n * nrow(b)), n)
  if (Sys.getenv("F1C_COPULA") != "1" || !nrow(b)) return(Z)   # off unless asked: ETR is a placeholder until the GTS sheets land (Andrew, 23 Nov)
  R <- tryCatch(readRDS("data/cache/etr_copula.rds")$R, error = function(e) NULL)
  if (is.null(R)) return(Z)
  U <- chol(R); roles <- c("QB", "RB1", "RB2", "WR1", "WR2", "WR3", "TE1"); need <- c(QB = 1, RB = 2, WR = 3, TE = 1)
  opp <- if ("Opp" %in% names(b)) norm_team(sub("^@", "", ifelse(is.na(b$Opp), "", b$Opp))) else rep("", nrow(b))
  slot <- rep(NA_integer_, nrow(b))
  for (tm in unique(b$nfl)) for (p in names(need)) {
    ix <- which(b$nfl == tm & b$pos == p); ix <- head(ix[order(-b$med[ix])], need[[p]])
    for (j in seq_along(ix)) slot[ix[j]] <- match(if (p == "QB") "QB" else if (p == "TE") "TE1" else paste0(p, j), roles)
  }
  # one 14-wide block of correlated normals per game (team listed first alphabetically takes columns 1-7)
  key <- ifelse(opp == "" | is.na(opp), b$nfl, ifelse(b$nfl < opp, paste(b$nfl, opp), paste(opp, b$nfl)))
  for (k in unique(key[!is.na(slot)])) {
    W <- matrix(rnorm(n * 14), n) %*% U
    first <- strsplit(k, " ")[[1]][1]
    for (i in which(key == k & !is.na(slot))) Z[, i] <- W[, slot[i] + if (b$nfl[i] == first) 0 else 7]
  }
  Z
}

sim_week <- function(lg, week, board = NULL, nsim = SIM_N, seed = 42, gts = NULL, keep = 0) {
  board <- board %||% sim_board(lg, week, gts = gts)
  set.seed(seed)
  ids <- sort(unique(board$franchise_id))
  board$.i <- seq_len(nrow(board))
  DR <- if (keep > 0) matrix(0, nrow(board), keep) else NULL
  pick <- NULL
  gdraw <- NULL
  # GTS: one SimID per simulated week, shared by every GTS player, so players in the same game
  # (on any F1C team) come from the same simulated game. Fewer GTS sims than nsim: resampled.
  if (!is.null(gts) && any((board$src == "gts" | board$gts_team %in% TRUE) & !is.na(board$gkey))) {
    sims  <- sort(unique(gts$SimID))
    pick  <- sims[sample.int(length(sims), nsim, replace = length(sims) < nsim)]
    # finished players too: their pre-game draws ship to the live page (history rebuilt from play-by-play needs them)
    need  <- unique(board$gkey[(board$src == "gts" | (board$done & board$gts_team %in% TRUE)) & !is.na(board$gkey)])
    gw    <- gts %>% mutate(gkey = paste(player, team, sep = "|")) %>% filter(gkey %in% need)
    gdraw <- lapply(split(gw, gw$gkey), function(d) { v <- numeric(max(sims)); v[d$SimID] <- d$pts; v[pick] })
  }
  # ETR players' normals for the whole slate at once, so players in the same game are correlated (any F1C team)
  erow <- which((board$src == "etr" | (board$done & !(board$gts_team %in% TRUE & !is.na(board$gkey)))) & board$med > 0)
  zcol <- integer(nrow(board)); zcol[erow] <- seq_along(erow)
  ZE <- if (length(erow)) etr_normals(board[erow, ], nsim) else NULL
  scores <- sapply(ids, function(fid) {
    d <- board %>% filter(franchise_id == fid)
    m <- matrix(0, nsim, nrow(d))
    live <- which((d$src == "etr" | (d$done & !(d$gts_team %in% TRUE & !is.na(d$gkey)))) & d$med > 0)
    if (length(live))
      m[, live] <- matrix(d$med[live], nsim, length(live), byrow = TRUE) *
        exp(sweep(ZE[, zcol[d$.i[live]], drop = FALSE], 2, d$sigma[live], "*") -
            matrix(d$sigma[live]^2 / 2, nsim, length(live), byrow = TRUE))
    if (!is.null(gdraw)) for (j in which((d$src == "gts" | (d$done & d$gts_team %in% TRUE)) & !is.na(d$gkey))) if (!is.null(gdraw[[d$gkey[j]]])) m[, j] <- gdraw[[d$gkey[j]]]
    if (keep > 0) DR[d$.i, ] <<- t(m[seq_len(keep), , drop = FALSE])
    fixed <- which(d$done)
    if (length(fixed)) m[, fixed] <- matrix(d$actual[fixed], nsim, length(fixed), byrow = TRUE)
    apply(m, 1, function(v) sum(v[!is.na(sim_fill(v, d$pos))]))
  })
  rk <- t(apply(-scores, 1, rank, ties.method = "first"))

  det <- board %>% filter(!is.na(slot)) %>% group_by(franchise_id) %>%
    summarise(proj = sum(value), banked = sum(value[done]), .groups = "drop")

  out <- tibble(franchise_id = ids,
         mean  = round(colMeans(scores), 1),
         win   = round(100 * colMeans(rk == 1), 1),
         top3  = round(100 * colMeans(rk <= 3), 1),
         top6  = round(100 * colMeans(rk <= 6), 1),
         expF1 = round(colMeans(matrix(F1_WEEK[rk], nsim)), 2)) %>%
    left_join(det, by = "franchise_id") %>%
    left_join(lg$teams, by = "franchise_id") %>%
    arrange(desc(expF1)) %>%
    mutate(Pos = row_number()) %>%
    select(Pos, franchise_id, Name, Franchise, proj, banked, mean, win, top3, top6, expF1)
  if (keep > 0) { attr(out, "draws") <- DR; attr(out, "pick") <- if (!is.null(pick)) pick[seq_len(keep)] }
  out
}
