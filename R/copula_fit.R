# Fit the role-by-role correlation of F1C points within an NFL game from the GTS sims (data/gts/week-*-gts.rds),
# as a Gaussian copula (correlation of normal scores), for ETR-only players (games without a GTS sheet).
#   Rscript R/copula_fit.R        -> data/cache/etr_copula.rds  (14 x 14: a team's 7 roles, then its opponent's 7)
# Roles within a team: QB, RB1, RB2, WR1, WR2, WR3, TE1, ranked by mean points in that game's sims. Positions come
# from that week's ETR projections (the GTS output keeps no position).
suppressMessages({ library(dplyr); library(data.table) })
setwd(dirname(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))))))
ROLES <- c("QB", "RB1", "RB2", "WR1", "WR2", "WR3", "TE1"); NEED <- c(QB = 1, RB = 2, WR = 3, TE = 1)
nk <- function(x) tolower(gsub("[^A-Za-z]", "", gsub(" (Jr|Sr|II|III|IV|V)\\.?$", "", x)))
nt <- function(t) { t <- toupper(t); m <- c(SFO = "SF", LAR = "LA", NEP = "NE", GBP = "GB", TBB = "TB", LVR = "LV", KCC = "KC", NOS = "NO", JAC = "JAX", WSH = "WAS"); ifelse(t %in% names(m), m[t], t) }
sm <- matrix(0, 14, 14); cnt <- matrix(0, 14, 14); games <- 0
for (f in list.files("data/gts", "^week-\\d+-gts\\.rds$", full.names = TRUE)) {
  wk <- as.integer(sub(".*week-(\\d+)-gts\\.rds", "\\1", f))
  ef <- list.files("data/etr", sprintf("^ETR_Week%d_.*\\.csv$", wk), full.names = TRUE)
  if (!length(ef)) next
  E <- read.csv(ef[which.max(file.mtime(ef))], check.names = FALSE) %>% transmute(k = nk(Player), team = nt(Team), pos = Pos) %>% distinct(k, team, .keep_all = TRUE)
  G <- as.data.table(readRDS(f)); G[, team := nt(team)]; G[, k := nk(player)]
  G <- merge(G, as.data.table(E), by = c("k", "team"))
  for (gm in unique(G$game)) {
    d <- G[game == gm]; S <- max(d$SimID); tms <- unique(d$team)
    if (length(tms) != 2 || S < 2000) next
    block <- function(tm) {   # S x 7 matrix of normal scores for the team's roles (NA if the role is missing)
      dt <- d[team == tm]; mu <- dt[, .(m = mean(pts)), by = .(player, pos)][order(-m)]
      out <- matrix(NA_real_, S, 7)
      for (p in names(NEED)) {
        pl <- head(mu[pos == p, player], NEED[[p]])
        for (j in seq_along(pl)) {
          v <- numeric(S); x <- dt[player == pl[j]]; v[x$SimID] <- x$pts
          col <- match(if (p == "QB") "QB" else if (p == "TE") "TE1" else paste0(p, j), ROLES)
          out[, col] <- qnorm((rank(v, ties.method = "random") - .5) / S)
        }
      }
      out
    }
    A <- block(tms[1]); B <- block(tms[2])
    for (M in list(cbind(A, B), cbind(B, A))) {   # both orientations, so the matrix is symmetric in team order
      C <- suppressWarnings(cor(M)); ok <- !is.na(C)
      sm[ok] <- sm[ok] + C[ok]; cnt[ok] <- cnt[ok] + 1
    }
    games <- games + 1
  }
}
R <- sm / pmax(cnt, 1); diag(R) <- 1
dimnames(R) <- list(c(ROLES, paste0("opp_", ROLES)), c(ROLES, paste0("opp_", ROLES)))
# nearest positive-definite (eigenvalue floor), then back to a correlation matrix
e <- eigen(R, symmetric = TRUE); R2 <- e$vectors %*% diag(pmax(e$values, 1e-3)) %*% t(e$vectors); R2 <- cov2cor(R2); dimnames(R2) <- dimnames(R)
dir.create("data/cache", showWarnings = FALSE)
saveRDS(list(R = R2, games = games, built = Sys.time()), "data/cache/etr_copula.rds")
cat(sprintf("Copula from %d GTS games\n", games)); print(round(R2[1:7, ], 2))
