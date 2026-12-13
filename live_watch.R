# F1C watcher (Andrew, 7 Dec 2026: "make sure this checks for occasional roster updates, and grabs the MNF sims and SNF
# sims automatically once it gets to within 30 minutes of kick off"). Task "F1C live page watch": every 5 minutes.
# Light: it only decides whether there is work, then hands it to live_refresh.R (which holds the lock, the 45-minute cap
# and does one sim for both pages). No Claude involved, no projections fetched (newest ETR file, GTS where simmed).
#
#  1. GTS sheets by kickoff: from 35 minutes before any kickoff this week until 5 minutes after it (this week's ESPN
#     schedule, so Thursday, Saturday, international and holiday games are covered without a fixed timetable), a new or
#     re-saved sheet in GTS/NFL/slates starts  live_refresh.R --gts  (sims only games that have not kicked off).
#  2. Rosters: about every 2 hours from 9 AM to 11 PM, MFL rosters are compared with the last check. A change starts
#     live_refresh.R --roster --force, except while games are being played when every changed player's NFL game is
#     already over this week (nothing left to change on the page; the next noon refresh picks it up anyway).
#
#  Rscript live_watch.R [--dry-run] [--now "2026-12-13 12:40"]   (--now: pretend it is that local time, with --dry-run)
# One line in logs/live_watch.log only when it acts or something is wrong.

suppressMessages(library(jsonlite))
args <- commandArgs(trailingOnly = TRUE)
setwd(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))))
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
RSCRIPT <- file.path(R.home("bin"), "Rscript.exe")
SLATES  <- "C:/Users/astuk/OneDrive/Documents/GTS/NFL/slates"
GSTATE  <- "logs/live_refresh_gts_state.json"   # sheet -> modified time last simmed (live_refresh.R writes it)
WSTATE  <- "logs/live_watch_state.json"         # schedule cache, roster snapshot, last roster check
LOCK    <- "logs/live_refresh_preview.lock"
DRY     <- "--dry-run" %in% args
ni      <- match("--now", args)
NOW     <- if (!is.na(ni)) as.POSIXct(args[ni + 1]) else Sys.time()
dir.create("logs", showWarnings = FALSE)
logl <- function(...) { line <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M"), "  ", paste0(...)); cat(line, "\n", file = "logs/live_watch.log", append = TRUE); cat(line, "\n") }
st <- if (file.exists(WSTATE)) tryCatch(read_json(WSTATE), error = function(e) list()) else list()
save_state <- function() if (!DRY) write_json(st, WSTATE, auto_unbox = TRUE, digits = NA)
busy <- function() {   # a live_refresh run (sim) is going: leave it alone, look again in 5 minutes
  if (!file.exists(LOCK) || difftime(Sys.time(), file.mtime(LOCK), units = "mins") >= 90) return(FALSE)
  pid <- readLines(LOCK, warn = FALSE)[1]
  o <- suppressWarnings(tryCatch(system2("tasklist", c("/FI", shQuote(sprintf("PID eq %s", pid)), "/NH"), stdout = TRUE, stderr = FALSE), error = function(e) character()))
  any(grepl(sprintf("\\b%s\\b", pid), o))
}
run <- function(mode, ...) {
  if (DRY) { logl("DRY RUN would start live_refresh.R ", paste(c(mode, ...), collapse = " ")); return(invisible()) }
  out <- sprintf("logs/live_refresh_stdout_watch_%s.log", sub("^--", "", mode))
  # wait for it (13 Dec 2026): a run started with wait = FALSE was killed when the scheduled task ended, so nothing ran.
  # The task allows 90 minutes and skips its own 5-minute starts while this one is going.
  system2(RSCRIPT, c("live_refresh.R", mode, ...), stdout = out, stderr = out, wait = TRUE)
}

# ---- this week's schedule (ESPN), cached for 6 hours ----
age <- as.numeric(NOW) - as.numeric(st$sched_at %||% 0)
if (is.null(st$games) || age > 6 * 3600 || age < 0) {
  wk <- tryCatch(as.integer(fromJSON("https://api.sleeper.app/v1/state/nfl")$week), error = function(e) NA_integer_)
  sb <- if (is.na(wk)) NULL else tryCatch(fromJSON(sprintf("https://site.api.espn.com/apis/site/v2/sports/football/nfl/scoreboard?seasontype=2&week=%d&dates=2026", wk),
                                                   simplifyVector = FALSE)$events, error = function(e) NULL)
  if (length(sb)) {
    fx <- function(t) { m <- c(WSH = "WAS", LA = "LAR", JAC = "JAX"); ifelse(t %in% names(m), m[t], t) }
    st$week <- wk; st$sched_at <- as.numeric(Sys.time())
    st$games <- lapply(sb, function(e) list(kick = as.numeric(as.POSIXct(e$date, format = "%Y-%m-%dT%H:%MZ", tz = "UTC")),
                                            teams = as.list(fx(trimws(strsplit(e$shortName, "@|\\bVS\\b", perl = TRUE)[[1]])))))
    save_state()
  } else if (is.null(st$games)) { logl("schedule unavailable (Sleeper / ESPN) and none cached: nothing checked"); quit(save = "no", status = 0) }
}
WEEK  <- as.integer(st$week)
kicks <- sort(unique(vapply(st$games, function(g) as.numeric(g$kick), 0)))
now   <- as.numeric(NOW)

# ---- 1. GTS sheets, 35 minutes before a kickoff to 5 minutes after ----
near <- kicks[now >= kicks - 35 * 60 & now <= kicks + 5 * 60]
if (length(near)) {
  thu  <- as.Date("2026-09-10") + 7 * (WEEK - 1); days <- format(thu + (-2):4, "%Y-%m-%d")
  f <- list.files(SLATES, "\\.xlsx$", full.names = TRUE)
  f <- f[substr(basename(f), 1, 10) %in% days & !grepl("\\.bak|~\\$|copy", basename(f), ignore.case = TRUE)]
  gs <- if (file.exists(GSTATE)) tryCatch(read_json(GSTATE), error = function(e) list()) else list()
  new <- f[as.numeric(file.mtime(f)) > vapply(basename(f), function(b) as.numeric(gs[[b]] %||% -1), 0) + 1]
  if (length(new)) {
    if (busy()) { logl("new GTS sheet (", paste(basename(new), collapse = ", "), ") but a refresh is still running: next check in 5 minutes"); quit(save = "no", status = 0) }
    logl(sprintf("week %d: kickoff %s, new GTS sheet %s -> live_refresh.R --gts", WEEK, format(as.POSIXct(near[1], origin = "1970-01-01"), "%a %I:%M %p"),
                 paste(basename(new), collapse = ", ")))
    run("--gts"); quit(save = "no", status = 0)
  }
}

# ---- 2. rosters, about every 2 hours, 9 AM to 11 PM ----
hr <- as.integer(format(NOW, "%H"))
if (hr >= 9 && hr <= 23 && now - as.numeric(st$roster_at %||% 0) >= 110 * 60) {
  ros <- tryCatch({
    r <- fromJSON("https://api.myfantasyleague.com/2026/export?TYPE=rosters&L=43580&JSON=1", simplifyVector = FALSE)$rosters$franchise
    sort(unlist(lapply(r, function(fr) paste(fr$id, vapply(fr$player, function(p) p$id, ""), sep = ":"))))
  }, error = function(e) NULL)
  if (is.null(ros) || length(ros) < 50) { logl("MFL rosters unavailable: roster check skipped this time"); quit(save = "no", status = 0) }
  st$roster_at <- now
  old <- unlist(st[["roster"]])
  if (is.null(old)) { st[["roster"]] <- as.list(ros); save_state(); quit(save = "no", status = 0) }   # first run: just remember them
  chg <- union(setdiff(ros, old), setdiff(old, ros))
  if (!length(chg)) { save_state(); quit(save = "no", status = 0) }
  ids <- unique(sub("^.*:", "", chg))
  # the changed players' NFL teams (MFL player list, only when something changed)
  tm <- tryCatch({
    p <- fromJSON(sprintf("https://api.myfantasyleague.com/2026/export?TYPE=players&PLAYERS=%s&JSON=1", paste(ids, collapse = ",")), simplifyVector = FALSE)$players$player
    if (!is.null(p$id)) p <- list(p)
    fx <- function(t) { m <- c(WAS = "WAS", KCC = "KC", GBP = "GB", NEP = "NE", NOS = "NO", SFO = "SF", TBB = "TB", LVR = "LV", JAC = "JAX", HST = "HOU", BLT = "BAL", CLV = "CLE", ARZ = "ARI", RAM = "LAR", LAR = "LAR")
                        ifelse(t %in% names(m), m[t], t) }
    fx(vapply(p, function(x) x$team %||% "", ""))
  }, error = function(e) character())
  # "already played" = game over (kickoff more than 4 hours ago). A player whose game is still going counts as open,
  # so a trade during his game always rebuilds (Andrew, 7 Dec 2026).
  started <- unlist(lapply(st$games, function(g) if (as.numeric(g$kick) + 4 * 3600 <= now) unlist(g$teams)))
  playing <- any(now >= kicks & now <= kicks + 4 * 3600)          # a game is on right now
  open    <- !length(tm) || any(!tm %in% started)                 # a changed player whose game has not kicked off (or unknown)
  st[["roster"]] <- as.list(ros)
  if (playing && !open) { save_state(); logl(sprintf("week %d: %d roster change(s), all on teams that already played, games on: left for the noon refresh", WEEK, length(ids))); quit(save = "no", status = 0) }
  if (busy()) { st[["roster"]] <- as.list(old); st$roster_at <- now - 105 * 60; save_state()   # look again in 5 minutes
                logl("roster change found but a refresh is still running: next check in 5 minutes"); quit(save = "no", status = 0) }
  save_state()
  logl(sprintf("week %d: %d roster change(s) on MFL -> live_refresh.R --roster --force", WEEK, length(ids)))
  run("--roster", "--force")
}
