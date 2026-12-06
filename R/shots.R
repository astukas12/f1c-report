# shots.R: when headless-Edge screenshots may be taken (24 Nov 2026, Andrew: "why is f1c taking that many screenshots. we can just do every 30 minutes during
# game windows, and nothing in between games (maybe 1 when the gts sim piece update lands)").
# Mode comes from the environment variable F1C_SHOTS (set by live_refresh.R):
#   off    data only, never a screenshot      (the daily roster refresh, the Friday / Saturday ETR refresh, the MFL watcher)
#   force  take them                           (a GTS sheet just landed and was simmed: the one picture for that update; manual runs too)
#   gated  take them only inside a game window AND at most one run per 30 minutes
SHOTS_LAST <- "logs/shots_last.txt"
shots_mode <- function() { m <- Sys.getenv("F1C_SHOTS", "force"); if (m %in% c("off", "gated", "force")) m else "force" }
in_game_window <- function() {   # an NFL game is being played, or one kicks off within 30 minutes (ESPN scoreboard)
  sb <- tryCatch(jsonlite::fromJSON("https://site.api.espn.com/apis/site/v2/sports/football/nfl/scoreboard", simplifyVector = FALSE)$events, error = function(e) NULL)
  if (is.null(sb)) return(FALSE)
  now <- Sys.time()
  any(vapply(sb, function(e) { st <- e$status$type$state; k <- as.POSIXct(e$date, format = "%Y-%m-%dT%H:%MZ", tz = "UTC")
    identical(st, "in") || (identical(st, "pre") && !is.na(k) && k > now && k <= now + 30 * 60) }, NA))
}
shots_ok <- function() {   # called once per run; the answer covers every picture of that run
  m <- shots_mode()
  if (m == "off") return(FALSE)
  if (m == "gated") {
    if (file.exists(SHOTS_LAST) && difftime(Sys.time(), file.mtime(SHOTS_LAST), units = "mins") < 30) return(FALSE)
    if (!in_game_window()) return(FALSE)
  }
  dir.create(dirname(SHOTS_LAST), showWarnings = FALSE); writeLines(format(Sys.time()), SHOTS_LAST)
  TRUE
}
