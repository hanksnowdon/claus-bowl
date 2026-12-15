# Builds site/index.html: CLAuS Bowl standings, picks by game, and picks by person.
# Picks come from the spreadsheet below. Scores come from the CollegeFootballData API
# (needs the CFBD_API_KEY environment variable; without it the page builds with no scores).

library(readxl)
library(jsonlite)

PICKS_FILE <- "picks.xlsx"

# Spreadsheet team name -> CFBD team name, for teams whose names differ
NAME_FIX <- c("Miami (FL)" = "Miami", "Appalachian State" = "App State")

esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x)))
fix_name <- function(x) ifelse(x %in% names(NAME_FIX), NAME_FIX[x], x)

# ---- Games and picks from the spreadsheet ----
sheet <- read_excel(PICKS_FILE)
players <- names(sheet)[8:ncol(sheet)]

games <- data.frame(
  bowl   = sub("^\\d+:\\s*", "", sub(",\\s*Point Spread.*$", "", sheet$Description)),
  date   = as.Date(sheet$Date),
  value  = sheet$`Claus Bowl Points`,
  spread = suppressWarnings(as.numeric(sheet$Spread)),
  fav    = trimws(sub("^Favorite:", "", sheet$Favorite)),
  und    = trimws(sub("^Underdog:", "", sheet$Underdog))
)

# One column per player: "fav", "und", or NA (no pick yet)
picks <- sapply(sheet[players], function(v) ifelse(grepl("^Favorite", v), "fav", ifelse(grepl("^Underdog", v), "und", NA)))

# ---- Scores from CFBD ----
get_scores <- function(year) {
  key <- Sys.getenv("CFBD_API_KEY")
  if (key == "") return(NULL)
  h <- curl::new_handle()
  curl::handle_setheaders(h, Authorization = paste("Bearer", key))
  url <- sprintf("https://api.collegefootballdata.com/games?year=%d&seasonType=postseason", year)
  res <- curl::curl_fetch_memory(url, handle = h)
  if (res$status_code != 200) stop("CFBD request failed: ", res$status_code)
  fromJSON(rawToChar(res$content))
}

games$fav_pts <- NA
games$und_pts <- NA
games$done <- FALSE

live <- get_scores(as.integer(format(min(games$date), "%Y")))
if (!is.null(live)) {
  live$day <- as.Date(substr(live$startDate, 1, 10))
  for (i in seq_len(nrow(games))) {
    f <- fix_name(games$fav[i])
    u <- fix_name(games$und[i])
    # Match on either team name and a date within a day (UTC start times can roll over)
    m <- which(abs(live$day - games$date[i]) <= 1 & (live$homeTeam %in% c(f, u) | live$awayTeam %in% c(f, u)))
    if (length(m) == 0) {
      if (games$fav[i] != "TBD") message("No CFBD match: ", games$bowl[i], " (", f, " vs ", u, ")")
      next
    }
    g <- live[m[1], ]
    fav_home <- g$homeTeam == f || g$awayTeam == u
    games$fav_pts[i] <- if (fav_home) g$homePoints else g$awayPoints
    games$und_pts[i] <- if (fav_home) g$awayPoints else g$homePoints
    games$done[i] <- isTRUE(g$completed)
  }
}

# Favorite must win by more than the spread to cover; a push goes to the favorite
games$winner <- ifelse(games$done, ifelse(games$fav_pts - games$spread >= games$und_pts, "fav", "und"), NA)

# Points each player earned on each game (NA until the game is final)
earned <- ifelse(picks == games$winner, games$value, 0)

# ---- Standings ----
totals <- colSums(earned, na.rm = TRUE)
standings <- data.frame(name = players, pts = totals)
standings <- standings[order(-standings$pts, standings$name), ]
standings$rank <- rank(-standings$pts, ties.method = "min")

# ---- HTML ----
team <- function(i, side) if (side == "fav") games$fav[i] else games$und[i]
fmt_date <- function(d) format(d, "%b %d")

score_line <- function(i) {
  g <- games[i, ]
  if (is.na(g$fav_pts)) return("")
  status <- if (g$done) "Final" else "Live"
  sprintf("<div class=\"score\">%s: %s %s, %s %s</div>", status, esc(g$fav), g$fav_pts, esc(g$und), g$und_pts)
}

game_html <- sapply(seq_len(nrow(games)), function(i) {
  g <- games[i, ]
  matchup <- if (g$fav == "TBD") "Teams TBD" else sprintf("%s &minus;%s vs %s", esc(g$fav), g$spread, esc(g$und))
  side_list <- function(side) {
    who <- players[which(picks[i, ] == side)]
    cls <- if (is.na(g$winner)) "" else if (g$winner == side) " class=\"win\"" else " class=\"loss\""
    sprintf("<div%s><b>%s (%d)</b><br>%s</div>", cls, esc(team(i, side)), length(who), esc(paste(who, collapse = ", ")))
  }
  sprintf(
    "<details><summary>%s &middot; %s &middot; %s pt%s<br><span class=\"muted\">%s</span>%s</summary><div class=\"sides\">%s%s</div></details>",
    fmt_date(g$date), esc(g$bowl), g$value, ifelse(g$value == 1, "", "s"), matchup, score_line(i),
    side_list("fav"), side_list("und")
  )
})

person_html <- sapply(players, function(p) {
  rows <- sapply(seq_len(nrow(games)), function(i) {
    s <- picks[i, p]
    pick <- if (is.na(s)) "&ndash;" else esc(team(i, s))
    pts <- earned[i, p]
    cls <- if (is.na(pts)) "" else if (pts > 0) " class=\"win\"" else " class=\"loss\""
    sprintf("<tr%s><td>%s</td><td>%s</td><td>%s</td></tr>", cls, esc(games$bowl[i]), pick, ifelse(is.na(pts), "", pts))
  })
  sprintf("<details><summary>%s &middot; %s pts</summary><table><tr><th>Game</th><th>Pick</th><th>Pts</th></tr>%s</table></details>",
          esc(p), totals[p], paste(rows, collapse = ""))
})

standings_rows <- sprintf("<tr><td>%s</td><td>%s</td><td>%s</td></tr>", standings$rank, esc(standings$name), standings$pts)

season <- format(min(games$date), "%Y")
updated <- format(Sys.time(), "%b %d, %I:%M %p ET", tz = "America/New_York")

page <- paste0(
  '<!doctype html><html lang="en"><head><meta charset="utf-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>CLAuS Bowl ', season, '</title><style>',
  'body{font-family:system-ui,sans-serif;max-width:40rem;margin:0 auto;padding:1rem;line-height:1.4;color:#222;background:#fff}',
  'h1{margin:0}h2{margin-top:2rem;border-bottom:1px solid #ccc}',
  'table{border-collapse:collapse;width:100%}td,th{text-align:left;padding:.3rem .4rem;border-bottom:1px solid #eee}',
  'details{border-bottom:1px solid #ddd;padding:.5rem 0}summary{cursor:pointer}',
  '.muted{color:#666}.score{font-weight:600}',
  '.sides{display:grid;grid-template-columns:1fr 1fr;gap:.75rem;margin-top:.5rem}.sides div{padding:.4rem}',
  '.win{background:#e3f4e1}.loss{background:#fbe5e5}',
  '</style></head><body>',
  '<h1>CLAuS Bowl ', season, '&ndash;', as.integer(season) + 1, '</h1>',
  '<p class="muted">Updated ', updated, '. A family competition for fun only &ndash; no money involved.</p>',
  '<h2>Standings</h2><table><tr><th>#</th><th>Name</th><th>Pts</th></tr>', paste(standings_rows, collapse = ""), '</table>',
  '<h2>Games</h2><p class="muted">Tap a game to see who picked each side.</p>', paste(game_html, collapse = ""),
  '<h2>Picks by person</h2>', paste(person_html, collapse = ""),
  '</body></html>'
)

dir.create("site", showWarnings = FALSE)
writeLines(page, "site/index.html", useBytes = TRUE)
