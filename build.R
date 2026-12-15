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
cfbd <- function(path) {
  key <- Sys.getenv("CFBD_API_KEY")
  if (key == "") return(NULL)
  h <- curl::new_handle()
  curl::handle_setheaders(h, Authorization = paste("Bearer", key))
  res <- curl::curl_fetch_memory(paste0("https://api.collegefootballdata.com", path), handle = h)
  if (res$status_code != 200) stop("CFBD request failed: ", res$status_code)
  fromJSON(rawToChar(res$content))
}

games$fav_pts <- NA
games$und_pts <- NA
games$done <- FALSE
games$time <- ""

# Kickoff time as e.g. "7p" or "12:30p" (Eastern)
fmt_time <- function(start) {
  t <- as.POSIXct(start, format = "%Y-%m-%dT%H:%M", tz = "UTC")
  s <- tolower(format(t, "%I:%M%p", tz = "America/New_York"))
  sub("m$", "", sub(":00", "", sub("^0", "", s)))
}

live <- cfbd(sprintf("/games?year=%s&seasonType=postseason", format(min(games$date), "%Y")))

# Team logos: CFBD school name -> ESPN logo URL (CFBD team ids match ESPN's)
logos <- if (is.null(live)) c() else
  setNames(sprintf("https://a.espncdn.com/i/teamlogos/ncaa/500/%s.png", c(live$homeId, live$awayId)),
           c(live$homeTeam, live$awayTeam))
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
    if (!isTRUE(g$startTimeTBD)) games$time[i] <- fmt_time(g$startDate)
  }
}

# Favorite must win by more than the spread to cover; landing exactly on the spread is a push
margin <- games$fav_pts - games$spread - games$und_pts
games$winner <- ifelse(games$done, ifelse(margin > 0, "fav", ifelse(margin < 0, "und", "push")), NA)

# Points each player earned on each game (NA until the game is final; 0 for everyone on a push)
earned <- ifelse(picks == games$winner, games$value, 0)

# ---- Standings ----
totals <- colSums(earned, na.rm = TRUE)
standings <- data.frame(name = players, pts = totals)
standings <- standings[order(-standings$pts, standings$name), ]
standings$rank <- rank(-standings$pts, ties.method = "min")

# ---- HTML ----
team <- function(i, side) if (side == "fav") games$fav[i] else games$und[i]

# Team name with its logo in front (just the name if no logo is found)
team_html <- function(name) {
  url <- logos[fix_name(name)]
  if (length(url) == 0 || is.na(url)) return(esc(name))
  sprintf("<img class=\"logo\" src=\"%s\" alt=\"\" loading=\"lazy\">%s", url, esc(name))
}
fmt_date <- function(d) format(d, "%b %d")

score_line <- function(i) {
  g <- games[i, ]
  if (is.na(g$fav_pts)) return("")
  status <- if (g$done) "Final" else "Live"
  sprintf("<div class=\"score\">%s: %s %s, %s %s</div>", status, esc(g$fav), g$fav_pts, esc(g$und), g$und_pts)
}

game_html <- sapply(seq_len(nrow(games)), function(i) {
  g <- games[i, ]
  matchup <- if (g$fav == "TBD") "Teams TBD" else sprintf("%s favored by %s over %s", esc(g$fav), g$spread, esc(g$und))
  when <- if (g$time == "") fmt_date(g$date) else paste0(fmt_date(g$date), " &middot; ", g$time, " ET")
  side_list <- function(side) {
    who <- players[which(picks[i, ] == side)]
    cls <- if (is.na(g$winner)) "" else if (g$winner == "push") " class=\"push\"" else if (g$winner == side) " class=\"win\"" else " class=\"loss\""
    sprintf("<div%s><b>%s (%d)</b><br>%s</div>", cls, team_html(team(i, side)), length(who), esc(paste(who, collapse = ", ")))
  }
  sprintf(
    "<details><summary>%s &middot; %s%s<br><span class=\"muted\">%s</span>%s</summary><div class=\"sides\">%s%s</div></details>",
    when, esc(g$bowl), ifelse(g$value == 1, "", paste0(" &middot; ", g$value, " pts")), matchup, score_line(i),
    side_list("fav"), side_list("und")
  )
})

person_html <- sapply(players, function(p) {
  rows <- sapply(seq_len(nrow(games)), function(i) {
    s <- picks[i, p]
    pick <- if (is.na(s)) "&ndash;" else team_html(team(i, s))
    spread <- if (is.na(s) || is.na(games$spread[i])) "" else paste0(if (s == "fav") "&minus;" else "+", games$spread[i])
    pts <- earned[i, p]
    cls <- if (is.na(pts)) "" else if (games$winner[i] == "push") " class=\"push\"" else if (pts > 0) " class=\"win\"" else " class=\"loss\""
    sprintf("<tr%s><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>", cls, esc(games$bowl[i]), pick, spread, ifelse(is.na(pts), "", pts))
  })
  sprintf("<details><summary>%s &middot; %s pts</summary><table><tr><th>Game</th><th>Pick</th><th>Spread</th><th>Pts</th></tr>%s</table></details>",
          esc(p), totals[p], paste(rows, collapse = ""))
})

standings_rows <- sprintf("<tr><td>%s</td><td>%s</td><td>%s</td></tr>", standings$rank, esc(standings$name), standings$pts)

# Games tab groups, by game date relative to today (Eastern); empty groups are left out
today <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = "America/New_York"))
game_group <- function(title, idx) {
  if (length(idx) == 0) return("")
  paste0("<h3>", title, "</h3>", paste(game_html[idx], collapse = ""))
}
games_tab <- paste0(
  game_group("Today", which(games$date == today)),
  game_group("Yesterday", which(games$date == today - 1)),
  game_group("Upcoming", which(games$date > today)),
  game_group("Earlier", rev(which(games$date < today - 1)))  # most recent first
)

season <- format(min(games$date), "%Y")
updated <- format(Sys.time(), "%b %d, %I:%M %p ET", tz = "America/New_York")

page <- paste0(
  '<!doctype html><html lang="en"><head><meta charset="utf-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>CLAuS Bowl ', season, '</title><style>',
  'body{font-family:system-ui,sans-serif;max-width:40rem;margin:0 auto;padding:1rem;line-height:1.4;color:#222;background:#fff}',
  'h1{margin:0}h3{margin:1.5rem 0 0;font-size:1rem;text-transform:uppercase;letter-spacing:.05em;color:#666}',
  'nav{display:flex;gap:.5rem;margin:1rem 0}nav button{flex:1;padding:.5rem;font:inherit;border:1px solid #ccc;background:#f5f5f5;border-radius:4px}',
  'nav button.on{background:#222;color:#fff;border-color:#222}',
  'table{border-collapse:collapse;width:100%}td,th{text-align:left;padding:.3rem .4rem;border-bottom:1px solid #eee}',
  'details{border-bottom:1px solid #ddd;padding:.5rem 0}summary{cursor:pointer}',
  '.logo{width:1.2em;height:1.2em;vertical-align:-.25em;margin-right:.25em}',
  '.muted{color:#666}.score{font-weight:600}',
  '.sides{display:grid;grid-template-columns:1fr 1fr;gap:.75rem;margin-top:.5rem}.sides div{padding:.4rem}',
  '.win{background:#e3f4e1}.loss{background:#fbe5e5}.push{background:#fff3c4}',
  '</style></head><body>',
  '<h1>CLAuS Bowl ', season, '&ndash;', as.integer(season) + 1, '</h1>',
  '<p class="muted">Updated ', updated, '</p>',
  '<nav><button class="on" data-tab="standings">Standings</button><button data-tab="games">Games</button><button data-tab="people">Picks by person</button></nav>',
  '<section id="standings"><table><tr><th>#</th><th>Name</th><th>Pts</th></tr>', paste(standings_rows, collapse = ""), '</table></section>',
  '<section id="games" hidden><p class="muted">Tap a game to see who picked each team.</p>', games_tab, '</section>',
  '<section id="people" hidden>', paste(person_html, collapse = ""), '</section>',
  # Tab switching: show the section matching the clicked button
  '<script>document.querySelectorAll("nav button").forEach(b => b.onclick = () => {',
  'document.querySelectorAll("section").forEach(s => s.hidden = s.id != b.dataset.tab);',
  'document.querySelectorAll("nav button").forEach(x => x.classList.toggle("on", x == b));});</script>',
  '</body></html>'
)

dir.create("site", showWarnings = FALSE)
writeLines(page, "site/index.html", useBytes = TRUE)
