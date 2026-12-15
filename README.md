# CLAuS Bowl Standings

Family CFB bowl-season picks competition (just for fun, no money is involved, this is not gambling -- point spreads exist only to eliminate all skill).

Site: https://hanksnowdon.github.io/claus-bowl/

## How it works

- `picks.xlsx` holds the games, spreads, point values, and everyone's picks.
- `build.R` reads the spreadsheet, gets scores from the CollegeFootballData API, and writes the page to `site/index.html`.
- A GitHub Action (`.github/workflows/deploy.yml`) runs `build.R` and publishes the page. It runs on every push to `main`, every hour from 11am to midnight ET between Dec 15 and Jan 20, and on demand from the Actions tab.

## Updating the Site

#### When new picks come in (e.g. playoff matchups)

1. Replace `picks.xlsx` with the updated spreadsheet. Keep the file name `picks.xlsx`.
   - Filled-in games need `Favorite: Team` / `Underdog: Team` in the Favorite, Underdog, and player columns, and a number in the Spread column.
2. Commit and push. 

#### New season

1. Replace `picks.xlsx` with the new season's spreadsheet. The layout must match: game info in the first 7 columns, then one column per player.
2. Commit and push. 

#### If a game's score doesn't show up

Open the latest run in the repo's Actions tab, open the "Build page" step, and look for `No CFBD match:` lines. Each one means a team name in the spreadsheet doesn't match the API's name. Add the pair to `NAME_FIX` near the top of `build.R` (e.g. `"Miami (FL)" = "Miami"`) and push.