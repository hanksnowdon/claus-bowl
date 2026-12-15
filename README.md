# CLAuS Bowl Standings

A family bowl-season picks competition, played just for fun. No money is involved: nobody pays to enter and nobody wins anything. This is not gambling. The point spreads exist only to make the picks interesting.

Site: https://hanksnowdon.github.io/claus-bowl/

## How it works

- `picks.xlsx` holds the games, spreads, point values, and everyone's picks.
- `build.R` reads the spreadsheet, gets scores from the CollegeFootballData API, and writes the page to `site/index.html`.
- A GitHub Action (`.github/workflows/deploy.yml`) runs `build.R` and publishes the page. It runs on every push to `main`, every hour from 11am to midnight ET between Dec 15 and Jan 20 (update those dates in the workflow each season), and on demand from the Actions tab.

## When new picks come in (e.g. playoff matchups)

1. Replace `picks.xlsx` with the updated spreadsheet. Keep the file name `picks.xlsx`.
   - Filled-in games need `Favorite: Team` / `Underdog: Team` in the Favorite, Underdog, and player columns, and a number in the Spread column.
2. Commit and push:
   ```
   git add picks.xlsx
   git commit -m "Update picks"
   git push
   ```
3. Wait about 2 minutes, then refresh the site.

## New season

1. Replace `picks.xlsx` with the new season's spreadsheet. The layout must match: game info in the first 7 columns, then one column per player.
2. Commit and push as above.

The season year on the page comes from the game dates, so there's nothing to edit in the code.

## If a game's score doesn't show up

Open the latest run in the repo's Actions tab, open the "Build page" step, and look for `No CFBD match:` lines. Each one means a team name in the spreadsheet doesn't match the API's name. Add the pair to `NAME_FIX` near the top of `build.R` (e.g. `"Miami (FL)" = "Miami"`) and push.

## Preview locally

```
Rscript build.R
```
Then open `site/index.html` in a browser. Without a `CFBD_API_KEY` environment variable, the page builds with no scores.

## One-time setup (already done)

- Repo is public; Settings → Pages → Source is "GitHub Actions".
- Settings → Secrets and variables → Actions has `CFB_SECRET`, a free API key from collegefootballdata.com.
