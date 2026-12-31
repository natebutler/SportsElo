# 🏆 Sports Elo Ratings Hub

A unified, modern sports analytics dashboard tracking dynamic Elo ratings for **Major League Baseball (MLB)**, the **National Football League (NFL)**, and the **National Hockey League (NHL)**, deployed directly to **GitHub Pages**.

Built with a zero-build static architecture using **Tailwind CSS**, **Alpine.js**, and **Chart.js**, backed by **R** data pipelines utilizing `mlbplotR`, `nflreadr`/`nflfastR`, and the official NHL Web API (`api-web.nhle.com/v1`).

---

## ⚡ Features

- **Instant Tab Switching**: Flip between **⚾ MLB**, **🏈 NFL**, and **🏒 NHL** with zero latency or page reloads (supports `#mlb`, `#nfl`, and `#nhl` URL hashes).
- **100% Team Logo Preservation**: Direct integration with high-resolution ESPN CDN logos, official team branding colors, and scoreboard logos.
- **Interactive Leaderboard**:
  - Live search/filtering by team name or city abbreviation.
  - Column sorting for Rank, Team, Record (`W-L-OTL` for NHL), Points (NHL), Daily Change (MLB & NHL), and Elo Rating.
  - Medal badges for the top 3 contenders.
- **Interactive Season Elo Progression**: Chart.js trajectory graphs with clickable team logo badges, division filters, and team spotlighting (plus an embedded `mlbplotR` static view for MLB).
- **Automated Data Pipelines**: Scheduled GitHub Actions workflows that compute ratings, update JSON data, and refresh the live site.

---

## 📂 Repository Structure

```
SportsElo/
├── index.html                   # Unified modern dashboard (Tailwind CSS + Alpine.js + Chart.js)
├── data/
│   ├── mlb.json                 # Current MLB rankings, records, and logo links
│   ├── mlb_history.json         # MLB daily Elo time-series for interactive charting
│   ├── mlb_trend.png            # MLB season trajectory graphic with scoreboard logos
│   ├── mlb_elo.rds              # R data backup for MLB
│   ├── nfl.json                 # Current NFL rankings, records, and logo links
│   ├── nfl_history.json         # NFL weekly Elo time-series for interactive charting
│   ├── nfl_elo.rds              # R data backup for NFL
│   ├── nhl.json                 # Current NHL rankings, W-L-OTL records, points, and logo links
│   ├── nhl_history.json         # NHL daily Elo time-series for interactive charting
│   └── nhl_elo.rds              # R data backup for NHL
├── scripts/
│   ├── update_mlb.R             # Fetches MLB scores & computes Elo ratings
│   ├── update_nfl.R             # Fetches NFL schedules & computes Elo ratings
│   ├── update_nhl.R             # Fetches NHL schedules/scores & computes Elo ratings
│   └── export_from_rds.R        # Helper to export JSON from local RDS files
├── .github/
│   └── workflows/
│       ├── update-mlb.yml       # Daily scheduled run (Daily)
│       ├── update-nfl.yml       # Weekly scheduled run (Tuesday Morning)
│       ├── update-nhl.yml       # Daily scheduled run (Daily)
│       └── manual-update.yml    # On-demand manual trigger via GitHub Actions
```

---

## 🏒 NHL Elo Scoring System

Powered by the unauthenticated official NHL Web API (`https://api-web.nhle.com/v1`), starting all 32 teams evenly at **1500** at the start of the **2024–25 season**:

- **K-Factor (`K = 15` Regular Season, `K = 18` Playoffs)**: Sits between NFL (`30`) and MLB (`7`) for an 82-game schedule, with slightly higher weight on Stanley Cup Playoff games (`gameType == 3`).
- **Home-Ice Advantage (`HIA = +20`)**: Reflects the ~52.4% observed NHL home win rate (`0` for neutral-site games).
- **OT / Shootout Dampening**: Regular-season regulation wins/losses count as `1.0 / 0.0`, while 3-on-3 OT counts as **`0.75 / 0.25`** and shootouts count as **`0.65 / 0.35`** (no Margin of Victory multiplier). Playoff games are 5-on-5 sudden death and count as `1.0 / 0.0`.
- **Offseason Regression (`40%`)**: Between each season, every team is pulled **40% back toward 1500** (retaining 60% of prior rating deviation). Records & Points stay strictly regular-season only.

---

## ⚙️ Automated Workflows

- **Daily MLB Update (`update-mlb.yml`)**: Runs every morning at 5:00 AM CDT during the baseball season, calculating daily game results and committing fresh `data/mlb.json`, `data/mlb_history.json`, and `data/mlb_trend.png`.
- **Weekly NFL Update (`update-nfl.yml`)**: Runs every Tuesday at 10:00 AM CDT following Monday Night Football, computing week-by-week Elo ratings.
- **Manual Trigger (`manual-update.yml`)**: Allows manual execution anytime via the GitHub Actions UI (`all`, `mlb`, `nfl`, or `nhl`).
- **Daily NHL Update (`update-nhl.yml`)**: Runs every morning at 4:23 AM CST / 5:23 AM CDT (`23 10 * * *` UTC), updating `data/nhl.json`, `data/nhl_history.json`, and `data/nhl_elo.rds`.
