# scripts/update_nhl.R
# Fetches NHL schedules & scores from the official NHL Web API (api-web.nhle.com/v1),
# computes dynamic Elo ratings across seasons, validates calibration metrics, and
# exports structured JSON + daily history + RDS matching the SportsElo repo format.

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(tibble)
})

# --- Configuration ---
NHL_API_BASE <- "https://api-web.nhle.com/v1"
NHL_SEASONS  <- c("20242025", "20252026", "20262027")

# Core Elo Parameters
ELO_START     <- 1500   # All teams start evenly at 1500 at the start of 2024-25
ELO_K         <- 15     # Regular season K (between NFL 30 and MLB 7)
ELO_K_PLAYOFF <- 18     # Playoff K (Stanley Cup Playoffs, gameType == 3)
HOME_ICE_ADV  <- 20     # ~52.9% expected home win rate (matches ~52.4% NHL actual)
OT_OUTCOME    <- 0.75   # Regular season 3-on-3 OT win/loss = 0.75 / 0.25
SO_OUTCOME    <- 0.65   # Regular season shootout win/loss = 0.65 / 0.35
USE_MOV       <- FALSE  # No Margin of Victory (avoids empty-net goal inflation)
OFFSEASON_REG <- 0.40   # Regress 40% toward 1500 between seasons (retains 60%)

# Official primary team colors for all 32 NHL franchises
NHL_TEAM_COLORS <- c(
  ANA = "#F47A38", BOS = "#FFB81C", BUF = "#003087", CGY = "#D2001C",
  CAR = "#CC0000", CHI = "#CF0A2C", COL = "#6F263D", CBJ = "#002654",
  DAL = "#006847", DET = "#CE1126", EDM = "#FF4C00", FLA = "#C8102E",
  LAK = "#111111", MIN = "#154734", MTL = "#AF1E2D", NSH = "#FFB81C",
  NJD = "#CE1126", NYI = "#00539B", NYR = "#0038A8", OTT = "#C52032",
  PHI = "#F74902", PIT = "#FCB514", SJS = "#006D75", SEA = "#99D9D9",
  STL = "#002F87", TBL = "#002868", TOR = "#00205B", UTA = "#69B3E7",
  VAN = "#00205B", VGK = "#B4975A", WSH = "#C8102E", WPG = "#041E42"
)

# Map NHL API 3-letter abbrev -> ESPN CDN logo slug
NHL_TO_ESPN_ABBR <- c(
  LAK = "la", NJD = "nj", SJS = "sj", TBL = "tb", UTA = "utah"
)

get_espn_logo_url <- function(nhl_abbr) {
  slug <- ifelse(nhl_abbr %in% names(NHL_TO_ESPN_ABBR),
                 NHL_TO_ESPN_ABBR[nhl_abbr],
                 tolower(nhl_abbr))
  paste0("https://a.espncdn.com/i/teamlogos/nhl/500/", slug, ".png")
}

# --- 1. API Helpers ---
nhl_get_json <- function(url, retries = 2) {
  for (attempt in seq_len(retries + 1)) {
    res <- tryCatch({
      GET(url, user_agent("SportsElo-NHL/1.0"), timeout(20))
    }, error = function(e) NULL)

    if (!is.null(res) && status_code(res) == 200) {
      txt <- content(res, as = "text", encoding = "UTF-8")
      parsed <- tryCatch(fromJSON(txt, flatten = TRUE), error = function(e) NULL)
      if (!is.null(parsed)) return(parsed)
    }
    if (attempt <= retries) Sys.sleep(0.5)
  }
  return(NULL)
}

fetch_nhl_teams <- function() {
  url <- paste0(NHL_API_BASE, "/standings/now")
  data <- nhl_get_json(url)
  if (is.null(data) || is.null(data$standings)) {
    stop("Failed to fetch NHL standings from ", url)
  }
  s <- data$standings
  tibble(
    team_abbr = s$teamAbbrev.default,
    team_name = s$teamName.default,
    conference = s$conferenceName,
    division = paste0(s$conferenceName, " - ", s$divisionName),
    division_short = s$divisionName,
    team_logo_nhl = s$teamLogo,
    team_logo_espn = get_espn_logo_url(s$teamAbbrev.default),
    team_color = unname(ifelse(
      s$teamAbbrev.default %in% names(NHL_TEAM_COLORS),
      NHL_TEAM_COLORS[s$teamAbbrev.default],
      "#00205B"
    )),
    api_wins = as.integer(s$wins),
    api_losses = as.integer(s$losses),
    api_ot_losses = as.integer(s$otLosses),
    api_points = as.integer(s$points),
    api_gp = as.integer(s$gamesPlayed)
  ) %>%
    distinct(team_abbr, .keep_all = TRUE) %>%
    arrange(team_abbr)
}

fetch_season_games <- function(season_id, team_abbrs) {
  message("Fetching NHL schedule for season ", season_id, " (", length(team_abbrs), " teams)...")
  game_dfs <- vector("list", length(team_abbrs))

  for (idx in seq_along(team_abbrs)) {
    abbr <- team_abbrs[idx]
    url <- paste0(NHL_API_BASE, "/club-schedule-season/", abbr, "/", season_id)
    data <- nhl_get_json(url)
    if (is.null(data) || is.null(data$games) || length(data$games) == 0) next

    g <- data$games
    if (!is.data.frame(g) || nrow(g) == 0) next

    # Keep Regular Season (gameType == 2) and Playoffs (gameType == 3) completed games
    g <- g %>%
      filter(
        gameType %in% c(2, 3),
        gameState %in% c("FINAL", "OFF"),
        !is.na(homeTeam.score),
        !is.na(awayTeam.score)
      )

    if (nrow(g) == 0) next

    last_period <- if ("gameOutcome.lastPeriodType" %in% names(g)) {
      as.character(g$gameOutcome.lastPeriodType)
    } else {
      rep("REG", nrow(g))
    }

    neutral <- if ("neutralSite" %in% names(g)) {
      as.logical(g$neutralSite)
    } else {
      rep(FALSE, nrow(g))
    }

    game_dfs[[idx]] <- tibble(
      game_id = as.character(g$id),
      season = as.character(g$season),
      game_type = as.integer(g$gameType),
      game_date = as.Date(g$gameDate),
      start_time_utc = as.character(g$startTimeUTC),
      neutral_site = ifelse(is.na(neutral), FALSE, neutral),
      home_team = as.character(g$homeTeam.abbrev),
      away_team = as.character(g$awayTeam.abbrev),
      home_score = as.integer(g$homeTeam.score),
      away_score = as.integer(g$awayTeam.score),
      last_period_type = ifelse(is.na(last_period), "REG", last_period)
    )
  }

  bind_rows(game_dfs) %>%
    distinct(game_id, .keep_all = TRUE) %>%
    arrange(game_date, start_time_utc, game_id)
}

# --- 2. Elo Engine (supports pure, OT/SO-weighted, and MOV variants) ---
run_nhl_elo <- function(games,
                        team_abbrs,
                        k = ELO_K,
                        k_playoff = ELO_K_PLAYOFF,
                        home_ice = HOME_ICE_ADV,
                        regress = OFFSEASON_REG,
                        mean_elo = ELO_START,
                        ot_outcome = 1.0,
                        so_outcome = 1.0,
                        use_mov = FALSE) {

  teams <- sort(unique(team_abbrs))
  elo <- setNames(rep(mean_elo, length(teams)), teams)

  wins <- setNames(rep(0L, length(teams)), teams)
  losses <- setNames(rep(0L, length(teams)), teams)
  ot_losses <- setNames(rep(0L, length(teams)), teams)
  po_wins <- setNames(rep(0L, length(teams)), teams)
  po_losses <- setNames(rep(0L, length(teams)), teams)

  seasons <- sort(unique(games$season))
  first_season <- seasons[1]

  # Pre-allocate evaluation vectors
  n_games <- nrow(games)
  pred_probs <- numeric(n_games)
  actual_home <- numeric(n_games)

  # Track end-of-day snapshots for history chart (current season)
  history_list <- list()
  season_end_snapshots <- list()
  snap_idx <- 1L

  # Track previous game-day Elo for daily_change
  prev_day_elo <- elo
  last_game_date_seen <- as.Date(NA)

  for (s in seasons) {
    if (s != first_season) {
      # Reset season W-L-OTL records
      wins[] <- 0L
      losses[] <- 0L
      ot_losses[] <- 0L
      po_wins[] <- 0L
      po_losses[] <- 0L
      # Offseason regression toward 1500
      elo <- elo + regress * (mean_elo - elo)
      prev_day_elo <- elo
    }

    s_idx <- which(games$season == s)
    s_dates <- sort(unique(games$game_date[s_idx]))

    # Record season start baseline
    history_list[[snap_idx]] <- tibble(
      season = s,
      date = min(s_dates) - 1,
      team = teams,
      rating = round(unname(elo[teams]), 1),
      wins = unname(wins[teams]),
      losses = unname(losses[teams]),
      ot_losses = unname(ot_losses[teams])
    )
    snap_idx <- snap_idx + 1L

    for (d in s_dates) {
      d <- as.Date(d, origin = "1970-01-01")
      prev_day_elo <- elo
      last_game_date_seen <- d

      day_idx <- s_idx[games$game_date[s_idx] == d]

      for (gi in day_idx) {
        h <- games$home_team[gi]
        a <- games$away_team[gi]
        hs <- games$home_score[gi]
        as_ <- games$away_score[gi]
        gt <- games$game_type[gi]
        lpt <- games$last_period_type[gi]
        hia <- if (games$neutral_site[gi]) 0 else home_ice
        is_playoff <- (gt == 3L)

        if (!(h %in% teams) || !(a %in% teams)) next

        r_h <- elo[[h]]
        r_a <- elo[[a]]

        # Expected home win probability
        e_h <- 1 / (1 + 10 ^ ((r_a - (r_h + hia)) / 400))

        # Binary actual winner (for evaluation metrics)
        home_won <- hs > as_
        pred_probs[gi] <- e_h
        actual_home[gi] <- if (home_won) 1 else 0

        # Outcome score S_home:
        # Playoffs are 5-on-5 sudden death (no 3-on-3 OT or SO) -> always 1.0 / 0.0
        if (is_playoff) {
          s_h <- if (home_won) 1.0 else 0.0
          k_use <- k_playoff
        } else {
          k_use <- k
          if (lpt == "SO") {
            s_h <- if (home_won) so_outcome else (1 - so_outcome)
          } else if (lpt == "OT") {
            s_h <- if (home_won) ot_outcome else (1 - ot_outcome)
          } else {
            s_h <- if (home_won) 1.0 else 0.0
          }
        }

        # Optional logarithmic Margin of Victory multiplier (capped, 1 for OT/SO)
        mov_mult <- 1.0
        if (use_mov && !is_playoff && lpt == "REG") {
          goal_diff <- abs(hs - as_)
          elo_diff_win <- if (home_won) ((r_h + hia) - r_a) else (r_a - (r_h + hia))
          mov_mult <- log(goal_diff + 1) * (2.2 / (elo_diff_win * 0.001 + 2.2))
        }

        delta <- k_use * mov_mult * (s_h - e_h)
        elo[[h]] <- r_h + delta
        elo[[a]] <- r_a - delta

        # Keep W-L-OTL records strictly regular-season so standings match NHL API
        if (is_playoff) {
          if (home_won) {
            po_wins[[h]] <- po_wins[[h]] + 1L
            po_losses[[a]] <- po_losses[[a]] + 1L
          } else {
            po_wins[[a]] <- po_wins[[a]] + 1L
            po_losses[[h]] <- po_losses[[h]] + 1L
          }
        } else {
          if (home_won) {
            wins[[h]] <- wins[[h]] + 1L
            if (lpt %in% c("OT", "SO")) {
              ot_losses[[a]] <- ot_losses[[a]] + 1L
            } else {
              losses[[a]] <- losses[[a]] + 1L
            }
          } else {
            wins[[a]] <- wins[[a]] + 1L
            if (lpt %in% c("OT", "SO")) {
              ot_losses[[h]] <- ot_losses[[h]] + 1L
            } else {
              losses[[h]] <- losses[[h]] + 1L
            }
          }
        }
      }

      history_list[[snap_idx]] <- tibble(
        season = s,
        date = d,
        team = teams,
        rating = round(unname(elo[teams]), 1),
        wins = unname(wins[teams]),
        losses = unname(losses[teams]),
        ot_losses = unname(ot_losses[teams])
      )
      snap_idx <- snap_idx + 1L
    }

    # Save end-of-season snapshot (post-playoffs, pre-offseason regression)
    w_s <- unname(wins[teams])
    l_s <- unname(losses[teams])
    ot_s <- unname(ot_losses[teams])
    pw_s <- unname(po_wins[teams])
    pl_s <- unname(po_losses[teams])
    e_s <- round(unname(elo[teams]), 1)
    season_end_snapshots[[s]] <- tibble(
      team = teams,
      end_elo = e_s,
      next_start_elo = round(e_s + regress * (mean_elo - e_s), 1),
      reg_record = paste0(w_s, "-", l_s, "-", ot_s),
      reg_pts = 2L * w_s + ot_s,
      playoff_record = ifelse(pw_s + pl_s > 0, paste0(pw_s, "-", pl_s), "-")
    ) %>%
      arrange(desc(end_elo), desc(reg_pts)) %>%
      mutate(rank = row_number()) %>%
      select(rank, everything())
  }

  # Calibration metrics (clip probabilities slightly for numerical safety)
  p_clip <- pmin(pmax(pred_probs, 1e-6), 1 - 1e-6)
  brier <- mean((p_clip - actual_home)^2)
  log_loss <- -mean(actual_home * log(p_clip) + (1 - actual_home) * log(1 - p_clip))
  accuracy <- mean((p_clip >= 0.5) == (actual_home == 1))

  # Evaluate current season separately as well (after burn-in of 2025-26)
  cur_season <- max(seasons)
  cur_mask <- games$season == cur_season
  cur_brier <- mean((p_clip[cur_mask] - actual_home[cur_mask])^2)
  cur_ll <- -mean(actual_home[cur_mask] * log(p_clip[cur_mask]) +
                    (1 - actual_home[cur_mask]) * log(1 - p_clip[cur_mask]))
  cur_acc <- mean((p_clip[cur_mask] >= 0.5) == (actual_home[cur_mask] == 1))

  wins_vec <- unname(wins[teams])
  losses_vec <- unname(losses[teams])
  ot_losses_vec <- unname(ot_losses[teams])
  pts_vec <- 2L * wins_vec + ot_losses_vec

  final_df <- tibble(
    team = teams,
    rating = round(unname(elo[teams]), 1),
    daily_change = round(unname(elo[teams] - prev_day_elo[teams]), 1),
    wins = wins_vec,
    losses = losses_vec,
    ot_losses = ot_losses_vec,
    points = pts_vec,
    record = paste0(wins_vec, "-", losses_vec, "-", ot_losses_vec)
  ) %>%
    arrange(desc(rating), desc(points))

  list(
    final = final_df,
    history = bind_rows(history_list),
    season_ends = season_end_snapshots,
    last_game_date = last_game_date_seen,
    metrics = list(
      all_games = n_games,
      brier = round(brier, 5),
      log_loss = round(log_loss, 5),
      accuracy = round(accuracy * 100, 2),
      cur_season = cur_season,
      cur_games = sum(cur_mask),
      cur_brier = round(cur_brier, 5),
      cur_log_loss = round(cur_ll, 5),
      cur_accuracy = round(cur_acc * 100, 2),
      home_win_pct = round(mean(actual_home) * 100, 2),
      mean_elo = round(mean(final_df$rating), 2)
    )
  )
}

# --- 3. Execute Pipeline ---
message("=== NHL Elo Rating Pipeline ===")
teams_meta <- fetch_nhl_teams()
message("Loaded ", nrow(teams_meta), " NHL teams from standings API.")

all_games <- bind_rows(lapply(NHL_SEASONS, fetch_season_games, team_abbrs = teams_meta$team_abbr)) %>%
  distinct(game_id, .keep_all = TRUE) %>%
  arrange(game_date, start_time_utc, game_id)

message("Fetched ", nrow(all_games), " completed games across ",
        paste(NHL_SEASONS, collapse = ", "), " (Regular Season + Playoffs).")
message("Date range: ", min(all_games$game_date), " to ", max(all_games$game_date))
message("Game type breakdown (2 = Regular Season, 3 = Playoffs):")
print(table(all_games$season, all_games$game_type))
message("Outcome breakdown:")
print(table(all_games$season, all_games$last_period_type))

# Compare candidate playoff K configurations across all 3 seasons
message("\n--- Scoring System Comparison (2024-25 through 2026-27) ---")
variants <- list(
  "No Playoffs (K=15, 0.75/0.65)"           = list(k = 15, kp = 0,  home_ice = 20, ot = 0.75, so = 0.65, mov = FALSE),
  "Playoffs K=15 (0.75/0.65)"               = list(k = 15, kp = 15, home_ice = 20, ot = 0.75, so = 0.65, mov = FALSE),
  "Selected: K=15, Playoffs K=18"           = list(k = 15, kp = 18, home_ice = 20, ot = 0.75, so = 0.65, mov = FALSE),
  "Previous: K=15, Playoffs K=20"           = list(k = 15, kp = 20, home_ice = 20, ot = 0.75, so = 0.65, mov = FALSE)
)

comp_rows <- lapply(names(variants), function(nm) {
  v <- variants[[nm]]
  g_sub <- if (v$kp == 0) all_games %>% filter(game_type == 2) else all_games
  res <- run_nhl_elo(
    games = g_sub,
    team_abbrs = teams_meta$team_abbr,
    k = v$k,
    k_playoff = max(v$kp, 0),
    home_ice = v$home_ice,
    regress = OFFSEASON_REG,
    mean_elo = ELO_START,
    ot_outcome = v$ot,
    so_outcome = v$so,
    use_mov = v$mov
  )
  m <- res$metrics
  tibble(
    model = nm,
    all_brier = m$brier,
    all_logloss = m$log_loss,
    all_acc_pct = m$accuracy,
    s26_brier = m$cur_brier,
    s26_logloss = m$cur_log_loss,
    s26_acc_pct = m$cur_accuracy,
    spread = round(max(res$final$rating) - min(res$final$rating), 1)
  )
})
print(bind_rows(comp_rows), width = Inf)

# Primary model output
primary_res <- run_nhl_elo(
  games = all_games,
  team_abbrs = teams_meta$team_abbr,
  k = ELO_K,
  k_playoff = ELO_K_PLAYOFF,
  home_ice = HOME_ICE_ADV,
  regress = OFFSEASON_REG,
  mean_elo = ELO_START,
  ot_outcome = OT_OUTCOME,
  so_outcome = SO_OUTCOME,
  use_mov = USE_MOV
)

message("\n--- End of 2024-25 Full Season (Top 10, Playoffs K=", ELO_K_PLAYOFF, ") ---")
print(primary_res$season_ends[["20242025"]], n = 10)

message("\n--- End of 2025-26 Full Season (Top 10, Playoffs K=", ELO_K_PLAYOFF, ") ---")
print(primary_res$season_ends[["20252026"]], n = 10)

final_elo <- primary_res$final %>%
  mutate(rank = row_number()) %>%
  left_join(teams_meta, by = c("team" = "team_abbr"))

message("\n--- Current 2026-27 Standings (K=", ELO_K, ", Playoff K=", ELO_K_PLAYOFF,
        ", HIA=", HOME_ICE_ADV, ", OT=", OT_OUTCOME, ", SO=", SO_OUTCOME,
        ", Regress=", OFFSEASON_REG, ") ---")
message("Home win %: ", primary_res$metrics$home_win_pct, "% | Mean Elo: ",
        primary_res$metrics$mean_elo, " | Last game: ", primary_res$last_game_date)
print(
  final_elo %>%
    select(rank, team, rating, daily_change, record, points, api_points, api_gp),
  n = 32
)

# Verify record sync against NHL API
record_mismatch <- final_elo %>%
  filter(
    is.na(wins) | is.na(losses) | is.na(ot_losses) | is.na(points) |
    (wins + losses + ot_losses) != api_gp | points != api_points
  )
if (nrow(record_mismatch) > 0) {
  message("\n[WARNING] Record mismatch vs standings API for ", nrow(record_mismatch), " teams:")
  print(record_mismatch %>% select(team, wins, losses, ot_losses, points, api_wins, api_losses, api_ot_losses, api_points, api_gp))
} else {
  message("\n[OK] All 32 team W-L-OTL records and points match the NHL standings API exactly!")
}

# --- 4. Save RDS & JSON Outputs ---
dir.create("data", showWarnings = FALSE)
saveRDS(final_elo, "data/nhl_elo.rds")

Sys.setenv(TZ = "America/Chicago")
updated_timestamp <- format(Sys.time(), "%b %d, %Y %I:%M %p %Z")

nhl_export <- list(
  sport = "NHL",
  seasons = NHL_SEASONS,
  parameters = list(
    k_factor = ELO_K,
    playoff_k_factor = ELO_K_PLAYOFF,
    home_ice_advantage = HOME_ICE_ADV,
    ot_outcome_weight = OT_OUTCOME,
    so_outcome_weight = SO_OUTCOME,
    use_mov = USE_MOV,
    offseason_regression = OFFSEASON_REG,
    starting_elo = ELO_START,
    mean_elo = primary_res$metrics$mean_elo
  ),
  metrics = primary_res$metrics,
  updated_at = updated_timestamp,
  last_game_date = as.character(primary_res$last_game_date),
  total_teams = nrow(final_elo),
  teams = final_elo %>%
    transmute(
      rank = as.integer(rank),
      team_name = team_name,
      team_abbr = team,
      division = division,
      team_logo_espn = team_logo_espn,
      team_logo_nhl = team_logo_nhl,
      team_color = team_color,
      rating = as.numeric(rating),
      daily_change = as.numeric(daily_change),
      wins = as.integer(wins),
      losses = as.integer(losses),
      ot_losses = as.integer(ot_losses),
      points = as.integer(points),
      record = record
    )
)

write_json(nhl_export, "data/nhl.json", pretty = TRUE, auto_unbox = TRUE)
message("Wrote data/nhl.json successfully.")

# Export current-season history JSON for interactive Chart.js
cur_season <- max(primary_res$history$season)
cur_hist <- primary_res$history %>% filter(season == cur_season)
all_dates <- sort(unique(cur_hist$date))
formatted_dates <- format(all_dates, "%Y-%m-%d")
display_dates <- format(all_dates, "%b %d")

teams_list <- list()
for (i in seq_len(nrow(final_elo))) {
  abbr <- final_elo$team[i]
  tm_hist <- cur_hist %>% filter(team == abbr) %>% arrange(date)
  ratings_vec <- rep(NA_real_, length(all_dates))
  match_idx <- match(tm_hist$date, all_dates)
  ratings_vec[match_idx] <- round(as.numeric(tm_hist$rating), 1)
  for (idx in seq_along(ratings_vec)) {
    if (is.na(ratings_vec[idx]) && idx > 1) ratings_vec[idx] <- ratings_vec[idx - 1]
  }
  teams_list[[abbr]] <- list(
    name = final_elo$team_name[i],
    abbr = abbr,
    color = final_elo$team_color[i],
    logo = final_elo$team_logo_espn[i],
    division = final_elo$division[i],
    current_rank = as.integer(final_elo$rank[i]),
    current_rating = as.numeric(final_elo$rating[i]),
    record = final_elo$record[i],
    ratings = ratings_vec
  )
}

history_export <- list(
  sport = "NHL",
  season = cur_season,
  dates = formatted_dates,
  display_dates = display_dates,
  teams = teams_list
)

write_json(history_export, "data/nhl_history.json", pretty = FALSE, auto_unbox = TRUE)
message("Wrote data/nhl_history.json successfully (season ", cur_season, ", ", length(all_dates), " dates).")
