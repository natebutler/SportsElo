# scripts/update_nfl.R
# Computes NFL Elo ratings using nflfastR and exports structured JSON + weekly history + RDS

suppressPackageStartupMessages({
  library(nflfastR)
  library(nflreadr)
  library(dplyr)
  library(jsonlite)
  library(tibble)
})

run_nfl_elo <- function(seasons = c(2025, 2026),
                        k = 30,
                        home_field = 40,
                        regress = 0.45,
                        mean_elo = 1500) {
  
  message("Loading NFL schedules for seasons: ", paste(seasons, collapse = ", "))
  games <- load_schedules(seasons) %>%
    filter(game_type == "REG", !is.na(home_score)) %>%
    select(season, week, home_team, away_team, home_score, away_score) %>%
    arrange(season, week)
  
  teams <- sort(unique(c(games$home_team, games$away_team)))
  elo <- data.frame(
    team = teams, 
    rating = mean_elo,
    wins = 0, 
    losses = 0, 
    ties = 0,
    stringsAsFactors = FALSE
  )
  
  # Track week-by-week historical snapshots for interactive charting
  history_rows <- list()
  snap_idx <- 1
  
  record_snapshot <- function(period_key, display_label, season_val, week_val, rating_df) {
    history_rows[[snap_idx]] <<- data.frame(
      period_key = period_key,
      display_label = display_label,
      season = season_val,
      week = week_val,
      team = rating_df$team,
      rating = round(rating_df$rating, 1),
      wins = rating_df$wins,
      losses = rating_df$losses,
      ties = rating_df$ties,
      stringsAsFactors = FALSE
    )
    snap_idx <<- snap_idx + 1
  }
  
  sorted_seasons <- sort(unique(games$season))
  prev_week_ratings <- setNames(rep(mean_elo, length(teams)), teams)
  
  # Record initial baseline prior to first season
  first_season <- min(sorted_seasons)
  record_snapshot(
    period_key = paste0(first_season, "-S"),
    display_label = paste0(first_season, " Start"),
    season_val = first_season,
    week_val = 0,
    rating_df = elo
  )
  
  for (s in sorted_seasons) {
    # Reset season records
    elo$wins <- 0
    elo$losses <- 0
    elo$ties <- 0
    
    # Offseason regression toward mean for multi-year tracking
    if (s != first_season) {
      elo$rating <- elo$rating + regress * (mean_elo - elo$rating)
      record_snapshot(
        period_key = paste0(s, "-S"),
        display_label = paste0(s, " Start"),
        season_val = s,
        week_val = 0,
        rating_df = elo
      )
      prev_week_ratings <- setNames(elo$rating, elo$team)
    }
    
    season_games <- games %>% filter(season == s)
    
    for (w in sort(unique(season_games$week))) {
      week_games <- season_games %>% filter(week == w)
      prev_week_ratings <- setNames(elo$rating, elo$team)
      
      for (i in seq_len(nrow(week_games))) {
        h <- which(elo$team == week_games$home_team[i])
        a <- which(elo$team == week_games$away_team[i])
        
        home_pts <- week_games$home_score[i]
        away_pts <- week_games$away_score[i]
        
        home_result <- if (home_pts > away_pts) 1 else if (home_pts < away_pts) 0 else 0.5
        
        expected_home <- 1 / (1 + 10^((elo$rating[a] - (elo$rating[h] + home_field)) / 400))
        
        elo$rating[h] <- elo$rating[h] + k * (home_result - expected_home)
        elo$rating[a] <- elo$rating[a] + k * ((1 - home_result) - (1 - expected_home))
        
        # Update records
        if (home_result == 1) {
          elo$wins[h]   <- elo$wins[h] + 1
          elo$losses[a] <- elo$losses[a] + 1
        } else if (home_result == 0) {
          elo$losses[h] <- elo$losses[h] + 1
          elo$wins[a]   <- elo$wins[a] + 1
        } else {
          elo$ties[h] <- elo$ties[h] + 1
          elo$ties[a] <- elo$ties[a] + 1
        }
      }
      
      # Snapshot at the end of every completed week
      record_snapshot(
        period_key = sprintf("%d-W%02d", s, w),
        display_label = sprintf("%d Wk %d", s, w),
        season_val = s,
        week_val = w,
        rating_df = elo
      )
    }
  }
  
  elo$weekly_change <- round(elo$rating - prev_week_ratings[elo$team], 1)
  
  elo_res <- elo %>%
    mutate(record = ifelse(ties > 0,
                           paste0(wins, "-", losses, "-", ties),
                           paste0(wins, "-", losses))) %>%
    select(team, rating, weekly_change, record, wins, losses, ties) %>%
    arrange(desc(rating))
  
  history_df <- bind_rows(history_rows)
  
  return(list(final = elo_res, history = history_df))
}

# --- Execution ---
message("Updating NFL Elo Ratings...")
nfl_seasons <- c(2025, 2026)
nfl_results <- run_nfl_elo(seasons = nfl_seasons, k = 30, regress = 0.45, home_field = 40)
final_elo <- nfl_results$final
history_df <- nfl_results$history

# Save RDS backup (keep data/nfl_elo.rds format unchanged for compatibility)
saveRDS(final_elo, "data/nfl_elo.rds")

# Join with official NFL team branding, logos & divisions
message("Fetching NFL logos & team information...")
team_logos <- load_teams() %>%
  select(team_abbr, team_name, team_logo_espn, team_color, team_division)

# Fallback division lookup in case of abbreviation differences
nfl_divisions <- list(
  "BUF" = "AFC East", "MIA" = "AFC East", "NE" = "AFC East", "NYJ" = "AFC East",
  "BAL" = "AFC North", "CIN" = "AFC North", "CLE" = "AFC North", "PIT" = "AFC North",
  "HOU" = "AFC South", "IND" = "AFC South", "JAX" = "AFC South", "TEN" = "AFC South",
  "DEN" = "AFC West", "KC" = "AFC West", "LV" = "AFC West", "LAC" = "AFC West",
  "DAL" = "NFC East", "NYG" = "NFC East", "PHI" = "NFC East", "WAS" = "NFC East", "WSH" = "NFC East",
  "CHI" = "NFC North", "DET" = "NFC North", "GB" = "NFC North", "MIN" = "NFC North",
  "ATL" = "NFC South", "CAR" = "NFC South", "NO" = "NFC South", "TB" = "NFC South",
  "ARI" = "NFC West", "LA" = "NFC West", "LAR" = "NFC West", "SF" = "NFC West", "SEA" = "NFC West"
)

elo_table <- final_elo %>%
  mutate(rank = row_number()) %>%
  left_join(team_logos, by = c("team" = "team_abbr"))

Sys.setenv(TZ = "America/Chicago")
updated_timestamp <- format(Sys.time(), "%b %d, %Y %I:%M %p %Z")

nfl_export <- list(
  sport = "NFL",
  seasons = nfl_seasons,
  updated_at = updated_timestamp,
  total_teams = nrow(elo_table),
  teams = elo_table %>%
    transmute(
      rank = as.integer(rank),
      team_name = coalesce(team_name, team),
      team_abbr = team,
      team_logo_espn = team_logo_espn,
      team_color = coalesce(team_color, "#013369"),
      rating = round(rating, 1),
      weekly_change = round(weekly_change, 1),
      wins = as.integer(wins),
      losses = as.integer(losses),
      ties = as.integer(ties),
      record = record
    )
)

write_json(nfl_export, "data/nfl.json", pretty = TRUE, auto_unbox = TRUE)
message("Wrote data/nfl.json successfully.")

# Export current-season week-by-week time-series history for interactive Chart.js
# (Ratings are still computed across all configured seasons for multi-year regression.)
message("Exporting data/nfl_history.json for interactive visualization (current season only)...")
current_season <- max(history_df$season, na.rm = TRUE)
current_history_df <- history_df %>%
  filter(season == current_season)

period_meta <- current_history_df %>%
  distinct(period_key, display_label, season, week) %>%
  arrange(season, week)

period_keys <- period_meta$period_key
display_dates <- period_meta$display_label

teams_list <- list()
for (i in seq_len(nrow(elo_table))) {
  abbr <- elo_table$team[i]
  tm_name <- ifelse(is.na(elo_table$team_name[i]), abbr, elo_table$team_name[i])
  
  tm_history <- current_history_df %>%
    filter(team == abbr) %>%
    select(period_key, rating)
  
  ratings_vec <- rep(NA_real_, length(period_keys))
  match_idx <- match(tm_history$period_key, period_keys)
  ratings_vec[match_idx] <- round(as.numeric(tm_history$rating), 1)
  
  # Carry forward through bye weeks or missing entries
  for (idx in seq_along(ratings_vec)) {
    if (is.na(ratings_vec[idx]) && idx > 1) {
      ratings_vec[idx] <- ratings_vec[idx - 1]
    }
  }
  
  div_val <- elo_table$team_division[i]
  if (is.na(div_val) || div_val == "") {
    div_val <- nfl_divisions[[abbr]]
  }
  if (is.null(div_val) || is.na(div_val)) div_val <- "NFL"
  
  teams_list[[abbr]] <- list(
    name = tm_name,
    abbr = abbr,
    color = ifelse(is.na(elo_table$team_color[i]), "#013369", elo_table$team_color[i]),
    logo = elo_table$team_logo_espn[i],
    division = div_val,
    current_rank = as.integer(elo_table$rank[i]),
    current_rating = round(as.numeric(elo_table$rating[i]), 1),
    record = elo_table$record[i],
    ratings = ratings_vec
  )
}

history_export <- list(
  sport = "NFL",
  season = as.integer(current_season),
  dates = period_keys,
  display_dates = display_dates,
  teams = teams_list
)

write_json(history_export, "data/nfl_history.json", pretty = FALSE, auto_unbox = TRUE)
message("Wrote data/nfl_history.json successfully (season ", current_season, ", ", length(period_keys), " periods, ", nrow(elo_table), " teams).")
