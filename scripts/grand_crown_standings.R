source("scripts/database.R")

library(dplyr)

# Competition configuration
CROWN_SEASONS <- 2026:2031
DOUBLE_POINTS_SEASON <- 2031L

# Core factor scoring
WIN_MULTIPLIER <- 1.75
POINTS_MULTIPLIER <- 0.015
ALL_PLAY_MULTIPLIER <- 0.15

FINISH_POINTS <- c(
  "1"  = 14,
  "2"  = 10,
  "3"  = 8,
  "4"  = 6,
  "5"  = 3,
  "6"  = 0,
  "7"  = -2,
  "8"  = -5,
  "9"  = -7,
  "10" = -9,
  "11" = -12
)

# Bonus scoring
PLAYOFF_STREAK_POINTS <- c(1, 2, 3, 5, 7, 10)
GRAND_SLAM_POINTS <- 4
CONSOLATION_CHAMP_POINTS <- 2
CROWN_WEEK_WIN_POINTS <- 1

# Crown Challenge participation
CROWN_CHALLENGES <- data.frame(
  season = 2026L,
  accepted = FALSE
)

# Retrieve source data
crown_data <- with_database(function(con) {
  list(
    owners = DBI::dbReadTable(con, "mappings_owners"),
    teams = DBI::dbReadTable(con, "mappings_teams"),
    weeks = DBI::dbReadTable(con, "mappings_weeks"),
    matchups = DBI::dbReadTable(con, "weekly_matchups"),
    results = DBI::dbReadTable(con, "weekly_results"),
    placements = DBI::dbReadTable(con, "season_final_placement")
  )
})

# Competition team mapping
crown_teams <- crown_data$teams |>
  filter(
    season %in% CROWN_SEASONS
  ) |>
  left_join(
    crown_data$owners |>
      select(
        owner_id,
        owner_first_name,
        owner_last_name,
        owner_name,
        owner_type
      ),
    by = "owner_id",
    relationship = "many-to-one"
  ) |>
  arrange(season, owner_id)

stopifnot(!anyNA(crown_teams$owner_type))

# Competition weekly results
crown_results <- crown_data$results |>
  inner_join(
    crown_data$matchups |>
      select(game_id, week_id, elimination_game, frb),
    by = "game_id",
    relationship = "many-to-one"
  ) |>
  inner_join(
    crown_data$weeks |>
      filter(season %in% CROWN_SEASONS) |>
      select(week_id, season, week, reg_po),
    by = "week_id",
    relationship = "many-to-one"
  ) |>
  left_join(
    crown_teams |>
      select(team_id, season, owner_id, owner_name, owner_type),
    by = c("team_id", "season"),
    relationship = "many-to-one"
  ) |>
  arrange(season, week, owner_id)

stopifnot(!anyNA(crown_results$owner_id))

# Core factor: Wins
crown_wins <- crown_results |>
  filter(
    owner_type == "human",
    reg_po == "Regular Season"
  ) |>
  summarise(
    games_played = n(),
    wins = sum(result),
    .by = c(season, owner_id)
  ) |>
  mutate(
    league_avg_wins = mean(wins),
    wins_above_avg = wins - league_avg_wins,
    win_points = wins_above_avg * WIN_MULTIPLIER * if_else(season == DOUBLE_POINTS_SEASON, 2, 1),
    .by = season
  )

stopifnot(
  all(
    crown_wins |>
      summarise(
        equal_games = n_distinct(games_played) == 1L,
        .by = season
      ) |>
      pull(equal_games)
  )
)

# Core factor: Points Scored
crown_points <- crown_results |>
  filter(
    owner_type == "human"
  ) |>
  summarise(
    games_played = n(),
    points_scored = sum(score),
    .by = c(season, owner_id)
  ) |>
  mutate(
    points_per_game = points_scored / games_played,
    max_games_played = max(games_played),
    adjusted_points = points_per_game * max_games_played,
    league_avg_points = mean(adjusted_points),
    points_above_avg = adjusted_points - league_avg_points,
    scoring_points = points_above_avg * POINTS_MULTIPLIER * if_else(season == DOUBLE_POINTS_SEASON, 2, 1),
    .by = season
  )

# Core factor: All-Play Record
crown_all_play <- crown_results |>
  filter(
    owner_type == "human",
    reg_po == "Regular Season"
  ) |>
  summarise(
    games_played = n(),
    all_play_wins = sum(all_play_wins),
    all_play_losses = sum(all_play_losses),
    all_play_ties = sum(all_play_ties),
    .by = c(season, owner_id)
  ) |>
  mutate(
    adjusted_all_play_wins = all_play_wins + 0.5 * all_play_ties,
    league_avg_all_play_wins = mean(adjusted_all_play_wins),
    all_play_wins_above_avg = adjusted_all_play_wins - league_avg_all_play_wins,
    all_play_points = all_play_wins_above_avg * ALL_PLAY_MULTIPLIER * if_else(season == DOUBLE_POINTS_SEASON, 2, 1),
    .by = season
  )

stopifnot(
  all(
    crown_all_play |>
      summarise(
        equal_games = n_distinct(games_played) == 1L,
        .by = season
      ) |>
      pull(equal_games)
  )
)

# Core factor: Season Finishes
calculate_finish_points <- function(place, n_tied = 1L) {
  
  occupied_places <- place + seq_len(n_tied) - 1L
  
  points <- FINISH_POINTS[as.character(occupied_places)]
  
  if (anyNA(points)) {
    stop(
      "invalid_finish_placement",
      call. = FALSE
    )
  }
  
  mean(points)
}

crown_finishes <- crown_teams |>
  filter(
    owner_type == "human"
  ) |>
  select(
    season, owner_id, team_id
  ) |>
  left_join(
    crown_data$placements |>
      select(team_id, place),
    by = "team_id",
    relationship = "one-to-one"
  ) |>
  mutate(
    season_complete = all(!is.na(place)),
    .by = season
  ) |>
  mutate(
    place = if_else(season_complete, place, NA_integer_)
  ) |>
  mutate(
    n_tied = if_else(is.na(place), NA_integer_, n()),
    finish_points = if (is.na(first(place))) {
      0
    } else {
      calculate_finish_points(first(place), n())
    },
    .by = c(season, place)
  ) |>
  mutate(
    finish_points = finish_points * if_else(season == DOUBLE_POINTS_SEASON, 2, 1)
  )

# Regular-season completion
crown_regular_season <- crown_data$weeks |>
  filter(
    season %in% CROWN_SEASONS,
    reg_po == "Regular Season"
  ) |>
  select(
    season, week
  ) |>
  inner_join(
    crown_teams |>
      summarise(expected_teams = n_distinct(team_id), .by = season),
    by = "season",
    relationship = "many-to-one"
  ) |>
  left_join(
    crown_results |>
      filter(
        reg_po == "Regular Season",
        !is.na(score),
        result %in% c(0, 0.5, 1)
      ) |>
      summarise(
        recorded_results = n(),
        recorded_teams = n_distinct(team_id),
        .by = c(season, week)
      ),
    by = c("season", "week"),
    relationship = "one-to-one"
  ) |>
  mutate(
    recorded_results = coalesce(recorded_results, 0L),
    recorded_teams = coalesce(recorded_teams, 0L),
    week_complete = (recorded_results == expected_teams) & (recorded_teams == expected_teams)
  ) |>
  summarise(
    regular_season_weeks = n(),
    completed_weeks = sum(week_complete),
    regular_season_complete = all(week_complete),
    .by = season
  )

# Postseason opening round
crown_opening_round <- crown_data$weeks |>
  filter(
    season %in% CROWN_SEASONS,
    reg_po == "Postseason"
  ) |>
  filter(
    week == min(week),
    .by = season
  ) |>
  inner_join(
    crown_data$matchups,
    by = "week_id",
    relationship = "one-to-many"
  )

# Playoff qualification
crown_opening_participants <- crown_opening_round |>
  reframe(
    team_id = c(team_1_id, team_2_id, team_3_id),
    .by = c(season, game_id, elimination_game, frb)
  ) |>
  filter(
    !is.na(team_id)
  ) |>
  mutate(
    opening_round_qualified = elimination_game | coalesce(frb, FALSE)
  )

stopifnot(
  !anyNA(crown_opening_participants$elimination_game),
  !anyDuplicated(crown_opening_participants[c("season", "team_id")]),
  nrow(
    anti_join(
      crown_opening_participants,
      crown_teams,
      by = c("season", "team_id")
    )
  ) == 0L
)

crown_playoffs <- crown_teams |>
  filter(
    owner_type == "human"
  ) |>
  select(
    season, owner_id, team_id
  ) |>
  left_join(
    crown_opening_participants |>
      select(season, team_id, opening_round_qualified),
    by = c("season", "team_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_regular_season |>
      select(season, regular_season_complete),
    by = "season",
    relationship = "many-to-one"
  ) |>
  mutate(
    qualification_known = coalesce(regular_season_complete, FALSE) &
      all(!is.na(opening_round_qualified)),
    .by = season
  ) |>
  mutate(
    playoff_qualified = if_else(
      qualification_known,
      opening_round_qualified,
      NA
    )
  )

# Bonus: Playoff Streak
calculate_playoff_streak <- function(qualified) {
  streaks <- rep(NA_integer_, length(qualified))
  current_streak <- 0L
  
  for (i in seq_along(qualified)) {
    if (is.na(qualified[i])) {
      next
    }
    
    if (qualified[i]) {
      current_streak <- current_streak + 1L
    } else {
      current_streak <- 0L
    }
    
    streaks[i] <- current_streak
  }
  
  streaks
}

crown_playoff_streak <- crown_playoffs |>
  select(
    season, owner_id, playoff_qualified
  ) |>
  arrange(owner_id, season) |>
  mutate(
    playoff_streak = calculate_playoff_streak(playoff_qualified),
    .by = owner_id
  ) |>
  mutate(
    playoff_streak_points = c(0, PLAYOFF_STREAK_POINTS)[
      coalesce(playoff_streak, 0L) + 1L
    ]
  )

# Bonus: Grand Slam
crown_grand_slam <- crown_finishes |>
  select(
    season, owner_id, place, season_complete
  ) |>
  left_join(
    crown_wins |>
      select(season, owner_id, wins),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_points |>
      select(season, owner_id, adjusted_points),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_all_play |>
      select(season, owner_id, adjusted_all_play_wins),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  mutate(
    wins_leader = wins == max(wins),
    points_leader = near(adjusted_points, max(adjusted_points)),
    all_play_leader = adjusted_all_play_wins == max(adjusted_all_play_wins),
    top_two_finish = if_else(season_complete, place <= 2L, NA),
    .by = season
  ) |>
  mutate(
    grand_slam = season_complete &
      wins_leader &
      points_leader &
      all_play_leader &
      top_two_finish,
    grand_slam_points = if_else(grand_slam, GRAND_SLAM_POINTS, 0)
  )

# Bonus: Consolidation Championship
crown_consolation <- crown_finishes |>
  select(
    season, owner_id, place, season_complete
  ) |>
  mutate(
    consolation_champion = if_else(
      season_complete,
      place == 5L,
      NA
    ),
    consolation_points = if_else(
      coalesce(consolation_champion, FALSE),
      CONSOLATION_CHAMP_POINTS,
      0
    )
  )

# Bonus: Crown Week
crown_week_schedule <- crown_data$weeks |>
  filter(
    season %in% CROWN_SEASONS,
    reg_po == "Regular Season"
  ) |>
  filter(
    week == nth(sort(week, decreasing = TRUE), 8L),
    .by = season
  ) |>
  select(
    season, week, week_id
  ) |>
  inner_join(
    crown_data$matchups,
    by = "week_id",
    relationship = "one-to-many"
  ) |>
  mutate(
    ghost_matchup =
      team_1_id %in% crown_teams$team_id[crown_teams$owner_type == "ghost"] |
      team_2_id %in% crown_teams$team_id[crown_teams$owner_type == "ghost"] |
      team_3_id %in% crown_teams$team_id[crown_teams$owner_type == "ghost"]
  ) |>
  left_join(
    CROWN_CHALLENGES,
    by = "season",
    relationship = "many-to-one"
  ) |>
  mutate(
    crown_week_eligible = !ghost_matchup | accepted
  )

crown_week <- crown_teams |>
  filter(
    owner_type == "human"
  ) |>
  select(
    season, owner_id
  ) |>
  left_join(
    crown_results |>
      filter(owner_type == "human") |>
      inner_join(
        crown_week_schedule |>
          select(game_id, crown_week_eligible),
        by = "game_id",
        relationship = "many-to-one"
      ) |>
      select(season, owner_id, result, crown_week_eligible),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  mutate(
    crown_week_wins = as.integer(crown_week_eligible %in% TRUE & result %in% 1),
    crown_week_losses = as.integer(crown_week_eligible %in% TRUE & result %in% 0),
    crown_week_ties = as.integer(crown_week_eligible %in% TRUE & result %in% 0.5),
    crown_week_points = crown_week_wins * CROWN_WEEK_WIN_POINTS
  )

# Combine season-level scoring
crown_season_scores <- crown_finishes |>
  select(
    season, owner_id, place, season_complete, finish_points
  ) |>
  semi_join(
    crown_results |> distinct(season),
    by = "season"
  ) |>
  left_join(
    crown_wins |>
      select(season, owner_id, wins, wins_above_avg, win_points),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_points |>
      select(season, owner_id, adjusted_points, points_above_avg, scoring_points),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_all_play |>
      select(season, owner_id, adjusted_all_play_wins, all_play_wins_above_avg, all_play_points),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_playoff_streak |>
      select(season, owner_id, playoff_qualified, playoff_streak, playoff_streak_points),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_grand_slam |>
      select(
        season,
        owner_id,
        wins_leader,
        points_leader,
        all_play_leader,
        top_two_finish,
        grand_slam,
        grand_slam_points
      ),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_consolation |>
      select(season, owner_id, consolation_champion, consolation_points),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  left_join(
    crown_week |>
      select(
        season,
        owner_id,
        crown_week_wins,
        crown_week_losses,
        crown_week_ties,
        crown_week_points
      ),
    by = c("season", "owner_id"),
    relationship = "one-to-one"
  ) |>
  mutate(
    core_points = win_points + scoring_points + all_play_points + finish_points,
    bonus_points = playoff_streak_points + grand_slam_points + consolation_points + crown_week_points,
    total_points = core_points + bonus_points
  )

stopifnot(!anyNA(crown_season_scores$total_points))

# Cumulative Grand Crown standings
crown_standings <- crown_season_scores |>
  summarise(
    wins_above_avg = sum(wins_above_avg),
    points_above_avg = sum(points_above_avg),
    all_play_wins_above_avg = sum(all_play_wins_above_avg),
    win_points = sum(win_points),
    scoring_points = sum(scoring_points),
    all_play_points = sum(all_play_points),
    finish_points = sum(finish_points),
    playoff_streak_points = sum(playoff_streak_points),
    grand_slam_points = sum(grand_slam_points),
    consolation_points = sum(consolation_points),
    crown_week_points = sum(crown_week_points),
    crown_week_wins = sum(crown_week_wins),
    crown_week_losses = sum(crown_week_losses),
    crown_week_ties = sum(crown_week_ties),
    core_points = sum(core_points),
    bonus_points = sum(bonus_points),
    total_points = sum(total_points),
    .by = owner_id
  ) |>
  left_join(
    crown_data$owners |>
      select(
        owner_id,
        owner_first_name,
        owner_last_name,
        owner_name
      ),
    by = "owner_id",
    relationship = "one-to-one"
  ) |>
  mutate(
    rank = min_rank(desc(total_points)),
    points_behind = max(total_points) - total_points
  ) |>
  arrange(rank, owner_name) |>
  relocate(rank, owner_id, owner_first_name, owner_last_name, owner_name)

# Scoring integrity validation
crown_validation <- crown_season_scores |>
  summarise(
    wins_balanced = near(sum(win_points), 0),
    scoring_balanced = near(sum(scoring_points), 0),
    all_play_balanced = near(sum(all_play_points), 0),
    core_points_valid = all(
      near(core_points, win_points + scoring_points + all_play_points + finish_points)
    ),
    bonus_points_valid = all(
      near(bonus_points, playoff_streak_points + grand_slam_points + consolation_points + crown_week_points)
    ),
    total_points_valid = all(
      near(total_points, core_points + bonus_points)
    ),
    .by = season
  )

stopifnot(
  all(as.matrix(select(crown_validation, -season))),
  near(
    sum(crown_standings$total_points),
    sum(crown_season_scores$total_points)
  )
)

# Display formatting
DISPLAY_DECIMALS <- 3L

format_points <- function(x, signed = FALSE) {
  rounded <- round(x, DISPLAY_DECIMALS)
  rounded[rounded == 0 & !is.na(rounded)] <- 0
  
  formatted <- formatC(
    rounded,
    format = "f",
    digits = DISPLAY_DECIMALS,
    drop0trailing = TRUE
  )
  
  if (signed) {
    formatted <- if_else(
      rounded > 0,
      paste0("+", formatted),
      formatted
    )
  }
  
  formatted
}

# Visualization assets
ASSET_DIR <- Sys.getenv(
  "WOFFL_CROWN_ASSET_DIR",
  unset = "C:/Users/jerem/Documents/Fantasy/2026"
)

LOGO_PATH <- file.path(ASSET_DIR, "grandCrownLogo.png")
HEADSHOT_DIR <- file.path(ASSET_DIR, "headshots")

crown_standings <- crown_standings |>
  mutate(
    headshot_path = file.path(
      HEADSHOT_DIR,
      paste0(owner_first_name, owner_last_name, ".png")
    )
  )

stopifnot(
  file.exists(LOGO_PATH),
  all(file.exists(crown_standings$headshot_path))
)

# Embed image assets
image_data_uri <- function(path) {
  base64enc::dataURI(
    file = path,
    mime = "image/png"
  )
}

crown_logo_uri <- image_data_uri(LOGO_PATH)

crown_standings <- crown_standings |>
  mutate(
    headshot_uri = vapply(
      headshot_path,
      image_data_uri,
      FUN.VALUE = character(1)
    )
  )

# Base standings table
crown_table <- crown_standings |>
  select(
    rank,
    owner_name,
    win_points,
    scoring_points,
    all_play_points,
    finish_points,
    playoff_streak_points,
    grand_slam_points,
    consolation_points,
    crown_week_points,
    total_points
  ) |>
  gt::gt() |>
  gt::cols_label(
    rank = "",
    owner_name = "",
    win_points = "WINS",
    scoring_points = "POINTS SCORED",
    all_play_points = gt::html("ALL-PLAY<br>RECORD"),
    finish_points = "SEASON FINISHES",
    playoff_streak_points = "PLAYOFF STREAK",
    grand_slam_points = "GRAND SLAM",
    consolation_points = gt::html("CONSOLIDATION<br>CHAMPIONSHIP"),
    crown_week_points = "CROWN WEEK",
    total_points = "GRAND CROWN POINTS"
  ) |>
  gt::tab_spanner(
    label = gt::html(
      '<span class="crown-group-spanner">CORE FACTORS</span>'
    ),
    id = "core_factors",
    columns = c(
      win_points,
      scoring_points,
      all_play_points,
      finish_points
    )
  ) |>
  gt::tab_spanner(
    label = gt::html(
      '<span class="crown-group-spanner">BONUSES</span>'
    ),
    id = "bonuses",
    columns = c(
      playoff_streak_points,
      grand_slam_points,
      consolation_points,
      crown_week_points
    )
  )

# Grand Crown visual palette
CROWN_COLORS <- c(
  background = "#1D171B",
  masthead = "#350B13",
  owner = "#30252C",
  text = "#F5F2EE",
  muted = "#A69DA5",
  border = "#41373E",
  gold = "#E6BF65",
  wins = "#F4D34F",
  wins_bg = "#302B22",
  scoring = "#F49AB9",
  scoring_bg = "#35252E",
  all_play = "#83C8EF",
  all_play_bg = "#222D36",
  finishes = "#B8DE8C",
  finishes_bg = "#283127",
  bonuses = "#B8AECF"
)

# Foundational table styling
crown_table <- crown_table |>
  gt::tab_options(
    table.background.color = CROWN_COLORS[["background"]],
    table.font.color = CROWN_COLORS[["text"]],
    table.font.names = c("Space Grotesk", "Arial", "sans-serif"),
    table.font.size = gt::px(16),
    table.border.top.style = "none",
    table.border.bottom.style = "none",
    column_labels.background.color = CROWN_COLORS[["background"]],
    column_labels.font.weight = "bold",
    column_labels.border.top.style = "none",
    column_labels.border.bottom.color = CROWN_COLORS[["border"]],
    column_labels.border.bottom.width = gt::px(1),
    table_body.hlines.color = CROWN_COLORS[["border"]],
    table_body.hlines.width = gt::px(1),
    table_body.border.top.style = "none",
    table_body.border.bottom.style = "none",
    data_row.padding = gt::px(6)
  )

# Category header styling
crown_table <- crown_table |>
  gt::tab_style(
    style = list(
      gt::cell_fill(color = CROWN_COLORS[["wins"]]),
      gt::cell_text(color = CROWN_COLORS[["background"]])
    ),
    locations = gt::cells_column_labels(columns = win_points)
  ) |>
  gt::tab_style(
    style = list(
      gt::cell_fill(color = CROWN_COLORS[["scoring"]]),
      gt::cell_text(color = CROWN_COLORS[["background"]])
    ),
    locations = gt::cells_column_labels(columns = scoring_points)
  ) |>
  gt::tab_style(
    style = list(
      gt::cell_fill(color = CROWN_COLORS[["all_play"]]),
      gt::cell_text(color = CROWN_COLORS[["background"]])
    ),
    locations = gt::cells_column_labels(columns = all_play_points)
  ) |>
  gt::tab_style(
    style = list(
      gt::cell_fill(color = CROWN_COLORS[["finishes"]]),
      gt::cell_text(color = CROWN_COLORS[["background"]])
    ),
    locations = gt::cells_column_labels(columns = finish_points)
  ) |>
  gt::tab_style(
    style = list(
      gt::cell_fill(color = CROWN_COLORS[["bonuses"]]),
      gt::cell_text(color = CROWN_COLORS[["background"]])
    ),
    locations = gt::cells_column_labels(
      columns = c(
        playoff_streak_points,
        grand_slam_points,
        consolation_points,
        crown_week_points
      )
    )
  ) |>
  gt::tab_style(
    style = gt::cell_text(
      font = "Space Grotesk",
      weight = 700,
      align = "center",
      v_align = "middle"
    ),
    locations = gt::cells_column_labels()
  ) |>
  gt::opt_css(
    css = "
      .gt_column_spanner_outer {
        vertical-align: middle;
      }
      .gt_column_spanner {
        border-bottom: none;
        vertical-align: middle;
      }
      .crown-group-spanner {
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 12px;
        font-family: Oxanium;
        font-size: 16px;
        font-weight: 700;
        letter-spacing: 2px;
      }
      .crown-group-spanner::before,
      .crown-group-spanner::after {
        content: '';
        flex: 1;
        border-top: 1px solid #65565E;
      }
      .gt_col_heading {
        text-transform: uppercase;
        letter-spacing: 0.6px;
        text-align: center;
        vertical-align: middle;
        height: 52px;
        padding: 8px 6px;
        white-space: normal;
      }
    "
  )

# Core factor cell renderer
render_core_cell <- function(raw_value, crown_points, max_abs, color, metric_label) {
  bar_width <- if (max_abs == 0) {
    0
  } else {
    50 * abs(raw_value) / max_abs
  }
  
  bar_left <- if (raw_value < 0) {
    50 - bar_width
  } else {
    50
  }
  
  sprintf(
    paste0(
      '<div style="min-width:110px;text-align:center;padding:6px;">',
      '<div style="font-family:Space Grotesk;font-size:15px;white-space:nowrap;">%s %s</div>',
      '<div style="position:relative;height:8px;background:rgba(255,255,255,0.08);margin:8px 0;">',
      '<div style="position:absolute;left:%f%%;width:%f%%;height:100%%;background:%s;"></div>',
      '<div style="position:absolute;left:50%%;top:-3px;height:14px;width:1px;background:#D4CED2;"></div>',
      '</div>',
      '<div style="font-family:Oxanium;font-size:26px;font-weight:700;">%s</div>',
      '</div>'
    ),
    format_points(round(raw_value, 1), signed = TRUE),
    metric_label,
    bar_left,
    bar_width,
    color,
    format_points(crown_points, signed = TRUE)
  )
}

# Core factor bar scales
wins_max_abs <- max(abs(crown_standings$wins_above_avg))
scoring_max_abs <- max(abs(crown_standings$points_above_avg))
all_play_max_abs <- max(abs(crown_standings$all_play_wins_above_avg))

# Apply custom core factor cells
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = win_points),
    fn = function(x) {
      mapply(
        render_core_cell,
        raw_value = crown_standings$wins_above_avg,
        crown_points = crown_standings$win_points,
        MoreArgs = list(
          max_abs = wins_max_abs,
          color = CROWN_COLORS[["wins"]],
          metric_label = "WALA"
        ),
        USE.NAMES = FALSE
      )
    }
  ) |>
  gt::text_transform(
    locations = gt::cells_body(columns = scoring_points),
    fn = function(x) {
      mapply(
        render_core_cell,
        raw_value = crown_standings$points_above_avg,
        crown_points = crown_standings$scoring_points,
        MoreArgs = list(
          max_abs = scoring_max_abs,
          color = CROWN_COLORS[["scoring"]],
          metric_label = "PALA"
        ),
        USE.NAMES = FALSE
      )
    }
  ) |>
  gt::text_transform(
    locations = gt::cells_body(columns = all_play_points),
    fn = function(x) {
      mapply(
        render_core_cell,
        raw_value = crown_standings$all_play_wins_above_avg,
        crown_points = crown_standings$all_play_points,
        MoreArgs = list(
          max_abs = all_play_max_abs,
          color = CROWN_COLORS[["all_play"]],
          metric_label = "APALA"
        ),
        USE.NAMES = FALSE
      )
    }
  ) |>
  gt::tab_style(
    style = gt::cell_fill(color = CROWN_COLORS[["wins_bg"]]),
    locations = gt::cells_body(columns = win_points)
  ) |>
  gt::tab_style(
    style = gt::cell_fill(color = CROWN_COLORS[["scoring_bg"]]),
    locations = gt::cells_body(columns = scoring_points)
  ) |>
  gt::tab_style(
    style = gt::cell_fill(color = CROWN_COLORS[["all_play_bg"]]),
    locations = gt::cells_body(columns = all_play_points)
  )

# Placement color treatments
PLACEMENT_BACKGROUNDS <- c(
  "1" = "linear-gradient(135deg,#8D681D 0%,#F6DD91 45%,#B68A32 100%)",
  "2" = "linear-gradient(135deg,#747C85 0%,#E8EDF2 45%,#9EA7B0 100%)",
  "3" = "linear-gradient(135deg,#81502E 0%,#E4AB80 45%,#A46438 100%)",
  "4" = "#515B60",
  "5" = "#515B60",
  "6" = "#515B60",
  "7" = "#515B60",
  "8" = "#515B60",
  "9" = "#604D32",
  "10" = "#4D3B27",
  "11" = "#392B1C"
)

# Individual placement tile renderer
render_placement_tile <- function(place) {
  if (is.na(place)) {
    background <- CROWN_COLORS[["finishes_bg"]]
    border <- "#687565"
    text_color <- CROWN_COLORS[["text"]]
    label <- ""
  } else {
    background <- PLACEMENT_BACKGROUNDS[[as.character(place)]]
    border <- "rgba(255,255,255,0.15)"
    text_color <- if (place <= 3L) "#241B13" else "#FFFFFF"
    label <- as.character(place)
  }
  
  sprintf(
    paste0(
      '<div style="width:24px;height:24px;box-sizing:border-box;',
      'display:flex;align-items:center;justify-content:center;',
      'border-radius:5px;border:1px solid %s;',
      'background:%s;color:%s;',
      'font-family:Oxanium;font-size:16px;font-weight:700;">',
      '%s</div>'
    ),
    border,
    background,
    text_color,
    label
  )
}

# Season Finishes cell renderer
render_finishes_cell <- function(owner_id, finish_points) {
  owner_finishes <- crown_season_scores |>
    filter(.data$owner_id == .env$owner_id)
  
  placements <- owner_finishes$place[
    match(CROWN_SEASONS, owner_finishes$season)
  ]
  
  tiles <- vapply(
    placements,
    render_placement_tile,
    FUN.VALUE = character(1)
  )
  
  sprintf(
    paste0(
      '<div style="min-width:170px;text-align:center;padding:6px;">',
      '<div style="display:flex;justify-content:center;gap:4px;margin:8px 0;">',
      '%s',
      '</div>',
      '<div style="font-family:Oxanium;font-size:26px;font-weight:700;">',
      '%s',
      '</div>',
      '</div>'
    ),
    paste0(tiles, collapse = ""),
    format_points(finish_points, signed = TRUE)
  )
}

# Apply Season Finishes cells
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = finish_points),
    fn = function(x) {
      mapply(
        render_finishes_cell,
        owner_id = crown_standings$owner_id,
        finish_points = crown_standings$finish_points,
        USE.NAMES = FALSE
      )
    }
  ) |>
  gt::tab_style(
    style = gt::cell_fill(color = CROWN_COLORS[["finishes_bg"]]),
    locations = gt::cells_body(columns = finish_points)
  )

# Playoff Streak circle renderer
render_playoff_circle <- function(qualified, points) {
  if (is.na(qualified)) {
    background <- CROWN_COLORS[["background"]]
    border <- "#69616D"
    label <- ""
  } else if (qualified) {
    background <- "#427D50"
    border <- background
    label <- format_points(points)
  } else {
    background <- "#963E49"
    border <- background
    label <- "&#215;"
  }
  
  sprintf(
    paste0(
      '<div style="position:relative;z-index:1;',
      'width:24px;height:24px;box-sizing:border-box;',
      'display:flex;align-items:center;justify-content:center;',
      'border-radius:50%%;border:1px solid %s;',
      'background:%s;color:#FFFFFF;',
      'font-family:Oxanium;font-size:15px;font-weight:700;">',
      '%s</div>'
    ),
    border,
    background,
    label
  )
}

# Playoff Streak cell renderer
render_playoff_streak_cell <- function(owner_id, streak_points) {
  owner_playoffs <- crown_season_scores |>
    filter(.data$owner_id == .env$owner_id)
  
  season_index <- match(CROWN_SEASONS, owner_playoffs$season)
  
  qualified <- owner_playoffs$playoff_qualified[season_index]
  points <- owner_playoffs$playoff_streak_points[season_index]
  
  circles <- mapply(
    render_playoff_circle,
    qualified = qualified,
    points = points,
    USE.NAMES = FALSE
  )
  
  elements <- vapply(
    seq_along(circles),
    function(i) {
      connector <- ""
      
      if (i > 1L &&
          isTRUE(qualified[i - 1L]) &&
          isTRUE(qualified[i])) {
        connector <- paste0(
          '<div style="position:absolute;right:100%;',
          'top:8px;width:4px;height:8px;',
          'background:#427D50;"></div>'
        )
      }
      
      paste0(
        '<div style="position:relative;flex-shrink:0;">',
        connector,
        circles[i],
        '</div>'
      )
    },
    FUN.VALUE = character(1)
  )
  
  sprintf(
    paste0(
      '<div style="min-width:170px;text-align:center;padding:6px;">',
      '<div style="display:flex;justify-content:center;gap:4px;margin:8px 0;">',
      '%s',
      '</div>',
      '<div style="font-family:Oxanium;font-size:26px;font-weight:700;">',
      '%s',
      '</div>',
      '</div>'
    ),
    paste0(elements, collapse = ""),
    format_points(streak_points, signed = TRUE)
  )
}

# Apply Playoff Streak cells
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = playoff_streak_points),
    fn = function(x) {
      mapply(
        render_playoff_streak_cell,
        owner_id = crown_standings$owner_id,
        streak_points = crown_standings$playoff_streak_points,
        USE.NAMES = FALSE
      )
    }
  )

# Grand Slam season tile renderer
render_grand_slam_tile <- function(
    wins_leader,
    points_leader,
    all_play_leader,
    top_two_finish,
    grand_slam
) {
  if (isTRUE(grand_slam)) {
    return(sprintf(
      paste0(
        '<div style="width:26px;height:26px;',
        'display:flex;align-items:center;justify-content:center;',
        'border-radius:4px;background:%s;',
        'color:#241B13;font-family:Oxanium;',
        'font-size:16px;font-weight:700;">%s</div>'
      ),
      PLACEMENT_BACKGROUNDS[["1"]],
      format_points(GRAND_SLAM_POINTS, signed = TRUE)
    ))
  }
  
  criteria <- c(
    wins_leader,
    points_leader,
    all_play_leader,
    top_two_finish
  )
  
  colors <- CROWN_COLORS[
    c("wins", "scoring", "all_play", "finishes")
  ]
  
  quadrants <- mapply(
    function(criterion, color) {
      background <- if (is.na(criterion)) {
        CROWN_COLORS[["background"]]
      } else if (criterion) {
        color
      } else {
        "#3D363E"
      }
      
      border <- if (is.na(criterion)) {
        "#69616D"
      } else {
        background
      }
      
      sprintf(
        paste0(
          '<div style="width:12px;height:12px;',
          'box-sizing:border-box;border-radius:2px;',
          'background:%s;border:1px solid %s;"></div>'
        ),
        background,
        border
      )
    },
    criterion = criteria,
    color = colors,
    USE.NAMES = FALSE
  )
  
  paste0(
    '<div style="display:grid;grid-template-columns:repeat(2,12px);',
    'grid-template-rows:repeat(2,12px);gap:2px;width:26px;height:26px;">',
    paste0(quadrants, collapse = ""),
    '</div>'
  )
}

# Grand Slam cell renderer
render_grand_slam_cell <- function(owner_id, grand_slam_points) {
  owner_slams <- crown_season_scores |>
    filter(.data$owner_id == .env$owner_id)
  
  season_index <- match(CROWN_SEASONS, owner_slams$season)
  
  tiles <- mapply(
    render_grand_slam_tile,
    wins_leader = owner_slams$wins_leader[season_index],
    points_leader = owner_slams$points_leader[season_index],
    all_play_leader = owner_slams$all_play_leader[season_index],
    top_two_finish = owner_slams$top_two_finish[season_index],
    grand_slam = owner_slams$grand_slam[season_index],
    USE.NAMES = FALSE
  )
  
  sprintf(
    paste0(
      '<div style="min-width:180px;text-align:center;padding:6px;">',
      '<div style="display:flex;justify-content:center;gap:4px;margin:8px 0;">',
      '%s',
      '</div>',
      '<div style="font-family:Oxanium;font-size:26px;font-weight:700;">',
      '%s',
      '</div>',
      '</div>'
    ),
    paste0(tiles, collapse = ""),
    format_points(grand_slam_points, signed = TRUE)
  )
}

# Apply Grand Slam cells
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = grand_slam_points),
    fn = function(x) {
      mapply(
        render_grand_slam_cell,
        owner_id = crown_standings$owner_id,
        grand_slam_points = crown_standings$grand_slam_points,
        USE.NAMES = FALSE
      )
    }
  )

# Consolidation Championship cell renderer
render_consolation_cell <- function(owner_id, consolation_points) {
  championship_years <- crown_season_scores |>
    filter(
      .data$owner_id == .env$owner_id,
      consolation_champion
    ) |>
    arrange(season) |>
    pull(season)

  if (length(championship_years) == 0L) {
    banner <- paste0(
      '<div style="flex:1;text-align:center;',
      'color:#A69DA5;">&mdash;</div>'
    )
  } else {
    banner <- paste0(
      '<div style="flex:1;position:relative;min-width:0;',
      'background:#DED3E8;',
      'clip-path:polygon(0 0,100% 0,100% calc(100% - 12px),',
      '50% 100%,0 calc(100% - 12px));',
      'padding:2px;">',
      
      '<div style="background:linear-gradient(135deg,#C9BDD9,',
      CROWN_COLORS[["bonuses"]], ',#9C8CAC);',
      'clip-path:polygon(0 0,100% 0,100% calc(100% - 11px),',
      '50% 100%,0 calc(100% - 11px));',
      'color:#1D171B;text-align:center;',
      'padding:5px 4px 15px;">',
      
      '<div style="font-family:Space Grotesk;',
      'font-size:9px;font-weight:700;',
      'letter-spacing:0.6px;line-height:1.2;">',
      'CONSOLIDATION<br>CHAMP',
      '</div>',
      
      '<div style="height:1px;background:#746580;',
      'margin:4px 15px;"></div>',
      
      '<div style="font-family:Oxanium;',
      'font-size:15px;font-weight:700;">',
      paste(championship_years, collapse = " &middot; "),
      '</div>',
      
      '</div>',
      '</div>'
    )
  }

  sprintf(
    paste0(
      '<div style="min-width:155px;display:flex;',
      'align-items:center;gap:8px;padding:6px;">',
        '%s',
        '<div style="min-width:32px;text-align:right;',
        'font-family:Oxanium;font-size:26px;font-weight:700;',
        'color:%s;">%s</div>',
      '</div>'
    ),
    banner,
    CROWN_COLORS[["text"]],
    format_points(consolation_points, signed = TRUE)
  )
}

# Apply Consolidation Championship cells
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = consolation_points),
    fn = function(x) {
      mapply(
        render_consolation_cell,
        owner_id = crown_standings$owner_id,
        consolation_points = crown_standings$consolation_points,
        USE.NAMES = FALSE
      )
    }
  )

# Crown Week cell renderer
render_crown_week_cell <- function(wins, losses, ties, crown_points) {
  games <- wins + losses + ties
  
  record <- sprintf(
    paste0(
      '<span style="color:#70BA80;">%d</span>',
      '<span style="color:#A69DA5;">&ndash;</span>',
      '<span style="color:#D96D79;">%d</span>'
    ),
    wins,
    losses
  )
  
  if (ties > 0L) {
    record <- paste0(
      record,
      sprintf(
        '<span style="color:#A69DA5;">&ndash;%d</span>',
        ties
      )
    )
  }
  
  segments <- ""
  
  if (games > 0L) {
    segments <- paste0(
      sprintf(
        '<div style="width:%f%%;background:%s;height:100%%;"></div>',
        100 * c(wins, losses, ties) / games,
        c("#427D50", "#963E49", "#85818A")
      ),
      collapse = ""
    )
  }
  
  sprintf(
    paste0(
      '<div style="min-width:110px;text-align:center;padding:6px;">',
      '<div style="font-family:Oxanium;',
      'font-size:20px;font-weight:700;">%s</div>',
      '<div style="display:flex;height:8px;',
      'background:#3D363E;margin:8px 0;">%s</div>',
      '<div style="font-family:Oxanium;',
      'font-size:26px;font-weight:700;',
      'color:%s;">%s</div>',
      '</div>'
    ),
    record,
    segments,
    CROWN_COLORS[["text"]],
    format_points(crown_points, signed = TRUE)
  )
}

# Apply Crown Week cells
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = crown_week_points),
    fn = function(x) {
      mapply(
        render_crown_week_cell,
        wins = crown_standings$crown_week_wins,
        losses = crown_standings$crown_week_losses,
        ties = crown_standings$crown_week_ties,
        crown_points = crown_standings$crown_week_points,
        USE.NAMES = FALSE
      )
    }
  )

# Bonus column separators
crown_table <- crown_table |>
  gt::tab_style(
    style = gt::cell_borders(
      sides = "left",
      color = CROWN_COLORS[["border"]],
      weight = gt::px(1)
    ),
    locations = gt::cells_body(
      columns = c(
        grand_slam_points,
        consolation_points,
        crown_week_points
      )
    )
  ) |>
  gt::tab_style(
    style = gt::cell_borders(
      sides = "left",
      color = "#978DAA",
      weight = gt::px(1)
    ),
    locations = gt::cells_column_labels(
      columns = c(
        grand_slam_points,
        consolation_points,
        crown_week_points
      )
    )
  )

# Integrated rank and owner nameplate
render_owner_cell <- function(rank, first_name, last_name, headshot_uri) {
  
  rank_background <- if (rank <= 3L) {
    PLACEMENT_BACKGROUNDS[[as.character(rank)]]
  } else {
    CROWN_COLORS[["owner"]]
  }
  
  edge_color <- switch(
    as.character(rank),
    "1" = "#C6A15A",
    "2" = "#A9B0B8",
    "3" = "#B78057",
    "#51454D"
  )
  
  rank_text_color <- if (rank <= 3L) {
    "#241B13"
  } else {
    CROWN_COLORS[["text"]]
  }
  
  sprintf(
    paste0(
      '<div style="position:relative;width:324px;height:88px;',
      'text-align:left;overflow:visible;">',
      
      # Main nameplate background
      '<div style="position:absolute;inset:0;',
      'background:linear-gradient(110deg,#40323B,#30252C);',
      'clip-path:polygon(12px 12px,322px 12px,',
      '304px 86px,2px 86px);"></div>',
      
      # Contrasting portrait background
      '<div style="position:absolute;inset:0;',
      'background:#514650;',
      'clip-path:polygon(65px 12px,140px 12px,',
      '120px 86px,45px 86px);"></div>',
      
      # Rank segment
      '<div style="position:absolute;inset:0;',
      'background:%s;',
      'clip-path:polygon(12px 12px,65px 12px,',
      '45px 86px,2px 86px);"></div>',
      
      # Nameplate edging
      '<svg viewBox="0 0 324 88" ',
      'style="position:absolute;inset:0;width:324px;height:88px;">',
      '<path d="M12 12 H322 L304 86 H2 Z" ',
      'fill="none" stroke="%s" stroke-width="1"/>',
      '<path d="M65 12 L45 86" ',
      'fill="none" stroke="%s" stroke-width="1"/>',
      '<path d="M2 86 H304" ',
      'fill="none" stroke="%s" stroke-width="2"/>',
      '</svg>',
      
      # Rank number
      '<div style="position:absolute;left:5px;',
      'top:12px;width:52px;height:74px;',
      'display:flex;align-items:center;justify-content:center;',
      'font-family:Oxanium;font-size:32px;font-weight:700;',
      'color:%s;">%d</div>',
      
      # Headshot
      '<img src="%s" style="position:absolute;',
      'left:51px;bottom:2px;width:88px;height:88px;',
      'object-fit:contain;object-position:bottom center;">',
      
      # Owner name
      '<div style="position:absolute;left:145px;',
      'right:22px;top:49px;transform:translateY(-50%%);">',
      '<div style="font-family:Space Grotesk;',
      'font-size:14px;font-weight:500;',
      'letter-spacing:1.2px;color:#C9BFC6;',
      'text-transform:uppercase;">%s</div>',
      '<div style="font-family:Oxanium;',
      'font-size:24px;font-weight:700;',
      'line-height:1.15;text-transform:uppercase;',
      'white-space:nowrap;">%s</div>',
      '</div>',
      
      '</div>'
    ),
    rank_background,
    edge_color,
    edge_color,
    edge_color,
    rank_text_color,
    rank,
    headshot_uri,
    htmltools::htmlEscape(first_name),
    htmltools::htmlEscape(last_name)
  )
}

# Apply integrated rank and owner nameplates
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = owner_name),
    fn = function(x) {
      mapply(
        render_owner_cell,
        rank = crown_standings$rank,
        first_name = crown_standings$owner_first_name,
        last_name = crown_standings$owner_last_name,
        headshot_uri = crown_standings$headshot_uri,
        USE.NAMES = FALSE
      )
    }
  ) |>
  gt::cols_hide(columns = rank) |>
  gt::cols_align(
    align = "left",
    columns = owner_name
  )

# Grand Crown Points nameplate renderer
render_total_cell <- function(rank, total_points, points_behind) {
  leader <- rank == 1L
  
  background <- if (leader) {
    "linear-gradient(110deg,#514024,#30251C)"
  } else {
    CROWN_COLORS[["owner"]]
  }
  
  edge_color <- if (leader) "#E6BF65" else "#786344"
  score_color <- if (leader) "#F6DD91" else CROWN_COLORS[["text"]]
  label_color <- if (leader) "#E6BF65" else CROWN_COLORS[["muted"]]
  
  label <- if (leader) {
    "CROWN LEADER"
  } else {
    paste(format_points(points_behind), "POINTS BEHIND")
  }
  
  crown_icon <- if (leader) {
    paste0(
      '<svg viewBox="0 0 100 80" ',
      'style="position:absolute;left:25px;top:28px;',
      'width:48px;height:42px;">',
      
      '<defs>',
      '<linearGradient id="leader-crown-gold" ',
      'x1="0%" y1="0%" x2="100%" y2="80%">',
      '<stop offset="0%" stop-color="#AC7624"/>',
      '<stop offset="42%" stop-color="#FFE9A1"/>',
      '<stop offset="65%" stop-color="#D5A343"/>',
      '<stop offset="100%" stop-color="#E6BF65"/>',
      '</linearGradient>',
      '</defs>',
      
      '<path d="M2 21 L28 34 L19 33 L25 47 ',
      'Q42 41 46 23 L41 22 L50 2 L59 22 L54 23 ',
      'Q58 41 75 47 L81 33 L72 34 L98 21 ',
      'L83 63 Q50 45 17 63 Z" ',
      'fill="url(#leader-crown-gold)"/>',
      
      '<path d="M50 12 L54 24 L50 37 L46 24 Z" ',
      'fill="#30251C"/>',
      
      '<path d="M19 67 Q50 50 81 67 ',
      'L79 73 Q50 58 21 73 Z" ',
      'fill="url(#leader-crown-gold)"/>',
      
      '</svg>'
    )
  } else {
    ""
  }
  
  sprintf(
    paste0(
      '<div style="position:relative;width:235px;height:88px;">',
      
      # Angled background
      '<div style="position:absolute;inset:0;',
      'background:%s;',
      'clip-path:polygon(18px 12px,233px 12px,',
      '215px 86px,2px 86px);"></div>',
      
      # Nameplate edging
      '<svg viewBox="0 0 235 88" ',
      'style="position:absolute;inset:0;width:235px;height:88px;">',
      '<path d="M18 12 H233 L215 86 H2 Z" ',
      'fill="none" stroke="%s" stroke-width="1"/>',
      '<path d="M2 86 H215" ',
      'fill="none" stroke="%s" stroke-width="2"/>',
      '</svg>',
      
      # Leader crown
      '%s',
      
      # Score and supporting label
      '<div style="position:absolute;left:%dpx;right:18px;',
      'top:49px;transform:translateY(-50%%);',
      'text-align:center;">',
      
      '<div style="font-family:Oxanium;',
      'font-size:36px;font-weight:700;',
      'line-height:1.05;color:%s;">%s</div>',
      
      '<div style="font-family:Space Grotesk;',
      'font-size:11px;font-weight:600;',
      'letter-spacing:0.7px;margin-top:5px;',
      'color:%s;">%s</div>',
      
      '</div>',
      '</div>'
    ),
    background,
    edge_color,
    edge_color,
    crown_icon,
    if (leader) 64L else 18L,
    score_color,
    format_points(total_points),
    label_color,
    label
  )
}

# Apply Grand Crown Points nameplates
crown_table <- crown_table |>
  gt::text_transform(
    locations = gt::cells_body(columns = total_points),
    fn = function(x) {
      mapply(
        render_total_cell,
        rank = crown_standings$rank,
        total_points = crown_standings$total_points,
        points_behind = crown_standings$points_behind,
        USE.NAMES = FALSE
      )
    }
  ) |>
  gt::tab_spanner(
    label = "",
    id = "total_spanner",
    columns = total_points
  ) |>
  gt::cols_label(
    total_points = "GRAND CROWN POINTS"
  ) |>
  gt::tab_style(
    style = list(
      gt::cell_text(
        color = "#241B13",
        font = "Space Grotesk",
        weight = "bold",
        align = "center"
      ),
      paste0(
        "background:",
        PLACEMENT_BACKGROUNDS[["1"]],
        ";"
      )
    ),
    locations = gt::cells_column_labels(
      columns = total_points
    )
  ) |>
  gt::tab_style(
    style = gt::cell_borders(
      sides = "bottom",
      color = CROWN_COLORS[["background"]],
      weight = gt::px(0)
    ),
    locations = gt::cells_column_spanners(
      spanners = "total_spanner"
    )
  ) |>
  gt::cols_align(
    align = "center",
    columns = total_points
  )

# Grand Crown season timeline
crown_timeline <- data.frame(
    season = CROWN_SEASONS
  ) |>
  left_join(
    crown_finishes |>
      summarise(
        season_complete = all(season_complete),
        .by = season
      ),
    by = "season",
    relationship = "one-to-one"
  ) |>
  mutate(
    season_complete = coalesce(season_complete, FALSE),
    season_started = season %in% crown_results$season,
    status = case_when(
      season_complete ~ "completed",
      season_started ~ "current",
      TRUE ~ "upcoming"
    )
  )

# Season timeline renderer
render_timeline_tile <- function(season, status) {
  background <- switch(
    status,
    completed = "#8B7668",
    current = "#E6BF65",
    upcoming = "transparent"
  )

  text_color <- switch(
    status,
    completed = "#F5F2EE",
    current = "#241B13",
    upcoming = "#B5A2A2"
  )

  border_color <- if (status == "current") {
    "#E6BF65"
  } else {
    "#896B60"
  }

  sprintf(
    paste0(
      '<div style="width:70px;height:48px;',
      'display:flex;align-items:center;justify-content:center;',
      'box-sizing:border-box;background:%s;',
      'color:%s;border:1px solid %s;',
      'font-family:Oxanium;font-size:19px;font-weight:700;">',
      '%d</div>'
    ),
    background,
    text_color,
    border_color,
    season
  )
}

# Masthead renderer
render_masthead <- function() {
  timeline_tiles <- mapply(
    render_timeline_tile,
    season = crown_timeline$season,
    status = crown_timeline$status,
    USE.NAMES = FALSE
  )

  sprintf(
    paste0(
      '<div style="position:relative;overflow:hidden;',
      'display:flex;align-items:center;',
      'background:%s;border-bottom:3px solid #E6BF65;',
      'padding:18px 30px;min-height:150px;',
      'box-sizing:border-box;text-align:left;">',

        # Background crown watermark
        '<svg viewBox="0 0 100 80" ',
        'style="position:absolute;right:80px;top:-130px;',
        'width:520px;height:416px;opacity:0.055;">',
          '<path d="M2 21 L28 34 L19 33 L25 47 ',
          'Q42 41 46 23 L41 22 L50 2 L59 22 L54 23 ',
          'Q58 41 75 47 L81 33 L72 34 L98 21 ',
          'L83 63 Q50 45 17 63 Z" fill="#E6BF65"/>',
          '<path d="M19 67 Q50 50 81 67 ',
          'L79 73 Q50 58 21 73 Z" fill="#E6BF65"/>',
        '</svg>',

        # Grand Crown logo
        '<img src="%s" style="position:relative;',
        'width:130px;height:130px;object-fit:contain;',
        'flex-shrink:0;">',

        # Angled gold separator
        '<div style="position:relative;width:3px;height:110px;',
        'background:linear-gradient(#8D681D,#F6DD91,#B68A32);',
        'transform:skewX(-16deg);margin:0 32px;',
        'flex-shrink:0;"></div>',

        # Title block
        '<div style="position:relative;flex:1;">',

          '<div style="font-family:Space Grotesk;',
          'font-size:16px;font-weight:500;',
          'letter-spacing:2px;color:#D6C4C5;',
          'text-transform:uppercase;">',
            'White Oak Fantasy Football League',
          '</div>',

          '<div style="font-family:Oxanium;',
          'font-size:58px;font-weight:800;',
          'line-height:1.1;letter-spacing:2px;',
          'color:#E6BF65;background:%s;',
          '-webkit-background-clip:text;',
          '-webkit-text-fill-color:transparent;">',
            'GRAND CROWN',
          '</div>',

          '<div style="font-family:Oxanium;',
          'font-size:24px;font-weight:600;',
          'letter-spacing:8px;color:#F5F2EE;">',
            'STANDINGS',
          '</div>',

        '</div>',

        # Season timeline
        '<div style="position:relative;display:flex;',
        'gap:6px;align-items:center;',
        'margin-left:30px;flex-shrink:0;">',
          '%s',
        '</div>',

      '</div>'
    ),
    CROWN_COLORS[["masthead"]],
    crown_logo_uri,
    PLACEMENT_BACKGROUNDS[["1"]],
    paste0(timeline_tiles, collapse = "")
  )
}

# Apply masthead
crown_table <- crown_table |>
  gt::tab_header(
    title = gt::html(render_masthead())
  ) |>
  gt::tab_options(
    heading.background.color = CROWN_COLORS[["masthead"]],
    heading.padding = gt::px(0),
    heading.border.bottom.style = "none"
  )

# Identify the latest completed week
crown_completed_weeks <- crown_data$matchups |>
  inner_join(
    crown_data$weeks |>
      filter(season %in% CROWN_SEASONS) |>
      select(week_id, season, week),
    by = "week_id",
    relationship = "many-to-one"
  ) |>
  filter(!is.na(team_2_id) | !is.na(team_3_id)) |>
  reframe(
    team_id = c(team_1_id, team_2_id, team_3_id),
    .by = c(season, week, game_id)
  ) |>
  filter(!is.na(team_id)) |>
  left_join(
    crown_data$results |>
      select(game_id, team_id, score, result),
    by = c("game_id", "team_id"),
    relationship = "one-to-one"
  ) |>
  summarise(
    week_complete = all(
      !is.na(score) & result %in% c(0, 0.5, 1)
    ),
    .by = c(season, week)
  ) |>
  filter(week_complete) |>
  arrange(desc(season), desc(week))

stopifnot(nrow(crown_completed_weeks) > 0L)

latest_completed_week <- crown_completed_weeks |>
  slice_head(n = 1)

# Dynamic update footer
crown_footer <- sprintf(
  paste0(
    '<div style="font-family:Space Grotesk;',
    'font-size:20px;font-weight:500;',
    'color:#A69DA5;padding:10px 8px;',
    'text-align:center;">',
    'Updated through Week %d &middot; %d Season',
    '</div>'
  ),
  latest_completed_week$week,
  latest_completed_week$season
)

crown_table <- crown_table |>
  gt::tab_source_note(
    source_note = gt::html(crown_footer)
  )

# Metallic row background highlights
crown_table <- crown_table |>
  gt::tab_style(
    style = gt::cell_fill(color = "#29211F"),
    locations = gt::cells_body(
      columns = c(
        owner_name,
        playoff_streak_points,
        grand_slam_points,
        consolation_points,
        crown_week_points,
        total_points
      ),
      rows = rank == 1L
    )
  ) |>
  gt::tab_style(
    style = gt::cell_fill(color = "#272226"),
    locations = gt::cells_body(
      columns = c(
        owner_name,
        playoff_streak_points,
        grand_slam_points,
        consolation_points,
        crown_week_points,
        total_points
      ),
      rows = rank == 2L
    )
  ) |>
  gt::tab_style(
    style = gt::cell_fill(color = "#281E1F"),
    locations = gt::cells_body(
      columns = c(
        owner_name,
        playoff_streak_points,
        grand_slam_points,
        consolation_points,
        crown_week_points,
        total_points
      ),
      rows = rank == 3L
    )
  )

# Remove empty total-points spanner decoration
crown_table <- crown_table |>
  gt::opt_css(
    css = "
      #total_spanner,
      #total_spanner .gt_column_spanner {
        border: none !important;
      }

      #total_spanner::before,
      #total_spanner::after,
      #total_spanner .gt_column_spanner::before,
      #total_spanner .gt_column_spanner::after {
        display: none !important;
      }
    "
  )

# Export Grand Crown standings
OUTPUT_ROOT <- Sys.getenv(
  "WOFFL_CROWN_OUTPUT_ROOT",
  unset = "C:/Users/jerem/Documents/Fantasy"
)

output_dir <- file.path(
  OUTPUT_ROOT,
  latest_completed_week$season,
  "gc_standings"
)

output_filename <- sprintf(
  "gc_standings_wk%d.png",
  latest_completed_week$week
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

gt::gtsave(
  crown_table,
  filename = output_filename,
  path = output_dir,
  vwidth = 3000,
  vheight = 2000,
  zoom = 2,
  expand = 0
)
