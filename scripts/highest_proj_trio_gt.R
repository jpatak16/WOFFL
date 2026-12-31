library(dplyr)
library(gt)

source("scripts/database.R")
source("scripts/s3.R")

# Configuration
start_season <- 2018
reference_season <- 2026
top_n <- 15
include_qb <- TRUE

output_dir <- "temp/output"
filename <- "projected_starting_trios.png"

# Dax's Week 15 lineup is not yet in weekly_players.
manual_lineup <- tibble(
  season = 2026L,
  week = 15L,
  owner_name = "Dax Davis",
  player_name = c("Jahmyr Gibbs", "James Cook III", "Zach Charbonnet"),
  projected_score = c(21.34, 18.92, 20.24),
  pro_team_abbr = c("DET", "BUF", "SEA"),
  lineup_slot_name = c("RB", "FLEX", "RB")
)

# Data retrieval
history <- with_database(function(con) {
  list(
    starters = DBI::dbGetQuery(con, "
      SELECT
        w.season,
        w.week,
        wp.team_id,
        t.team_name,
        t.team_logo,
        o.owner_name,
        wp.pro_player_id,
        p.player_name,
        p.position,
        s.lineup_slot_name,
        pt.pro_team_logo,
        wp.projected_score,
        pop.player_headshot
      FROM weekly_players wp
      JOIN mappings_weeks w ON wp.week_id = w.week_id
      JOIN mappings_lineup_slots s ON wp.lineup_slot_id = s.lineup_slot_id
      JOIN mappings_pro_players p ON wp.pro_player_id = p.pro_player_id
      LEFT JOIN mappings_pro_teams pt ON wp.pro_team_id = pt.pro_team_id
      JOIN mappings_teams t ON wp.team_id = t.team_id
      JOIN mappings_owners o ON t.owner_id = o.owner_id
      LEFT JOIN pro_players_season_population pop
        ON wp.pro_player_id = pop.pro_player_id
        AND w.season = pop.season
      WHERE s.starter = TRUE
        AND wp.projected_score IS NOT NULL
        AND o.owner_type = 'human'
        AND NOT EXISTS (
          SELECT 1
          FROM weekly_matchups m
          WHERE m.week_id = wp.week_id
            AND m.team_1_id = wp.team_id
            AND m.team_2_id IS NULL
            AND m.team_3_id IS NULL
        )
    "),
    
    team_scores = DBI::dbGetQuery(con, "
      SELECT
        w.season,
        r.score
      FROM weekly_results r
      JOIN weekly_matchups m ON r.game_id = m.game_id
      JOIN mappings_weeks w ON m.week_id = w.week_id
      JOIN mappings_teams t ON r.team_id = t.team_id
      JOIN mappings_owners o ON t.owner_id = o.owner_id
      WHERE o.owner_type = 'human'
        AND r.score IS NOT NULL
        AND NOT (
          m.team_1_id IS NOT NULL
          AND m.team_2_id IS NULL
          AND m.team_3_id IS NULL
        )
    "),
    
    players = DBI::dbGetQuery(con, "
      SELECT
        pop.season,
        p.pro_player_id,
        p.player_name,
        p.position,
        pop.player_headshot
      FROM pro_players_season_population pop
      JOIN mappings_pro_players p ON pop.pro_player_id = p.pro_player_id
    "),
    
    teams = DBI::dbGetQuery(con, "
      SELECT
        t.season,
        t.team_id,
        t.team_name,
        t.team_logo,
        o.owner_name
      FROM mappings_teams t
      JOIN mappings_owners o ON t.owner_id = o.owner_id
      WHERE o.owner_type = 'human'
    "),
    
    pro_teams = DBI::dbGetQuery(con, "
      SELECT
        pro_team_abbr,
        pro_team_logo,
        first_season,
        last_season
      FROM mappings_pro_teams
    "),
    
    roster_slots = DBI::dbGetQuery(con, "
      SELECT
        c.season,
        s.lineup_slot_name,
        c.slot_count
      FROM season_roster_config c
      JOIN mappings_lineup_slots s
        ON c.lineup_slot_id = s.lineup_slot_id
      WHERE s.starter = TRUE
    ")
  )
})

# Season benchmarks
starters <- history$starters |>
  filter(
    season >= start_season,
    include_qb | position != "QB"
  ) |>
  mutate(
    position = case_when(
      player_name == "Devin Funchess" & season %in% 2015:2019 ~ "WR",
      player_name == "Kelvin Benjamin" & season %in% 2014:2018 ~ "WR",
      TRUE ~ position
    )
  )

# Assign analysis slots to recorded starters
assign_analysis_slots <- function(lineup, season) {
  config <- history$roster_slots |>
    filter(.data$season == !!season)
  
  assigned_slot <- rep(NA_character_, nrow(lineup))
  
  slot_order <- c("QB", "RB", "WR", "TE", "D/ST", "K", "HC", "WR/TE", "FLEX")
  
  eligible_positions <- list(
    "QB" = "QB",
    "RB" = "RB",
    "WR" = "WR",
    "TE" = "TE",
    "D/ST" = "D/ST",
    "K" = "K",
    "HC" = "HC",
    "WR/TE" = c("WR", "TE"),
    "FLEX" = c("RB", "WR", "TE")
  )
  
  for (slot in slot_order) {
    count <- config$slot_count[config$lineup_slot_name == slot]
    
    if (length(count) == 0L || count == 0L) {
      next
    }
    
    candidates <- which(
      is.na(assigned_slot) &
        lineup$position %in% eligible_positions[[slot]]
    )
    
    candidates <- candidates[
      order(
        -lineup$projected_score[candidates],
        lineup$pro_player_id[candidates]
      )
    ]
    
    chosen <- head(candidates, count)
    assigned_slot[chosen] <- slot
  }
  
  if (anyNA(assigned_slot)) {
    print(
      lineup |>
        mutate(analysis_slot = assigned_slot) |>
        select(
          player_name,
          position,
          lineup_slot_name,
          projected_score,
          analysis_slot
        ),
      row.names = FALSE
    )
    
    stop(
      "Could not assign every starter in season ",
      season,
      "."
    )
  }
  
  lineup$lineup_slot_name <- assigned_slot
  lineup
}

starters <- starters |>
  group_by(season, week, team_id) |>
  group_modify(
    ~ assign_analysis_slots(.x, .y$season[[1]])
  ) |>
  ungroup()

slot_averages <- starters |>
  summarise(
    avg_projection = mean(projected_score),
    .by = c(season, lineup_slot_name)
  )

season_scoring <- history$team_scores |>
  filter(season >= start_season) |>
  summarise(
    avg_team_score = mean(score),
    .by = season
  )

reference_score <- season_scoring |>
  filter(season == reference_season) |>
  pull(avg_team_score)

if (length(reference_score) != 1L || is.na(reference_score) || reference_score <= 0) {
  stop("Reference season must have a positive average team score.")
}

season_factors <- season_scoring |>
  mutate(
    adjustment_factor = reference_score / avg_team_score
  )

# Match the manual lineup to database records
manual_players <- manual_lineup |>
  left_join(
    history$players,
    by = c("season", "player_name")
  ) |>
  left_join(
    history$teams,
    by = c("season", "owner_name")
  ) |>
  left_join(
    history$pro_teams,
    by = "pro_team_abbr",
    relationship = "many-to-many"
  ) |>
  filter(
    !is.na(first_season),
    season >= first_season,
    is.na(last_season) | season <= last_season
  )

if (
  nrow(manual_players) != nrow(manual_lineup) ||
  anyNA(manual_players$pro_player_id) ||
  anyNA(manual_players$team_id)
) {
  stop("Manual players and teams must each match exactly one database record.")
}

manual_players <- manual_players |>
  select(all_of(names(starters)))

if (nrow(semi_join(
  starters,
  manual_players,
  by = c("season", "week", "team_id")
)) > 0L) {
  stop("The manual team-week already has starter records in the database.")
}

# Rank the top three starters from each team-week
player_values <- bind_rows(starters, manual_players) |>
  left_join(
    slot_averages,
    by = c("season", "lineup_slot_name")
  ) |>
  left_join(
    season_factors,
    by = "season"
  ) |>
  mutate(
    adjusted_value = (projected_score - avg_projection) * adjustment_factor
  )

if (anyNA(player_values$adjusted_value)) {
  stop("A player is missing a positional average or season adjustment factor.")
}

top_players <- player_values |>
  arrange(
    season, week, team_id,
    desc(adjusted_value), pro_player_id
  ) |>
  mutate(
    player_order = row_number(),
    .by = c(season, week, team_id)
  ) |>
  filter(player_order <= 3L)

ranking <- top_players |>
  summarise(
    player_count = n(),
    combined_value = sum(adjusted_value),
    .by = c(season, week, team_id, team_name, team_logo, owner_name)
  ) |>
  filter(player_count == 3L) |>
  arrange(desc(combined_value), season, week, team_id) |>
  mutate(rank = row_number())

# Select lineups and players for the table
selected <- ranking |>
  slice_head(n = top_n)

selected_players <- top_players |>
  semi_join(
    selected,
    by = c("season", "week", "team_id")
  )

# Image helpers
data_uri <- function(bytes, mime) {
  paste0(
    "data:", mime, ";base64,",
    base64enc::base64encode(bytes)
  )
}

shield <- data_uri(
  charToRaw(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 48 56">
       <path fill="#B4B7BA" d="M24 2 44 9v17c0 12-8 21-20 28C12 47 4 38 4 26V9Z"/>
     </svg>'
  ),
  "image/svg+xml"
)

player_placeholder <- data_uri(
  charToRaw(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 48 48">
       <circle cx="24" cy="24" r="24" fill="#DADDD8"/>
       <circle cx="24" cy="17" r="8" fill="#9BA39C"/>
       <path d="M9 43c1-10 7-15 15-15s14 5 15 15" fill="#9BA39C"/>
     </svg>'
  ),
  "image/svg+xml"
)

image_keys <- unique(c(
  selected$team_logo,
  selected_players$player_headshot,
  selected_players$pro_team_logo
))

image_keys <- image_keys[!is.na(image_keys) & nzchar(image_keys)]

image_uris <- setNames(character(), character())

if (length(image_keys) > 0L) {
  image_uris <- with_s3(function(request) {
    uris <- vapply(
      image_keys,
      function(key) {
        object <- read_s3_object(key, request)
        data_uri(object$body, object$content_type)
      },
      character(1)
    )
    
    setNames(uris, image_keys)
  })
}

get_image_uri <- function(key, fallback) {
  if (is.na(key) || !nzchar(key)) {
    return(fallback)
  }
  
  image_uris[[key]]
}

selected$logo_uri <- vapply(
  selected$team_logo,
  get_image_uri,
  character(1),
  fallback = shield
)

selected_players$headshot_uri <- vapply(
  selected_players$player_headshot,
  get_image_uri,
  character(1),
  fallback = player_placeholder
)

selected_players$pro_logo_uri <- vapply(
  selected_players$pro_team_logo,
  get_image_uri,
  character(1),
  fallback = ""
)

# Prepare table cells
team_cell <- function(uri, name, owner) {
  paste0(
    '<div class="woffl-team">',
    '<img class="woffl-logo" src="', uri, '" alt="">',
    '<div>',
    '<div class="woffl-team-name">',
    htmltools::htmlEscape(name),
    '</div>',
    '<div class="woffl-owner">',
    htmltools::htmlEscape(owner),
    '</div>',
    '</div>',
    '</div>'
  )
}

player_cell <- function(uri, pro_logo_uri, name, position, lineup_slot) {
  logo <- ifelse(
    nzchar(pro_logo_uri),
    paste0(
      '<img class="woffl-pro-logo" src="',
      pro_logo_uri,
      '" alt="">'
    ),
    ""
  )
  
  paste0(
    '<div class="woffl-player">',
    '<div class="woffl-portrait">',
    logo,
    '<img class="woffl-headshot" src="', uri, '" alt="">',
    '</div>',
    '<div>',
    '<div class="woffl-player-name">',
    htmltools::htmlEscape(name),
    '</div>',
    '<div class="woffl-position">',
    htmltools::htmlEscape(position),
    ' · ',
    htmltools::htmlEscape(lineup_slot),
    '</div>',
    '</div>',
    '</div>'
  )
}

display <- selected |>
  transmute(
    season,
    week,
    team_id,
    rank,
    team = team_cell(logo_uri, team_name, owner_name),
    combined_value
  )

for (i in 1:3) {
  player_columns <- selected_players |>
    filter(player_order == i) |>
    transmute(
      season,
      week,
      team_id,
      player = player_cell(
        headshot_uri,
        pro_logo_uri,
        player_name,
        position,
        lineup_slot_name
      ),
      value = adjusted_value
    )
  
  names(player_columns)[names(player_columns) == "player"] <- paste0("player_", i)
  names(player_columns)[names(player_columns) == "value"] <- paste0("value_", i)
  
  display <- display |>
    left_join(
      player_columns,
      by = c("season", "week", "team_id")
    )
}

display <- display |>
  select(
    rank, team, season, week,
    player_1, value_1,
    player_2, value_2,
    player_3, value_3,
    combined_value
  )

# Build the graphic
table <- gt(display, id = "woffl_trios") |>
  fmt_markdown(
    columns = c(team, player_1, player_2, player_3)
  ) |>
  fmt_number(
    columns = c(value_1, value_2, value_3, combined_value),
    decimals = 2,
    force_sign = TRUE
  ) |>
  tab_header(
    title = html(
      '<div class="woffl-masthead">
       <span>WOFFL</span>
       <span>THE RECORD BOOK</span>
       <span>PROJECTIONS / 2026</span>
     </div>
     <div class="woffl-kicker">THE LINEUP REPORT · HISTORICAL RANKINGS</div>
     <div class="woffl-title">Starting Trios Above the Rest</div>'
    ),
    subtitle = html(
      '<div class="woffl-subtitle">
        Three-player combinations ranked by projected points above their season’s
        lineup-slot averages, adjusted to the 2026 scoring environment
      </div>'
    )
  ) |>
  tab_spanner(
    label = "Player 1",
    columns = c(player_1, value_1)
  ) |>
  tab_spanner(
    label = "Player 2",
    columns = c(player_2, value_2)
  ) |>
  tab_spanner(
    label = "Player 3",
    columns = c(player_3, value_3)
  ) |>
  cols_label(
    rank = "Rank",
    team = "Team / Owner",
    season = "Season",
    week = "Week",
    player_1 = "Player",
    value_1 = "Value",
    player_2 = "Player",
    value_2 = "Value",
    player_3 = "Player",
    value_3 = "Value",
    combined_value = "Total"
  ) |>
  cols_width(
    rank ~ px(58),
    team ~ px(230),
    season ~ px(70),
    week ~ px(60),
    c(player_1, player_2, player_3) ~ px(200),
    c(value_1, value_2, value_3) ~ px(78),
    combined_value ~ px(90)
  ) |>
  cols_align(
    align = "left",
    columns = c(team, player_1, player_2, player_3)
  ) |>
  cols_align(
    align = "center",
    columns = c(rank, season, week)
  ) |>
  cols_align(
    align = "right",
    columns = c(value_1, value_2, value_3, combined_value)
  ) |>
  tab_source_note(
    source_note = html(
      paste0(
        "Projected points above the season’s average starter in the same ",
        "analysis-assigned lineup slot, adjusted to 2026 scoring. ",
        "Slots are assigned by projection and may differ from the submitted lineup. ",
        "2013–2017 and 2023 Week 1 excluded: projections unavailable."
      )
    )
  ) |>
  tab_options(
    table.width = px(1342),
    table.layout = "fixed",
    table.font.names = "Arial",
    table.font.size = px(14),
    table.font.color = "#263128",
    table.background.color = "#F5F0E4",
    table.border.top.style = "none",
    table.border.bottom.style = "none",
    heading.align = "left",
    heading.padding = px(12),
    heading.border.bottom.style = "none",
    column_labels.background.color = "#263E31",
    column_labels.font.size = px(11),
    column_labels.font.weight = "bold",
    column_labels.padding = px(9),
    column_labels.border.top.style = "none",
    column_labels.border.bottom.style = "none",
    data_row.padding = px(9),
    table_body.hlines.color = "#D1D3C8",
    table_body.hlines.width = px(1),
    table_body.border.bottom.color = "#263E31",
    table_body.border.bottom.width = px(2),
    source_notes.font.size = px(11),
    source_notes.padding = px(12)
  ) |>
  tab_style(
    style = cell_text(color = "#F8F3E8"),
    locations = list(
      cells_column_labels(),
      cells_column_spanners()
    )
  ) |>
  tab_style(
    style = cell_borders(
      sides = "left",
      color = "#BAC3B8",
      weight = px(1)
    ),
    locations = list(
      cells_body(columns = c(player_1, player_2, player_3)),
      cells_column_labels(columns = c(player_1, player_2, player_3))
    )
  ) |>
  tab_style(
    style = list(
      cell_fill(color = "#ECE2D4"),
      cell_text(color = "#924B33", weight = "bold"),
      cell_borders(sides = "left", color = "#A15A3F", weight = px(3))
    ),
    locations = cells_body(columns = combined_value)
  ) |>
  tab_style(
    style = cell_text(color = "#A15A3F", weight = "bold"),
    locations = cells_body(columns = rank)
  ) |>
  opt_css("
    .gt_table {
      font-variant-numeric: tabular-nums;
    }

    .gt_row {
      vertical-align: middle;
    }

    .woffl-masthead {
      display: flex;
      justify-content: space-between;
      border-top: 5px solid #263E31;
      border-bottom: 3px double #263E31;
      padding: 9px 0;
      font-size: 11px;
      font-weight: bold;
      letter-spacing: 1.5px;
    }

    .woffl-kicker {
      margin-top: 18px;
      color: #A15A3F;
      font-size: 11px;
      font-weight: bold;
      letter-spacing: 1.3px;
    }

    .woffl-title {
      margin-top: 5px;
      font-family: Georgia, serif;
      font-size: 34px;
      font-weight: bold;
    }

    .woffl-subtitle {
      border-top: 1px solid #A6AD9F;
      margin-top: 8px;
      padding-top: 9px;
      font-size: 13px;
      font-style: italic;
    }

    .woffl-subtitle span {
      float: right;
      color: #A15A3F;
      font-size: 10px;
      font-style: normal;
      font-weight: bold;
      letter-spacing: 1px;
    }

    .woffl-team, .woffl-player {
      display: flex;
      align-items: center;
      gap: 9px;
      min-height: 48px;
    }

    .woffl-logo {
      width: 48px;
      height: 48px;
      padding: 4px;
      box-sizing: border-box;
      object-fit: contain;
      flex-shrink: 0;
      background: #E2E8DF;
      border: 1px solid #BAC7BA;
      border-radius: 50%;
    }

    .woffl-portrait {
      position: relative;
      width: 50px;
      height: 50px;
      flex-shrink: 0;
      overflow: hidden;
      background: #E2E8DF;
      border: 1px solid #BAC7BA;
      border-radius: 50%;
    }

    .woffl-pro-logo {
      position: absolute;
      inset: 3px;
      width: calc(100% - 6px);
      height: calc(100% - 6px);
      object-fit: contain;
      opacity: 0.28;
    }

    .woffl-headshot {
      position: absolute;
      inset: 0;
      width: 100%;
      height: 100%;
      object-fit: cover;
      object-position: center top;
    }

    .woffl-team-name, .woffl-player-name {
      font-weight: bold;
      overflow-wrap: anywhere;
    }

    .woffl-owner, .woffl-position {
      margin-top: 4px;
      color: #68766A;
      font-size: 11px;
    }
  ")

# Highlight Dax's 2026 lineups
highlight_rows <- which(
  selected$season == 2026 &
    selected$owner_name == "Dax Davis"
)

if (length(highlight_rows) > 0L) {
  table <- table |>
    tab_style(
      style = cell_fill(color = "#E7E9DB"),
      locations = cells_body(
        columns = -combined_value,
        rows = highlight_rows
      )
    )
}

# Export
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

gtsave(
  table,
  filename = filename,
  path = output_dir,
  zoom = 2,
  expand = 18,
  vwidth = 1450,
  vheight = 1600
)

print(table)
