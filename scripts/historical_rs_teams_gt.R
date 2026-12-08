library(dplyr)
library(gt)

source("scripts/database.R")
source("scripts/s3.R")

# Configuration
direction <- "best" # best or worst
population <- "all" # all or playoffs
sort_by <- "ppg_vs_avg" # ap_win_pct, ppg_vs_avg, or h2h_win_pct
start_season <- 2013
end_season <- 2026
top_n <- 15
playoff_field_size <- NULL # NULL for any playoff field size
highlight_season <- 2026 # NULL for no highlights
output_dir <- "temp/output"
filename <- "historical_rs_test_gt.png"

# Helper functions
format_record <- function(wins, losses, ties) {
  ifelse(
    ties > 0,
    paste(wins, losses, ties, sep = "-"),
    paste(wins, losses, sep = "-")
  )
}

format_ordinal <- function(place, tied = FALSE) {
  suffix <- case_when(
    place %% 100 %in% 11:13 ~ "th",
    place %% 10 == 1 ~ "st",
    place %% 10 == 2 ~ "nd",
    place %% 10 == 3 ~ "rd",
    TRUE ~ "th"
  )

  ifelse(
    is.na(place), 
    "",
    paste0(
      ifelse(tied, "T-", ""), 
      place, 
      suffix
    )
  )
}

# Data Retreival
history <- with_database(
  function(con) {
    list(
      regular = DBI::dbGetQuery(con, "
        SELECT
          w.season,
          w.week,
          w.week_id,
          r.game_id,
          r.team_id,
          t.owner_id,
          t.team_name,
          t.team_logo,
          o.owner_first_name,
          o.owner_last_name,
          o.owner_type,
          r.score,
          r.result,
          r.all_play_wins,
          r.all_play_losses,
          r.all_play_ties
        FROM weekly_results r
        JOIN weekly_matchups m USING (game_id)
        JOIN mappings_weeks w USING (week_id)
        JOIN mappings_teams t USING (team_id)
        JOIN mappings_owners o USING (owner_id)
        WHERE w.reg_po = 'Regular Season'
      "),

      weeks = DBI::dbGetQuery(con, "
        SELECT season, week, week_id, end_date
        FROM mappings_weeks
        WHERE reg_po = 'Regular Season'
      "),

      placements = DBI::dbGetQuery(con, "
        SELECT team_id, place, tied
        FROM season_final_placement
      "),

      playoff_opening = DBI::dbGetQuery(con, "
        SELECT
          w.season,
          m.team_1_id,
          m.team_2_id,
          m.team_3_id,
          m.elimination_game,
          m.frb
        FROM weekly_matchups m
        JOIN mappings_weeks w USING (week_id)
        WHERE w.reg_po = 'Postseason'
          AND w.week = (
            SELECT MIN(p.week)
            FROM mappings_weeks p
            WHERE p.season = w.season
              AND p.reg_po = 'Postseason'
          )
      ")
    )
  }
)

regular <- history$regular
weeks <- history$weeks
placements <- history$placements
playoff_opening <- history$playoff_opening

analysis_seasons <- start_season:end_season

# Playoff qualification
if (population == "playoffs") {
  playoff_qualifiers <- playoff_opening |>
    filter(
      season %in% analysis_seasons,
      elimination_game | frb %in% TRUE
    ) |>
    reframe(
      team_id = c(team_1_id, team_2_id, team_3_id),
      .by = season
    ) |>
    filter(
      !is.na(team_id)
    )

  if (!is.null(playoff_field_size)) {
    analysis_seasons <- playoff_qualifiers |>
      count(season) |>
      filter(
        n == playoff_field_size
      ) |>
      pull(season)
  }
}

# Regular season
season_schedule <- weeks |>
  filter(
    season %in% analysis_seasons
  ) |>
  count(
    season, 
    name = "expected_weeks"
  )

human <- regular |>
  filter(
    season %in% analysis_seasons,
    owner_type == "human"
  ) |>
  mutate(
    owner_full_name = paste(owner_first_name, owner_last_name)
  )

season_baselines <- human |>
  summarise(
    league_ppg = mean(score),
    .by = season
  )

performance <- human |>
  summarise(
    games_played = n(),
    wins = sum(result == 1),
    losses = sum(result == 0),
    ties = sum(result == 0.5),
    team_ppg = mean(score),
    ap_wins = sum(all_play_wins),
    ap_losses = sum(all_play_losses),
    ap_ties = sum(all_play_ties),
    .by = c(season, team_id, owner_id, team_name, team_logo, owner_full_name)
  ) |>
  left_join(
    season_schedule, 
    by = "season"
  ) |>
  filter(
    games_played == expected_weeks
  ) |>
  left_join(
    season_baselines, 
    by = "season"
  ) |>
  mutate(
    h2h_pct = (wins + 0.5 * ties) / games_played,
    ap_pct = (ap_wins + 0.5 * ap_ties) / (ap_wins + ap_losses + ap_ties),
    relative_scoring = team_ppg / league_ppg - 1
  )

# Historical rankings
ranking <- performance |>
  left_join(
    placements, 
    by = "team_id"
  )

if (population == "playoffs") {
  ranking <- ranking |>
    semi_join(
      playoff_qualifiers, 
      by = c("season", "team_id")
    )
}

metric_columns <- c(
  ap_win_pct = "ap_pct",
  ppg_vs_avg = "relative_scoring",
  h2h_win_pct = "h2h_pct"
)

primary_column <- metric_columns[[sort_by]]
sort_columns <- unique(c(primary_column, unname(metric_columns)))

ranking <- ranking |>
  arrange(
    across(
      all_of(sort_columns),
      ~ if (direction == "best") desc(.x) else .x
    ),
    season, team_id
  ) |>
  mutate(
    rank = row_number(),
    ap_metric_rank = min_rank(if (direction == "best") desc(ap_pct) else ap_pct),
    scoring_metric_rank = min_rank(if (direction == "best") desc(relative_scoring) else relative_scoring),
    ap_metric_tied = duplicated(ap_pct) | duplicated(ap_pct, fromLast = TRUE),
    scoring_metric_tied = duplicated(relative_scoring) | duplicated(relative_scoring, fromLast = TRUE),
    is_highlight = season %in% highlight_season & rank <= top_n
  )

selected <- ranking |>
  slice_head(n = top_n)

# Team logos
data_uri <- function(bytes, mime) {
  paste0("data:", mime, ";base64,", base64enc::base64encode(bytes))
}

shield <- data_uri(
  charToRaw(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 48 56">
    <path fill="#B4B7BA" d="M24 2 44 9v17c0 12-8 21-20 28C12 47 4 38 4 26V9Z"/>
    </svg>'
  ),
  "image/svg+xml"
)

selected$logo_uri <- shield
has_logo <- !is.na(selected$team_logo) & selected$team_logo != ""

if (any(has_logo)) {
  selected$logo_uri[has_logo] <- with_s3(function(request) {
    sapply(
      selected$team_logo[has_logo], 
      function(key) {
        object <- read_s3_object(key, request)
        data_uri(object$body, object$content_type)
      }
    )
  })
}

team_cell <- function(uri, name, owner) {
  paste0(
    '<div class="woffl-team">',
      '<img class="woffl-logo" src="', uri, '">',
      '<div class="woffl-identity">',
        '<div class="woffl-name">', htmltools::htmlEscape(name), '</div>',
        '<div class="woffl-owner">', htmltools::htmlEscape(owner), '</div>',
      '</div>',
    '</div>'
  )
}

# Historical distribution
metric_labels <- c(
  ap_win_pct = "All-Play Win %",
  ppg_vs_avg = "PPG vs. Avg.",
  h2h_win_pct = "H2H Win %"
)

metric_descriptions <- c(
  ap_win_pct = "All-Play Winning Percentage",
  ppg_vs_avg = "Scoring relative to the season league average",
  h2h_win_pct = "Head-to-Head Winning Percentage"
)

plot_values <- ranking[[primary_column]]

if (sort_by == "ppg_vs_avg") {
  plot_max <- max(0.1, ceiling(max(abs(plot_values)) * 10) / 10)
  plot_min <- -plot_max
} else {
  plot_min <- 0
  plot_max <- 1
}

plot_ticks <- seq(plot_min, plot_max, length.out = 3)
tick_labels <- sprintf("%.0f%%", plot_ticks * 100)

dot_x <- 12 + 296 * (plot_values - plot_min) / (plot_max - plot_min)

# Stack nearby dots vertically
lanes <- rep(-Inf, nrow(ranking))
dot_lane <- numeric(nrow(ranking))

for (i in order(dot_x)) {
  lane <- which(dot_x[i] - lanes >= 5)[1]
  dot_lane[i] <- lane
  lanes[lane] <- dot_x[i]
}

dot_y <- ifelse(
  dot_lane %% 2 == 0,
  dot_lane / 2,
  -(dot_lane - 1) / 2
)

spacing <- min(6, 36 / max(1, abs(dot_y)))
dot_y <- 54 + dot_y * spacing
radius <- min(1.6, spacing / 3)

dot_radius <- ifelse(ranking$is_highlight, radius * 1.5, radius)

dot_color <- case_when(
  ranking$is_highlight ~ "#AB7E2E",
  ranking$rank <= top_n ~ "#35383B",
  TRUE ~ "#BEC2C6"
)

dots <- paste(
  sprintf(
    '<circle cx="%.3f" cy="%.1f" r="%.2f" fill="%s"/>',
    dot_x, dot_y, dot_radius, dot_color
  ),
  collapse = ""
)

distribution <- paste0(
  '<svg class="woffl-history" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 320 112">',
  '<text x="12" y="10" fill="#6C7074" font-size="10">',
  'All ', 
  nrow(ranking),
  ifelse(
    population == "playoffs", 
    " playoff teams", 
    " team-seasons"
  ),
  ' · ', 
  metric_labels[[sort_by]], 
  '</text>',
  dots,
  '<g fill="#85898D" font-size="9">',
  paste(
    sprintf(
      '<text x="%d" y="108" text-anchor="middle">%s</text>',
      c(12, 160, 308), 
      tick_labels
    ),
    collapse = ""
  ),
  '</g></svg>'
)

metric_cell <- function(value, metric_rank, tied_rank, is_scoring = FALSE) {
  label <- if (is_scoring) {
    sprintf("%+.1f%%", value * 100)
  } else {
    sprintf("%.1f%%", value * 100)
  }

  metric <- if (is_scoring) "ppg_vs_avg" else "ap_win_pct"
  primary <- if (sort_by == metric) " woffl-primary" else ""

  paste0(
    '<div class="woffl-metric', primary, '">',
    '<div class="woffl-value">', label, '</div>',
    '<div class="woffl-metric-rank">',
    format_ordinal(metric_rank, tied_rank), " ", direction,
    " of ", nrow(ranking),
    '</div>',
    '</div>'
  )
}

display <- selected |>
  transmute(
    rank,
    team = team_cell(logo_uri, team_name, owner_full_name),
    season,
    record = format_record(wins, losses, ties),
    all_play = format_record(ap_wins, ap_losses, ap_ties),
    ap_pct = metric_cell(ap_pct, ap_metric_rank, ap_metric_tied),
    relative_scoring = metric_cell(
      relative_scoring, scoring_metric_rank, scoring_metric_tied,
      is_scoring = TRUE
    ),
    finish = format_ordinal(place, tied)
  )

ink <- "#292B2D"
muted <- "#6C7074"
rule <- "#E2E3E4"

season_label <- if (all(diff(analysis_seasons) == 1)) {
  paste(range(analysis_seasons), collapse = "-")
} else {
  paste(analysis_seasons, collapse = ", ")
}

if (length(analysis_seasons) == 1) {
  season_label <- as.character(analysis_seasons)
}

title <- paste(
  "The",
  ifelse(direction == "best", "Best", "Worst"),
  ifelse(
    population == "playoffs",
    "Teams to Make the WOFFL Playoffs",
    "Teams in WOFFL History"
  )
)

subtitle <- paste0(
  "Ranked by regular-season ",
  metric_descriptions[[sort_by]],
  ", ", season_label
)

if (population == "playoffs" && !is.null(playoff_field_size)) {
  subtitle <- paste0(playoff_field_size, "-team playoff era<br>", subtitle)
}

primary_display_column <- c(
  ap_win_pct = "ap_pct",
  ppg_vs_avg = "relative_scoring",
  h2h_win_pct = "record"
)[[sort_by]]

# Build table
table <- gt(
    display, 
    id = "woffl_history"
  ) |>
  fmt_markdown(
    columns = c(team, ap_pct, relative_scoring)
  ) |>
  tab_header(
    title = html(paste0(
      '<div class="woffl-masthead">',
      '<div>',
      '<div class="woffl-heading-title">', title, '</div>',
      '<div class="woffl-heading-subtitle">', subtitle, '</div>',
      '</div>',
      distribution,
      '</div>'
    ))
  ) |>
  cols_label(
    rank = "Rank",
    team = "Team",
    season = "Season",
    record = "Record",
    all_play = "All-Play",
    ap_pct = "AP Win %",
    relative_scoring = "PPG vs. Avg.",
    finish = "Finish"
  ) |>
  cols_width(
    rank ~ px(62),
    team ~ px(320),
    season ~ px(72),
    record ~ px(88),
    all_play ~ px(96),
    ap_pct ~ px(144),
    relative_scoring ~ px(150),
    finish ~ px(80)
  ) |>
  cols_align(
    "left", 
    columns = team
  ) |>
  cols_align(
    "center", 
    columns = c(rank, season, record, all_play, finish)
  ) |>
  cols_align(
    "right", 
    columns = c(ap_pct, relative_scoring)
  ) |>
  tab_options(
    table.width = px(1092),
    table.layout = "fixed",
    table.font.names = "Arial",
    table.font.size = px(16),
    table.font.color = ink,
    table.background.color = "white",
    table.border.top.style = "none",
    table.border.bottom.style = "none",
    heading.align = "left",
    heading.padding = px(8),
    heading.border.bottom.style = "none",
    column_labels.font.size = px(12),
    column_labels.font.weight = "600",
    column_labels.padding = px(12),
    column_labels.border.top.style = "none",
    column_labels.border.bottom.color = "#B9BDC0",
    column_labels.border.bottom.width = px(1),
    data_row.padding = px(10),
    table_body.hlines.color = rule,
    table_body.hlines.width = px(1),
    table_body.border.bottom.color = "#B9BDC0",
    table_body.border.bottom.width = px(1)
  ) |>
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(columns = all_of(c("rank", primary_display_column)))
  ) |>
  tab_style(
    style = cell_text(color = muted),
    locations = cells_column_labels()
  ) |>
  opt_css("
    .gt_table {
      font-variant-numeric: tabular-nums;
    }

    .gt_row {
      vertical-align: middle;
    }

    .gt_heading {
      padding: 8px 12px;
    }

    .woffl-masthead {
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 24px;
    }

    .woffl-heading-title {
      font-size: 29px;
      font-weight: bold;
      line-height: 1.15;
    }

    .woffl-heading-subtitle {
      font-size: 14px;
      font-weight: normal;
      color: #6C7074;
      margin-top: 10px;
    }

    .woffl-history {
      width: 300px;
      height: 105px;
      flex-shrink: 0;
    }

    .woffl-team {
      display: flex;
      align-items: center;
      gap: 14px;
      min-height: 46px;
    }

    .woffl-logo {
      width: 46px;
      height: 46px;
      object-fit: contain;
      flex-shrink: 0;
    }

    .woffl-name {
      font-size: 16px;
      font-weight: bold;
      overflow-wrap: anywhere;
    }

    .woffl-owner {
      font-size: 12px;
      font-weight: normal;
      color: #6C7074;
      margin-top: 3px;
    }

    .woffl-value {
      font-size: 16px;
      font-weight: normal;
    }

    .woffl-primary .woffl-value {
      font-weight: bold;
    }

    .woffl-metric-rank {
      font-size: 10px;
      font-weight: normal;
      color: #6C7074;
      margin-top: 6px;
    }
  ")

if (any(selected$is_highlight)) {
  table <- table |>
    tab_style(
      style = cell_fill(color = "#FFF3D9"),
      locations = cells_body(rows = which(selected$is_highlight))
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
  vwidth = 1250,
  vheight = 1200
)

print(table)
