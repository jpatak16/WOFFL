library(DBI)
library(dplyr)
library(gt)

# Configuration
SEASON <- 2026

# Database connection
source("scripts/database.R")

# Retrieve schedule luck results
luck_data <- with_database(function(con) {
  dbGetQuery(
    con,
    "SELECT
        t.team_id,
        t.team_name,
        t.team_logo,
        o.owner_name,
        l.min_wins,
        l.max_wins,
        l.expected_wins,
        l.win_luck,
        l.min_pa,
        l.max_pa,
        l.expected_pa,
        l.pa_luck,
        l.pa_luck_pctl,
        l.best_finish,
        l.worst_finish,
        l.expected_finish,
        l.placement_luck
    FROM season_schedule_luck l
    JOIN mappings_teams t USING (team_id)
    JOIN mappings_owners o USING (owner_id)
    WHERE t.season = $1
    ORDER BY l.expected_wins DESC",
    params = list(as.integer(SEASON))
  )
})

# Calculate actual points against
luck_data <- luck_data |>
  mutate(
    actual_pa = expected_pa - pa_luck
  )

# Asset retrieval
source("scripts/s3.R")

LEAGUE_LOGO <- "../Logo/BlackPNG.png"
OUTPUT_DIR <- "../2026"
FILENAME <- paste0("season_schedule_luck_", SEASON, ".png")

# Image encoding
data_uri <- function(bytes, mime) {
  paste0(
    "data:", mime, ";base64,",
    base64enc::base64encode(bytes)
  )
}

# League logo
league_logo_uri <- data_uri(
  readBin(
    LEAGUE_LOGO,
    what = "raw",
    n = file.info(LEAGUE_LOGO)$size
  ),
  "image/png"
)

# Fallback team logo
shield <- data_uri(
  charToRaw(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 48 56">
      <path fill="#C4A66A" d="M24 2 44 9v17c0 12-8 21-20 28C12 47 4 38 4 26V9Z"/>
    </svg>'
  ),
  "image/svg+xml"
)

# Team logos
luck_data$logo_uri <- shield

has_logo <- !is.na(luck_data$team_logo) &
  luck_data$team_logo != ""

if (any(has_logo)) {
  luck_data$logo_uri[has_logo] <- with_s3(function(request) {
    vapply(
      luck_data$team_logo[has_logo],
      function(key) {
        object <- read_s3_object(key, request)
        data_uri(object$body, object$content_type)
      },
      character(1)
    )
  })
}

# Team cell HTML
team_cell <- function(uri, name, owner) {
  paste0(
    '<div class="woffl-team">',
    '<img class="woffl-logo" src="', uri, '">',
    '<div class="woffl-identity">',
    '<div class="woffl-name">',
    htmltools::htmlEscape(name),
    '</div>',
    '<div class="woffl-owner">',
    htmltools::htmlEscape(owner),
    '</div>',
    '</div>',
    '</div>'
  )
}

luck_data <- luck_data |>
  mutate(
    team_html = mapply(
      team_cell,
      logo_uri,
      team_name,
      owner_name,
      USE.NAMES = FALSE
    )
  )

# Points-against distribution graphics
pa_distribution <- function(min_pa, max_pa, expected_pa,  actual_pa, percentile) {
  
  width <- 220
  height <- 75
  padding <- 25
  baseline <- 65
  curve_height <- 37
  
  # Approximate distribution using observed range
  spread <- max(
    (max_pa - min_pa) / 8,
    0.01
  )
  
  domain_min <- min(min_pa, actual_pa)
  domain_max <- max(max_pa, actual_pa)
  
  scale_x <- function(x) {
    padding +
      (x - domain_min) /
      max(domain_max - domain_min, 0.01) *
      (width - 2 * padding)
  }
  
  # Continuous percentile color scale
  palette <- colorRampPalette(
    c("#E78D85", "#D8BD80", "#83D5A0")
  )(101)
  
  marker_color <- palette[
    round(percentile * 100) + 1L
  ]
  
  # Distribution curve
  x <- seq(min_pa, max_pa, length.out = 150)
  
  y <- baseline -
    exp(-0.5 * ((x - expected_pa) / spread)^2) *
    curve_height
  
  curve_points <- paste(
    sprintf("%.2f,%.2f", scale_x(x), y),
    collapse = " "
  )
  
  area_points <- paste(
    sprintf("%.2f,%s", scale_x(min_pa), baseline),
    curve_points,
    sprintf("%.2f,%s", scale_x(max_pa), baseline)
  )
  
  expected_x <- scale_x(expected_pa)
  actual_x <- scale_x(actual_pa)
  
  actual_y <- baseline -
    exp(-0.5 * ((actual_pa - expected_pa) / spread)^2) *
    curve_height
  
  paste0(
    '<div class="pa-distribution">',
    '<svg xmlns="http://www.w3.org/2000/svg" ',
    'viewBox="0 0 220 75" width="220" height="75">',
    
    # Distribution fill
    '<polygon points="', area_points,
    '" fill="#C4A66A" fill-opacity="0.12"/>',
    
    # Horizontal baseline
    '<line x1="25" y1="65" x2="195" y2="65" ',
    'stroke="#C4A66A" stroke-opacity="0.4"/>',
    
    # Distribution outline
    '<polyline points="', curve_points,
    '" fill="none" stroke="#C4A66A" ',
    'stroke-width="1.5"/>',
    
    # Expected PA reference
    '<line x1="', expected_x,
    '" x2="', expected_x,
    '" y1="25" y2="65" ',
    'stroke="#C4A66A" stroke-width="1" ',
    'stroke-opacity="0.6" ',
    'stroke-dasharray="3 3"/>',
    
    # Actual PA marker
    '<line x1="', actual_x,
    '" x2="', actual_x,
    '" y1="21" y2="65" ',
    'stroke="', marker_color,
    '" stroke-width="2.5"/>',
    
    # Point on distribution
    '<circle cx="', actual_x,
    '" cy="', actual_y,
    '" r="4" fill="', marker_color,
    '" stroke="#123B2C" stroke-width="1.2"/>',
    
    # Integrated percentile label
    '<text x="', actual_x,
    '" y="15" text-anchor="middle" ',
    'font-size="13" font-weight="700" ',
    'fill="', marker_color, '">',
    sprintf("%.1f%%", percentile * 100),
    '</text>',
    
    '</svg>',
    '</div>'
  )
}

luck_data <- luck_data |>
  mutate(
    pa_distribution_html = mapply(
      pa_distribution,
      min_pa,
      max_pa,
      expected_pa,
      actual_pa,
      pa_luck_pctl,
      USE.NAMES = FALSE
    )
  )

# Table construction
luck_table <- luck_data |>
  arrange(desc(expected_wins)) |>
  select(
    team_html, 
    min_wins, max_wins, expected_wins, win_luck,
    pa_luck, pa_luck_pctl, pa_distribution_html,
    best_finish, worst_finish, expected_finish, placement_luck
  ) |>
  gt() |>
  fmt_markdown(
    columns = c(team_html, pa_distribution_html)
  ) |>
  cols_label(
    team_html = "Team",
    min_wins = "Min",
    max_wins = "Max",
    expected_wins = "Expected",
    win_luck = "Luck",
    pa_luck = "Luck",
    pa_distribution_html = "Percentile",
    best_finish = "Best",
    worst_finish = "Worst",
    expected_finish = "Expected",
    placement_luck = "Luck"
  ) |>
  cols_hide(columns = pa_luck_pctl) |>
  tab_spanner(
    label = "Regular Season Wins",
    id = "wins",
    columns = c(
      min_wins,
      max_wins,
      expected_wins,
      win_luck
    )
  ) |>
  tab_spanner(
    label = "Points Against",
    id = "pa",
    columns = c(
      pa_luck,
      pa_distribution_html
    )
  ) |>
  tab_spanner(
    label = "Final Placement",
    id = "finish",
    columns = c(
      best_finish,
      worst_finish,
      expected_finish,
      placement_luck
    )
  ) |>
  fmt_number(
    columns = c(min_wins, max_wins),
    decimals = 1,
    drop_trailing_zeros = TRUE
  ) |>
  fmt_integer(
    columns = c(best_finish, worst_finish)
  ) |>
  fmt_number(
    columns = c(expected_wins, expected_finish),
    decimals = 2
  ) |>
  fmt_number(
    columns = c(win_luck, pa_luck, placement_luck),
    decimals = 2,
    force_sign = TRUE
  ) |>
  cols_align(
    align = "center",
    columns = -team_html
  ) |>
  cols_align(
    align = "left",
    columns = team_html
  ) |>
  cols_width(
    team_html ~ px(315),
    c(min_wins, max_wins) ~ px(55),
    c(expected_wins, expected_finish) ~ px(85),
    c(win_luck, placement_luck) ~ px(75),
    pa_luck ~ px(85),
    pa_distribution_html ~ px(230),
    c(best_finish, worst_finish) ~ px(55)
  )

# Visual theme
FELT <- "#123B2C"
FELT_DARK <- "#0B281E"
FELT_ALT <- "#174332"
GOLD <- "#C4A66A"
IVORY <- "#F5EEDC"
MUTED <- "#B5C4B8"
BORDER <- "#345746"

# Header
# Poker chip artwork
poker_chip <- function(logo_uri, rotation = 0) {
  
  edge_inserts <- paste(
    vapply(
      seq(0, 315, by = 45),
      function(angle) {
        paste0(
          '<path d="M -11 -69 L 11 -69 L 11 -53 L -11 -53 Z" ',
          'transform="rotate(', angle, ')" ',
          'fill="#202420"/>'
        )
      },
      character(1)
    ),
    collapse = ""
  )
  
  paste0(
    '<svg class="poker-chip" ',
    'xmlns="http://www.w3.org/2000/svg" ',
    'viewBox="0 0 160 160">',
    
    '<g transform="translate(80,80) rotate(', rotation, ')">',
    
    # Chip body
    '<circle r="70" fill="#B7AA90"/>',
    '<circle r="68" fill="#EDE5D2" ',
    'stroke="#C4A66A" stroke-width="1.5"/>',
    
    # Edge inserts
    edge_inserts,
    
    # Outer decorative rings
    '<circle r="65" fill="none" ',
    'stroke="#242823" stroke-width="0.8"/>',
    
    '<circle r="53" fill="none" ',
    'stroke="#242823" stroke-width="1.5"/>',
    
    # Center face
    '<circle r="48" fill="#F5EEDC" ',
    'stroke="#B49A62" stroke-width="2"/>',
    
    '<circle r="43" fill="none" ',
    'stroke="#B49A62" stroke-width="0.8"/>',
    
    # League logo
    '<image href="', logo_uri, '" ',
    'x="-37" y="-37" width="74" height="74" ',
    'preserveAspectRatio="xMidYMid meet"/>',
    
    '</g>',
    '</svg>'
  )
}

# Header
header_html <- paste0(
  '<div class="luck-header">',
  
  '<div class="chip-left">',
  poker_chip(league_logo_uri, -12),
  '</div>',
  
  '<div class="header-content">',
  
  '<div class="header-kicker">',
  SEASON, ' SEASON &nbsp; &#9824; &nbsp; SCHEDULE ANALYSIS',
  '</div>',
  
  '<div class="header-title">',
  'The Luck of the Draw',
  '</div>',
  
  '<div class="header-subtitle">',
  '100,000 simulated seasons. Same performances. Different schedules.',
  '</div>',
  
  '</div>',
  
  '<div class="chip-right">',
  poker_chip(league_logo_uri, 12),
  '</div>',
  
  '</div>'
)

# Luck color scale
luck_palette <- c(
  "#FF8080",
  "#F5EEDC",
  "#80DDA0"
)

luck_table <- luck_table |>
  tab_header(
    title = html(header_html)
  ) |>
  tab_options(
    table.background.color = FELT,
    table.font.names = c("Arial", "sans-serif"),
    table.font.color = IVORY,
    table.font.size = px(15),
    
    table.border.top.color = GOLD,
    table.border.top.width = px(2),
    table.border.bottom.color = GOLD,
    table.border.bottom.width = px(2),
    table.border.left.color = GOLD,
    table.border.left.width = px(2),
    table.border.right.color = GOLD,
    table.border.right.width = px(2),
    
    heading.background.color = FELT_DARK,
    heading.border.bottom.color = GOLD,
    heading.border.bottom.width = px(1),
    
    column_labels.background.color = FELT_DARK,
    column_labels.font.weight = "normal",
    column_labels.border.top.color = GOLD,
    column_labels.border.bottom.color = GOLD,
    column_labels.border.bottom.width = px(1),
    column_labels.padding = px(10),
    
    table_body.hlines.color = BORDER,
    table_body.hlines.width = px(1),
    table_body.border.bottom.color = GOLD,
    table_body.border.top.color = GOLD,
    table_body.border.top.width = px(1),
    
    data_row.padding = px(4),
    
    row.striping.include_table_body = TRUE,
    row.striping.background_color = FELT_ALT,
    
    source_notes.background.color = FELT_DARK,
    source_notes.font.size = px(11),
    source_notes.padding = px(12)
  ) |>
  tab_style(
    style = cell_text(
      color = GOLD,
      weight = "bold"
    ),
    locations = cells_column_spanners()
  ) |>
  tab_style(
    style = cell_text(color = MUTED),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style = cell_text(
      font = "Bahnschrift",
      size = px(16),
      color = MUTED
    ),
    locations = cells_body(
      columns = c(
        min_wins,
        max_wins,
        best_finish,
        worst_finish
      )
    )
  ) |>
  tab_style(
    style = cell_text(
      font = "Bahnschrift",
      size = px(20),
      color = "#E0C58B",
      weight = "600"
    ),
    locations = cells_body(
      columns = c(
        expected_wins,
        expected_finish
      )
    )
  ) |>
  tab_style(
    style = cell_text(
      font = "Bahnschrift",
      size = px(20),
      weight = "600"
    ),
    locations = cells_body(
      columns = c(
        win_luck,
        pa_luck,
        placement_luck
      )
    )
  ) |>
  data_color(
    columns = win_luck,
    palette = luck_palette,
    domain = c(
      -max(abs(luck_data$win_luck)),
      max(abs(luck_data$win_luck))
    ),
    autocolor_text = FALSE,
    apply_to = "text"
  ) |>
  data_color(
    columns = placement_luck,
    palette = luck_palette,
    domain = c(
      -max(abs(luck_data$placement_luck)),
      max(abs(luck_data$placement_luck))
    ),
    autocolor_text = FALSE,
    apply_to = "text"
  ) |>
  data_color(
    columns = pa_luck_pctl,
    target_columns = pa_luck,
    palette = c(
      "#E78D85",
      "#D8BD80",
      "#83D5A0"
    ),
    domain = c(0, 1),
    apply_to = "text",
    autocolor_text = FALSE
  ) |>
  tab_style(
    style = cell_borders(
      sides = "right",
      color = GOLD,
      weight = px(2)
    ),
    locations = list(
      cells_body(
        columns = c(
          team_html,
          win_luck,
          pa_distribution_html
        )
      ),
      cells_column_labels(
        columns = c(
          team_html,
          win_luck,
          pa_distribution_html
        )
      )
    )
  ) |>
  opt_css(
    css = "
      .gt_table {
        font-variant-numeric: tabular-nums;
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 width=%22180%22 height=%22180%22%3E%3Cfilter id=%22felt%22%3E%3CfeTurbulence type=%22fractalNoise%22 baseFrequency=%220.85%22 numOctaves=%223%22 stitchTiles=%22stitch%22/%3E%3C/filter%3E%3Crect width=%22100%25%22 height=%22100%25%22 filter=%22url(%23felt)%22 opacity=%220.12%22/%3E%3C/svg%3E');
        background-repeat: repeat;
      }

      .gt_row {
        background-color: transparent;
      }

      .gt_striped {
        background-color: rgba(255, 255, 255, 0.025) !important;
      }

      .luck-header {
        text-align: center;
        padding: 16px 20px 20px;
        background-color: #103D2B;
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 width=%22180%22 height=%22180%22%3E%3Cfilter id=%22felt%22%3E%3CfeTurbulence type=%22fractalNoise%22 baseFrequency=%220.85%22 numOctaves=%223%22 stitchTiles=%22stitch%22/%3E%3C/filter%3E%3Crect width=%22100%25%22 height=%22100%25%22 filter=%22url(%23felt)%22 opacity=%220.22%22/%3E%3C/svg%3E');
        background-repeat: repeat;
        box-shadow: inset 0 0 65px rgba(0, 0, 0, 0.35);
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 24px;
        padding: 24px 48px;
      }

      .header-content {
        flex: 1;
        text-align: center;
      }

      .chip-left,
      .chip-right {
        flex: 0 0 140px;
      }

      .poker-chip {
        display: block;
        width: 140px;
        height: 140px;
        filter: drop-shadow(3px 6px 4px rgba(0, 0, 0, 0.45));
      }

      .header-kicker {
        font-size: 11px;
        font-weight: 600;
        letter-spacing: 3px;
        color: #C4A66A;
        margin-bottom: 10px;
      }

      .header-title {
        font-family: Georgia, serif;
        font-size: 44px;
        font-weight: normal;
        letter-spacing: -0.8px;
        color: #F5EEDC;
        line-height: 1.15;
      }

      .header-subtitle {
        font-size: 13px;
        color: #B5C4B8;
        letter-spacing: 0.4px;
        margin-top: 12px;
      }

      .woffl-team {
        display: flex;
        align-items: center;
        gap: 14px;
        padding: 2px 8px;
      }

      .woffl-logo {
        width: 54px;
        height: 54px;
        min-width: 54px;
        border-radius: 50%;
        border: 2px solid #C4A66A;
        outline: 1px solid #8B754A;
        outline-offset: 2px;
        object-fit: cover;
        background-color: #0B281E;
        box-shadow: 2px 3px 5px rgba(0, 0, 0, 0.30);
      }

      .woffl-identity {
        text-align: left;
        line-height: 1.35;
      }

      .woffl-name {
        font-family: Georgia, serif;
        font-size: 17px;
        font-weight: 700;
        color: #F5EEDC;
      }

      .woffl-owner {
        font-family: Arial, sans-serif;
        font-size: 10px;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 1.1px;
        color: #C4A66A;
        margin-top: 5px;
      }

      .pa-distribution svg {
        display: block;
        width: 220px;
        height: 65px;
      }
      
      .gt_col_heading {
        font-family: Bahnschrift, Arial, sans-serif;
        text-transform: uppercase;
        font-size: 12px;
        font-weight: 600;
        letter-spacing: 0.8px;
      }

      .gt_column_spanner {
        font-family: Georgia, serif;
        font-size: 16px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 1.8px;
        color: #E0C58B;
        padding: 16px 6px;
        border-top: 2px solid #C4A66A;
        border-bottom: 2px solid #C4A66A;
        background: linear-gradient(
          180deg,
          #204B37 0%,
          #102E22 100%
        );
        text-shadow: 0 1px 2px rgba(0, 0, 0, 0.5);
      }
      
      #wins {
        background-color: #173D2C;
      }
      
      #pa {
        background-color: #0B281E;
      }
      
      #finish {
        background-color: #173D2C;
      }

      .gt_row[headers='pa_luck'],
      .gt_row[headers='pa_distribution_html'] {
        background-color: rgba(0, 0, 0, 0.12);
      }
      
      .gt_row[headers='team_html'] {
        background-color: rgba(0, 0, 0, 0.08);
      }
      
      .methodology {
        text-align: left;
        padding: 12px 20px 16px;
        color: #D5DCCF;
        font-size: 14px;
        line-height: 1.65;
      }
      
      .methodology-title {
        font-family: Georgia, serif;
        font-size: 24px;
        font-weight: normal;
        color: #C4A66A;
        margin-bottom: 10px;
      }
      
      .methodology p {
        margin: 0 0 10px;
      }
      
      .methodology-note {
        font-size: 12px;
        font-style: italic;
        color: #B5C4B8;
        border-top: 1px solid #345746;
        padding-top: 8px;
        margin-top: 12px;
      }
    "
  )

# Methodology
luck_table <- luck_table |>
  tab_source_note(
    source_note = html(
      paste0(
        '<div class="methodology">',
        
        '<div class="methodology-title">',
        'The Methodology',
        '</div>',
        
        '<p>',
        'This analysis measures schedule-based luck only, ',
        'not other forms of luck inherent in fantasy football, ',
        'such as injuries or outlier performances.',
        '</p>',
        
        '<p>',
        'The regular-season schedule is randomized 100,000 times ',
        'within the constraints of a valid league schedule. ',
        'Each team plays the same opponents the same number of times, ',
        'but in different weeks. With actual weekly scores held fixed, ',
        'these changes can affect regular-season records, playoff ',
        'qualification, seeding and ultimately final placement. ',
        'The table illustrates the impact of schedule luck on each team.',
        '</p>',
        
        '<div class="methodology-note">',
        'Positive luck values are favorable. Points-against curves ',
        'are approximations; displayed percentiles are empirical.',
        '</div>',
        
        '</div>'
      )
    )
  )

# Export
dir.create(
  OUTPUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)

gtsave(
  luck_table,
  filename = FILENAME,
  path = OUTPUT_DIR,
  vwidth = 1600,
  vheight = 1800,
  zoom = 2,
  expand = 0
)
