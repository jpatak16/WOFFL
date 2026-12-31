library(DBI)
library(dplyr)
library(ggplot2)
library(scales)
library(grid)
library(systemfonts)
library(ragg)
library(magick)

source("scripts/database.R")

# Configuration
rb_mode <- "starters"  # "starters" or "optimal"

start_season <- 2013
end_season <- 2026

# Plot configuration
output_dir <- "../2026"

image_width <- 1440
image_height <- 2560
image_dpi <- 200

x_limits <- c(-2,49)
y_limits <- NULL

# Manual highlights
highlights <- tribble(
  ~team_id, ~x_offset, ~y_offset, ~hjust, ~leader,
  141,        -6,       50,      1,    TRUE,
  63,        -3,       250,      1,    TRUE,
  142,        -4,     180,      0,    FALSE,
  132,        -4,     30,      1,    TRUE,
  119,        7,     30,      0,    TRUE,
  140,        4,     -30,      0,    TRUE,
  47,        14,     0,      0,    TRUE
)

# Retrieve data
rb_data <- with_database(function(con) {
  dbGetQuery(
    con,
    "WITH played_weeks AS (
        SELECT DISTINCT
            r.team_id,
            m.week_id
        FROM weekly_results r
        JOIN weekly_matchups m USING (game_id)
    )
    SELECT
        t.team_id,
        t.season,
        t.team_name,
        t.team_logo,
        o.owner_name,
        f.place,
        w.week_id,
        w.week,
        p.pro_player_id,
        p.lineup_slot_id,
        COALESCE(
            2 = ANY(p.eligible_lineup_slots), FALSE
        ) AS rb_eligible,
        p.score AS fantasy_score,
        p.game_status,
        s.pro_player_id IS NOT NULL AS stats_found,
        s.rushing_yards,
        s.receiving_yards,
        s.rushing_touchdowns,
        s.receiving_touchdowns
    FROM played_weeks g
    JOIN mappings_teams t
        ON g.team_id = t.team_id
    JOIN mappings_owners o
        ON t.owner_id = o.owner_id
    JOIN mappings_weeks w
        ON g.week_id = w.week_id
    LEFT JOIN season_final_placement f
        ON t.team_id = f.team_id
    LEFT JOIN weekly_players p
        ON g.team_id = p.team_id
        AND g.week_id = p.week_id
        AND (
            p.lineup_slot_id = 2
            OR 2 = ANY(p.eligible_lineup_slots)
        )
    LEFT JOIN weekly_player_stats s
        ON p.pro_player_id = s.pro_player_id
        AND p.week_id = s.week_id
    WHERE o.owner_type = 'human'
      AND t.season BETWEEN $1 AND $2
    ORDER BY t.season, t.team_id, w.week, p.pro_player_id",
    params = list(start_season, end_season)
  )
})

# Validate retrieved data
rb_data |>
  summarise(
    teams = n_distinct(team_id),
    player_records = sum(!is.na(pro_player_id)),
    missing_stats = sum(!is.na(pro_player_id) & !stats_found),
    missing_yards = sum(
      stats_found &
        (is.na(rushing_yards) | is.na(receiving_yards))
    ),
    missing_touchdowns = sum(
      stats_found &
        (is.na(rushing_touchdowns) | is.na(receiving_touchdowns))
    )
  ) |>
  print()

# Prepare team-weeks
team_weeks <- rb_data |>
  distinct(
    team_id, season, team_name, team_logo, owner_name,
    place, week_id, week
  )

# Prepare RB statistics
rb_candidates <- rb_data |>
  filter(
    !is.na(pro_player_id)
  ) |>
  mutate(
    scrimmage_yards = coalesce(rushing_yards, 0) + coalesce(receiving_yards, 0),
    scrimmage_touchdowns = coalesce(rushing_touchdowns, 0) + coalesce(receiving_touchdowns, 0)
  )

stopifnot(
  !anyDuplicated(
    rb_candidates |>
      select(team_id, week_id, pro_player_id)
  )
)

# Select RBs
rb_mode <- match.arg(rb_mode, c("starters", "optimal"))

selected_rbs <- if (rb_mode == "starters") {
  
  rb_candidates |>
    filter(
      lineup_slot_id == 2
    )
  
} else {
  
  rb_candidates |>
    filter(
      rb_eligible
    ) |>
    arrange(
      desc(fantasy_score), pro_player_id
    ) |>
    group_by(team_id, week_id) |>
    slice_head(n = 2) |>
    ungroup()
  
}

# Aggregate weekly production
weekly_rb_production <- selected_rbs |>
  summarise(
    rb_count = n(),
    scrimmage_yards = sum(scrimmage_yards),
    scrimmage_touchdowns = sum(scrimmage_touchdowns),
    .by = c(team_id, week_id)
  )

stopifnot(all(weekly_rb_production$rb_count <= 2))

weekly_rb_totals <- team_weeks |>
  left_join(
    weekly_rb_production,
    by = c("team_id", "week_id")
  ) |>
  mutate(
    rb_count = coalesce(rb_count, 0),
    scrimmage_yards = coalesce(scrimmage_yards, 0),
    scrimmage_touchdowns = coalesce(scrimmage_touchdowns, 0)
  )

# Aggregate seasonal production
season_rb_totals <- weekly_rb_totals |>
  summarise(
    games_played = n_distinct(week_id),
    rb_records = sum(rb_count),
    missing_rb_slots = 2L * games_played - rb_records,
    yards_raw = sum(scrimmage_yards),
    touchdowns_raw = sum(scrimmage_touchdowns),
    .by = c(team_id, season, team_name, team_logo, owner_name, place)
  )

# Normalize season totals
reference_games <- max(season_rb_totals$games_played)

season_rb_totals <- season_rb_totals |>
  mutate(
    adjustment_factor = reference_games / games_played,
    yards_adjusted = round(yards_raw * adjustment_factor),
    touchdowns_adjusted = round(touchdowns_raw * adjustment_factor),
    champion = !is.na(place) & place == 1L,
    yards_rank = min_rank(desc(yards_adjusted)),
    touchdowns_rank = min_rank(desc(touchdowns_adjusted))
  ) |>
  arrange(yards_rank, touchdowns_rank)

palette <- c(
  background = "#151B19",
  panel = "#1B2420",
  accent = "#D7F74A",
  text = "#F3F4ED",
  muted = "#AEB9B0",
  point = "#85948A",
  champion = "#B49AFF",
  grid = "#34423A"
)

# Prepare league logo
league_logo <- image_read("../Logo/WhitePNG.png") |>
  image_colorize(
    opacity = 100,
    color = unname(palette["accent"])
  ) |>
  image_trim() |>
  as.raster()

highlight_logo_size <- 0.25
highlight_ring_size <- 0.33
highlight_ring_width <- 1

highlight_team_font_size <- 14
highlight_owner_font_size <- 11
highlight_place_font_size <- 10

available_fonts <- system_fonts()$family

font_display <- c(
  "Barlow Condensed",
  "Arial Narrow",
  "Bahnschrift",
  "Arial",
  "sans"
)

font_display <- font_display[
  font_display %in% c(available_fonts, "sans")
][1]

font_body <- if ("Bahnschrift" %in% available_fonts) {
  "Bahnschrift"
} else {
  "sans"
}

# Prepare plot data
plot_data <- season_rb_totals |>
  mutate(
    team_type = factor(
      if_else(champion, "Champions", "All other teams"),
      levels = c("All other teams", "Champions")
    )
  ) |>
  arrange(champion)

mode_label <- if (rb_mode == "starters") {
  "Two starting RBs per week"
} else {
  "Two highest-scoring rostered RBs per week"
}
# Prepare manual highlights
stopifnot(
  !anyDuplicated(highlights$team_id),
  all(highlights$team_id %in% plot_data$team_id),
  all(highlights$hjust %in% c(0, 0.5, 1))
)

highlight_data <- highlights |>
  left_join(
    plot_data, 
    by = "team_id"
  ) |>
  mutate(
    label_x = touchdowns_adjusted + x_offset,
    label_y = yards_adjusted + y_offset
  )

# Mask logos to a circular boundary
mask_logo <- function(logo) {
  
  height <- nrow(logo)
  width <- ncol(logo)
  
  distance_squared <- outer(
    seq_len(height) - (height + 1) / 2,
    seq_len(width) - (width + 1) / 2,
    function(y, x) y^2 + x^2
  )
  
  radius <- min(height, width) / 2
  
  logo[distance_squared > radius^2] <- "#00000000"
  
  logo
}

# Retrieve highlight logos
highlight_logos <- list()

if (nrow(highlight_data) > 0L) {
  
  source("scripts/s3.R")
  
  highlight_logos <- with_s3(function(request) {
    
    logos <- lapply(highlight_data$team_logo, function(key) {
      
      if (is.na(key) || !nzchar(key)) {
        stop("A highlighted team is missing its logo.")
      }
      
      object <- read_s3_object(key, request)
      
      image <- image_read(object$body)[1]
      
      image |>
        image_resize("400x400") |>
        image_extent(
          geometry = "400x400",
          gravity = "center",
          color = "transparent"
        ) |>
        as.raster() |>
        mask_logo()
    })
    
    setNames(logos, as.character(highlight_data$team_id))
  })
}

# Construct scatterplot
p <- ggplot(
    plot_data,
    aes(
      x = touchdowns_adjusted,
      y = yards_adjusted
    )
  ) +
  geom_blank(
    data = plot_data
  ) +
  geom_point(
    data = filter(
      plot_data,
      !champion,
      !team_id %in% highlights$team_id
    ),
    aes(color = team_type),
    size = 2.8,
    alpha = 0.65
  ) +
  geom_point(
    data = filter(
      plot_data,
      champion,
      !team_id %in% highlights$team_id
    ),
    aes(color = team_type),
    size = 2.8,
    alpha = 1
  ) +
  scale_color_manual(
    values = c(
      "All other teams" = unname(palette["point"]),
      "Champions" = unname(palette["champion"])
    ),
    name = NULL
  ) +
  scale_x_continuous(
    breaks = breaks_width(5),
    minor_breaks = breaks_width(1),
    expand = expansion(mult = 0.07)
  ) +
  scale_y_continuous(
    breaks = breaks_width(500),
    minor_breaks = breaks_width(250),
    labels = label_comma(),
    expand = expansion(mult = 0.06)
  ) +
  coord_cartesian(
    xlim = x_limits,
    ylim = y_limits
  ) +
  labs(
    x = "SCRIMMAGE TOUCHDOWNS",
    y = "SCRIMMAGE YARDS"
  ) +
  theme_minimal(base_family = font_body) +
  theme(
    plot.background = element_rect(
      fill = palette["background"],
      color = NA
    ),
    panel.background = element_rect(
      fill = palette["panel"],
      color = NA
    ),
    panel.border = element_rect(
      color = palette["grid"],
      fill = NA,
      linewidth = 0.7
    ),
    panel.grid.major.y = element_line(
      color = palette["grid"],
      linewidth = 0.6
    ),
    panel.grid.major.x = element_line(
      color = palette["grid"],
      linewidth = 0.4,
      linetype = "dashed"
    ),
    panel.grid.minor.y = element_line(
      color = palette["grid"],
      linewidth = 0.2
    ),
    panel.grid.minor.x = element_blank(),
    axis.text = element_text(
      color = palette["muted"],
      size = 12
    ),
    axis.title = element_text(
      color = palette["text"],
      family = font_display,
      face = "bold",
      size = 17
    ),
    axis.title.x = element_text(
      margin = margin(t = 14)
    ),
    axis.title.y = element_text(
      margin = margin(r = 14)
    ),
    legend.position = "none",
    legend.justification = "left",
    legend.text = element_text(
      color = palette["muted"],
      size = 12
    ),
    legend.background = element_blank(),
    plot.margin = margin(8, 22, 12, 18)
  )

# Construct highlight markers
make_highlight_marker <- function(logo) {
  
  ring_radius <- highlight_ring_size / 2
  
  arc_angles <- list(
    seq(12, 78, length.out = 60),
    seq(102, 168, length.out = 60),
    seq(192, 258, length.out = 60),
    seq(282, 348, length.out = 60)
  )
  
  ring_segments <- lapply(arc_angles, function(angles) {
    
    radians <- angles * pi / 180
    
    linesGrob(
      x = unit(0.5, "npc") +
        unit(ring_radius * cos(radians), "in"),
      y = unit(0.5, "npc") +
        unit(ring_radius * sin(radians), "in"),
      gp = gpar(
        col = palette["accent"],
        lwd = highlight_ring_width,
        lineend = "round"
      )
    )
  })
  
  grobTree(
    circleGrob(
      r = unit(ring_radius, "in"),
      gp = gpar(
        fill = palette["background"],
        col = NA
      )
    ),
    rasterGrob(
      image = logo,
      width = unit(highlight_logo_size, "in"),
      height = unit(highlight_logo_size, "in"),
      interpolate = TRUE
    ),
    children = do.call(gList, ring_segments)
  )
}

# Add highlight annotations
if (nrow(highlight_data) > 0L) {
  
  p <- p +
    geom_segment(
      data = filter(highlight_data, leader),
      aes(
        x = touchdowns_adjusted,
        y = yards_adjusted,
        xend = label_x,
        yend = label_y
      ),
      inherit.aes = FALSE,
      color = palette["accent"],
      linewidth = 0.4,
      alpha = 0.8
    ) +
    geom_text(
      data = highlight_data,
      aes(
        x = label_x,
        y = label_y,
        label = team_name,
        hjust = hjust
      ),
      inherit.aes = FALSE,
      family = font_display,
      fontface = "bold",
      color = palette["text"],
      size = highlight_team_font_size / ggplot2::.pt,
      vjust = -0.5
    ) +
    geom_text(
      data = highlight_data,
      aes(
        x = label_x,
        y = label_y,
        label = paste(owner_name, season, sep = " / "),
        hjust = hjust
      ),
      inherit.aes = FALSE,
      family = font_body,
      color = palette["muted"],
      size = highlight_owner_font_size / ggplot2::.pt,
      vjust = 1
    ) +
    geom_text(
      data = highlight_data,
      aes(
        x = label_x,
        y = label_y,
        label = case_when(
          champion ~ "CHAMPION",
          is.na(place) ~ "",
          TRUE ~ paste("FINISHED", ordinal(place))
        ),
        hjust = hjust
      ),
      inherit.aes = FALSE,
      family = font_body,
      fontface = "bold",
      color = ifelse(
        highlight_data$champion,
        palette["champion"],
        palette["muted"]
      ),
      size = highlight_place_font_size / ggplot2::.pt,
      vjust = 2.8
    )
}

# Add highlight markers
if (nrow(highlight_data) > 0L) {
  
  for (i in seq_len(nrow(highlight_data))) {
    
    team <- highlight_data[i, ]
    
    marker <- make_highlight_marker(
      highlight_logos[[as.character(team$team_id)]]
    )
    
    p <- p +
      annotation_custom(
        grob = marker,
        xmin = team$touchdowns_adjusted,
        xmax = team$touchdowns_adjusted,
        ymin = team$yards_adjusted,
        ymax = team$yards_adjusted
      )
  }
}

# Construct and export graphic
save_plot <- function(plot, path) {
  
  agg_png(
    filename = path,
    width = image_width,
    height = image_height,
    units = "px",
    res = image_dpi,
    background = palette["background"]
  )
  
  on.exit(grDevices::dev.off(), add = TRUE)
  
  grid.newpage()
  
  pushViewport(
    viewport(
      layout = grid.layout(
        nrow = 3,
        heights = unit.c(
          unit(1.65, "in"),
          unit(1, "null"),
          unit(0.85, "in")
        )
      )
    )
  )
  
  # Draw header
  pushViewport(viewport(layout.pos.row = 1))
  
  grid.rect(
    y = unit(1, "npc"),
    height = unit(5, "pt"),
    just = "top",
    gp = gpar(fill = palette["accent"], col = NA)
  )
  
  grid.raster(
    league_logo,
    x = unit(0.945, "npc"),
    y = unit(0.50, "npc"),
    width = unit(1.20, "in"),
    just = "right",
    interpolate = TRUE
  )
  
  title_style <- gpar(
    col = palette["text"],
    fontfamily = font_display,
    fontface = "bold.italic",
    fontsize = 44
  )
  
  title_left <- textGrob(
    "GROUND & ",
    x = unit(0.055, "npc"),
    y = unit(0.65, "npc"),
    just = "left",
    gp = title_style
  )
  
  grid.draw(title_left)
  
  grid.text(
    "POUND.",
    x = unit(0.055, "npc") + grobWidth(title_left),
    y = unit(0.65, "npc"),
    just = "left",
    gp = gpar(
      col = palette["accent"],
      fontfamily = font_display,
      fontface = "bold.italic",
      fontsize = 44
    )
  )
  
  grid.text(
    paste0(
      start_season, "–", end_season,
      " / ",
      if (rb_mode == "starters") {
        "Season totals for the two RB starting slots"
      } else {
        "Season totals for the two highest-scoring rostered RBs each week"
      }
    ),
    x = unit(0.055, "npc"),
    y = unit(0.30, "npc"),
    just = "left",
    gp = gpar(
      col = palette["muted"],
      fontfamily = font_body,
      fontsize = 12
    )
  )
  
  popViewport()
  
  # Scatterplot
  print(
    plot,
    vp = viewport(layout.pos.row = 2),
    newpage = FALSE
  )
  
  # Footer
  pushViewport(viewport(layout.pos.row = 3))
  
  grid.segments(
    x0 = 0.055,
    x1 = 0.945,
    y0 = 0.92,
    y1 = 0.92,
    gp = gpar(
      col = palette["grid"],
      lwd = 1
    )
  )
  
  grid.text(
    "METHODOLOGY",
    x = 0.055,
    y = 0.72,
    just = "left",
    gp = gpar(
      col = palette["muted"],
      fontsize = 10,
      fontfamily = font_body,
      fontface = "bold"
    )
  )
  
  grid.text(
    paste0(
      "Scrimmage yards and TDs = rushing + receiving.\n",
      "Shorter seasons are prorated to ",
      reference_games,
      " fantasy games\n",
      "to account for byes and schedule differences."
    ),
    x = 0.055,
    y = 0.34,
    just = "left",
    gp = gpar(
      col = palette["muted"],
      fontsize = 9,
      fontfamily = font_body,
      lineheight = 1.2
    )
  )
  
  # Legend
  grid.points(
    x = unit(c(0.75, 0.75), "npc"),
    y = unit(c(0.65, 0.35), "npc"),
    pch = 16,
    size = unit(2.8, "mm"),
    gp = gpar(
      col = c(
        palette["point"],
        palette["champion"]
      ),
      alpha = c(0.65, 1)
    )
  )
  
  grid.text(
    c("All other teams", "Champions"),
    x = unit(c(0.78, 0.78), "npc"),
    y = unit(c(0.65, 0.35), "npc"),
    just = "left",
    gp = gpar(
      col = palette["muted"],
      fontsize = 11,
      fontfamily = font_body
    )
  )
  
  popViewport(2)
}

# Export
dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

save_plot(
  p,
  file.path(
    output_dir,
    paste0("ground_and_pound_", rb_mode, "_2026.png")
  )
)
