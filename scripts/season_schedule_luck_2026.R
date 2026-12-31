library(DBI)
library(dplyr)
library(tidyr)

# Configuration
SEASON <- 2026
N_SIMS <- 100000
SEED <- 1326
POSTSEASON_WEEKS <- 14:16
RS_WEEKS <- 1:(POSTSEASON_WEEKS[1]-1)
HOT_FINISH_WEEKS <- 7:max(RS_WEEKS)
WRITE_TO_DB <- TRUE

# Database connection
source("scripts/database.R")

# Retrieve season data
games <- with_database(function(con) {
  dbGetQuery(
    con,
    "SELECT
        w.season,
        w.week,
        w.reg_po,
        m.game_id,
        t.team_id,
        o.owner_name AS team,
        o.owner_type,
        r.score,
        r.result,
        m.team_1_id,
        m.team_2_id,
        m.team_3_id,
        p.place AS actual_finish
    FROM weekly_results r
    JOIN weekly_matchups m USING (game_id)
    JOIN mappings_weeks w USING (week_id)
    JOIN mappings_teams t ON r.team_id = t.team_id
    JOIN mappings_owners o USING (owner_id)
    LEFT JOIN season_final_placement p ON t.team_id = p.team_id
    WHERE w.season = $1
    ORDER BY w.week, t.team_id",
    params = list(as.integer(SEASON))
  )
})

# Identify season participants
teams <- games |>
  distinct(team_id, team, owner_type, actual_finish) |>
  arrange(team_id)

human_teams <- teams |>
  filter(
    owner_type == "human"
  )

# Separate regular-season and postseason results
regular_season_games <- games |>
  filter(
    week %in% RS_WEEKS
  )

postseason_games <- games |>
  filter(
    week %in% POSTSEASON_WEEKS
  )

# Construct complete postseason scoring grid
postseason_scores <- expand_grid(
    team_id = human_teams$team_id,
    week = POSTSEASON_WEEKS
  ) |>
  left_join(
    human_teams |>
      select(team_id, team),
    by = "team_id"
  ) |>
  left_join(
    postseason_games |>
      select(team_id, week, score),
    by = c("team_id", "week")
  ) |>
  arrange(week, team_id)

# Identify missing postseason scores
missing_postseason_scores <- postseason_scores |>
  filter(
    is.na(score)
  )

# Validate missing postseason score counts
expected_missing <- c(2L, 0L, 1L)

actual_missing <- tabulate(
  match(
    missing_postseason_scores$week,
    POSTSEASON_WEEKS
  ),
  nbins = length(POSTSEASON_WEEKS)
)

if (!identical(actual_missing, expected_missing)) {
  stop("Unexpected missing postseason scores. Check database completeness.")
}

# Require interactive input when postseason scores are missing
if (nrow(missing_postseason_scores) > 0L && !interactive()) {
  stop("Run this script in an interactive R session to enter missing postseason scores.")
}

# Collect missing postseason scores
for (i in which(is.na(postseason_scores$score))) {
  
  repeat {
    
    input <- readline(
      prompt = sprintf(
        "Enter Week %d score for %s: ",
        postseason_scores$week[i],
        postseason_scores$team[i]
      )
    )
    
    score <- suppressWarnings(as.numeric(input))
    
    if (is.finite(score)) {
      postseason_scores$score[i] <- score
      break
    }
    
    message("Invalid input. Please enter a numeric score.")
  }
}

# Identify potential postseason ties
postseason_scores <- postseason_scores |>
  mutate(
    tiebreak_rank = 1L
  )

postseason_ties <- postseason_scores |>
  filter(
    n() > 1L,
    .by = c(week, score)
  ) |>
  group_by(week, score) |>
  group_split()

# Require interactive input when postseason tiebreakers exist
if (length(postseason_ties) > 0L && !interactive()) {
  stop("Run this script in an interactive R session to resolve postseason ties.")
}

# Resolve postseason ties
for (tie in postseason_ties) {
  
  remaining <- tie
  rank <- 1L
  
  while (nrow(remaining) > 1L) {
    
    cat(sprintf(
      "\nWeek %d postseason tie: %.2f points\n",
      tie$week[1],
      tie$score[1]
    ))
    
    for (j in seq_len(nrow(remaining))) {
      cat(sprintf(
        "%d. %s\n", 
        j, 
        remaining$team[j]
      ))
    }
    
    repeat {
      
      input <- readline("Select the tiebreaker winner: ")
      choice <- suppressWarnings(as.numeric(input))
      
      if (is.finite(choice) &&
          choice == floor(choice) &&
          choice %in% seq_len(nrow(remaining))) {
        break
      }
      
      message("Invalid selection. Please try again.")
    }
    
    postseason_scores$tiebreak_rank[
      postseason_scores$week == tie$week[1] &
        postseason_scores$team_id == remaining$team_id[choice]
    ] <- rank
    
    remaining <- remaining[-choice, ]
    rank <- rank + 1L
  }
  
  postseason_scores$tiebreak_rank[
    postseason_scores$week == tie$week[1] &
      postseason_scores$team_id == remaining$team_id[1]
  ] <- rank
}

# Regular-season configuration
N_TEAMS <- nrow(teams)
N_WEEKS <- length(RS_WEEKS)

team_ids <- teams$team_id
ghost_idx <- which(teams$owner_type == "ghost")
human_idx <- which(teams$owner_type == "human")

stopifnot(
  N_TEAMS == 12L,
  length(ghost_idx) == 1L,
  length(human_idx) == 11L,
  nrow(regular_season_games) == N_TEAMS * N_WEEKS,
  !anyDuplicated(regular_season_games[c("team_id", "week")]),
  all(is.finite(regular_season_games$score))
)

# Identify actual opponents
regular_season_games <- regular_season_games |>
  mutate(
    opponent_id = if_else(
      team_id == team_1_id,
      team_2_id,
      team_1_id
    )
  )

# Initialize matrices
rs_scores <- matrix(
  NA_real_,
  nrow = N_TEAMS,
  ncol = N_WEEKS,
  dimnames = list(teams$team, paste0("wk", RS_WEEKS))
)

actual_schedule <- matrix(
  NA_integer_,
  nrow = N_TEAMS,
  ncol = N_WEEKS,
  dimnames = dimnames(rs_scores)
)

matchup_counts <- matrix(
  0L,
  nrow = N_TEAMS,
  ncol = N_TEAMS,
  dimnames = list(teams$team, teams$team)
)

# Populate matrices
for (i in 1:nrow(regular_season_games)) {
  
  t <- match(regular_season_games$team_id[i], team_ids)
  o <- match(regular_season_games$opponent_id[i], team_ids)
  w <- regular_season_games$week[i]
  
  rs_scores[t, w] <- regular_season_games$score[i]
  actual_schedule[t, w] <- o
  matchup_counts[t, o] <- matchup_counts[t, o] + 1L
}

# Validate matrices
stopifnot(
  !anyNA(rs_scores),
  !anyNA(actual_schedule),
  all(rowSums(matchup_counts) == N_WEEKS),
  all(diag(matchup_counts) == 0L),
  all(matchup_counts == t(matchup_counts)),
  all(vapply(seq_len(N_WEEKS), function(w) {
    all(actual_schedule[actual_schedule[, w], w] == seq_len(N_TEAMS))
  }, logical(1)))
)

# Validate fixed qualification tiebreakers
stopifnot(
  !anyDuplicated(
    round(
      rowSums(rs_scores[human_idx, , drop = FALSE]),
      2
    )
  ),
  !anyDuplicated(
    round(
      rowSums(
        rs_scores[human_idx, HOT_FINISH_WEEKS, drop = FALSE]
      ),
      2
    )
  )
)

# Validate a regular-season schedule
validate_schedule <- function(schedule) {
  
  if (!is.matrix(schedule) ||
      !identical(dim(schedule), c(N_TEAMS, N_WEEKS))) {
    return(FALSE)
  }
  
  if (anyNA(schedule) ||
      !all(schedule %in% seq_len(N_TEAMS))) {
    return(FALSE)
  }
  
  # Check each week's matchups
  for (w in seq_len(N_WEEKS)) {
    
    opponents <- schedule[, w]
    
    # No self-matchups
    if (any(opponents == seq_len(N_TEAMS))) {
      return(FALSE)
    }
    
    # All matchups must be reciprocal
    if (any(opponents[opponents] != seq_len(N_TEAMS))) {
      return(FALSE)
    }
  }
  
  # No consecutive matchups against the same opponent
  if (any(
    schedule[, -1L] == schedule[, -N_WEEKS]
  )) {
    return(FALSE)
  }
  
  # Preserve actual matchup frequencies
  simulated_counts <- t(vapply(
    seq_len(N_TEAMS),
    function(t) {
      tabulate(schedule[t, ], nbins = N_TEAMS)
    },
    integer(N_TEAMS)
  ))
  
  if (!all(simulated_counts == matchup_counts)) {
    return(FALSE)
  }
  
  TRUE
}

# Validate actual regular-season schedule
if (!validate_schedule(actual_schedule)) {
  stop("Actual regular-season schedule failed validation.")
}

# Generate a randomized regular-season schedule
generate_schedule <- function(max_attempts = 10000L, max_permutation_attempts = 1000L) {
  
  for (attempt in seq_len(max_attempts)) {
    
    remaining <- matchup_counts
    
    schedule <- matrix(
      NA_integer_,
      nrow = N_TEAMS,
      ncol = N_WEEKS
    )
    
    valid <- TRUE
    
    for (w in seq_len(N_WEEKS)) {
      
      available <- seq_len(N_TEAMS)
      
      while (length(available) > 0L) {
        
        # Identify eligible opponents for each available team
        eligible <- lapply(available, function(t) {
          
          opponents <- available[
            remaining[t, available] > 0L &
              available != t
          ]
          
          if (w > 1L) {
            opponents <- opponents[
              opponents != schedule[t, w - 1L]
            ]
          }
          
          opponents
        })
        
        n_eligible <- lengths(eligible)
        
        # Restart if any team cannot be paired
        if (any(n_eligible == 0L)) {
          valid <- FALSE
          break
        }
        
        # Randomly select among the most constrained teams
        candidates <- which(n_eligible == min(n_eligible))
        selected <- candidates[
          sample.int(length(candidates), 1L)
        ]
        
        t <- available[selected]
        
        # Randomly select an eligible opponent
        opponents <- eligible[[selected]]
        o <- opponents[
          sample.int(length(opponents), 1L)
        ]
        
        # Record reciprocal matchups
        schedule[t, w] <- o
        schedule[o, w] <- t
        
        # Decrement remaining matchup requirements
        remaining[t, o] <- remaining[t, o] - 1L
        remaining[o, t] <- remaining[o, t] - 1L
        
        # Remove paired teams from this week
        available <- available[
          !available %in% c(t, o)
        ]
      }
      
      if (!valid) {
        break
      }
    }
    
    if (valid && validate_schedule(schedule)) {
      
      # Randomize week order to reduce construction-order bias
      for (permutation_attempt in seq_len(max_permutation_attempts)) {
        
        week_order <- sample.int(N_WEEKS)
        
        randomized_schedule <- schedule[
          , week_order, drop = FALSE
        ]
        
        # Reject consecutive rematches
        if (any(
          randomized_schedule[, -1L] ==
          randomized_schedule[, -N_WEEKS]
        )) {
          next
        }
        
        # Validate the final randomized schedule
        if (!validate_schedule(randomized_schedule)) {
          stop("Randomized schedule failed validation.")
        }
        
        return(randomized_schedule)
      }
      
      # Restart schedule construction if no permutation succeeds
    }
  }
  
  stop("Unable to generate a valid schedule within the attempt limit.")
}

# Precompute ghost scores by opponent and week
ghost_scores <- matrix(
  NA_real_,
  nrow = N_TEAMS,
  ncol = N_WEEKS,
  dimnames = dimnames(rs_scores)
)

for (t in human_idx) {
  
  included_teams <- setdiff(human_idx, t)
  
  ghost_scores[t, ] <- colMeans(
    rs_scores[included_teams, , drop = FALSE]
  )
}

# Apply league ghost score rounding
ghost_scores <- floor(ghost_scores * 100 + 0.5 + 1e-9) / 100

# Calculate regular-season outcomes for a given schedule
calculate_regular_season <- function(schedule) {
  
  scores <- rs_scores
  
  # Recalculate ghost scores based on assigned opponents
  scores[ghost_idx, ] <- ghost_scores[
    cbind(
      schedule[ghost_idx, ],
      seq_len(N_WEEKS)
    )
  ]
  
  # Retrieve each team's opponent scores
  opponent_scores <- matrix(
    scores[
      cbind(
        as.vector(schedule),
        rep(
          seq_len(N_WEEKS), 
          each = N_TEAMS
        )
      )
    ],
    nrow = N_TEAMS,
    ncol = N_WEEKS
  )
  
  # Calculate weekly results
  results <- (scores > opponent_scores) +
    0.5 * (scores == opponent_scores)
  
  # Calculate head-to-head wins
  h2h_wins <- matrix(
    0,
    nrow = N_TEAMS,
    ncol = N_TEAMS
  )
  
  for (w in seq_len(N_WEEKS)) {
    idx <- cbind(seq_len(N_TEAMS), schedule[, w])
    
    h2h_wins[idx] <- h2h_wins[idx] + results[, w]
  }
  
  # Return regular-season statistics
  list(
    wins = rowSums(results),
    pf = round(rowSums(scores), 2),
    pa = round(rowSums(opponent_scores), 2),
    hot_finish_wins = rowSums(
      results[, HOT_FINISH_WEEKS, drop = FALSE]
    ),
    hot_finish_pf = round(
      rowSums(scores[, HOT_FINISH_WEEKS, drop = FALSE]),
      2
    ),
    h2h_wins = h2h_wins
  )
}

# Select a team using wins, head-to-head, and points for
select_by_record <- function(candidates, rs) {
  
  # Primary criterion: regular-season wins
  tied <- candidates[
    rs$wins[candidates] == max(rs$wins[candidates])
  ]
  
  if (length(tied) == 1L) {
    return(tied)
  }
  
  # Secondary criterion: head-to-head winning percentage
  h2h_pct <- rowSums(
    rs$h2h_wins[tied, tied, drop = FALSE]
  ) / rowSums(
    matchup_counts[tied, tied, drop = FALSE]
  )
  
  tied <- tied[h2h_pct == max(h2h_pct)]
  
  if (length(tied) == 1L) {
    return(tied)
  }
  
  # Tertiary criterion: regular-season points for
  tied <- tied[
    rs$pf[tied] == max(rs$pf[tied])
  ]
  
  if (length(tied) != 1L) {
    stop("Unresolved playoff qualification tiebreaker.")
  }
  
  return(tied)
}

# Determine playoff qualifiers and bracket seeds
calculate_seeds <- function(rs) {
  
  remaining <- human_idx
  
  # Seed 1: Regular-season champion
  seed_1 <- select_by_record(remaining, rs)
  remaining <- setdiff(remaining, seed_1)
  
  # Seed 2: Highest remaining points for
  seed_2 <- remaining[which.max(rs$pf[remaining])]
  remaining <- setdiff(remaining, seed_2)
  
  # Third qualifier: Best remaining record
  qualifier_3 <- select_by_record(remaining, rs)
  remaining <- setdiff(remaining, qualifier_3)
  
  # Fourth qualifier: Best remaining record
  qualifier_4 <- select_by_record(remaining, rs)
  remaining <- setdiff(remaining, qualifier_4)
  
  # Fifth qualifier: Hot Finish Wildcard
  qualifier_5 <- remaining[
    order(
      -rs$hot_finish_wins[remaining],
      -rs$hot_finish_pf[remaining]
    )[1L]
  ]
  remaining <- setdiff(remaining, qualifier_5)
  
  # Sixth qualifier: Highest remaining points for
  qualifier_6 <- remaining[which.max(rs$pf[remaining])]
  remaining <- setdiff(remaining, qualifier_6)
  
  # Reseed qualifiers 3–6 by wins, then points for
  qualifiers <- c(
    qualifier_3,
    qualifier_4,
    qualifier_5,
    qualifier_6
  )
  
  seeds_3_to_6 <- qualifiers[
    order(
      -rs$wins[qualifiers],
      -rs$pf[qualifiers]
    )
  ]
  
  # Seed non-playoff teams by wins, then points for
  seeds_7_to_11 <- remaining[
    order(
      -rs$wins[remaining],
      -rs$pf[remaining]
    )
  ]
  
  # Return team indices in seed order
  c(
    seed_1,
    seed_2,
    seeds_3_to_6,
    seeds_7_to_11
  )
}

# Prepare postseason score and tiebreaker matrices
po_scores <- matrix(
  NA_real_,
  nrow = N_TEAMS,
  ncol = length(POSTSEASON_WEEKS),
  dimnames = list(
    teams$team,
    paste0("wk", POSTSEASON_WEEKS)
  )
)

po_tiebreaks <- matrix(
  NA_integer_,
  nrow = N_TEAMS,
  ncol = length(POSTSEASON_WEEKS),
  dimnames = dimnames(po_scores)
)

# Populate postseason matrices
for (i in seq_len(nrow(postseason_scores))) {
  
  t <- match(postseason_scores$team_id[i], team_ids)
  w <- match(postseason_scores$week[i], POSTSEASON_WEEKS)
  
  po_scores[t, w] <- postseason_scores$score[i]
  po_tiebreaks[t, w] <- postseason_scores$tiebreak_rank[i]
}

# Validate postseason matrices
stopifnot(
  all(is.finite(po_scores[human_idx, ])),
  !anyNA(po_tiebreaks[human_idx, ]),
  all(is.na(po_scores[ghost_idx, ])),
  all(is.na(po_tiebreaks[ghost_idx, ]))
)

# Resolve a postseason matchup
resolve_matchup <- function(participants, week) {
  
  w <- match(week, POSTSEASON_WEEKS)
  
  participants[
    order(
      -po_scores[participants, w],
      po_tiebreaks[participants, w]
    )
  ]
}

# Calculate final postseason placements
calculate_postseason <- function(seeds) {
  
  w1 <- POSTSEASON_WEEKS[1]
  w2 <- POSTSEASON_WEEKS[2]
  w3 <- POSTSEASON_WEEKS[3]
  
  # First round
  a <- resolve_matchup(seeds[c(3, 6)], w1)
  b <- resolve_matchup(seeds[c(4, 5)], w1)
  c <- resolve_matchup(seeds[c(7, 11)], w1)
  d <- resolve_matchup(seeds[c(8, 9, 10)], w1)
  
  # Second round
  e <- resolve_matchup(c(seeds[2], a[1]), w2)
  f <- resolve_matchup(c(seeds[1], b[1]), w2)
  g <- resolve_matchup(c(a[2], c[1]), w2)
  h <- resolve_matchup(c(b[2], d[1]), w2)
  i <- resolve_matchup(c(c[2], d[2:3]), w2)
  
  # Final round
  championship <- resolve_matchup(c(e[1], f[1]), w3)
  third_place <- resolve_matchup(c(e[2], f[2]), w3)
  consolidation <- resolve_matchup(c(g[1], h[1]), w3)
  seventh_place <- resolve_matchup(c(g[2], h[2]), w3)
  last_place <- resolve_matchup(i[2:3], w3)
  
  # Arrange teams in final placement order
  finish_order <- c(
    championship,
    third_place,
    consolidation,
    seventh_place,
    i[1],
    last_place
  )
  
  # Convert finishing order into team-indexed placements
  placements <- rep(NA_integer_, N_TEAMS)
  placements[finish_order] <- seq_along(finish_order)
  
  return(placements)
}

# Reconstruct actual season outcomes
actual_rs <- calculate_regular_season(actual_schedule)
actual_seeds <- calculate_seeds(actual_rs)
actual_placements <- calculate_postseason(actual_seeds)

# Validate actual postseason bye teams
expected_byes <- data.frame(
  team_id = team_ids[
    c(
      actual_seeds[1:2],
      which(actual_placements == 9L)
    )
  ],
  week = POSTSEASON_WEEKS[c(1, 1, 3)]
)

stopifnot(
  setequal(
    expected_byes,
    missing_postseason_scores |>
      select(team_id, week)
  )
)

# Validate actual ghost scores
stopifnot(
  all(
    abs(
      rs_scores[ghost_idx, ] -
        ghost_scores[
          cbind(
            actual_schedule[ghost_idx, ],
            seq_len(N_WEEKS)
          )
        ]
    ) < 1e-9
  )
)

# Retrieve recorded regular-season wins
actual_recorded_wins <- regular_season_games |>
  group_by(team_id) |>
  summarise(
    wins = sum(result),
    .groups = "drop"
  ) |>
  arrange(match(team_id, team_ids))

# Validate actual regular-season records
stopifnot(
  identical(actual_recorded_wins$team_id, team_ids),
  all(actual_rs$wins == actual_recorded_wins$wins)
)

# Validate actual final placements
stopifnot(
  !anyNA(teams$actual_finish[human_idx]),
  all(
    actual_placements[human_idx] ==
      teams$actual_finish[human_idx]
  ),
  is.na(actual_placements[ghost_idx])
)

message("Actual season replay passed all validation checks.")

# Initialize simulation accumulators
sim_totals <- list(
  
  # Regular-season wins
  wins_sum = numeric(N_TEAMS),
  wins_min = rep(Inf, N_TEAMS),
  wins_max = rep(-Inf, N_TEAMS),
  wins_below = integer(N_TEAMS),
  wins_equal = integer(N_TEAMS),
  
  # Points against
  pa_sum = numeric(N_TEAMS),
  pa_min = rep(Inf, N_TEAMS),
  pa_max = rep(-Inf, N_TEAMS),
  pa_above = integer(N_TEAMS),
  pa_equal = integer(N_TEAMS),
  
  # Playoff qualification
  rs_champ_count = integer(N_TEAMS),
  playoff_count = integer(N_TEAMS),
  bye_count = integer(N_TEAMS),
  
  # Final placement
  finish_counts = matrix(
    0L,
    nrow = N_TEAMS,
    ncol = length(human_idx),
    dimnames = list(
      teams$team,
      seq_along(human_idx)
    )
  )
)

# Initialize random number generator
set.seed(SEED)

# Run season simulations
simulation_start <- Sys.time()

for (sim in seq_len(N_SIMS)) {
  
  # Simulate season
  schedule <- generate_schedule()
  rs <- calculate_regular_season(schedule)
  seeds <- calculate_seeds(rs)
  placements <- calculate_postseason(seeds)
  
  # Aggregate regular-season wins
  sim_totals$wins_sum <- sim_totals$wins_sum + rs$wins
  
  sim_totals$wins_min <- pmin(
    sim_totals$wins_min, rs$wins
  )
  
  sim_totals$wins_max <- pmax(
    sim_totals$wins_max, rs$wins
  )
  
  sim_totals$wins_below <- sim_totals$wins_below +
    (rs$wins < actual_rs$wins)
  
  sim_totals$wins_equal <- sim_totals$wins_equal +
    (rs$wins == actual_rs$wins)
  
  # Aggregate points against
  sim_totals$pa_sum <- sim_totals$pa_sum + rs$pa
  
  sim_totals$pa_min <- pmin(
    sim_totals$pa_min, rs$pa
  )
  
  sim_totals$pa_max <- pmax(
    sim_totals$pa_max, rs$pa
  )
  
  sim_totals$pa_above <- sim_totals$pa_above +
    (rs$pa > actual_rs$pa)
  
  sim_totals$pa_equal <- sim_totals$pa_equal +
    (rs$pa == actual_rs$pa)
  
  # Aggregate playoff qualification outcomes
  sim_totals$rs_champ_count[seeds[1]] <-
    sim_totals$rs_champ_count[seeds[1]] + 1L
  
  sim_totals$playoff_count[seeds[1:6]] <-
    sim_totals$playoff_count[seeds[1:6]] + 1L
  
  sim_totals$bye_count[seeds[1:2]] <-
    sim_totals$bye_count[seeds[1:2]] + 1L
  
  # Aggregate final placements
  finish_idx <- cbind(
    human_idx,
    placements[human_idx]
  )
  
  sim_totals$finish_counts[finish_idx] <-
    sim_totals$finish_counts[finish_idx] + 1L
  
  # Report simulation progress
  if (sim %% 1000L == 0L || sim == N_SIMS) {
    
    elapsed <- as.numeric(
      difftime(
        Sys.time(),
        simulation_start,
        units = "secs"
      )
    )
    
    remaining <- elapsed / sim * (N_SIMS - sim)
    
    message(sprintf(
      "%s / %s (%.1f%%) | Elapsed: %.1f min | ETA: %.1f min",
      format(sim, big.mark = ","),
      format(N_SIMS, big.mark = ","),
      100 * sim / N_SIMS,
      elapsed / 60,
      remaining / 60
    ))
  }
}

message("Season simulations complete.")

# Validate simulation results
stopifnot(
  
  # Six regular-season matchups per week
  sum(sim_totals$wins_sum) ==
    N_SIMS * N_WEEKS * N_TEAMS / 2,
  
  # Exactly one regular-season champion per simulation
  sum(sim_totals$rs_champ_count) == N_SIMS,
  
  # Exactly six playoff qualifiers per simulation
  sum(sim_totals$playoff_count) == 6L * N_SIMS,
  
  # Exactly two first-round byes per simulation
  sum(sim_totals$bye_count) == 2L * N_SIMS,
  
  # Every human team receives one placement per simulation
  all(
    rowSums(sim_totals$finish_counts)[human_idx] == N_SIMS
  ),
  
  # Every final placement is assigned once per simulation
  all(
    colSums(sim_totals$finish_counts) == N_SIMS
  ),
  
  # Ghost team is excluded from postseason outcomes
  sim_totals$rs_champ_count[ghost_idx] == 0L,
  sim_totals$playoff_count[ghost_idx] == 0L,
  sim_totals$bye_count[ghost_idx] == 0L,
  all(sim_totals$finish_counts[ghost_idx, ] == 0L),
  
  # Qualification probabilities follow logical constraints
  all(sim_totals$rs_champ_count <= sim_totals$bye_count),
  all(sim_totals$bye_count <= sim_totals$playoff_count),
  
  # Championship appearances require playoff qualification
  all(
    rowSums(sim_totals$finish_counts[, 1:2, drop = FALSE]) <=
      sim_totals$playoff_count
  ),
  
  # Luck percentile counts cannot exceed simulation count
  all(
    sim_totals$wins_below + sim_totals$wins_equal <= N_SIMS
  ),
  all(
    sim_totals$pa_above + sim_totals$pa_equal <= N_SIMS
  ),
  
  # Observed minimums cannot exceed maximums
  all(sim_totals$wins_min <= sim_totals$wins_max),
  all(sim_totals$pa_min <= sim_totals$pa_max)
)

message("Simulation results passed all validation checks.")

# Calculate final placement metrics
finish_counts <- sim_totals$finish_counts[
  human_idx, , drop = FALSE
]

finish_probs <- finish_counts / N_SIMS
finish_values <- seq_len(ncol(finish_counts))
actual_finish <- actual_placements[human_idx]

# Compile simulation results
luck_results <- tibble(
  
  team_id = team_ids[human_idx],
  team = teams$team[human_idx],
  season = SEASON,
  
  # Regular-season wins
  expected_wins = sim_totals$wins_sum[human_idx] / N_SIMS,
  
  win_luck = actual_rs$wins[human_idx] - expected_wins,
  
  win_luck_pctl = (
    sim_totals$wins_below[human_idx] +
      0.5 * sim_totals$wins_equal[human_idx]
  ) / N_SIMS,
  
  min_wins = sim_totals$wins_min[human_idx],
  max_wins = sim_totals$wins_max[human_idx],
  
  # Points against
  expected_pa = sim_totals$pa_sum[human_idx] / N_SIMS,
  
  pa_luck = expected_pa - actual_rs$pa[human_idx],
  
  pa_luck_pctl = (
    sim_totals$pa_above[human_idx] +
      0.5 * sim_totals$pa_equal[human_idx]
  ) / N_SIMS,
  
  min_pa = sim_totals$pa_min[human_idx],
  max_pa = sim_totals$pa_max[human_idx],
  
  # Playoff qualification
  rs_champ_prob = sim_totals$rs_champ_count[human_idx] / N_SIMS,
  playoff_prob = sim_totals$playoff_count[human_idx] / N_SIMS,
  bye_prob = sim_totals$bye_count[human_idx] / N_SIMS,
  
  # Final placement
  expected_finish = as.vector(finish_probs %*% finish_values),
  
  placement_luck = expected_finish - actual_finish,
  
  placement_luck_pctl = vapply(
    seq_along(human_idx),
    function(i) {
      (
        sum(finish_counts[i, finish_values > actual_finish[i]]) +
          0.5 * finish_counts[i, actual_finish[i]]
      ) / N_SIMS
    },
    numeric(1)
  ),
  
  best_finish = apply(
    finish_counts, 1,
    function(x) min(which(x > 0))
  ),
  
  worst_finish = apply(
    finish_counts, 1,
    function(x) max(which(x > 0))
  )
)

# Append individual placement probabilities
colnames(finish_probs) <- paste0(
  "place_", finish_values, "_prob"
)

luck_results <- bind_cols(
  luck_results,
  as_tibble(finish_probs)
)

# Validate final simulation metrics
stopifnot(
  
  # Exactly one record per human team
  nrow(luck_results) == length(human_idx),
  !anyDuplicated(luck_results$team_id),
  setequal(luck_results$team_id, team_ids[human_idx]),
  
  # All numeric values must be finite
  all(vapply(
    luck_results |> select(where(is.numeric)),
    function(x) all(is.finite(x)),
    logical(1)
  )),
  
  # All probabilities and percentiles must be between 0 and 1
  all(vapply(
    luck_results |> select(ends_with(c("_prob", "_pctl"))),
    function(x) all(x >= 0 & x <= 1),
    logical(1)
  )),
  
  # Placement probabilities must sum to 1 for each team
  all(
    abs(
      rowSums(
        luck_results |> select(matches("^place_[0-9]+_prob$"))
      ) - 1
    ) < 1e-9
  ),
  
  # Expected wins must fall within observed extremes
  all(luck_results$expected_wins >= luck_results$min_wins - 1e-9),
  all(luck_results$expected_wins <= luck_results$max_wins + 1e-9),
  
  # Expected points against must fall within observed extremes
  all(luck_results$expected_pa >= luck_results$min_pa - 1e-9),
  all(luck_results$expected_pa <= luck_results$max_pa + 1e-9),
  
  # Expected placement must fall within observed extremes
  all(luck_results$expected_finish >= luck_results$best_finish - 1e-9),
  all(luck_results$expected_finish <= luck_results$worst_finish + 1e-9)
)

message("Final simulation metrics passed all validation checks.")

# Prepare results for database upload
db_results <- luck_results |>
  select(-team, -season)

# Write results to PostgreSQL
if (WRITE_TO_DB) {
  
  with_database(function(con) {
    
    dbWithTransaction(con, {
      
      columns <- names(db_results)
      
      quoted_columns <- as.character(
        dbQuoteIdentifier(con, columns)
      )
      
      update_columns <- quoted_columns[columns != "team_id"]
      
      placeholders <- paste0("$", seq_along(columns))
      
      sql <- paste0(
        "INSERT INTO public.season_schedule_luck (",
        paste(quoted_columns, collapse = ", "),
        ") VALUES (",
        paste(placeholders, collapse = ", "),
        ") ON CONFLICT (team_id) DO UPDATE SET ",
        paste(
          paste0(update_columns, " = EXCLUDED.", update_columns),
          collapse = ", "
        )
      )
      
      for (i in seq_len(nrow(db_results))) {
        dbExecute(
          con,
          sql,
          params = unname(as.list(db_results[i, ]))
        )
      }
    })
  })
  
  message(sprintf(
    "Successfully uploaded schedule luck results for %d teams.",
    nrow(db_results)
  ))
  
} else {
  
  message("Database upload skipped (WRITE_TO_DB = FALSE).")
}