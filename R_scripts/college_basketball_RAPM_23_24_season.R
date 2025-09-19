library(tidyverse)
library(Matrix)
library(glmnet)

print("College Basketball RAPM Calculator - 2023-24 Season")
print("=================================================")

# Read in the data - just using the existing lineup summary approach but with 2023-24 data
print("Loading 2023-24 season data...")

# First create a lineup summary from the raw play-by-play data similar to how the working version works
pbp23_data <- read_csv("../outputs/pbp23_plays_with_lineups_2023_24.csv", show_col_types = FALSE)
combined_stats <- read_csv("../data/combined_player_stats_new.csv", show_col_types = FALSE)
player_info <- combined_stats |>
  filter(season == 2024)|>
  select(player_id = plays.player_id, player_name, team_name) |>
  distinct() |>
  group_by(player_id) |>
  slice_head(n = 1) |>
  ungroup()

# Create a simple lineup summary focusing on the key elements that worked in 2024-25
print("Creating lineup summary...")

# Use a basic stint/lineup approach like the working version
lineup_summary_23 <- pbp23_data %>%
  filter(!is.na(plays.play_id), 
         !is.na(home_player1_id), !is.na(away_player1_id)) %>%
  # Group by lineup combinations and game
  mutate(
    home_lineup = paste(home_player1_id, home_player2_id, home_player3_id, home_player4_id, home_player5_id, sep = "_"),
    away_lineup = paste(away_player1_id, away_player2_id, away_player3_id, away_player4_id, away_player5_id, sep = "_"),
    full_lineup_id = paste(home_lineup, "vs", away_lineup)
  ) %>%
  group_by(full_lineup_id, plays.game_id) %>%
  summarise(
    home_lineup = first(home_lineup),
    away_lineup = first(away_lineup),
    plays_count = n(),
    total_possessions = n() / 3,  # Rough estimate: ~3 plays per possession
    home_points = sum(ifelse(plays.team_id == home_team_id & plays.made == TRUE, 
                            case_when(
                              plays.action_type == "3pt" ~ 3,
                              plays.action_type == "2pt" ~ 2,
                              plays.action_type == "freethrow" ~ 1,
                              TRUE ~ 0
                            ), 0), na.rm = TRUE),
    away_points = sum(ifelse(plays.team_id == away_team_id & plays.made == TRUE, 
                            case_when(
                              plays.action_type == "3pt" ~ 3,
                              plays.action_type == "2pt" ~ 2,
                              plays.action_type == "freethrow" ~ 1,
                              TRUE ~ 0
                            ), 0), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Now group across games to get total lineup performance
  group_by(full_lineup_id, home_lineup, away_lineup) %>%
  summarise(
    total_possessions = sum(total_possessions),
    home_points = sum(home_points),
    away_points = sum(away_points),
    plays_count = sum(plays_count),
    games_count = n(),
    .groups = "drop"
  ) %>%
  filter(total_possessions >= 3)

print("Data loaded and processed successfully")

# Process data with balanced filtering - exact same approach as working version
print("Processing lineup data...")
lineup_data_23 <- lineup_summary_23 %>%
  # Extract player IDs from the full_lineup_id
  separate(full_lineup_id, 
           into = c("home_ids", "away_ids"), 
           sep = " vs ", 
           remove = FALSE) %>%
  # Split home team player IDs
  separate(home_ids, 
           into = paste0("home_player", 1:5, "_id"), 
           sep = "_") %>%
  # Split away team player IDs  
  separate(away_ids,
           into = paste0("away_player", 1:5, "_id"),
           sep = "_") %>%
  # Convert to numeric
  mutate(across(contains("player") & contains("_id"), as.numeric)) %>%
  # Calculate points per 100 possessions
  mutate(
    home_ppp100 = 100 * home_points / total_possessions,
    away_ppp100 = 100 * away_points / total_possessions
  ) %>%
  select(
    contains("home_player") & contains("_id"),
    contains("away_player") & contains("_id"),
    possessions = total_possessions,
    home_ppp100,
    away_ppp100
  )

print(paste0("Lineups after initial filtering: ", nrow(lineup_data_23)))

# Calculate player possession totals
print("Calculating player statistics...")
player_possessions_23 <- lineup_data_23 %>%
  pivot_longer(
    cols = contains("player") & contains("_id"),
    names_to = "position",
    values_to = "player_id"
  ) %>%
  group_by(player_id) %>%
  summarise(
    total_poss = sum(possessions),
    lineups = n(),
    .groups = "drop"
  ) %>%
  filter(!is.na(player_id)) %>%
  arrange(desc(total_poss))

# Filter to players with at least 200 possessions (meaningful sample)
min_possessions <- 200
qualified_players_23 <- player_possessions_23 %>%
  filter(total_poss >= min_possessions) %>%
  pull(player_id)

print(paste0("Players with >= ", min_possessions, " possessions: ", length(qualified_players_23)))

# Filter lineup data to only include lineups where ALL 10 players meet the threshold
lineup_data_filtered_23 <- lineup_data_23 %>%
  filter(
    home_player1_id %in% qualified_players_23,
    home_player2_id %in% qualified_players_23,
    home_player3_id %in% qualified_players_23,
    home_player4_id %in% qualified_players_23,
    home_player5_id %in% qualified_players_23,
    away_player1_id %in% qualified_players_23,
    away_player2_id %in% qualified_players_23,
    away_player3_id %in% qualified_players_23,
    away_player4_id %in% qualified_players_23,
    away_player5_id %in% qualified_players_23
  )

players_23 <- sort(qualified_players_23)
print(paste0("Final dataset: ", nrow(lineup_data_filtered_23), " lineups, ", length(players_23), " players"))

if (nrow(lineup_data_filtered_23) < 10) {
  print("Warning: Very few lineups remain. Consider reducing min_possessions.")
}

# Create design matrix using sparse Matrix operations - exact same function as working version
print("Creating design matrix...")

create_design_matrix_23 <- function(lineup_data, players) {
  n_lineups <- nrow(lineup_data)
  n_players <- length(players)
  
  # Create indices for sparse matrix
  # Each lineup contributes 10 non-zero entries (5 home +1, 5 away -1)
  row_indices <- rep(1:n_lineups, each = 10)
  col_indices <- numeric(n_lineups * 10)
  values <- numeric(n_lineups * 10)
  
  for (i in 1:n_lineups) {
    # Home players (offense) get +1 in first n_players columns
    home_players <- c(
      lineup_data$home_player1_id[i], lineup_data$home_player2_id[i],
      lineup_data$home_player3_id[i], lineup_data$home_player4_id[i],
      lineup_data$home_player5_id[i]
    )
    
    # Away players (defense) get -1 in columns n_players+1 to 2*n_players
    away_players <- c(
      lineup_data$away_player1_id[i], lineup_data$away_player2_id[i],
      lineup_data$away_player3_id[i], lineup_data$away_player4_id[i],
      lineup_data$away_player5_id[i]
    )
    
    start_idx <- (i - 1) * 10 + 1
    
    # Home team indices and values (+1)
    home_col_indices <- match(home_players, players)
    col_indices[start_idx:(start_idx + 4)] <- home_col_indices
    values[start_idx:(start_idx + 4)] <- 1
    
    # Away team indices and values (-1) - offset by n_players for defensive ratings
    away_col_indices <- match(away_players, players) + n_players
    col_indices[(start_idx + 5):(start_idx + 9)] <- away_col_indices
    values[(start_idx + 5):(start_idx + 9)] <- -1
    
    if (i %% 1000 == 0) {
      cat("Processed", i, "of", n_lineups, "lineups\n")
    }
  }
  
  # Create sparse matrix
  design_matrix <- sparseMatrix(
    i = row_indices,
    j = col_indices,
    x = values,
    dims = c(n_lineups, n_players * 2)
  )
  
  return(design_matrix)
}

# Create matrices for both home and away perspectives
design_matrix_home_23 <- create_design_matrix_23(lineup_data_filtered_23, players_23)
target_home_23 <- lineup_data_filtered_23$home_ppp100

# Create away perspective by swapping home/away
lineup_data_swapped_23 <- lineup_data_filtered_23 %>%
  rename_with(~str_replace(.x, "^home_", "temp_"), contains("home_")) %>%
  rename_with(~str_replace(.x, "^away_", "home_"), contains("away_")) %>%
  rename_with(~str_replace(.x, "^temp_", "away_"), contains("temp_"))

design_matrix_away_23 <- create_design_matrix_23(lineup_data_swapped_23, players_23)
target_away_23 <- lineup_data_filtered_23$away_ppp100

# Combine both perspectives
design_matrix_23 <- rbind(design_matrix_home_23, design_matrix_away_23)
target_23 <- c(target_home_23, target_away_23)

print(paste0("Final design matrix: ", nrow(design_matrix_23), " observations x ", ncol(design_matrix_23), " features"))

# Fit RAPM model with ridge regression - exact same as working version
print("Fitting RAPM model...")
cv_model_23 <- cv.glmnet(
  x = design_matrix_23,
  y = target_23,
  alpha = 0,  # Ridge regression
  standardize = FALSE,
  nfolds = min(5, nrow(design_matrix_23))  # Don't use more folds than observations
)

optimal_lambda_23 <- cv_model_23$lambda.min
print(paste0("Optimal lambda: ", round(optimal_lambda_23, 4)))

# Refit with optimal lambda
rapm_model_23 <- glmnet(
  x = design_matrix_23,
  y = target_23,
  alpha = 0,
  standardize = FALSE,
  lambda = optimal_lambda_23
)

# Extract and process results - exact same as working version
coeffs_23 <- as.vector(rapm_model_23$beta)
n_players_23 <- length(players_23)

rapm_results_23 <- tibble(
  player_id = players_23,
  o_rapm = coeffs_23[1:n_players_23],
  d_rapm = coeffs_23[(n_players_23 + 1):(2 * n_players_23)],
  rapm = coeffs_23[1:n_players_23] + coeffs_23[(n_players_23 + 1):(2 * n_players_23)]
) %>%
  left_join(
    player_info %>% select(player_id, player_name, team_name), 
    by = c("player_id" = "player_id")
  ) %>%
  left_join(
    player_possessions_23 %>% filter(player_id %in% players_23), 
    by = "player_id"
  ) %>%
  filter(!is.na(player_name)) %>%
  arrange(desc(rapm)) %>%
  select(
    player_id,
    Player = player_name,
    Team = team_name,
    Possessions = total_poss,
    RAPM = rapm,
    `O-RAPM` = o_rapm,
    `D-RAPM` = d_rapm
  )

# Display results
print("\n=== TOP 30 COLLEGE BASKETBALL RAPM PLAYERS (2023-24 SEASON) ===")
top_30_23 <- rapm_results_23 %>%
  head(30) %>%
  mutate(
    RAPM = round(RAPM, 2),
    `O-RAPM` = round(`O-RAPM`, 2),
    `D-RAPM` = round(`D-RAPM`, 2),
    Rank = row_number()
  ) %>%
  select(Rank, everything())

print(top_30_23)

# Display worst performers for context
print("\n=== BOTTOM 10 COLLEGE BASKETBALL RAPM PLAYERS (2023-24 SEASON) ===")
bottom_10_23 <- rapm_results_23 %>%
  tail(10) %>%
  mutate(
    RAPM = round(RAPM, 2),
    `O-RAPM` = round(`O-RAPM`, 2),
    `D-RAPM` = round(`D-RAPM`, 2)
  )

print(bottom_10_23)

# Save complete results
write_csv(rapm_results_23 %>% 
            mutate(season = 2024) %>%  # Add season column
            rename_with(~str_replace_all(.x, "-", "_")),  # Replace - with _ in column names
          "../outputs/college_basketball_RAPM_23_24_season.csv")

# Summary statistics
print("\n=== SUMMARY STATISTICS ===")
print(paste0("Total players analyzed: ", nrow(rapm_results_23)))
print(paste0("Total lineup observations: ", nrow(design_matrix_23)))
print(paste0("Minimum possessions required: ", min_possessions))
print(paste0("RAPM range: ", round(min(rapm_results_23$RAPM), 2), " to ", round(max(rapm_results_23$RAPM), 2)))
print(paste0("RAPM standard deviation: ", round(sd(rapm_results_23$RAPM), 2)))

# Top teams by average RAPM
team_rapm_23 <- rapm_results_23 %>%
  group_by(Team) %>%
  summarise(
    Players = n(),
    Avg_RAPM = mean(RAPM),
    .groups = "drop"
  ) %>%
  filter(Players >= 3) %>%  # Teams with at least 3 qualified players
  arrange(desc(Avg_RAPM)) %>%
  head(10) %>%
  mutate(Avg_RAPM = round(Avg_RAPM, 2))

print("\n=== TOP 10 TEAMS BY AVERAGE RAPM (3+ qualified players) ===")
print(team_rapm_23)

print(paste0("\nComplete results saved to: college_basketball_RAPM_23_24_season.csv"))
print("RAPM calculation complete!")