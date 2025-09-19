library(tidyverse)
library(Matrix)
library(glmnet)

cat("RAPM Team Effect Diagnostic and Fix\n")
cat("====================================\n")

# Load existing processed data
lineup_summary <- read_csv("../outputs/lineup_summary_FULL.csv", show_col_types = FALSE)
player_info <- read_csv("../data/player_info_table.csv", show_col_types = FALSE)

# Use the same data processing as your original script
lineup_data <- lineup_summary %>%
  filter(total_possessions >= 3) %>%
  separate(full_lineup_id, 
           into = c("home_ids", "away_ids"), 
           sep = " vs ", 
           remove = FALSE) %>%
  separate(home_ids, 
           into = paste0("home_player", 1:5, "_id"), 
           sep = "_") %>%
  separate(away_ids,
           into = paste0("away_player", 1:5, "_id"),
           sep = "_") %>%
  mutate(across(contains("player") & contains("_id"), as.numeric)) %>%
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

# Calculate player possessions and filter
player_possessions <- lineup_data %>%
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
  filter(!is.na(player_id))

min_possessions <- 200
qualified_players <- player_possessions %>%
  filter(total_poss >= min_possessions) %>%
  pull(player_id)

lineup_data_filtered <- lineup_data %>%
  filter(
    home_player1_id %in% qualified_players,
    home_player2_id %in% qualified_players,
    home_player3_id %in% qualified_players,
    home_player4_id %in% qualified_players,
    home_player5_id %in% qualified_players,
    away_player1_id %in% qualified_players,
    away_player2_id %in% qualified_players,
    away_player3_id %in% qualified_players,
    away_player4_id %in% qualified_players,
    away_player5_id %in% qualified_players
  )

players <- sort(qualified_players)

# Use your existing design matrix function
create_design_matrix <- function(lineup_data, players) {
  n_lineups <- nrow(lineup_data)
  n_players <- length(players)
  
  row_indices <- rep(1:n_lineups, each = 10)
  col_indices <- numeric(n_lineups * 10)
  values <- numeric(n_lineups * 10)
  
  for (i in 1:n_lineups) {
    home_players <- c(
      lineup_data$home_player1_id[i], lineup_data$home_player2_id[i],
      lineup_data$home_player3_id[i], lineup_data$home_player4_id[i],
      lineup_data$home_player5_id[i]
    )
    
    away_players <- c(
      lineup_data$away_player1_id[i], lineup_data$away_player2_id[i],
      lineup_data$away_player3_id[i], lineup_data$away_player4_id[i],
      lineup_data$away_player5_id[i]
    )
    
    start_idx <- (i - 1) * 10 + 1
    
    home_col_indices <- match(home_players, players)
    col_indices[start_idx:(start_idx + 4)] <- home_col_indices
    values[start_idx:(start_idx + 4)] <- 1
    
    away_col_indices <- match(away_players, players) + n_players
    col_indices[(start_idx + 5):(start_idx + 9)] <- away_col_indices
    values[(start_idx + 5):(start_idx + 9)] <- -1
  }
  
  design_matrix <- sparseMatrix(
    i = row_indices,
    j = col_indices,
    x = values,
    dims = c(n_lineups, n_players * 2)
  )
  
  return(design_matrix)
}

# Create design matrices
design_matrix_home <- create_design_matrix(lineup_data_filtered, players)
target_home <- lineup_data_filtered$home_ppp100

lineup_data_swapped <- lineup_data_filtered %>%
  rename_with(~str_replace(.x, "^home_", "temp_"), contains("home_")) %>%
  rename_with(~str_replace(.x, "^away_", "home_"), contains("away_")) %>%
  rename_with(~str_replace(.x, "^temp_", "away_"), contains("temp_"))

design_matrix_away <- create_design_matrix(lineup_data_swapped, players)
target_away <- lineup_data_filtered$away_ppp100

design_matrix <- rbind(design_matrix_home, design_matrix_away)
target <- c(target_home, target_away)

# Function to calculate team clustering metric
calculate_team_clustering <- function(rapm_results, top_n = 50) {
  top_players <- rapm_results %>% head(top_n)
  
  # Count teams with multiple players in top N
  team_counts <- top_players %>%
    count(Team, sort = TRUE)
  
  # Calculate clustering metrics
  max_players_per_team <- max(team_counts$n)
  teams_with_multiple <- sum(team_counts$n >= 2)
  total_teams_represented <- nrow(team_counts)
  
  # Gini coefficient for team concentration
  team_props <- team_counts$n / top_n
  gini <- sum(team_props * (2 * seq_along(team_props) - length(team_props) - 1)) / (length(team_props) * sum(team_props))
  
  return(list(
    max_per_team = max_players_per_team,
    teams_with_multiple = teams_with_multiple,
    total_teams = total_teams_represented,
    gini_concentration = gini,
    top_team_counts = head(team_counts, 5)
  ))
}

# Function to fit RAPM with specific lambda and return results
fit_rapm_with_lambda <- function(design_matrix, target, players, lambda_val) {
  rapm_model <- glmnet(
    x = design_matrix,
    y = target,
    alpha = 0,
    standardize = FALSE,
    lambda = lambda_val
  )
  
  coeffs <- as.vector(rapm_model$beta)
  n_players <- length(players)
  
  rapm_results <- tibble(
    player_id = players,
    o_rapm = coeffs[1:n_players],
    d_rapm = coeffs[(n_players + 1):(2 * n_players)],
    rapm = coeffs[1:n_players] + coeffs[(n_players + 1):(2 * n_players)]
  ) %>%
    left_join(
      player_info %>% select(sq_player_id, player_name, team_name), 
      by = c("player_id" = "sq_player_id")
    ) %>%
    filter(!is.na(player_name)) %>%
    arrange(desc(rapm)) %>%
    select(Player = player_name, Team = team_name, RAPM = rapm)
  
  return(rapm_results)
}

# Test different lambda values
cat("Testing different regularization levels...\n")

# Get current lambda from CV
cv_model <- cv.glmnet(
  x = design_matrix,
  y = target,
  alpha = 0,
  standardize = FALSE
)

current_lambda <- cv_model$lambda.min
cat("Current optimal lambda:", round(current_lambda, 6), "\n\n")

# Test range of lambda values
lambda_values <- c(current_lambda, current_lambda * 2, current_lambda * 5, 
                   current_lambda * 10, current_lambda * 20)

results_summary <- tibble()

for(i in seq_along(lambda_values)) {
  lambda_val <- lambda_values[i]
  cat("Testing lambda =", round(lambda_val, 6), "\n")
  
  rapm_results <- fit_rapm_with_lambda(design_matrix, target, players, lambda_val)
  clustering <- calculate_team_clustering(rapm_results, 50)
  
  results_summary <- bind_rows(results_summary, tibble(
    lambda = lambda_val,
    lambda_multiplier = lambda_val / current_lambda,
    max_per_team = clustering$max_per_team,
    teams_with_multiple = clustering$teams_with_multiple,
    total_teams = clustering$total_teams,
    gini_concentration = clustering$gini_concentration,
    rapm_range = max(rapm_results$RAPM) - min(rapm_results$RAPM)
  ))
  
  cat("  Max players per team:", clustering$max_per_team, "\n")
  cat("  Teams with 2+ players:", clustering$teams_with_multiple, "\n")
  cat("  Total teams in top 50:", clustering$total_teams, "\n")
  cat("  RAPM range:", round(max(rapm_results$RAPM) - min(rapm_results$RAPM), 2), "\n\n")
}

cat("=== REGULARIZATION EFFECT SUMMARY ===\n")
print(results_summary %>%
  mutate(across(where(is.numeric), ~round(.x, 3))))

# Find optimal lambda that balances team clustering and RAPM range
optimal_idx <- which.min(results_summary$gini_concentration)
optimal_lambda <- results_summary$lambda[optimal_idx]

cat("\n=== RECOMMENDED LAMBDA ===\n")
cat("Optimal lambda for reduced team clustering:", round(optimal_lambda, 6), "\n")
cat("This is", round(optimal_lambda / current_lambda, 1), "x the CV-selected lambda\n")

# Generate final results with optimal lambda
cat("\nGenerating final RAPM with reduced team effects...\n")
final_rapm <- fit_rapm_with_lambda(design_matrix, target, players, optimal_lambda)

# Show improvement
final_clustering <- calculate_team_clustering(final_rapm, 50)
cat("\nFINAL RESULTS TEAM CLUSTERING:\n")
cat("Max players per team:", final_clustering$max_per_team, "\n")
cat("Teams with 2+ players:", final_clustering$teams_with_multiple, "\n")  
cat("Total teams represented:", final_clustering$total_teams, "\n")

cat("\nTop teams in final rankings:\n")
print(final_clustering$top_team_counts)

cat("\nTop 20 players with reduced team effects:\n")
print(final_rapm %>% 
  head(20) %>%
  mutate(RAPM = round(RAPM, 2)) %>%
  mutate(Rank = row_number()) %>%
  select(Rank, Player, Team, RAPM))

# Save improved results
write_csv(final_rapm %>%
  left_join(player_possessions %>% select(player_id, total_poss), 
            by = c("Player" = "player_name")) %>%
  mutate(season = 2024),
  "college_basketball_RAPM_2024_improved.csv")

cat("\nImproved RAPM saved to: college_basketball_RAPM_2024_improved.csv\n")
cat("Analysis complete!\n")