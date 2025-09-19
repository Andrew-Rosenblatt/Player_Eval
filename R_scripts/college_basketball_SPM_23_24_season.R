library(tidyverse)

print("College Basketball Statistical Plus Minus (SPM) Calculator - 2023-24 Season")
print("===========================================================================")

# Read in the data - being mindful of R session variable naming
spm_rapm_data_23 <- read_csv("../outputs/college_basketball_RAPM_23_24_season.csv", show_col_types = FALSE)
spm_box_data_23 <- read_csv("../data/combined_player_stats_new.csv", show_col_types = FALSE)

print("Data loaded for SPM modeling")

# Filter box score data to 2024 season and convert to per-40 minutes (college standard)
spm_box_data_23 <- spm_box_data_23 %>% 
  filter(season == 2024) %>%
  # Only include players with meaningful minutes (similar to RAPM threshold)
  filter(minutes_played >= 200) %>%  # About 5 minutes per game over 40 games
  # Convert counting stats to per-40 minutes following the tutorial approach
  mutate(
    # Convert ALL NUMERIC counting stats to per-40 (like the NBA tutorial does per-48)
    across(where(is.numeric) & !c(plays.player_id, minutes_played, season), 
           ~{40 * (.x / minutes_played)})
  ) %>%
  # Calculate 2-point makes and attempts from the data we have
  mutate(
    fg2m = overall_shot_makes - three_total_3pt_makes,
    fg2a = overall_shot_attempts - three_total_3pt_attempts,
    reb = offensive_rebounds + defensive_rebounds
  ) %>%
  # Select and rename to match the tutorial format (adding _per40 suffix for clarity)
  select(
    player_id = plays.player_id,
    player_name,
    team_name,
    min = minutes_played,
    pts_per40 = pts,
    fgm_per40 = overall_shot_makes,
    fga_per40 = overall_shot_attempts, 
    fg3m_per40 = three_total_3pt_makes,
    fg3a_per40 = three_total_3pt_attempts,
    fg2m_per40 = fg2m,
    fg2a_per40 = fg2a,
    ftm_per40 = ftm,
    fta_per40 = fta,
    reb_per40 = reb,
    oreb_per40 = offensive_rebounds,
    dreb_per40 = defensive_rebounds,
    ast_per40 = assists,
    stl_per40 = steals.y,
    tov_per40 = turnovers,
    blk_per40 = blocks,
    pf_per40 = player_fouls
  )

print(paste0("Box score players after filtering: ", nrow(spm_box_data_23)))

# Join RAPM and box score data
spm_combined_data_23 <- spm_rapm_data_23 %>%
  inner_join(spm_box_data_23, by = "player_id") %>%
  # Remove any rows with missing RAPM or key box score stats
  filter(!is.na(RAPM), !is.na(pts_per40), !is.na(min)) %>%
  # Use minutes as weights (like the NBA tutorial)
  mutate(weight = min)

print(paste0("Combined dataset: ", nrow(spm_combined_data_23), " players"))

if(nrow(spm_combined_data_23) < 100) {
  stop("Too few players in combined dataset. Check player ID matching.")
}

# Define box score components exactly like the NBA tutorial (with _per40 suffix)
spm_box_components_23 <- c("pts_per40", "fgm_per40", "fga_per40", "fg3m_per40", "fg3a_per40", 
                        "fg2m_per40", "fg2a_per40", "ftm_per40", "fta_per40", "reb_per40",
                        "oreb_per40", "dreb_per40", "ast_per40",
                        "stl_per40", "tov_per40", "blk_per40", "pf_per40")

# Check for multicollinearity
print("Checking correlations between variables...")
cor_matrix_23 <- cor(select(spm_combined_data_23, all_of(spm_box_components_23)), use = "complete.obs")

# Find highly correlated pairs (>0.85)
high_cor_pairs_23 <- which(abs(cor_matrix_23) > 0.85 & cor_matrix_23 != 1, arr.ind = TRUE)
if(nrow(high_cor_pairs_23) > 0) {
  print("High correlation pairs found:")
  for(i in 1:nrow(high_cor_pairs_23)) {
    var1 <- rownames(cor_matrix_23)[high_cor_pairs_23[i,1]]
    var2 <- colnames(cor_matrix_23)[high_cor_pairs_23[i,2]]
    cor_val <- cor_matrix_23[high_cor_pairs_23[i,1], high_cor_pairs_23[i,2]]
    print(paste0(var1, " vs ", var2, ": ", round(cor_val, 3)))
  }
}

# Remove highly correlated variables to avoid singularities (following NBA tutorial logic)
# Remove FGM (correlated with PTS), total rebounds (sum of OREB+DREB), FG2M/FG2A (derived)
spm_box_components_final_23 <- c("pts_per40", "fga_per40", "fg3m_per40", "fg3a_per40", 
                              "fta_per40", "oreb_per40", "dreb_per40", "ast_per40",
                              "stl_per40", "tov_per40", "blk_per40", "pf_per40")

print(paste0("Using ", length(spm_box_components_final_23), " variables for SPM model"))

# Create formula for SPM model
spm_formula_23 <- formula(paste("RAPM ~ ", paste(spm_box_components_final_23, collapse = " + ")))

# Leave-One-Out Cross Validation like the NBA tutorial
players_list_23 <- unique(spm_combined_data_23$player_id)
n_players_spm_23 <- length(players_list_23)

print("Starting Leave-One-Out Cross Validation...")
print(paste0("This will fit ", n_players_spm_23, " models..."))

spm_coeff_list_23 <- vector("list", length = n_players_spm_23)
spm_pred_list_23 <- vector("list", length = n_players_spm_23)

# Progress tracking
progress_interval_23 <- max(1, floor(n_players_spm_23 / 20))

for(i in 1:n_players_spm_23) {
  player <- players_list_23[i]
  
  training_data_23 <- spm_combined_data_23 %>% filter(player_id != player)
  testing_data_23 <- spm_combined_data_23 %>% filter(player_id == player)
  
  # Fit weighted regression (weighted by minutes)
  model_23 <- lm(spm_formula_23, data = training_data_23, weights = weight)
  
  spm_coeff_list_23[[i]] <- model_23$coefficients
  spm_pred_list_23[[i]] <- predict(model_23, newdata = testing_data_23)
  
  if(i %% progress_interval_23 == 0) {
    cat("Completed", i, "of", n_players_spm_23, "models\n")
  }
}

print("Cross-validation complete!")

# Combine coefficients
spm_coeff_frame_23 <- bind_rows(spm_coeff_list_23)

# Check for any NA coefficients
na_columns_23 <- colnames(spm_coeff_frame_23)[colSums(is.na(spm_coeff_frame_23)) > 0]
if(length(na_columns_23) > 0) {
  print("Warning: Some coefficients have NAs due to multicollinearity:")
  print(na_columns_23)
}

# Add predictions to data
spm_combined_data_23 <- spm_combined_data_23 %>%
  mutate(
    predicted_RAPM = unlist(spm_pred_list_23),
    residual = predicted_RAPM - RAPM
  )

# Calculate model performance
print("Calculating model performance metrics...")

# Remove any rows with missing predictions
spm_performance_data_23 <- spm_combined_data_23 %>%
  filter(!is.na(predicted_RAPM), !is.na(RAPM))

print(paste0("Valid predictions: ", nrow(spm_performance_data_23), " out of ", nrow(spm_combined_data_23)))

# RMSE function (since mltools not available)
calculate_rmse_23 <- function(actual, predicted, weights = NULL) {
  if(is.null(weights)) {
    return(sqrt(mean((actual - predicted)^2, na.rm = TRUE)))
  } else {
    # Remove NAs from both vectors and weights
    valid_idx <- !is.na(actual) & !is.na(predicted) & !is.na(weights)
    if(sum(valid_idx) == 0) return(NA)
    
    actual_clean <- actual[valid_idx]
    predicted_clean <- predicted[valid_idx]
    weights_clean <- weights[valid_idx]
    
    weighted_errors <- weights_clean * (actual_clean - predicted_clean)^2
    return(sqrt(sum(weighted_errors) / sum(weights_clean)))
  }
}

# Calculate RMSE (both weighted and unweighted)
spm_rmse_unweighted_23 <- calculate_rmse_23(spm_performance_data_23$RAPM, 
                                     spm_performance_data_23$predicted_RAPM)

spm_rmse_weighted_23 <- calculate_rmse_23(spm_performance_data_23$RAPM, 
                                   spm_performance_data_23$predicted_RAPM, 
                                   weights = spm_performance_data_23$weight)

# Calculate R-squared
spm_correlation_23 <- cor(spm_performance_data_23$RAPM, spm_performance_data_23$predicted_RAPM, use = "complete.obs")
spm_r_squared_23 <- spm_correlation_23^2

# Calculate Mean Absolute Error for additional context  
spm_mae_23 <- mean(abs(spm_performance_data_23$RAPM - spm_performance_data_23$predicted_RAPM), na.rm = TRUE)

print("\n=== SPM MODEL PERFORMANCE (2023-24 SEASON) ===")
print(paste0("Sample size: ", nrow(spm_performance_data_23), " players"))
print(paste0("Correlation: ", round(spm_correlation_23, 3)))
print(paste0("R-squared: ", round(spm_r_squared_23, 3)))
print(paste0("RMSE (unweighted): ", round(spm_rmse_unweighted_23, 3)))
print(paste0("RMSE (weighted by minutes): ", round(spm_rmse_weighted_23, 3)))
print(paste0("Mean Absolute Error: ", round(spm_mae_23, 3)))
print("==============================================")

# Calculate coefficient distributions
spm_coeff_dist_23 <- t(apply(spm_coeff_frame_23, MARGIN = 2, function(x) c(mean(x, na.rm = TRUE), sd(x, na.rm = TRUE)))) %>%
  as.data.frame() %>% 
  rownames_to_column(var = "variable") %>% 
  rename(mean_coeff = V1, sd_coeff = V2) %>%
  arrange(desc(abs(mean_coeff)))

print("Top coefficient magnitudes:")
print(head(spm_coeff_dist_23, 10))

# Show best and worst predictions
print("\n=== BEST SPM PREDICTIONS (closest to actual RAPM) ===")
best_predictions_23 <- spm_combined_data_23 %>%
  mutate(abs_residual = abs(residual)) %>%
  arrange(abs_residual) %>%
  head(15) %>%
  select(Player, Team, RAPM, predicted_RAPM, residual) %>%
  mutate(
    RAPM = round(RAPM, 2),
    predicted_RAPM = round(predicted_RAPM, 2),
    residual = round(residual, 2)
  )

print(best_predictions_23)

print("\n=== WORST SPM PREDICTIONS (furthest from actual RAPM) ===")
worst_predictions_23 <- spm_combined_data_23 %>%
  mutate(abs_residual = abs(residual)) %>%
  arrange(desc(abs_residual)) %>%
  head(15) %>%
  select(Player, Team, RAPM, predicted_RAPM, residual) %>%
  mutate(
    RAPM = round(RAPM, 2),
    predicted_RAPM = round(predicted_RAPM, 2),
    residual = round(residual, 2)
  )

print(worst_predictions_23)

# Save results
write_csv(spm_combined_data_23 %>% 
            select(-Player, -Team) %>%  # Remove Player and Team columns
            relocate(player_name, team_name, .after = player_id) %>%  # Move player_name and team_name after player_id
            rename(SPM = predicted_RAPM) %>%  # Rename predicted_RAPM to SPM
            relocate(SPM, .after = RAPM) %>%  # Move SPM after RAPM
            mutate(season = 2024) %>%  # Add season column
            rename_with(~str_replace_all(.x, "-", "_")) %>%  # Replace - with _ in column names
            arrange(desc(RAPM)), 
          "college_basketball_SPM_23_24_season.csv")

spm_combined_data_clean_23 <- spm_combined_data_23 %>% 
  select(-Player, -Team) %>%  # Remove Player and Team columns
  relocate(player_name, team_name, .after = player_id) %>%  # Move player_name and team_name after player_id
  rename(SPM = predicted_RAPM) %>%  # Rename predicted_RAPM to SPM
  relocate(SPM, .after = RAPM) %>%  # Move SPM after RAPM
  arrange(desc(RAPM))

write_csv(spm_coeff_dist_23, "college_basketball_SPM_coefficients_23_24_season.csv")

# Calculate Versatility Score
print("\nCalculating Versatility Scores...")

# Versatility score based on how well-rounded a player's per-40 stats are
# Higher scores = more balanced across multiple categories
versatility_data_23 <- spm_combined_data_23 %>%
  select(player_id, player_name, team_name, pts_per40, ast_per40, oreb_per40, dreb_per40, 
         stl_per40, blk_per40, fg3m_per40) %>%
  # Normalize each stat to 0-1 scale within the dataset
  mutate(
    pts_norm = (pts_per40 - min(pts_per40, na.rm = TRUE)) / (max(pts_per40, na.rm = TRUE) - min(pts_per40, na.rm = TRUE)),
    ast_norm = (ast_per40 - min(ast_per40, na.rm = TRUE)) / (max(ast_per40, na.rm = TRUE) - min(ast_per40, na.rm = TRUE)),
    reb_norm = ((oreb_per40 + dreb_per40) - min(oreb_per40 + dreb_per40, na.rm = TRUE)) / 
               (max(oreb_per40 + dreb_per40, na.rm = TRUE) - min(oreb_per40 + dreb_per40, na.rm = TRUE)),
    stl_norm = (stl_per40 - min(stl_per40, na.rm = TRUE)) / (max(stl_per40, na.rm = TRUE) - min(stl_per40, na.rm = TRUE)),
    blk_norm = (blk_per40 - min(blk_per40, na.rm = TRUE)) / (max(blk_per40, na.rm = TRUE) - min(blk_per40, na.rm = TRUE)),
    fg3_norm = (fg3m_per40 - min(fg3m_per40, na.rm = TRUE)) / (max(fg3m_per40, na.rm = TRUE) - min(fg3m_per40, na.rm = TRUE))
  ) %>%
  # Calculate versatility as the minimum of normalized stats (how good is your worst category?)
  # Alternative: could use standard deviation (lower = more balanced)
  mutate(
    versatility_min = pmin(pts_norm, ast_norm, reb_norm, stl_norm, blk_norm, fg3_norm, na.rm = TRUE),
    versatility_mean = (pts_norm + ast_norm + reb_norm + stl_norm + blk_norm + fg3_norm) / 6,
    # Inverse of coefficient of variation (lower CV = more balanced = higher score)
    stat_cv = apply(cbind(pts_norm, ast_norm, reb_norm, stl_norm, blk_norm, fg3_norm), 1, 
                   function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)),
    versatility_balance = 1 / (1 + stat_cv)  # Bounded between 0 and 1
  ) %>%
  arrange(desc(versatility_balance)) %>%
  select(player_name, team_name, versatility_min, versatility_mean, versatility_balance, 
         pts_per40, ast_per40, oreb_per40, dreb_per40, stl_per40, blk_per40, fg3m_per40)

print("=== TOP 15 MOST VERSATILE PLAYERS (Balanced Across Categories) ===")
print(versatility_data_23 %>% 
      head(15) %>%
      mutate(across(where(is.numeric), ~round(.x, 3))))

# Save versatility results
write_csv(versatility_data_23, "college_basketball_versatility_23_24_season.csv")

print("\nResults saved:")
print("- college_basketball_SPM_23_24_season.csv (player predictions)")  
print("- college_basketball_SPM_coefficients_23_24_season.csv (model coefficients)")
print("- college_basketball_versatility_23_24_season.csv (versatility scores)")
print("\nCollege Basketball SPM calculation complete!")

print("\n=== EXPLANATION OF OUTPUTS ===")
print("WEIGHT: Minutes played - used to weight regression (more reliable players get more influence)")
print("STATS: All box score stats are PER-40 MINUTES (college standard)")
print("VERSATILITY: How balanced a player is across scoring, playmaking, rebounding, defense, and shooting")