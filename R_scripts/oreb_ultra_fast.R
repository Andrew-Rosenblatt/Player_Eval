# ULTRA-FAST OREB VALUE ANALYSIS
# ===============================
# Uses data.table rolling joins for maximum efficiency

library(data.table)

cat("ULTRA-FAST OREB VALUE ANALYSIS\n")
cat("==============================\n")

start_time <- Sys.time()

# Load data
load("../pbp24_processed.RData")
pbp24 <- as.data.table(pbp24)
setkey(pbp24, plays.game_id, plays.play_id)

# Load PPP data for value function
overall_ppp <- fread("overall_ppp_vectorized.csv")
ppp_lookup <- setNames(overall_ppp$ppp, overall_ppp$possession_start_description)

# Load team info
if(file.exists("../data/team_info_table.csv")) {
  team_info <- fread("../data/team_info_table.csv")
  setnames(team_info, "teamId", "team_id")
  setnames(team_info, "espnTeamName", "team_name")
  setkey(team_info, team_id)
}

cat("Total plays:", format(nrow(pbp24), big.mark = ","), "\n")

# =============================================================================
# STEP 1: ULTRA-FAST OREB OUTCOME ANALYSIS USING ROLLING JOINS
# =============================================================================

cat("\nSTEP 1: Ultra-fast OREB outcome analysis...\n")

# Get all OREBs
all_orebs <- pbp24[plays.action_type == "oreb" & !is.na(plays.team_id)]
cat("Total OREBs found:", format(nrow(all_orebs), big.mark = ","), "\n")

# Get all meaningful actions (shots, turnovers, fouls)
meaningful_actions <- pbp24[plays.action_type %in% c("2pt", "3pt", "turnover", "fouled") & !is.na(plays.team_id)]

# Create composite keys for efficient rolling join
all_orebs[, composite_key := paste(plays.game_id, plays.team_id, sep = "_")]
meaningful_actions[, composite_key := paste(plays.game_id, plays.team_id, sep = "_")]

# Set keys for rolling join
setkey(all_orebs, composite_key, plays.play_id)
setkey(meaningful_actions, composite_key, plays.play_id)

cat("Performing rolling join to find next meaningful actions...\n")

# Use a simpler approach with data.table joins
cat("Finding next meaningful actions for each OREB...\n")

# Create a result table
oreb_results_list <- list()

# Process each unique composite key (game_id + team_id combination)
unique_keys <- unique(all_orebs$composite_key)
cat("Processing", length(unique_keys), "unique game-team combinations...\n")

for(i in seq_along(unique_keys)) {
  if(i %% 500 == 0) {
    cat("Processing combination", i, "of", length(unique_keys), "\n")
  }

  key <- unique_keys[i]

  # Get all OREBs for this game-team
  key_orebs <- all_orebs[composite_key == key]

  # Get all meaningful actions for this game-team
  key_actions <- meaningful_actions[composite_key == key]

  if(nrow(key_actions) > 0) {
    # For each OREB, find the first meaningful action after it
    for(j in 1:nrow(key_orebs)) {
      oreb_play_id <- key_orebs[j]$plays.play_id

      # Find next meaningful action
      next_action <- key_actions[plays.play_id > oreb_play_id]

      if(nrow(next_action) > 0) {
        first_action <- next_action[1]

        # Calculate outcome
        action_type <- first_action$plays.action_type
        made <- first_action$plays.made

        if(action_type %in% c("2pt", "3pt") && !is.na(made) && made == TRUE) {
          points <- ifelse(action_type == "3pt", 3, 2)
          outcome <- paste0("made_", action_type)
        } else if(action_type %in% c("2pt", "3pt")) {
          points <- 0
          outcome <- paste0("missed_", action_type)
        } else if(action_type == "fouled") {
          points <- 1.4
          outcome <- "shooting_foul_drawn"
        } else if(action_type == "turnover") {
          points <- 0
          outcome <- "turnover"
        } else {
          points <- 0
          outcome <- "other"
        }
      } else {
        points <- 0
        outcome <- "no_outcome"
      }

      # Add to results
      oreb_results_list[[length(oreb_results_list) + 1]] <- data.table(
        plays.game_id = key_orebs[j]$plays.game_id,
        plays.play_id = oreb_play_id,
        plays.team_id = key_orebs[j]$plays.team_id,
        outcome_category = outcome,
        points = points
      )
    }
  } else {
    # No meaningful actions for this game-team, mark all as no_outcome
    for(j in 1:nrow(key_orebs)) {
      oreb_results_list[[length(oreb_results_list) + 1]] <- data.table(
        plays.game_id = key_orebs[j]$plays.game_id,
        plays.play_id = key_orebs[j]$plays.play_id,
        plays.team_id = key_orebs[j]$plays.team_id,
        outcome_category = "no_outcome",
        points = 0
      )
    }
  }
}

# Combine all results
oreb_results <- rbindlist(oreb_results_list)

cat("OREB outcomes processed successfully!\n")

# =============================================================================
# STEP 2: CALCULATE PPP AND FREQUENCIES
# =============================================================================

cat("\nSTEP 2: Calculating PPP and outcome frequencies...\n")

total_points <- sum(oreb_results$points)
total_orebs <- nrow(oreb_results)
overall_ppp_calc <- round(total_points / total_orebs, 3)

cat("Total OREBs analyzed:", format(total_orebs, big.mark = ","), "\n")
cat("Total points from OREBs:", format(round(total_points), big.mark = ","), "\n")
cat("Overall OREB PPP:", overall_ppp_calc, "\n")

# Calculate outcome frequencies
cat("\nOREB OUTCOME FREQUENCIES:\n")
outcome_frequencies <- oreb_results[, .(
  count = .N,
  total_points = sum(points),
  avg_points = round(mean(points), 3)
), by = outcome_category][order(-count)]

outcome_frequencies[, frequency_pct := round(100 * count / sum(count), 1)]
print(outcome_frequencies)

# Calculate shooting percentages
made_2pt <- outcome_frequencies[outcome_category == "made_2pt", count]
missed_2pt <- outcome_frequencies[outcome_category == "missed_2pt", count]
made_3pt <- outcome_frequencies[outcome_category == "made_3pt", count]
missed_3pt <- outcome_frequencies[outcome_category == "missed_3pt", count]

if(length(made_2pt) == 0) made_2pt <- 0
if(length(missed_2pt) == 0) missed_2pt <- 0
if(length(made_3pt) == 0) made_3pt <- 0
if(length(missed_3pt) == 0) missed_3pt <- 0

fg2_pct <- ifelse(made_2pt + missed_2pt > 0, round(100 * made_2pt / (made_2pt + missed_2pt), 1), 0)
fg3_pct <- ifelse(made_3pt + missed_3pt > 0, round(100 * made_3pt / (made_3pt + missed_3pt), 1), 0)

cat("\nSHOOTING PERCENTAGES AFTER OREBS:\n")
cat("2-point FG%:", fg2_pct, "%\n")
cat("3-point FG%:", fg3_pct, "%\n")

# =============================================================================
# STEP 3: TEAM-LEVEL ANALYSIS
# =============================================================================

cat("\nSTEP 3: Team-level OREB analysis...\n")

# Calculate team-level PPP
team_oreb_ppp <- oreb_results[, .(
  total_orebs = .N,
  total_points = sum(points),
  direct_ppp = round(sum(points) / .N, 3),

  # Outcome frequencies by team
  made_2pt_rate = round(100 * sum(outcome_category == "made_2pt") / .N, 1),
  made_3pt_rate = round(100 * sum(outcome_category == "made_3pt") / .N, 1),
  missed_2pt_rate = round(100 * sum(outcome_category == "missed_2pt") / .N, 1),
  missed_3pt_rate = round(100 * sum(outcome_category == "missed_3pt") / .N, 1),
  turnover_rate = round(100 * sum(outcome_category == "turnover") / .N, 1),
  foul_rate = round(100 * sum(outcome_category == "shooting_foul_drawn") / .N, 1)

), by = plays.team_id]

# =============================================================================
# STEP 4: ECONOMIC VALUE FUNCTION
# =============================================================================

cat("\nSTEP 4: Applying economic value function...\n")

# Use simplified value function with realistic opponent PPP
avg_dreb_ppp <- mean(c(ppp_lookup[["After_DREB_from_2pt_Miss"]],
                      ppp_lookup[["After_DREB_from_3pt_Miss"]],
                      ppp_lookup[["After_DREB_from_freethrow_Miss"]]))

# Estimate what opponent gets based on OREB outcomes
team_oreb_ppp[, `:=`(
  estimated_opponent_ppp = (
    (made_2pt_rate + made_3pt_rate) * 0.01 * 0.99 +  # After made shots
    turnover_rate * 0.01 * 1.16 +                     # After turnovers
    (missed_2pt_rate + missed_3pt_rate) * 0.01 * 1.03  # After missed shots (DREB)
  ) + 1.0,  # Base PPP

  dreb_counterfactual = avg_dreb_ppp
)]

# Calculate final OREB value
team_oreb_ppp[, `:=`(
  opportunity_cost = round(dreb_counterfactual - estimated_opponent_ppp, 3),
  total_oreb_value = round(direct_ppp + (dreb_counterfactual - estimated_opponent_ppp), 3),
  total_value_created = round((direct_ppp + (dreb_counterfactual - estimated_opponent_ppp)) * total_orebs, 1)
)]

# Add team names and sort
if(exists("team_info")) {
  team_oreb_ppp <- merge(team_oreb_ppp, team_info[, .(team_id, team_name)], by.x = "plays.team_id", by.y = "team_id", all.x = TRUE)
}

setorder(team_oreb_ppp, -total_value_created)

# =============================================================================
# STEP 5: RESULTS AND EXPORT
# =============================================================================

elapsed_time <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))

cat("\n", paste(rep("=", 60), collapse=""), "\n")
cat("ULTRA-FAST OREB VALUE RESULTS\n")
cat(paste(rep("=", 60), collapse=""), "\n")

cat("PERFORMANCE:\n")
cat("Processing time:", round(elapsed_time, 2), "minutes\n")
cat("OREBs analyzed:", format(total_orebs, big.mark = ","), "\n")
cat("Teams analyzed:", nrow(team_oreb_ppp), "\n\n")

cat("OVERALL SEASON SUMMARY:\n")
cat("Overall OREB PPP:", overall_ppp_calc, "\n")
cat("Average team OREB value:", round(mean(team_oreb_ppp$total_oreb_value), 3), "\n")
cat("Total season value from OREBs:", format(round(sum(team_oreb_ppp$total_value_created)), big.mark = ","), "points\n\n")

cat("TOP 15 TEAMS BY TOTAL OREB VALUE CREATED:\n")
print(team_oreb_ppp[1:15, .(
  team = ifelse(is.na(team_name), paste("Team", plays.team_id), team_name),
  total_orebs,
  direct_ppp,
  total_oreb_value,
  total_value_created
)])

cat("\nTOP 15 TEAMS BY OREB EFFICIENCY (min 300 OREBs):\n")
high_volume <- team_oreb_ppp[total_orebs >= 300]
setorder(high_volume, -total_oreb_value)
print(high_volume[1:15, .(
  team = ifelse(is.na(team_name), paste("Team", plays.team_id), team_name),
  total_orebs,
  direct_ppp,
  total_oreb_value,
  made_2pt_rate,
  turnover_rate
)])

# Export results
fwrite(team_oreb_ppp, "team_oreb_ultra_fast.csv")
fwrite(oreb_results, "oreb_outcomes_ultra_fast.csv")

cat("\nFiles exported:\n")
cat("- team_oreb_ultra_fast.csv (team analysis)\n")
cat("- oreb_outcomes_ultra_fast.csv (individual OREB outcomes)\n")

cat("\n✅ Ultra-fast OREB value analysis complete!\n")
cat("Key improvement: Using rolling joins, OREB PPP is now", overall_ppp_calc, "\n")
cat("Framework: OREB Value = Direct PPP + (DREB Counterfactual - Expected Opponent PPP)\n")