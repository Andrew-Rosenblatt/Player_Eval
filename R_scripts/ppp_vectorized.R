# ULTRA-FAST VECTORIZED PPP ANALYSIS
# ===================================
# Vectorized approach for maximum speed

library(data.table)

cat("Loading data...\n")
load("../pbp24_processed.RData")

# Convert to data.table
pbp24 <- as.data.table(pbp24)
setkey(pbp24, plays.game_id, plays.play_id)

# Load team info
if(file.exists("../data/team_info_table.csv")) {
  team_info <- fread("../data/team_info_table.csv")
  setnames(team_info, "teamId", "team_id")
  setnames(team_info, "espnTeamName", "team_name")
  setkey(team_info, team_id)
  cat("Loaded team info for", nrow(team_info), "teams\n")
} else {
  team_info <- NULL
}

total_games <- length(unique(pbp24$plays.game_id))
cat("Processing", format(total_games, big.mark = ","), "games with vectorized approach\n")

start_time <- Sys.time()

# STEP 1: Vectorized turnover classification
cat("Step 1: Classifying turnovers...\n")

# First, create a lookup of steals by game and parent_play_id
steal_lookup <- pbp24[plays.action_type == "steal" & !is.na(plays.parent_play_id),
                     .(has_steal = TRUE),
                     by = .(plays.game_id, plays.parent_play_id)]

# Join back to turnovers to classify them
pbp24 <- merge(pbp24, steal_lookup,
               by = c("plays.game_id", "plays.parent_play_id"),
               all.x = TRUE)

# Create clean turnover classification variable
pbp24[, turnover_type := fcase(
  plays.action_type == "turnover" & has_steal == TRUE, "Live_Ball",
  plays.action_type == "turnover" & (is.na(has_steal) | has_steal != TRUE), "Dead_Ball",
  default = NA_character_
)]

# Clean up temporary variable
pbp24[, has_steal := NULL]

# STEP 2: Vectorized DREB source classification
cat("Step 2: Classifying DREB sources...\n")
miss_sources <- pbp24[plays.action_type %in% c("2pt", "3pt", "freethrow") & plays.made == FALSE,
                     .(miss_type = first(plays.action_type)), by = plays.parent_play_id]
pbp24 <- merge(pbp24, miss_sources, by = "plays.parent_play_id", all.x = TRUE)

# STEP 3: Vectorized possession change detection
cat("Step 3: Detecting possession changes...\n")
pbp24[, `:=`(
  is_made_shot = (plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE),
  is_made_ft = (plays.action_type == "freethrow" & plays.made == TRUE),
  is_turnover = (plays.action_type == "turnover"),
  is_dreb = (plays.action_type == "dreb")
)]

# FT sequence detection - vectorized
pbp24[, `:=`(
  next_play_id = shift(plays.play_id, type = "lead"),
  next_team_id = shift(plays.team_id, type = "lead"),
  next_action = shift(plays.action_type, type = "lead")
), by = plays.game_id]

pbp24[, is_non_final_ft := (is_made_ft &
                            !is.na(next_play_id) &
                            next_play_id == plays.play_id + 1 &
                            next_team_id == plays.team_id &
                            next_action == "freethrow")]

pbp24[, is_final_possession_change := (is_made_shot | is_made_ft | is_turnover | is_dreb) & !is_non_final_ft]

# STEP 4: Vectorized possession start descriptions
cat("Step 4: Creating possession descriptions...\n")
pbp24[, possession_start_description := fcase(
  !is_final_possession_change, NA_character_,
  is_made_shot, paste0("After_Made_", plays.action_type),
  is_made_ft, "After_Made_FT",
  is_turnover & turnover_type == "Live_Ball", "After_Live_Ball_Turnover",
  is_turnover & turnover_type == "Dead_Ball", "After_Dead_Ball_Turnover",
  is_dreb & !is.na(miss_type), paste0("After_DREB_from_", miss_type, "_Miss"),
  is_dreb & is.na(miss_type), "After_DREB_Unknown",
  default = "Unknown"
)]

# STEP 5: Vectorized possession_starting_action with proper timing
cat("Step 5: Creating possession starting actions...\n")
pbp24[, next_possession_type := fifelse(is_final_possession_change, possession_start_description, NA_character_)]
pbp24[, possession_starting_action := shift(next_possession_type, fill = "Game_Start"), by = plays.game_id]

# Vectorized fill down using nafill for locf (last observation carried forward)
# For character data, we need a different approach
pbp24[, possession_starting_action := {
  # Convert to numeric for nafill, then back
  vals <- possession_starting_action
  unique_vals <- unique(vals[!is.na(vals)])
  numeric_vals <- match(vals, unique_vals)
  filled_numeric <- nafill(numeric_vals, type = "locf")
  unique_vals[filled_numeric]
}, by = plays.game_id]

# STEP 6: Vectorized team possession assignment
cat("Step 6: Assigning possessions to teams...\n")

# Get opponent mapping for each game
game_teams <- pbp24[!is.na(plays.team_id), .(teams = list(unique(plays.team_id))), by = plays.game_id]
game_teams[, `:=`(
  team1 = sapply(teams, function(x) if(length(x) >= 1) x[1] else NA),
  team2 = sapply(teams, function(x) if(length(x) >= 2) x[2] else NA)
)]

pbp24 <- merge(pbp24, game_teams[, .(plays.game_id, team1, team2)], by = "plays.game_id")

pbp24[, possession_team := fcase(
  is_final_possession_change & plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE & plays.team_id == team1, team2,
  is_final_possession_change & plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE & plays.team_id == team2, team1,
  is_final_possession_change & plays.action_type == "freethrow" & plays.made == TRUE & plays.team_id == team1, team2,
  is_final_possession_change & plays.action_type == "freethrow" & plays.made == TRUE & plays.team_id == team2, team1,
  is_final_possession_change & plays.action_type == "turnover" & plays.team_id == team1, team2,
  is_final_possession_change & plays.action_type == "turnover" & plays.team_id == team2, team1,
  is_final_possession_change & plays.action_type == "dreb", plays.team_id,
  default = NA_integer_
)]

# STEP 7: Fast aggregations
cat("Step 7: Computing aggregations...\n")

# Overall possessions
overall_possessions <- pbp24[is_final_possession_change == TRUE & !is.na(possession_start_description),
                            .(possessions = .N), by = possession_start_description]

# Overall points
pbp24[, points := fcase(
  plays.action_type == "2pt" & plays.made == TRUE, 2L,
  plays.action_type == "3pt" & plays.made == TRUE, 3L,
  plays.action_type == "freethrow" & plays.made == TRUE, 1L,
  default = 0L
)]

overall_points <- pbp24[!is.na(possession_starting_action) & points > 0,
                       .(total_points = sum(points), scoring_plays = .N),
                       by = possession_starting_action]

# Team possessions
team_possessions <- pbp24[is_final_possession_change == TRUE &
                         !is.na(possession_start_description) &
                         !is.na(possession_team),
                         .(possessions = .N),
                         by = .(team_id = possession_team, possession_start_description)]

# Team points
team_points <- pbp24[!is.na(possession_starting_action) & !is.na(plays.team_id) & points > 0,
                    .(total_points = sum(points), scoring_plays = .N),
                    by = .(team_id = plays.team_id, possession_starting_action)]

# STEP 8: Final calculations
cat("Step 8: Final calculations...\n")

# Overall PPP
setkey(overall_possessions, possession_start_description)
setkey(overall_points, possession_starting_action)

overall_ppp <- merge(overall_possessions, overall_points,
                    by.x = "possession_start_description", by.y = "possession_starting_action",
                    all.x = TRUE)
overall_ppp[is.na(total_points), total_points := 0L]
overall_ppp[is.na(scoring_plays), scoring_plays := 0L]
overall_ppp[, ppp := round(total_points / possessions, 3)]
setorder(overall_ppp, -ppp)

# Team PPP
setkey(team_possessions, team_id, possession_start_description)
setkey(team_points, team_id, possession_starting_action)

team_ppp <- merge(team_possessions, team_points,
                 by.x = c("team_id", "possession_start_description"),
                 by.y = c("team_id", "possession_starting_action"),
                 all.x = TRUE)

team_ppp[is.na(total_points), total_points := 0L]
team_ppp[is.na(scoring_plays), scoring_plays := 0L]
team_ppp[, ppp := round(total_points / possessions, 3)]

# Add team names
if(!is.null(team_info)) {
  team_ppp <- merge(team_ppp, team_info[, .(team_id, team_name)], by = "team_id", all.x = TRUE)
  team_ppp <- team_ppp[, .(team_id, team_name, possession_start_description, ppp, possessions, total_points, scoring_plays)]
} else {
  team_ppp <- team_ppp[, .(team_id, possession_start_description, ppp, possessions, total_points, scoring_plays)]
}

setorder(team_ppp, team_id, -ppp)

# Results
elapsed_total <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))

cat("\n=== VECTORIZED RESULTS ===\n")
cat("Total points:", format(sum(overall_ppp$total_points), big.mark = ","), "\n")
cat("Total possessions:", format(sum(overall_ppp$possessions), big.mark = ","), "\n")
cat("Teams analyzed:", length(unique(team_ppp$team_id)), "\n")
cat("Processing time:", round(elapsed_total, 1), "minutes\n\n")

# Export
fwrite(overall_ppp, "overall_ppp_vectorized.csv")
fwrite(team_ppp, "team_ppp_vectorized.csv")

cat("✅ Vectorized analysis complete!\n")
cat("Files saved: overall_ppp_vectorized.csv, team_ppp_vectorized.csv\n")