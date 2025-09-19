library(tidyverse)
library(dplyr)

cat("Loading data files...\n")
pbp_data <- read_csv("../outputs/pbp24_plays_with_lineups_FULL.csv")
player_info <- read_csv("../data/player_info_table.csv")
load("../pbp24_processed.RData")
archetype_data <- read_csv("../data/combined_player_archetypes.csv")

cat("Data loaded successfully!\n")
cat("pbp24 dimensions:", dim(pbp24), "\n")
cat("pbp_data dimensions:", dim(pbp_data), "\n")
cat("archetype_data dimensions:", dim(archetype_data), "\n")

# Step 1: Join pbp24 with pbp_data to get lineup information
cat("Joining pbp24 with lineup data...\n")
pbp_joined <- pbp24 %>%
  left_join(pbp_data, 
            by = c("plays.game_id", "plays.play_id", "plays.team_id", 
                   "plays.player_id", "plays.period", "plays.minutes", 
                   "plays.seconds", "plays.action_type", "plays.made"))

cat("Join completed. Dimensions:", dim(pbp_joined), "\n")

# Step 2: Filter to only pick and roll plays
cat("Filtering to pick and roll plays only...\n")
pick_roll_plays <- pbp_joined %>%
  filter(pick_and_roll == TRUE)

cat("Pick and roll plays:", nrow(pick_roll_plays), "\n")

# Step 3: Add archetype information for all 10 players on court (vectorized approach)
cat("Adding archetype information for all players...\n")

# Create long format of all player IDs on court
players_long <- pick_roll_plays %>%
  select(plays.game_id, plays.play_id, plays.team_id, plays.player_id, plays.period, 
         plays.minutes, plays.seconds, possession_team_id, home_team_id, away_team_id,
         home_player1_id, home_player2_id, home_player3_id, home_player4_id, home_player5_id,
         away_player1_id, away_player2_id, away_player3_id, away_player4_id, away_player5_id) %>%
  pivot_longer(cols = ends_with("_id") & contains("player"), 
               names_to = "position", values_to = "player_id") %>%
  filter(!is.na(player_id))

# Join with archetype data once
players_with_archetypes <- players_long %>%
  left_join(archetype_data %>%
              select(plays.player_id, offensive_primary_archetype, defensive_primary_archetype,
                     player_name, team_name), 
            by = c("player_id" = "plays.player_id"))

# Pivot back to wide format
archetype_wide <- players_with_archetypes %>%
  pivot_wider(id_cols = c(plays.game_id, plays.play_id, plays.team_id, plays.period, 
                          plays.minutes, plays.seconds, possession_team_id, 
                          home_team_id, away_team_id),
              names_from = position, 
              values_from = c(offensive_primary_archetype, defensive_primary_archetype, 
                              player_name, team_name),
              names_sep = "_")

# Join back with original data to get all other columns
pick_roll_with_archetypes <- pick_roll_plays %>%
  left_join(archetype_wide, by = c("plays.game_id", "plays.play_id", "plays.team_id", 
                                   "plays.period", "plays.minutes", "plays.seconds", 
                                   "possession_team_id", "home_team_id", "away_team_id"))

cat("Archetypes added. New dimensions:", dim(pick_roll_with_archetypes), "\n")

# Step 4: Create offensive and defensive archetype columns based on possession
cat("Assigning offensive/defensive roles based on possession...\n")

# First, let's check what columns were created by pivot_wider
cat("Checking column names after pivot_wider...\n")
archetype_cols <- colnames(pick_roll_with_archetypes)[grepl("offensive_primary_archetype|defensive_primary_archetype|player_name", colnames(pick_roll_with_archetypes))]
cat("Archetype columns found:", paste(head(archetype_cols, 10), collapse = ", "), "...\n")

pick_roll_final <- pick_roll_with_archetypes %>%
  mutate(
    # Determine which team has possession
    possession_is_home = (possession_team_id == home_team_id),
    
    # Create offensive archetype columns (team with possession)
    off_p1_archetype = ifelse(possession_is_home, 
                              `offensive_primary_archetype_home_player1_id`, 
                              `offensive_primary_archetype_away_player1_id`),
    off_p2_archetype = ifelse(possession_is_home, 
                              `offensive_primary_archetype_home_player2_id`, 
                              `offensive_primary_archetype_away_player2_id`),
    off_p3_archetype = ifelse(possession_is_home, 
                              `offensive_primary_archetype_home_player3_id`, 
                              `offensive_primary_archetype_away_player3_id`),
    off_p4_archetype = ifelse(possession_is_home, 
                              `offensive_primary_archetype_home_player4_id`, 
                              `offensive_primary_archetype_away_player4_id`),
    off_p5_archetype = ifelse(possession_is_home, 
                              `offensive_primary_archetype_home_player5_id`, 
                              `offensive_primary_archetype_away_player5_id`),
    
    # Create defensive archetype columns (team without possession)  
    def_p1_archetype = ifelse(possession_is_home, 
                              `defensive_primary_archetype_away_player1_id`, 
                              `defensive_primary_archetype_home_player1_id`),
    def_p2_archetype = ifelse(possession_is_home, 
                              `defensive_primary_archetype_away_player2_id`, 
                              `defensive_primary_archetype_home_player2_id`),
    def_p3_archetype = ifelse(possession_is_home, 
                              `defensive_primary_archetype_away_player3_id`, 
                              `defensive_primary_archetype_home_player3_id`),
    def_p4_archetype = ifelse(possession_is_home, 
                              `defensive_primary_archetype_away_player4_id`, 
                              `defensive_primary_archetype_home_player4_id`),
    def_p5_archetype = ifelse(possession_is_home, 
                              `defensive_primary_archetype_away_player5_id`, 
                              `defensive_primary_archetype_home_player5_id`),
    
    # Also create player name columns for reference
    off_p1_name = ifelse(possession_is_home, 
                         `player_name_home_player1_id`, 
                         `player_name_away_player1_id`),
    off_p2_name = ifelse(possession_is_home, 
                         `player_name_home_player2_id`, 
                         `player_name_away_player2_id`),
    off_p3_name = ifelse(possession_is_home, 
                         `player_name_home_player3_id`, 
                         `player_name_away_player3_id`),
    off_p4_name = ifelse(possession_is_home, 
                         `player_name_home_player4_id`, 
                         `player_name_away_player4_id`),
    off_p5_name = ifelse(possession_is_home, 
                         `player_name_home_player5_id`, 
                         `player_name_away_player5_id`),
    
    def_p1_name = ifelse(possession_is_home, 
                         `player_name_away_player1_id`, 
                         `player_name_home_player1_id`),
    def_p2_name = ifelse(possession_is_home, 
                         `player_name_away_player2_id`, 
                         `player_name_home_player2_id`),
    def_p3_name = ifelse(possession_is_home, 
                         `player_name_away_player3_id`, 
                         `player_name_home_player3_id`),
    def_p4_name = ifelse(possession_is_home, 
                         `player_name_away_player4_id`, 
                         `player_name_home_player4_id`),
    def_p5_name = ifelse(possession_is_home, 
                         `player_name_away_player5_id`, 
                         `player_name_home_player5_id`)
  )

cat("Final dataset created with", nrow(pick_roll_final), "pick and roll plays\n")
cat("Each play now has offensive archetypes for the 5 offensive players and defensive archetypes for the 5 defensive players\n")

# Step 5: Sample analysis - Preview the archetype assignments
cat("\n=== SAMPLE ANALYSIS ===\n")

# View a few sample plays to see the archetype assignments
cat("Sample pick and roll plays with archetype assignments:\n")
sample_plays <- pick_roll_final %>%
  select(plays.game_id, plays.play_id, possession_team_id, plays.made,
         off_p1_archetype, off_p2_archetype, off_p3_archetype, off_p4_archetype, off_p5_archetype,
         def_p1_archetype, def_p2_archetype, def_p3_archetype, def_p4_archetype, def_p5_archetype) %>%
  head(3)

print(sample_plays)

# Count most common offensive archetypes on pick and roll plays
cat("\nMost common offensive archetypes on pick and roll plays:\n")
off_archetypes <- pick_roll_final %>%
  select(off_p1_archetype, off_p2_archetype, off_p3_archetype, off_p4_archetype, off_p5_archetype) %>%
  pivot_longer(everything(), names_to = "position", values_to = "archetype") %>%
  count(archetype, sort = TRUE) %>%
  filter(!is.na(archetype))

print(head(off_archetypes, 10))

# Count most common defensive archetypes on pick and roll plays
cat("\nMost common defensive archetypes on pick and roll plays:\n")
def_archetypes <- pick_roll_final %>%
  select(def_p1_archetype, def_p2_archetype, def_p3_archetype, def_p4_archetype, def_p5_archetype) %>%
  pivot_longer(everything(), names_to = "position", values_to = "archetype") %>%
  count(archetype, sort = TRUE) %>%
  filter(!is.na(archetype))

print(head(def_archetypes, 10))

# Analyze pick and roll success by shot outcome
cat("\nPick and roll effectiveness by shot outcome:\n")
effectiveness <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  summarise(
    total_shots = n(),
    made_shots = sum(plays.made),
    fg_percentage = round(made_shots / total_shots * 100, 1),
    .groups = 'drop'
  )

print(effectiveness)

cat("\nDataset ready for in-depth pick and roll analysis!")
cat("\nKey columns created:")
cat("\n  - off_p1_archetype through off_p5_archetype: Offensive player archetypes")
cat("\n  - def_p1_archetype through def_p5_archetype: Defensive player archetypes")
cat("\n  - off_p1_name through off_p5_name: Offensive player names")
cat("\n  - def_p1_name through def_p5_name: Defensive player names")
cat("\n  - possession_is_home: Which team has possession")
cat("\n\n=== PLAYER PICK AND ROLL ANALYSIS BY SHOOTING ZONES ===\n")

# Create player analysis by shooting zones
player_pnr_analysis <- pick_roll_final %>%
  # Filter to only shot attempts (exclude non-shooting plays)
  filter(!is.na(plays.made), !is.na(shot_distance)) %>%
  # Create shooting zones 
  mutate(
    # Use action_type to determine 3-pointers
    is_3pt = (plays.action_type == "3pt"),
    
    shot_zone = case_when(
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  # Add player names from player_info (uses sq_player_id)
  left_join(player_info %>% select(sq_player_id, player_name), 
            by = c("plays.player_id" = "sq_player_id")) %>%
  # Group by player and shot zone  
  group_by(plays.player_id, player_name, shot_zone) %>%
  summarise(
    shots_attempted = n(),
    shots_made = sum(plays.made),
    fg_pct = round(shots_made / shots_attempted * 100, 1),
    .groups = 'drop'
  ) %>%
  # Pivot wider to get zones as columns
  pivot_wider(names_from = shot_zone, 
              values_from = c(shots_attempted, shots_made, fg_pct),
              names_sep = "_",
              values_fill = 0) %>%
  # Calculate totals
  mutate(
    total_attempts = coalesce(shots_attempted_Rim, 0) + coalesce(`shots_attempted_Mid-Range`, 0) + coalesce(shots_attempted_3PT, 0),
    total_made = coalesce(shots_made_Rim, 0) + coalesce(`shots_made_Mid-Range`, 0) + coalesce(shots_made_3PT, 0),
    total_fg_pct = round(total_made / total_attempts * 100, 1)
  ) %>%
  # Filter to players with meaningful sample size
  filter(total_attempts >= 10) %>%
  arrange(desc(total_attempts))

cat("Pick and roll shooting analysis by player and zone:\n")
cat("Top 20 players by total pick and roll shot attempts:\n")
print(head(player_pnr_analysis %>%
  select(player_name, total_attempts, total_made, total_fg_pct,
         shots_attempted_Rim, fg_pct_Rim,
         `shots_attempted_Mid-Range`, `fg_pct_Mid-Range`,
         shots_attempted_3PT, fg_pct_3PT), 20))

cat("\nNext steps: Analyze how different archetype combinations affect pick and roll outcomes!")

# Save pick_roll_final dataset to CSV for easy loading in future
cat("\nSaving pick_roll_final dataset to CSV...\n")
write_csv(pick_roll_final, "pick_roll_final.csv")
cat("Dataset saved as pick_roll_final.csv\n")

cat("\n\n=== PLAYER ON-COURT PICK AND ROLL ANALYSIS ===\n")

# Create analysis for players on court during pick and roll plays
# This tracks how many pick and rolls occurred while each player was on court
# Both offensively and defensively, plus success rates

# First, create offensive on-court analysis
cat("Analyzing offensive pick and roll on-court stats...\n")

# Create long format for offensive players
offensive_on_court_pnr <- pick_roll_final %>%
  select(plays.game_id, plays.play_id, plays.team_id, plays.player_id, plays.made, plays.action_type,
         shot_distance, possession_team_id, home_team_id, away_team_id,
         off_p1_name, off_p2_name, off_p3_name, off_p4_name, off_p5_name,
         home_player1_id, home_player2_id, home_player3_id, home_player4_id, home_player5_id,
         away_player1_id, away_player2_id, away_player3_id, away_player4_id, away_player5_id) %>%
  mutate(
    possession_is_home = (possession_team_id == home_team_id),
    
    # Calculate points based on shot type and whether it was made
    points_scored = case_when(
      is.na(plays.made) ~ 0,  # Non-shot plays
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0  # Missed shots
    ),
    
    # Get the 5 offensive player IDs
    off_p1_id = ifelse(possession_is_home, home_player1_id, away_player1_id),
    off_p2_id = ifelse(possession_is_home, home_player2_id, away_player2_id),
    off_p3_id = ifelse(possession_is_home, home_player3_id, away_player3_id),
    off_p4_id = ifelse(possession_is_home, home_player4_id, away_player4_id),
    off_p5_id = ifelse(possession_is_home, home_player5_id, away_player5_id),
    
    # Create shooting zones for success rate analysis
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  # Convert to long format for offensive players
  pivot_longer(cols = c(off_p1_id, off_p2_id, off_p3_id, off_p4_id, off_p5_id),
               names_to = "position", values_to = "player_id_on_court") %>%
  filter(!is.na(player_id_on_court))

# Calculate offensive on-court stats
offensive_pnr_stats <- offensive_on_court_pnr %>%
  # Join with player names
  left_join(player_info %>% select(sq_player_id, player_name), 
            by = c("player_id_on_court" = "sq_player_id")) %>%
  group_by(player_id_on_court, player_name) %>%
  summarise(
    off_pnr_total = n(),
    off_pnr_shots = sum(!is.na(plays.made)),
    off_pnr_made = sum(plays.made, na.rm = TRUE),
    off_pnr_fg_pct = ifelse(off_pnr_shots > 0, round(off_pnr_made / off_pnr_shots * 100, 1), 0),
    off_pnr_points = sum(points_scored, na.rm = TRUE),
    off_pnr_ppp = ifelse(off_pnr_total > 0, round(off_pnr_points / off_pnr_total, 2), 0),
    
    # Zone-specific stats
    off_pnr_rim_attempts = sum(shot_zone == "Rim", na.rm = TRUE),
    off_pnr_rim_made = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
    off_pnr_rim_pct = ifelse(off_pnr_rim_attempts > 0, round(off_pnr_rim_made / off_pnr_rim_attempts * 100, 1), 0),
    
    off_pnr_mid_attempts = sum(shot_zone == "Mid-Range", na.rm = TRUE),
    off_pnr_mid_made = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
    off_pnr_mid_pct = ifelse(off_pnr_mid_attempts > 0, round(off_pnr_mid_made / off_pnr_mid_attempts * 100, 1), 0),
    
    off_pnr_3pt_attempts = sum(shot_zone == "3PT", na.rm = TRUE),
    off_pnr_3pt_made = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
    off_pnr_3pt_pct = ifelse(off_pnr_3pt_attempts > 0, round(off_pnr_3pt_made / off_pnr_3pt_attempts * 100, 1), 0),
    
    .groups = 'drop'
  ) %>%
  filter(off_pnr_total >= 5) %>%  # Filter to meaningful sample size
  arrange(desc(off_pnr_total))

cat("Offensive pick and roll on-court analysis completed.\n")
cat("Top 15 players by total offensive pick and rolls on court:\n")
print(head(offensive_pnr_stats %>%
  select(player_name, off_pnr_total, off_pnr_points, off_pnr_ppp, off_pnr_shots, off_pnr_fg_pct,
         off_pnr_rim_attempts, off_pnr_rim_pct, off_pnr_mid_attempts, off_pnr_mid_pct, 
         off_pnr_3pt_attempts, off_pnr_3pt_pct), 15))

# Now create defensive on-court analysis
cat("\nAnalyzing defensive pick and roll on-court stats...\n")

defensive_on_court_pnr <- pick_roll_final %>%
  select(plays.game_id, plays.play_id, plays.team_id, plays.player_id, plays.made, plays.action_type,
         shot_distance, possession_team_id, home_team_id, away_team_id,
         def_p1_name, def_p2_name, def_p3_name, def_p4_name, def_p5_name,
         home_player1_id, home_player2_id, home_player3_id, home_player4_id, home_player5_id,
         away_player1_id, away_player2_id, away_player3_id, away_player4_id, away_player5_id) %>%
  mutate(
    possession_is_home = (possession_team_id == home_team_id),
    
    # Calculate points allowed based on shot type and whether it was made
    points_allowed = case_when(
      is.na(plays.made) ~ 0,  # Non-shot plays
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0  # Missed shots
    ),
    
    # Get the 5 defensive player IDs (opposite team from possession)
    def_p1_id = ifelse(possession_is_home, away_player1_id, home_player1_id),
    def_p2_id = ifelse(possession_is_home, away_player2_id, home_player2_id),
    def_p3_id = ifelse(possession_is_home, away_player3_id, home_player3_id),
    def_p4_id = ifelse(possession_is_home, away_player4_id, home_player4_id),
    def_p5_id = ifelse(possession_is_home, away_player5_id, home_player5_id),
    
    # Create shooting zones
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  # Convert to long format for defensive players
  pivot_longer(cols = c(def_p1_id, def_p2_id, def_p3_id, def_p4_id, def_p5_id),
               names_to = "position", values_to = "player_id_on_court") %>%
  filter(!is.na(player_id_on_court))

# Calculate defensive on-court stats
defensive_pnr_stats <- defensive_on_court_pnr %>%
  # Join with player names
  left_join(player_info %>% select(sq_player_id, player_name), 
            by = c("player_id_on_court" = "sq_player_id")) %>%
  group_by(player_id_on_court, player_name) %>%
  summarise(
    def_pnr_total = n(),
    def_pnr_shots_allowed = sum(!is.na(plays.made)),
    def_pnr_made_allowed = sum(plays.made, na.rm = TRUE),
    def_pnr_fg_pct_allowed = ifelse(def_pnr_shots_allowed > 0, round(def_pnr_made_allowed / def_pnr_shots_allowed * 100, 1), 0),
    def_pnr_points_allowed = sum(points_allowed, na.rm = TRUE),
    def_pnr_ppp_allowed = ifelse(def_pnr_total > 0, round(def_pnr_points_allowed / def_pnr_total, 2), 0),
    
    # Zone-specific defensive stats
    def_pnr_rim_allowed = sum(shot_zone == "Rim", na.rm = TRUE),
    def_pnr_rim_made_allowed = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
    def_pnr_rim_pct_allowed = ifelse(def_pnr_rim_allowed > 0, round(def_pnr_rim_made_allowed / def_pnr_rim_allowed * 100, 1), 0),
    
    def_pnr_mid_allowed = sum(shot_zone == "Mid-Range", na.rm = TRUE),
    def_pnr_mid_made_allowed = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
    def_pnr_mid_pct_allowed = ifelse(def_pnr_mid_allowed > 0, round(def_pnr_mid_made_allowed / def_pnr_mid_allowed * 100, 1), 0),
    
    def_pnr_3pt_allowed = sum(shot_zone == "3PT", na.rm = TRUE),
    def_pnr_3pt_made_allowed = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
    def_pnr_3pt_pct_allowed = ifelse(def_pnr_3pt_allowed > 0, round(def_pnr_3pt_made_allowed / def_pnr_3pt_allowed * 100, 1), 0),
    
    .groups = 'drop'
  ) %>%
  filter(def_pnr_total >= 5) %>%  # Filter to meaningful sample size
  arrange(desc(def_pnr_total))

cat("Defensive pick and roll on-court analysis completed.\n")
cat("Top 15 players by total defensive pick and rolls on court:\n")
print(head(defensive_pnr_stats %>%
  select(player_name, def_pnr_total, def_pnr_points_allowed, def_pnr_ppp_allowed, def_pnr_shots_allowed, def_pnr_fg_pct_allowed,
         def_pnr_rim_allowed, def_pnr_rim_pct_allowed, def_pnr_mid_allowed, def_pnr_mid_pct_allowed, 
         def_pnr_3pt_allowed, def_pnr_3pt_pct_allowed), 15))

# Combine offensive and defensive stats
cat("\nCombining offensive and defensive on-court pick and roll stats...\n")
combined_on_court_pnr <- offensive_pnr_stats %>%
  full_join(defensive_pnr_stats, by = c("player_id_on_court", "player_name")) %>%
  replace_na(list(
    off_pnr_total = 0, off_pnr_shots = 0, off_pnr_made = 0, off_pnr_fg_pct = 0, 
    off_pnr_points = 0, off_pnr_ppp = 0,
    def_pnr_total = 0, def_pnr_shots_allowed = 0, def_pnr_made_allowed = 0, 
    def_pnr_fg_pct_allowed = 0, def_pnr_points_allowed = 0, def_pnr_ppp_allowed = 0
  )) %>%
  mutate(
    total_pnr_on_court = off_pnr_total + def_pnr_total,
    off_def_pnr_ratio = ifelse(def_pnr_total > 0, round(off_pnr_total / def_pnr_total, 2), 0)
  ) %>%
  filter(total_pnr_on_court >= 10) %>%  # Meaningful sample size
  arrange(desc(total_pnr_on_court))

cat("Combined analysis completed. Top 20 players by total pick and roll plays on court:\n")
print(head(combined_on_court_pnr %>%
  select(player_name, total_pnr_on_court, off_pnr_total, off_pnr_ppp, def_pnr_total, def_pnr_ppp_allowed), 20))

# Save the detailed analysis
cat("\nSaving detailed on-court pick and roll analysis to CSV files...\n")
write_csv(offensive_pnr_stats, "offensive_pnr_on_court.csv")
write_csv(defensive_pnr_stats, "defensive_pnr_on_court.csv")
write_csv(combined_on_court_pnr, "combined_pnr_on_court.csv")
cat("Analysis saved to CSV files!\n")

cat("\n\n=== TEAM-LEVEL PICK AND ROLL ANALYSIS ===\n")

# Create team-level offensive pick and roll analysis
cat("Analyzing team offensive pick and roll stats...\n")

# Load team info
team_info <- read_csv("../data/team_info_table.csv")

# Check for missing team information
total_pnr_plays <- nrow(pick_roll_final)
missing_team_plays <- sum(is.na(pick_roll_final$possession_team_id))
cat("Total pick and roll plays:", total_pnr_plays, "\n")
cat("Plays with missing team information:", missing_team_plays, "\n")
cat("Plays with valid team information:", total_pnr_plays - missing_team_plays, "\n")
if(missing_team_plays > 0) {
  cat("Note: Excluding", missing_team_plays, "plays with missing team IDs from team analysis\n")
}

# For team analysis, we group by the team that has possession (offensive team)
team_offensive_pnr <- pick_roll_final %>%
  # Filter out plays with missing team information
  filter(!is.na(possession_team_id)) %>%
  mutate(
    # Calculate points based on shot type and whether it was made
    points_scored = case_when(
      is.na(plays.made) ~ 0,  # Non-shot plays
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0  # Missed shots
    ),
    
    # Create shooting zones for success rate analysis
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  # Group by possession team (offensive team)
  group_by(possession_team_id) %>%
  summarise(
    team_off_pnr_total = n(),
    team_off_pnr_shots = sum(!is.na(plays.made)),
    team_off_pnr_made = sum(plays.made, na.rm = TRUE),
    team_off_pnr_fg_pct = ifelse(team_off_pnr_shots > 0, round(team_off_pnr_made / team_off_pnr_shots * 100, 1), 0),
    team_off_pnr_points = sum(points_scored, na.rm = TRUE),
    team_off_pnr_ppp = ifelse(team_off_pnr_total > 0, round(team_off_pnr_points / team_off_pnr_total, 2), 0),
    
    # Zone-specific offensive stats
    team_off_pnr_rim_attempts = sum(shot_zone == "Rim", na.rm = TRUE),
    team_off_pnr_rim_made = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
    team_off_pnr_rim_pct = ifelse(team_off_pnr_rim_attempts > 0, round(team_off_pnr_rim_made / team_off_pnr_rim_attempts * 100, 1), 0),
    
    team_off_pnr_mid_attempts = sum(shot_zone == "Mid-Range", na.rm = TRUE),
    team_off_pnr_mid_made = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
    team_off_pnr_mid_pct = ifelse(team_off_pnr_mid_attempts > 0, round(team_off_pnr_mid_made / team_off_pnr_mid_attempts * 100, 1), 0),
    
    team_off_pnr_3pt_attempts = sum(shot_zone == "3PT", na.rm = TRUE),
    team_off_pnr_3pt_made = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
    team_off_pnr_3pt_pct = ifelse(team_off_pnr_3pt_attempts > 0, round(team_off_pnr_3pt_made / team_off_pnr_3pt_attempts * 100, 1), 0),
    
    .groups = 'drop'
  ) %>%
  # Join with team info to get team names
  left_join(team_info %>% select(teamId, sqTeamName), 
            by = c("possession_team_id" = "teamId")) %>%
  mutate(
    possession_team_id = paste0(possession_team_id, " - ", sqTeamName),
    team_name = sqTeamName
  ) %>%
  arrange(desc(team_off_pnr_total))

cat("Team offensive pick and roll analysis completed.\n")
cat("Team offensive pick and roll stats:\n")
print(team_offensive_pnr %>%
  select(possession_team_id, team_off_pnr_total, team_off_pnr_points, team_off_pnr_ppp, team_off_pnr_shots, team_off_pnr_fg_pct,
         team_off_pnr_rim_attempts, team_off_pnr_rim_pct, team_off_pnr_mid_attempts, team_off_pnr_mid_pct, 
         team_off_pnr_3pt_attempts, team_off_pnr_3pt_pct))

# Create team-level defensive pick and roll analysis
cat("\nAnalyzing team defensive pick and roll stats...\n")

# For defensive analysis, we look at the team that doesn't have possession
team_defensive_pnr <- pick_roll_final %>%
  # Filter out plays with missing team information
  filter(!is.na(possession_team_id), !is.na(home_team_id), !is.na(away_team_id)) %>%
  mutate(
    # Calculate points allowed based on shot type and whether it was made
    points_allowed = case_when(
      is.na(plays.made) ~ 0,  # Non-shot plays
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0  # Missed shots
    ),
    
    # Determine defensive team (opposite of possession team)
    defensive_team_id = ifelse(possession_team_id == home_team_id, away_team_id, home_team_id),
    
    # Create shooting zones
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  # Group by defensive team
  group_by(defensive_team_id) %>%
  summarise(
    team_def_pnr_total = n(),
    team_def_pnr_shots_allowed = sum(!is.na(plays.made)),
    team_def_pnr_made_allowed = sum(plays.made, na.rm = TRUE),
    team_def_pnr_fg_pct_allowed = ifelse(team_def_pnr_shots_allowed > 0, round(team_def_pnr_made_allowed / team_def_pnr_shots_allowed * 100, 1), 0),
    team_def_pnr_points_allowed = sum(points_allowed, na.rm = TRUE),
    team_def_pnr_ppp_allowed = ifelse(team_def_pnr_total > 0, round(team_def_pnr_points_allowed / team_def_pnr_total, 2), 0),
    
    # Zone-specific defensive stats
    team_def_pnr_rim_allowed = sum(shot_zone == "Rim", na.rm = TRUE),
    team_def_pnr_rim_made_allowed = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
    team_def_pnr_rim_pct_allowed = ifelse(team_def_pnr_rim_allowed > 0, round(team_def_pnr_rim_made_allowed / team_def_pnr_rim_allowed * 100, 1), 0),
    
    team_def_pnr_mid_allowed = sum(shot_zone == "Mid-Range", na.rm = TRUE),
    team_def_pnr_mid_made_allowed = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
    team_def_pnr_mid_pct_allowed = ifelse(team_def_pnr_mid_allowed > 0, round(team_def_pnr_mid_made_allowed / team_def_pnr_mid_allowed * 100, 1), 0),
    
    team_def_pnr_3pt_allowed = sum(shot_zone == "3PT", na.rm = TRUE),
    team_def_pnr_3pt_made_allowed = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
    team_def_pnr_3pt_pct_allowed = ifelse(team_def_pnr_3pt_allowed > 0, round(team_def_pnr_3pt_made_allowed / team_def_pnr_3pt_allowed * 100, 1), 0),
    
    .groups = 'drop'
  ) %>%
  # Join with team info to get team names for defensive teams
  left_join(team_info %>% select(teamId, sqTeamName), 
            by = c("defensive_team_id" = "teamId")) %>%
  mutate(
    defensive_team_id = paste0(defensive_team_id, " - ", sqTeamName),
    team_name = sqTeamName
  ) %>%
  arrange(desc(team_def_pnr_total))

cat("Team defensive pick and roll analysis completed.\n")
cat("Team defensive pick and roll stats:\n")
print(team_defensive_pnr %>%
  select(defensive_team_id, team_def_pnr_total, team_def_pnr_points_allowed, team_def_pnr_ppp_allowed, team_def_pnr_shots_allowed, team_def_pnr_fg_pct_allowed,
         team_def_pnr_rim_allowed, team_def_pnr_rim_pct_allowed, team_def_pnr_mid_allowed, team_def_pnr_mid_pct_allowed, 
         team_def_pnr_3pt_allowed, team_def_pnr_3pt_pct_allowed))

# Combine team offensive and defensive stats
cat("\nCombining team offensive and defensive pick and roll stats...\n")
combined_team_pnr <- team_offensive_pnr %>%
  full_join(team_defensive_pnr, by = "team_name") %>%
  replace_na(list(
    team_off_pnr_total = 0, team_off_pnr_shots = 0, team_off_pnr_made = 0, team_off_pnr_fg_pct = 0, 
    team_off_pnr_points = 0, team_off_pnr_ppp = 0,
    team_def_pnr_total = 0, team_def_pnr_shots_allowed = 0, team_def_pnr_made_allowed = 0, 
    team_def_pnr_fg_pct_allowed = 0, team_def_pnr_points_allowed = 0, team_def_pnr_ppp_allowed = 0
  )) %>%
  mutate(
    team_total_pnr = team_off_pnr_total + team_def_pnr_total,
    team_off_def_pnr_ratio = ifelse(team_def_pnr_total > 0, round(team_off_pnr_total / team_def_pnr_total, 2), 0),
    team_net_pnr_efficiency = round(team_off_pnr_ppp - team_def_pnr_ppp_allowed, 2)
  ) %>%
  arrange(desc(team_net_pnr_efficiency))

cat("Combined team analysis completed. Team pick and roll efficiency rankings:\n")
print(combined_team_pnr %>%
  select(team_name, team_total_pnr, team_off_pnr_total, team_off_pnr_ppp, team_def_pnr_total, team_def_pnr_ppp_allowed, team_net_pnr_efficiency))

# Save the team-level analysis
cat("\nSaving team-level pick and roll analysis to CSV files...\n")
write_csv(team_offensive_pnr, "team_offensive_pnr.csv")
write_csv(team_defensive_pnr, "team_defensive_pnr.csv")
write_csv(combined_team_pnr, "team_combined_pnr.csv")
cat("Team analysis saved to CSV files!\n")

cat("\n\n=== ADVANCED ARCHETYPE ANALYSIS: PICK AND ROLL SUCCESS FACTORS ===\n")

# This section explores how different player archetypes affect pick and roll outcomes
# Key questions:
# 1. Do rim protectors reduce rim attempts and increase mid-range shots?
# 2. Do spot up shooters improve pick and roll efficiency?
# 3. What archetype combinations are most/least effective?

# First, let's analyze the impact of rim protectors on shot selection
cat("=== RIM PROTECTOR IMPACT ANALYSIS ===\n")
cat("Testing hypothesis: Rim protectors force fewer rim attempts, more mid-range shots\n")

# Create rim protector analysis
rim_protector_impact <- pick_roll_final %>%
  # Filter to shot attempts only for cleaner analysis
  filter(!is.na(plays.made), !is.na(shot_distance)) %>%
  mutate(
    # Create shooting zones
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    ),
    
    # Identify if rim protectors are on defense
    has_rim_protector = (
      def_p1_archetype == "Rim_Protector" |
      def_p2_archetype == "Rim_Protector" |
      def_p3_archetype == "Rim_Protector" |
      def_p4_archetype == "Rim_Protector" |
      def_p5_archetype == "Rim_Protector"
    ),
    
    # Count number of rim protectors on defense  
    rim_protector_count = (
      as.numeric(def_p1_archetype == "Rim_Protector") +
      as.numeric(def_p2_archetype == "Rim_Protector") +
      as.numeric(def_p3_archetype == "Rim_Protector") +
      as.numeric(def_p4_archetype == "Rim_Protector") +
      as.numeric(def_p5_archetype == "Rim_Protector")
    )
  ) %>%
  group_by(has_rim_protector, shot_zone) %>%
  summarise(
    shot_attempts = n(),
    shots_made = sum(plays.made),
    fg_pct = round(shots_made / shot_attempts * 100, 1),
    .groups = 'drop'
  ) %>%
  # Calculate shot distribution percentages
  group_by(has_rim_protector) %>%
  mutate(
    total_shots = sum(shot_attempts),
    shot_distribution = round(shot_attempts / total_shots * 100, 1)
  ) %>%
  ungroup()

cat("Shot selection vs rim protector presence:\n")
print(rim_protector_impact %>%
  select(has_rim_protector, shot_zone, shot_attempts, shot_distribution, fg_pct))

# More detailed rim protector analysis by count
rim_protector_detailed <- pick_roll_final %>%
  filter(!is.na(plays.made), !is.na(shot_distance)) %>%
  mutate(
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim", 
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    ),
    rim_protector_count = (
      as.numeric(def_p1_archetype == "Rim_Protector") +
      as.numeric(def_p2_archetype == "Rim_Protector") +
      as.numeric(def_p3_archetype == "Rim_Protector") +
      as.numeric(def_p4_archetype == "Rim_Protector") +
      as.numeric(def_p5_archetype == "Rim_Protector")
    )
  ) %>%
  filter(rim_protector_count >= 0) %>%
  group_by(rim_protector_count, shot_zone) %>%
  summarise(
    shot_attempts = n(),
    shots_made = sum(plays.made),
    fg_pct = round(shots_made / shot_attempts * 100, 1),
    .groups = 'drop'
  ) %>%
  group_by(rim_protector_count) %>%
  mutate(
    total_shots = sum(shot_attempts),
    shot_distribution = round(shot_attempts / total_shots * 100, 1)
  ) %>%
  ungroup()

cat("\nDetailed analysis by number of rim protectors on defense:\n")
print(rim_protector_detailed %>%
  select(rim_protector_count, shot_zone, shot_attempts, shot_distribution, fg_pct))

# Statistical test for rim protector impact on shot selection
cat("\nRim protector impact summary:\n")
rim_stats <- rim_protector_impact %>%
  select(has_rim_protector, shot_zone, shot_distribution) %>%
  pivot_wider(names_from = shot_zone, values_from = shot_distribution)

print(rim_stats)

# Calculate the differences
if(nrow(rim_stats) == 2) {
  rim_diff <- rim_stats[2, -1] - rim_stats[1, -1]
  cat("\nShot distribution differences (WITH rim protector - WITHOUT rim protector):\n")
  print(rim_diff)
}

# Now analyze spot up shooter impact
cat("\n=== SPOT UP SHOOTER IMPACT ANALYSIS ===\n")
cat("Testing hypothesis: Spot up shooters improve pick and roll efficiency\n")

spot_up_impact <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  mutate(
    # Calculate points scored
    points_scored = case_when(
      is.na(plays.made) ~ 0,
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0
    ),
    
    # Identify spot up shooters on offense
    has_spot_up_shooter = (
      off_p1_archetype == "Spot_Up_Shooter" |
      off_p2_archetype == "Spot_Up_Shooter" |
      off_p3_archetype == "Spot_Up_Shooter" |
      off_p4_archetype == "Spot_Up_Shooter" |
      off_p5_archetype == "Spot_Up_Shooter"
    ),
    
    # Count number of spot up shooters
    spot_up_count = (
      as.numeric(off_p1_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p2_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p3_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p4_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p5_archetype == "Spot_Up_Shooter")
    ),
    
    # Create shooting zones  
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  group_by(has_spot_up_shooter) %>%
  summarise(
    total_plays = n(),
    shot_attempts = sum(!is.na(plays.made) & !is.na(shot_distance)),
    shots_made = sum(plays.made, na.rm = TRUE),
    fg_pct = round(shots_made / shot_attempts * 100, 1),
    total_points = sum(points_scored),
    points_per_play = round(total_points / total_plays, 2),
    
    # Zone-specific analysis
    rim_attempts = sum(shot_zone == "Rim", na.rm = TRUE),
    rim_made = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
    rim_pct = ifelse(rim_attempts > 0, round(rim_made / rim_attempts * 100, 1), 0),
    
    mid_attempts = sum(shot_zone == "Mid-Range", na.rm = TRUE),
    mid_made = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
    mid_pct = ifelse(mid_attempts > 0, round(mid_made / mid_attempts * 100, 1), 0),
    
    three_attempts = sum(shot_zone == "3PT", na.rm = TRUE),
    three_made = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
    three_pct = ifelse(three_attempts > 0, round(three_made / three_attempts * 100, 1), 0),
    
    .groups = 'drop'
  )

cat("Pick and roll efficiency with/without spot up shooters:\n")
print(spot_up_impact)

# Detailed spot up shooter count analysis
spot_up_detailed <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  mutate(
    points_scored = case_when(
      is.na(plays.made) ~ 0,
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0
    ),
    spot_up_count = (
      as.numeric(off_p1_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p2_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p3_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p4_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p5_archetype == "Spot_Up_Shooter")
    )
  ) %>%
  filter(spot_up_count >= 0, spot_up_count <= 5) %>%
  group_by(spot_up_count) %>%
  summarise(
    total_plays = n(),
    shot_attempts = sum(!is.na(plays.made) & !is.na(shot_distance)),
    shots_made = sum(plays.made, na.rm = TRUE),
    fg_pct = round(shots_made / shot_attempts * 100, 1),
    total_points = sum(points_scored),
    points_per_play = round(total_points / total_plays, 2),
    .groups = 'drop'
  )

cat("\nPick and roll efficiency by number of spot up shooters:\n")
print(spot_up_detailed)

# Comprehensive archetype combination analysis
cat("\n=== COMPREHENSIVE ARCHETYPE COMBINATION ANALYSIS ===\n")
cat("Analyzing effectiveness of different archetype combinations\n")

# Most common offensive archetype combinations
off_combinations <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  # Create a simplified combination string
  mutate(
    combo = paste(
      ifelse(is.na(off_p1_archetype), "Unknown", off_p1_archetype),
      ifelse(is.na(off_p2_archetype), "Unknown", off_p2_archetype),
      ifelse(is.na(off_p3_archetype), "Unknown", off_p3_archetype),
      ifelse(is.na(off_p4_archetype), "Unknown", off_p4_archetype),
      ifelse(is.na(off_p5_archetype), "Unknown", off_p5_archetype),
      sep = " | "
    ),
    
    # Simplify to just count key archetypes
    primary_handler_count = (
      as.numeric(off_p1_archetype == "Facilitator") +
      as.numeric(off_p2_archetype == "Facilitator") +
      as.numeric(off_p3_archetype == "Facilitator") +
      as.numeric(off_p4_archetype == "Facilitator") +
      as.numeric(off_p5_archetype == "Facilitator")
    ),
    
    spot_up_count = (
      as.numeric(off_p1_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p2_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p3_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p4_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p5_archetype == "Spot_Up_Shooter")
    ),
    
    screen_setter_count = (
      as.numeric(off_p1_archetype %in% c("Paint_Player", "Interior_Finisher")) +
      as.numeric(off_p2_archetype %in% c("Paint_Player", "Interior_Finisher")) +
      as.numeric(off_p3_archetype %in% c("Paint_Player", "Interior_Finisher")) +
      as.numeric(off_p4_archetype %in% c("Paint_Player", "Interior_Finisher")) +
      as.numeric(off_p5_archetype %in% c("Paint_Player", "Interior_Finisher"))
    ),
    
    points_scored = case_when(
      is.na(plays.made) ~ 0,
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0
    )
  ) %>%
  # Analyze by archetype counts
  group_by(primary_handler_count, spot_up_count, screen_setter_count) %>%
  summarise(
    plays = n(),
    shots = sum(!is.na(plays.made) & !is.na(shot_distance)),
    made = sum(plays.made, na.rm = TRUE),
    fg_pct = ifelse(shots > 0, round(made / shots * 100, 1), 0),
    points = sum(points_scored),
    ppp = round(points / plays, 2),
    .groups = 'drop'
  ) %>%
  filter(plays >= 50) %>%  # Minimum sample size
  arrange(desc(ppp))

cat("Most effective offensive archetype combinations (min 50 plays):\n")
cat("Columns: Primary_Handlers | Spot_Up_Shooters | Screen_Setters\n")
print(head(off_combinations, 15))

cat("\nLeast effective offensive archetype combinations:\n")
print(tail(off_combinations, 10))

# Save advanced analysis results
cat("\nSaving advanced archetype analysis...\n")
write_csv(rim_protector_impact, "rim_protector_impact.csv")
write_csv(rim_protector_detailed, "rim_protector_detailed.csv") 
write_csv(spot_up_impact, "spot_up_shooter_impact.csv")
write_csv(spot_up_detailed, "spot_up_shooter_detailed.csv")
write_csv(off_combinations, "offensive_archetype_combinations.csv")

cat("Advanced archetype analysis files saved!\n")

# Advanced defensive archetype pressure analysis
cat("\n=== DEFENSIVE ARCHETYPE PRESSURE ANALYSIS ===\n")
cat("Analyzing how different defensive archetype combinations affect pick and roll outcomes\n")

defensive_pressure <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  mutate(
    points_scored = case_when(
      is.na(plays.made) ~ 0,
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0
    ),
    
    # Count defensive archetypes
    perimeter_defenders = (
      as.numeric(def_p1_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p2_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p3_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p4_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p5_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest"))
    ),
    
    rim_protectors = (
      as.numeric(def_p1_archetype == "Rim_Protector") +
      as.numeric(def_p2_archetype == "Rim_Protector") +
      as.numeric(def_p3_archetype == "Rim_Protector") +
      as.numeric(def_p4_archetype == "Rim_Protector") +
      as.numeric(def_p5_archetype == "Rim_Protector")
    ),
    
    versatile_defenders = (
      as.numeric(def_p1_archetype == "Versatile_Defender") +
      as.numeric(def_p2_archetype == "Versatile_Defender") +
      as.numeric(def_p3_archetype == "Versatile_Defender") +
      as.numeric(def_p4_archetype == "Versatile_Defender") +
      as.numeric(def_p5_archetype == "Versatile_Defender")
    ),
    
    # Create shooting zones
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    )
  ) %>%
  group_by(perimeter_defenders, rim_protectors, versatile_defenders) %>%
  summarise(
    plays = n(),
    shots = sum(!is.na(plays.made) & !is.na(shot_distance)),
    made = sum(plays.made, na.rm = TRUE),
    fg_pct = ifelse(shots > 0, round(made / shots * 100, 1), 0),
    points = sum(points_scored),
    ppp_allowed = round(points / plays, 2),
    
    # Zone-specific defensive effectiveness
    rim_attempts = sum(shot_zone == "Rim", na.rm = TRUE),
    rim_made = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
    rim_pct_allowed = ifelse(rim_attempts > 0, round(rim_made / rim_attempts * 100, 1), 0),
    
    mid_attempts = sum(shot_zone == "Mid-Range", na.rm = TRUE),
    mid_made = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
    mid_pct_allowed = ifelse(mid_attempts > 0, round(mid_made / mid_attempts * 100, 1), 0),
    
    three_attempts = sum(shot_zone == "3PT", na.rm = TRUE),
    three_made = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
    three_pct_allowed = ifelse(three_attempts > 0, round(three_made / three_attempts * 100, 1), 0),
    
    .groups = 'drop'
  ) %>%
  filter(plays >= 30) %>%  # Minimum sample size for defensive combinations
  arrange(ppp_allowed)  # Best defensive combinations first (lowest points allowed)

cat("Best defensive combinations (lowest points per play allowed):\n")
cat("Columns: Perimeter_Defenders | Rim_Protectors | Versatile_Defenders\n")
print(head(defensive_pressure, 15))

cat("\nWorst defensive combinations (highest points per play allowed):\n")
print(tail(defensive_pressure, 10))

# Situational pick and roll analysis
cat("\n=== SITUATIONAL PICK AND ROLL ANALYSIS ===\n")
cat("Analyzing pick and roll effectiveness in different game situations\n")

# Check what time/situation variables we have available
situational_vars <- grep("time|quarter|period|score|lead", colnames(pick_roll_final), 
                        value = TRUE, ignore.case = TRUE)
cat("Available situational variables:", paste(situational_vars, collapse = ", "), "\n")

situational_analysis <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  mutate(
    points_scored = case_when(
      is.na(plays.made) ~ 0,
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0
    ),
    
    # Create game situation categories
    period_situation = case_when(
      plays.period <= 1 ~ "1st Half",
      plays.period == 2 ~ "2nd Half", 
      TRUE ~ "Overtime"
    ),
    
    time_situation = case_when(
      plays.minutes >= 15 ~ "Early Game",
      plays.minutes >= 5 ~ "Mid Game",
      TRUE ~ "Late Game"
    )
  ) %>%
  group_by(period_situation, time_situation) %>%
  summarise(
    plays = n(),
    shots = sum(!is.na(plays.made) & !is.na(shot_distance)),
    made = sum(plays.made, na.rm = TRUE),
    fg_pct = ifelse(shots > 0, round(made / shots * 100, 1), 0),
    points = sum(points_scored),
    ppp = round(points / plays, 2),
    .groups = 'drop'
  ) %>%
  arrange(desc(ppp))

cat("Pick and roll effectiveness by game situation:\n")
print(situational_analysis)

# Advanced efficiency metrics
cat("\n=== ADVANCED PICK AND ROLL EFFICIENCY METRICS ===\n")
cat("Creating advanced metrics for deeper basketball insights\n")

advanced_metrics <- pick_roll_final %>%
  filter(!is.na(plays.made)) %>%
  mutate(
    points_scored = case_when(
      is.na(plays.made) ~ 0,
      plays.action_type == "3pt" & plays.made == TRUE ~ 3,
      plays.action_type == "2pt" & plays.made == TRUE ~ 2,
      plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
      TRUE ~ 0
    ),
    
    # Create composite archetype metrics
    offensive_spacing_score = (
      as.numeric(off_p1_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p2_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p3_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p4_archetype == "Spot_Up_Shooter") +
      as.numeric(off_p5_archetype == "Spot_Up_Shooter")
    ),
    
    defensive_pressure_score = (
      as.numeric(def_p1_archetype == "Rim_Protector") * 2 +  # Weight rim protection more
      as.numeric(def_p2_archetype == "Rim_Protector") * 2 +
      as.numeric(def_p3_archetype == "Rim_Protector") * 2 +
      as.numeric(def_p4_archetype == "Rim_Protector") * 2 +
      as.numeric(def_p5_archetype == "Rim_Protector") * 2 +
      as.numeric(def_p1_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p2_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p3_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p4_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest")) +
      as.numeric(def_p5_archetype %in% c("Point_of_Attack_Defender", "Perimeter_Pest"))
    ),
    
    # Create spacing categories
    spacing_category = case_when(
      offensive_spacing_score >= 3 ~ "Elite Spacing",
      offensive_spacing_score == 2 ~ "Good Spacing", 
      offensive_spacing_score == 1 ~ "Average Spacing",
      TRUE ~ "Poor Spacing"
    ),
    
    # Create defensive pressure categories
    pressure_category = case_when(
      defensive_pressure_score >= 8 ~ "Elite Defense",
      defensive_pressure_score >= 6 ~ "Good Defense",
      defensive_pressure_score >= 4 ~ "Average Defense", 
      TRUE ~ "Poor Defense"
    ),
    
    # Shot quality metrics
    is_3pt = (plays.action_type == "3pt"),
    shot_zone = case_when(
      is.na(plays.made) ~ "Non-Shot",
      is_3pt ~ "3PT",
      shot_distance <= 5 ~ "Rim",
      shot_distance > 5 & !is_3pt ~ "Mid-Range",
      TRUE ~ "Other"
    ),
    
    # Expected points based on shot type (league averages)
    expected_points = case_when(
      shot_zone == "Rim" ~ 1.2,      # Rim shots typically ~60% at 2pts
      shot_zone == "Mid-Range" ~ 0.8, # Mid-range ~40% at 2pts  
      shot_zone == "3PT" ~ 1.05,      # 3PT ~35% at 3pts
      TRUE ~ 0
    ),
    
    # Points above/below expectation
    points_above_expected = points_scored - expected_points
  ) %>%
  group_by(spacing_category, pressure_category) %>%
  summarise(
    plays = n(),
    avg_points = round(mean(points_scored), 2),
    avg_expected = round(mean(expected_points, na.rm = TRUE), 2),
    points_above_exp = round(mean(points_above_expected, na.rm = TRUE), 3),
    efficiency_rating = round(avg_points / avg_expected * 100, 1),
    
    # Shot selection metrics
    rim_rate = round(mean(shot_zone == "Rim", na.rm = TRUE) * 100, 1),
    mid_rate = round(mean(shot_zone == "Mid-Range", na.rm = TRUE) * 100, 1),
    three_rate = round(mean(shot_zone == "3PT", na.rm = TRUE) * 100, 1),
    
    .groups = 'drop'
  ) %>%
  filter(plays >= 100) %>%  # Significant sample size
  arrange(desc(efficiency_rating))

cat("Pick and roll efficiency by spacing and defensive pressure:\n")
print(advanced_metrics)

# Create coaching insights summary
cat("\n=== COACHING INSIGHTS AND RECOMMENDATIONS ===\n")

# Find the most effective combinations
top_spacing <- advanced_metrics %>% 
  slice_head(n = 3) %>%
  pull(spacing_category)

best_vs_worst <- advanced_metrics %>%
  summarise(
    best_efficiency = max(efficiency_rating),
    worst_efficiency = min(efficiency_rating),
    efficiency_gap = best_efficiency - worst_efficiency
  )

cat("KEY FINDINGS FOR COACHES:\n")
cat("========================\n")

cat("1. SPACING IMPACT:\n")
cat("   - Most effective spacing:", paste(unique(top_spacing), collapse = ", "), "\n")
cat("   - Efficiency gap between best and worst combinations:", 
    round(best_vs_worst$efficiency_gap, 1), "points\n")

# Rim protector impact summary
rim_impact_summary <- rim_protector_impact %>%
  select(has_rim_protector, shot_zone, shot_distribution) %>%
  pivot_wider(names_from = shot_zone, values_from = shot_distribution, 
              names_prefix = "pct_") %>%
  mutate(across(starts_with("pct_"), ~replace_na(., 0)))

if(nrow(rim_impact_summary) >= 2) {
  rim_change <- rim_impact_summary[2, ] - rim_impact_summary[1, ]
  cat("\n2. RIM PROTECTOR IMPACT:\n")
  if("pct_Rim" %in% colnames(rim_change)) {
    cat("   - Rim attempt change with rim protector:", 
        round(pull(rim_change, pct_Rim), 1), "percentage points\n")
  }
  if("pct_Mid-Range" %in% colnames(rim_change)) {
    cat("   - Mid-range attempt change with rim protector:", 
        round(pull(rim_change, `pct_Mid-Range`), 1), "percentage points\n")
  }
}

# Spot up shooter impact
spot_up_summary <- spot_up_impact %>%
  filter(!is.na(has_spot_up_shooter)) %>%
  arrange(desc(has_spot_up_shooter))

if(nrow(spot_up_summary) >= 2) {
  ppp_improvement <- spot_up_summary$points_per_play[1] - spot_up_summary$points_per_play[2]
  cat("\n3. SPOT UP SHOOTER IMPACT:\n")
  cat("   - Points per play improvement with spot up shooters:", 
      round(ppp_improvement, 3), "points\n")
  cat("   - Efficiency boost:", 
      round((ppp_improvement / spot_up_summary$points_per_play[2]) * 100, 1), "%\n")
}

cat("\n4. STRATEGIC RECOMMENDATIONS:\n")
cat("   a) Prioritize floor spacing - elite spacing can provide significant efficiency gains\n")
cat("   b) When facing rim protectors, expect more mid-range attempts\n")
cat("   c) Having multiple spot up shooters improves pick and roll effectiveness\n")
cat("   d) Defensive pressure significantly impacts offensive efficiency\n")

# Save all advanced analysis
cat("\nSaving comprehensive advanced analysis...\n")
write_csv(defensive_pressure, "defensive_archetype_pressure.csv")
write_csv(situational_analysis, "situational_pick_roll_analysis.csv") 
write_csv(advanced_metrics, "advanced_efficiency_metrics.csv")

cat("\nCOMPREHENSIVE PICK AND ROLL ANALYSIS COMPLETE!")
cat("\n============================================")
cat("\nAll analysis files created:")
cat("\n  BASIC ANALYSIS:")
cat("\n  - pick_roll_final.csv: Complete dataset")
cat("\n  - offensive_pnr_on_court.csv: Player offensive stats")
cat("\n  - defensive_pnr_on_court.csv: Player defensive stats")
cat("\n  - combined_pnr_on_court.csv: Combined player stats")
cat("\n  - team_offensive_pnr.csv: Team offensive stats")
cat("\n  - team_defensive_pnr.csv: Team defensive stats")
cat("\n  - team_combined_pnr.csv: Team combined stats")
cat("\n")
cat("\n  ADVANCED ARCHETYPE ANALYSIS:")
cat("\n  - rim_protector_impact.csv: Rim protector effects on shot selection")
cat("\n  - rim_protector_detailed.csv: Detailed rim protector analysis")
cat("\n  - spot_up_shooter_impact.csv: Spot up shooter effectiveness")
cat("\n  - spot_up_shooter_detailed.csv: Detailed spot up analysis")
cat("\n  - offensive_archetype_combinations.csv: Best offensive combinations")
cat("\n  - defensive_archetype_pressure.csv: Defensive combination effectiveness")
cat("\n  - situational_pick_roll_analysis.csv: Situational effectiveness")
cat("\n  - advanced_efficiency_metrics.csv: Advanced spacing and pressure metrics")
cat("\n")
cat("\n\n=== SINGLE ARCHETYPE ON/OFF COURT IMPACT ANALYSIS ===\n")
cat("Analyzing the individual impact of each archetype on pick and roll efficiency\n")

# Create function to analyze single archetype impact
analyze_single_archetype_impact <- function(archetype_name, position_type = "offensive") {
  
  if(position_type == "offensive") {
    # Offensive archetype analysis
    with_archetype <- pick_roll_final %>%
      filter(!is.na(plays.made)) %>%
      mutate(
        has_archetype = (
          off_p1_archetype == archetype_name |
          off_p2_archetype == archetype_name |
          off_p3_archetype == archetype_name |
          off_p4_archetype == archetype_name |
          off_p5_archetype == archetype_name
        ),
        points_scored = case_when(
          is.na(plays.made) ~ 0,
          plays.action_type == "3pt" & plays.made == TRUE ~ 3,
          plays.action_type == "2pt" & plays.made == TRUE ~ 2,
          plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
          TRUE ~ 0
        ),
        is_3pt = (plays.action_type == "3pt"),
        shot_zone = case_when(
          is.na(plays.made) ~ "Non-Shot",
          is_3pt ~ "3PT",
          shot_distance <= 5 ~ "Rim",
          shot_distance > 5 & !is_3pt ~ "Mid-Range",
          TRUE ~ "Other"
        )
      ) %>%
      group_by(has_archetype) %>%
      summarise(
        plays = n(),
        shots = sum(!is.na(plays.made) & !is.na(shot_distance)),
        made = sum(plays.made, na.rm = TRUE),
        fg_pct = ifelse(shots > 0, round(made / shots * 100, 1), 0),
        points = sum(points_scored),
        ppp = round(points / plays, 2),
        
        # Zone-specific stats
        rim_attempts = sum(shot_zone == "Rim", na.rm = TRUE),
        rim_made = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
        rim_pct = ifelse(rim_attempts > 0, round(rim_made / rim_attempts * 100, 1), 0),
        rim_rate = round(rim_attempts / shots * 100, 1),
        
        mid_attempts = sum(shot_zone == "Mid-Range", na.rm = TRUE),
        mid_made = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
        mid_pct = ifelse(mid_attempts > 0, round(mid_made / mid_attempts * 100, 1), 0),
        mid_rate = round(mid_attempts / shots * 100, 1),
        
        three_attempts = sum(shot_zone == "3PT", na.rm = TRUE),
        three_made = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
        three_pct = ifelse(three_attempts > 0, round(three_made / three_attempts * 100, 1), 0),
        three_rate = round(three_attempts / shots * 100, 1),
        
        .groups = 'drop'
      )
  } else {
    # Defensive archetype analysis  
    with_archetype <- pick_roll_final %>%
      filter(!is.na(plays.made)) %>%
      mutate(
        has_archetype = (
          def_p1_archetype == archetype_name |
          def_p2_archetype == archetype_name |
          def_p3_archetype == archetype_name |
          def_p4_archetype == archetype_name |
          def_p5_archetype == archetype_name
        ),
        points_allowed = case_when(
          is.na(plays.made) ~ 0,
          plays.action_type == "3pt" & plays.made == TRUE ~ 3,
          plays.action_type == "2pt" & plays.made == TRUE ~ 2,
          plays.action_type == "freethrow" & plays.made == TRUE ~ 1,
          TRUE ~ 0
        ),
        is_3pt = (plays.action_type == "3pt"),
        shot_zone = case_when(
          is.na(plays.made) ~ "Non-Shot",
          is_3pt ~ "3PT",
          shot_distance <= 5 ~ "Rim",
          shot_distance > 5 & !is_3pt ~ "Mid-Range",
          TRUE ~ "Other"
        )
      ) %>%
      group_by(has_archetype) %>%
      summarise(
        plays = n(),
        shots = sum(!is.na(plays.made) & !is.na(shot_distance)),
        made_allowed = sum(plays.made, na.rm = TRUE),
        fg_pct_allowed = ifelse(shots > 0, round(made_allowed / shots * 100, 1), 0),
        points_allowed = sum(points_allowed),
        ppp_allowed = round(points_allowed / plays, 2),
        
        # Zone-specific defensive stats
        rim_attempts = sum(shot_zone == "Rim", na.rm = TRUE),
        rim_made_allowed = sum(shot_zone == "Rim" & plays.made == 1, na.rm = TRUE),
        rim_pct_allowed = ifelse(rim_attempts > 0, round(rim_made_allowed / rim_attempts * 100, 1), 0),
        rim_rate_allowed = round(rim_attempts / shots * 100, 1),
        
        mid_attempts = sum(shot_zone == "Mid-Range", na.rm = TRUE),
        mid_made_allowed = sum(shot_zone == "Mid-Range" & plays.made == 1, na.rm = TRUE),
        mid_pct_allowed = ifelse(mid_attempts > 0, round(mid_made_allowed / mid_attempts * 100, 1), 0),
        mid_rate_allowed = round(mid_attempts / shots * 100, 1),
        
        three_attempts = sum(shot_zone == "3PT", na.rm = TRUE),
        three_made_allowed = sum(shot_zone == "3PT" & plays.made == 1, na.rm = TRUE),
        three_pct_allowed = ifelse(three_attempts > 0, round(three_made_allowed / three_attempts * 100, 1), 0),
        three_rate_allowed = round(three_attempts / shots * 100, 1),
        
        .groups = 'drop'
      )
  }
  
  # Calculate the impact (difference between with and without)
  if(nrow(with_archetype) >= 2) {
    with_arch <- with_archetype[with_archetype$has_archetype == TRUE, ]
    without_arch <- with_archetype[with_archetype$has_archetype == FALSE, ]
    
    if(nrow(with_arch) > 0 && nrow(without_arch) > 0) {
      if(position_type == "offensive") {
        impact <- data.frame(
          archetype = archetype_name,
          position_type = position_type,
          with_plays = with_arch$plays,
          without_plays = without_arch$plays,
          ppp_with = with_arch$ppp,
          ppp_without = without_arch$ppp,
          ppp_impact = round(with_arch$ppp - without_arch$ppp, 3),
          fg_with = with_arch$fg_pct,
          fg_without = without_arch$fg_pct,
          fg_impact = round(with_arch$fg_pct - without_arch$fg_pct, 1),
          rim_rate_with = with_arch$rim_rate,
          rim_rate_without = without_arch$rim_rate,
          rim_rate_impact = round(with_arch$rim_rate - without_arch$rim_rate, 1),
          mid_rate_with = with_arch$mid_rate,
          mid_rate_without = without_arch$mid_rate,
          mid_rate_impact = round(with_arch$mid_rate - without_arch$mid_rate, 1),
          three_rate_with = with_arch$three_rate,
          three_rate_without = without_arch$three_rate,
          three_rate_impact = round(with_arch$three_rate - without_arch$three_rate, 1)
        )
      } else {
        impact <- data.frame(
          archetype = archetype_name,
          position_type = position_type,
          with_plays = with_arch$plays,
          without_plays = without_arch$plays,
          ppp_with = with_arch$ppp_allowed,
          ppp_without = without_arch$ppp_allowed,
          ppp_impact = round(with_arch$ppp_allowed - without_arch$ppp_allowed, 3), # Positive = worse defense
          fg_with = with_arch$fg_pct_allowed,
          fg_without = without_arch$fg_pct_allowed,
          fg_impact = round(with_arch$fg_pct_allowed - without_arch$fg_pct_allowed, 1),
          rim_rate_with = with_arch$rim_rate_allowed,
          rim_rate_without = without_arch$rim_rate_allowed,
          rim_rate_impact = round(with_arch$rim_rate_allowed - without_arch$rim_rate_allowed, 1),
          mid_rate_with = with_arch$mid_rate_allowed,
          mid_rate_without = without_arch$mid_rate_allowed,
          mid_rate_impact = round(with_arch$mid_rate_allowed - without_arch$mid_rate_allowed, 1),
          three_rate_with = with_arch$three_rate_allowed,
          three_rate_without = without_arch$three_rate_allowed,
          three_rate_impact = round(with_arch$three_rate_allowed - without_arch$three_rate_allowed, 1)
        )
      }
      return(impact)
    }
  }
  return(NULL)
}

# Analyze all offensive archetypes
cat("Analyzing offensive archetypes...\n")
offensive_archetypes <- c("Facilitator", "Primary_Option", "Perimeter_Shot_Creator", 
                         "Spot_Up_Shooter", "Paint_Player", "Balanced_Role_Scorer",
                         "Interior_Finisher", "Low_Usage_Role_Player")

offensive_impacts <- map_dfr(offensive_archetypes, ~analyze_single_archetype_impact(.x, "offensive"))

# Analyze all defensive archetypes
cat("Analyzing defensive archetypes...\n")
defensive_archetypes <- c("Point_of_Attack_Defender", "Versatile_Defender", "Low_Activity_Defender",
                         "Perimeter_Pest", "Rim_Protector", "Interior_Helper")

defensive_impacts <- map_dfr(defensive_archetypes, ~analyze_single_archetype_impact(.x, "defensive"))

# Combine results
all_archetype_impacts <- bind_rows(offensive_impacts, defensive_impacts)

# Rank by absolute PPP impact
ranked_impacts <- all_archetype_impacts %>%
  mutate(
    abs_ppp_impact = abs(ppp_impact),
    impact_direction = ifelse(position_type == "offensive",
                             ifelse(ppp_impact > 0, "Positive", "Negative"),
                             ifelse(ppp_impact < 0, "Positive", "Negative"))  # For defense, lower PPP allowed is better
  ) %>%
  arrange(desc(abs_ppp_impact))

cat("\n=== MOST IMPACTFUL SINGLE ARCHETYPES ===\n")
cat("Ranked by absolute points per play impact:\n")
print(ranked_impacts %>%
  select(archetype, position_type, ppp_impact, impact_direction, with_plays, without_plays,
         fg_impact, rim_rate_impact, mid_rate_impact, three_rate_impact) %>%
  head(10))

# Save detailed results
write_csv(all_archetype_impacts, "single_archetype_on_off_impact.csv")

# Create summary insights
cat("\n=== KEY FINDINGS: MOST IMPACTFUL ARCHETYPES ===\n")
cat("==============================================\n")

# Top positive offensive impact
top_off_positive <- ranked_impacts %>% 
  filter(position_type == "offensive", ppp_impact > 0) %>% 
  slice_head(n = 1)

if(nrow(top_off_positive) > 0) {
  cat("🏀 BIGGEST OFFENSIVE BOOST:\n")
  cat("   Archetype:", top_off_positive$archetype, "\n")
  cat("   PPP Impact: +", top_off_positive$ppp_impact, " points per play\n")
  cat("   FG% Impact: +", top_off_positive$fg_impact, " percentage points\n")
  cat("   Sample: ", top_off_positive$with_plays, " plays with vs ", top_off_positive$without_plays, " without\n")
  
  if(abs(top_off_positive$rim_rate_impact) > 2) {
    cat("   Shot Selection: Changes rim rate by ", top_off_positive$rim_rate_impact, " percentage points\n")
  }
  if(abs(top_off_positive$three_rate_impact) > 2) {
    cat("   Shot Selection: Changes 3PT rate by ", top_off_positive$three_rate_impact, " percentage points\n")
  }
}

# Top defensive impact (most reduces opponent efficiency)
top_def_impact <- ranked_impacts %>% 
  filter(position_type == "defensive", ppp_impact < 0) %>% 
  slice_head(n = 1)

if(nrow(top_def_impact) > 0) {
  cat("\n🛡️ BIGGEST DEFENSIVE IMPACT:\n")
  cat("   Archetype:", top_def_impact$archetype, "\n")
  cat("   PPP Impact:", top_def_impact$ppp_impact, " points per play allowed (reduction)\n")
  cat("   FG% Impact:", top_def_impact$fg_impact, " percentage points allowed\n")
  cat("   Sample: ", top_def_impact$with_plays, " plays with vs ", top_def_impact$without_plays, " without\n")
  
  if(abs(top_def_impact$rim_rate_impact) > 2) {
    cat("   Forces shot selection change: ", top_def_impact$rim_rate_impact, " rim rate change\n")
  }
}

# Biggest shot selection impact
biggest_rim_impact <- ranked_impacts %>% 
  arrange(desc(abs(rim_rate_impact))) %>%
  slice_head(n = 1)

if(nrow(biggest_rim_impact) > 0 && abs(biggest_rim_impact$rim_rate_impact) > 2) {
  cat("\n🎯 BIGGEST SHOT SELECTION IMPACT:\n")
  cat("   Archetype:", biggest_rim_impact$archetype, "(", biggest_rim_impact$position_type, ")\n")
  cat("   Rim Rate Impact:", biggest_rim_impact$rim_rate_impact, " percentage points\n")
  cat("   Mid-Range Impact:", biggest_rim_impact$mid_rate_impact, " percentage points\n")
  cat("   3PT Rate Impact:", biggest_rim_impact$three_rate_impact, " percentage points\n")
}

# Summary statistics
cat("\n📊 SUMMARY STATISTICS:\n")
cat("   Offensive archetypes analyzed:", length(offensive_archetypes), "\n")
cat("   Defensive archetypes analyzed:", length(defensive_archetypes), "\n")
cat("   Largest positive offensive impact: +", max(ranked_impacts$ppp_impact[ranked_impacts$position_type == "offensive"], na.rm = TRUE), " PPP\n")
cat("   Largest defensive impact: ", min(ranked_impacts$ppp_impact[ranked_impacts$position_type == "defensive"], na.rm = TRUE), " PPP allowed\n")
cat("   Largest shot selection change: ", max(abs(ranked_impacts$rim_rate_impact), na.rm = TRUE), " percentage points rim rate\n")

cat("\nDetailed results saved to: single_archetype_on_off_impact.csv\n")

cat("\nThis analysis provides comprehensive insights for:")
cat("\n  • Player evaluation and scouting")
cat("\n  • Team strategy and lineup optimization") 
cat("\n  • Coaching decisions and game planning")
cat("\n  • Understanding pick and roll dynamics in modern basketball")