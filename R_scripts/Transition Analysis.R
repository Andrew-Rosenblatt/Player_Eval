library(tidyverse)

cat("Loading data files...\n")
load("../pbp24_processed.RData")
player_info <- read_csv("../data/player_info_table.csv", show_col_types = FALSE)

cat("Processing transition shots...\n")
# Filter to just shots (2pt and 3pt)
all_shots <- pbp24 %>%
  filter(plays.action_type %in% c("2pt", "3pt"))

transition_shots <- all_shots %>%
  filter(transition == TRUE)

cat("Creating shot zone classifications...\n")
# Add shot zones using same logic as pick and roll analysis
add_shot_zones <- function(data) {
  data %>%
    mutate(
      is_3pt = (plays.action_type == "3pt"),
      shot_zone = case_when(
        is_3pt ~ "3PT",
        shot_distance <= 5 ~ "Rim",
        shot_distance > 5 & !is_3pt ~ "Mid",
        TRUE ~ "Other"
      )
    )
}

all_shots <- add_shot_zones(all_shots)
transition_shots <- add_shot_zones(transition_shots)

cat("Team-level transition analysis...\n")

# Get team info for joining
get_team_name <- function(data) {
  # Create team lookup from player data
  team_lookup <- data %>%
    select(plays.team_id, plays.player_id) %>%
    distinct() %>%
    left_join(player_info %>% select(sq_player_id, team_name), 
              by = c("plays.player_id" = "sq_player_id")) %>%
    filter(!is.na(team_name)) %>%
    group_by(plays.team_id) %>%
    slice(1) %>%
    ungroup() %>%
    select(team_id = plays.team_id, team_name)
  
  data %>%
    left_join(team_lookup, by = c("plays.team_id" = "team_id"))
}

# Team transition shot overview
team_transition_overview <- transition_shots %>%
  get_team_name() %>%
  group_by(Team = team_name, team_id = plays.team_id) %>%
  summarise(
    transition_shots = n(),
    transition_makes = sum(plays.made == TRUE, na.rm = TRUE),
    transition_fg_pct = round(transition_makes / transition_shots * 100, 1),
    rim_shots = sum(shot_zone == "Rim", na.rm = TRUE),
    mid_shots = sum(shot_zone == "Mid", na.rm = TRUE), 
    three_shots = sum(shot_zone == "3PT", na.rm = TRUE),
    rim_pct = round(rim_shots / transition_shots * 100, 1),
    mid_pct = round(mid_shots / transition_shots * 100, 1),
    three_pct = round(three_shots / transition_shots * 100, 1),
    .groups = "drop"
  ) %>%
  filter(!is.na(Team)) %>%
  arrange(desc(transition_shots))

# Team overall shot overview for comparison
team_all_shots_overview <- all_shots %>%
  get_team_name() %>%
  group_by(Team = team_name, team_id = plays.team_id) %>%
  summarise(
    total_shots = n(),
    total_makes = sum(plays.made == TRUE, na.rm = TRUE),
    overall_fg_pct = round(total_makes / total_shots * 100, 1),
    rim_shots_all = sum(shot_zone == "Rim", na.rm = TRUE),
    mid_shots_all = sum(shot_zone == "Mid", na.rm = TRUE),
    three_shots_all = sum(shot_zone == "3PT", na.rm = TRUE),
    rim_pct_all = round(rim_shots_all / total_shots * 100, 1),
    mid_pct_all = round(mid_shots_all / total_shots * 100, 1),
    three_pct_all = round(three_shots_all / total_shots * 100, 1),
    .groups = "drop"
  ) %>%
  filter(!is.na(Team))

# Combine transition and overall data
team_combined_analysis <- team_transition_overview %>%
  left_join(team_all_shots_overview, by = c("Team", "team_id")) %>%
  mutate(
    transition_rate = round(transition_shots / total_shots * 100, 1),
    fg_pct_diff = round(transition_fg_pct - overall_fg_pct, 1),
    rim_rate_diff = round(rim_pct - rim_pct_all, 1),
    mid_rate_diff = round(mid_pct - mid_pct_all, 1),
    three_rate_diff = round(three_pct - three_pct_all, 1)
  ) %>%
  arrange(desc(transition_rate))

cat("\n=== TEAM TRANSITION SHOT OVERVIEW ===\n")
cat("Top 15 teams by transition shot volume:\n")
print(team_transition_overview %>% 
  head(15) %>%
  select(Team, transition_shots, transition_fg_pct, rim_pct, mid_pct, three_pct))

cat("\n=== TRANSITION vs ALL SHOTS COMPARISON ===\n")
cat("Top 15 teams by transition rate:\n")
print(team_combined_analysis %>%
  head(15) %>%
  select(Team, transition_rate, fg_pct_diff, rim_rate_diff, mid_rate_diff, three_rate_diff))

cat("\n=== KEY INSIGHTS ===\n")
# Teams with highest transition rates
top_transition_teams <- team_combined_analysis %>% head(5)
cat("Highest transition rate teams:\n")
for(i in 1:nrow(top_transition_teams)) {
  team <- top_transition_teams[i,]
  cat(sprintf("  %s: %.1f%% of shots in transition\n", team$Team, team$transition_rate))
}

# Teams with biggest shooting differences in transition
biggest_fg_diff <- team_combined_analysis %>% 
  arrange(desc(abs(fg_pct_diff))) %>% 
  head(3)
cat("\nBiggest FG% differences (transition vs overall):\n")
for(i in 1:nrow(biggest_fg_diff)) {
  team <- biggest_fg_diff[i,]
  direction <- ifelse(team$fg_pct_diff > 0, "better", "worse")
  cat(sprintf("  %s: %.1f pp %s in transition\n", team$Team, abs(team$fg_pct_diff), direction))
}

# Overall league averages
league_transition_rate <- sum(team_combined_analysis$transition_shots, na.rm = TRUE) / 
                         sum(team_combined_analysis$total_shots, na.rm = TRUE) * 100

league_transition_fg <- sum(team_transition_overview$transition_makes, na.rm = TRUE) /
                       sum(team_transition_overview$transition_shots, na.rm = TRUE) * 100

league_overall_fg <- sum(team_all_shots_overview$total_makes, na.rm = TRUE) /
                    sum(team_all_shots_overview$total_shots, na.rm = TRUE) * 100

cat(sprintf("\nLeague averages:\n"))
cat(sprintf("  Transition rate: %.1f%%\n", league_transition_rate))
cat(sprintf("  Transition FG%%: %.1f%%\n", league_transition_fg))
cat(sprintf("  Overall FG%%: %.1f%%\n", league_overall_fg))
cat(sprintf("  Transition advantage: +%.1f pp\n", league_transition_fg - league_overall_fg))

cat("\n=== DEFENSIVE TRANSITION ANALYSIS ===\n")

# Defensive transition analysis - what teams allow in transition
# Simple approach: for each transition shot, find the other team in that game
team_defensive_transition <- transition_shots %>%
  # Get both teams in each game
  left_join(
    all_shots %>%
      select(plays.game_id, plays.team_id) %>%
      filter(!is.na(plays.team_id)) %>%
      distinct() %>%
      group_by(plays.game_id) %>%
      summarise(all_teams = list(plays.team_id), .groups = "drop") %>%
      filter(lengths(all_teams) == 2),
    by = "plays.game_id"
  ) %>%
  # Find the defending team (the other team in the game)
  rowwise() %>%
  mutate(
    defending_team_id = all_teams[all_teams != plays.team_id][[1]]
  ) %>%
  ungroup() %>%
  select(-all_teams) %>%
  # Get defending team names
  get_team_name() %>%
  left_join(
    all_shots %>% get_team_name() %>% 
    select(defending_team_id = plays.team_id, defending_team_name = team_name) %>% 
    distinct(),
    by = "defending_team_id"
  ) %>%
  # Group by defending team
  group_by(opponent_team_id = defending_team_id, opponent_team = defending_team_name) %>%
  summarise(
    opp_transition_shots_allowed = n(),
    opp_transition_makes_allowed = sum(plays.made == TRUE, na.rm = TRUE),
    opp_transition_fg_allowed = round(opp_transition_makes_allowed / opp_transition_shots_allowed * 100, 1),
    opp_rim_shots_allowed = sum(shot_zone == "Rim", na.rm = TRUE),
    opp_mid_shots_allowed = sum(shot_zone == "Mid", na.rm = TRUE),
    opp_three_shots_allowed = sum(shot_zone == "3PT", na.rm = TRUE),
    opp_rim_pct_allowed = round(opp_rim_shots_allowed / opp_transition_shots_allowed * 100, 1),
    opp_mid_pct_allowed = round(opp_mid_shots_allowed / opp_transition_shots_allowed * 100, 1),
    opp_three_pct_allowed = round(opp_three_shots_allowed / opp_transition_shots_allowed * 100, 1),
    .groups = "drop"
  ) %>%
  filter(!is.na(opponent_team)) %>%
  arrange(opp_transition_shots_allowed)

# Get opponent overall shots allowed for comparison  
team_defensive_overall <- all_shots %>%
  # Get both teams in each game
  left_join(
    all_shots %>%
      select(plays.game_id, plays.team_id) %>%
      filter(!is.na(plays.team_id)) %>%
      distinct() %>%
      group_by(plays.game_id) %>%
      summarise(all_teams = list(plays.team_id), .groups = "drop") %>%
      filter(lengths(all_teams) == 2),
    by = "plays.game_id"
  ) %>%
  # Find the defending team (the other team in the game)
  rowwise() %>%
  mutate(
    defending_team_id = all_teams[all_teams != plays.team_id][[1]]
  ) %>%
  ungroup() %>%
  select(-all_teams) %>%
  # Get defending team names
  get_team_name() %>%
  left_join(
    all_shots %>% get_team_name() %>% 
    select(defending_team_id = plays.team_id, defending_team_name = team_name) %>% 
    distinct(),
    by = "defending_team_id"
  ) %>%
  group_by(opponent_team_id = defending_team_id, opponent_team = defending_team_name) %>%
  summarise(
    opp_total_shots_allowed = n(),
    opp_total_makes_allowed = sum(plays.made == TRUE, na.rm = TRUE),
    opp_overall_fg_allowed = round(opp_total_makes_allowed / opp_total_shots_allowed * 100, 1),
    opp_rim_shots_all_allowed = sum(shot_zone == "Rim", na.rm = TRUE),
    opp_mid_shots_all_allowed = sum(shot_zone == "Mid", na.rm = TRUE),
    opp_three_shots_all_allowed = sum(shot_zone == "3PT", na.rm = TRUE),
    opp_rim_pct_all_allowed = round(opp_rim_shots_all_allowed / opp_total_shots_allowed * 100, 1),
    opp_mid_pct_all_allowed = round(opp_mid_shots_all_allowed / opp_total_shots_allowed * 100, 1),
    opp_three_pct_all_allowed = round(opp_three_shots_all_allowed / opp_total_shots_allowed * 100, 1),
    .groups = "drop"
  ) %>%
  filter(!is.na(opponent_team))

# Combine defensive data
team_defensive_combined <- team_defensive_transition %>%
  left_join(team_defensive_overall, by = c("opponent_team", "opponent_team_id")) %>%
  mutate(
    opp_transition_rate_allowed = round(opp_transition_shots_allowed / opp_total_shots_allowed * 100, 1),
    defensive_fg_diff = round(opp_transition_fg_allowed - opp_overall_fg_allowed, 1),
    defensive_rim_diff = round(opp_rim_pct_allowed - opp_rim_pct_all_allowed, 1),
    defensive_mid_diff = round(opp_mid_pct_allowed - opp_mid_pct_all_allowed, 1),
    defensive_three_diff = round(opp_three_pct_allowed - opp_three_pct_all_allowed, 1)
  ) %>%
  arrange(opp_transition_rate_allowed)

cat("Top 15 teams that LIMIT opponent transition (lowest rates allowed):\n")
print(team_defensive_combined %>%
  head(15) %>%
  select(Team = opponent_team, opp_transition_rate_allowed, opp_transition_fg_allowed, 
         opp_rim_pct_allowed, opp_mid_pct_allowed, opp_three_pct_allowed))

cat("\nTop 15 teams that get TORCHED in transition (highest rates allowed):\n")
print(team_defensive_combined %>%
  arrange(desc(opp_transition_rate_allowed)) %>%
  head(15) %>%
  select(Team = opponent_team, opp_transition_rate_allowed, defensive_fg_diff,
         defensive_rim_diff, defensive_mid_diff, defensive_three_diff))

# The money analysis - offensive vs defensive transition gaps
cat("\n=== OFFENSIVE vs DEFENSIVE TRANSITION GAPS ===\n")

# Join offensive and defensive data
transition_gaps <- team_combined_analysis %>%
  select(Team, team_id, transition_rate, transition_fg_pct, rim_pct, mid_pct, three_pct) %>%
  left_join(
    team_defensive_combined %>% 
      select(opponent_team, opponent_team_id, opp_transition_rate_allowed, 
             opp_transition_fg_allowed, opp_rim_pct_allowed, opp_mid_pct_allowed, opp_three_pct_allowed),
    by = c("Team" = "opponent_team", "team_id" = "opponent_team_id")
  ) %>%
  filter(!is.na(opp_transition_rate_allowed)) %>%
  mutate(
    transition_rate_gap = round(transition_rate - opp_transition_rate_allowed, 1),
    transition_fg_gap = round(transition_fg_pct - opp_transition_fg_allowed, 1),
    overall_transition_advantage = round((transition_rate_gap + transition_fg_gap) / 2, 1)
  ) %>%
  arrange(desc(transition_rate_gap))

cat("Teams with BIGGEST transition rate advantages (generate much more than they allow):\n")
print(transition_gaps %>%
  head(10) %>%
  select(Team, `Off Rate` = transition_rate, `Def Rate Allowed` = opp_transition_rate_allowed, 
         `Rate Gap` = transition_rate_gap, `FG Gap` = transition_fg_gap))

cat("\nTeams with BIGGEST transition rate disadvantages (allow much more than they generate):\n")
print(transition_gaps %>%
  arrange(transition_rate_gap) %>%
  head(10) %>%
  select(Team, `Off Rate` = transition_rate, `Def Rate Allowed` = opp_transition_rate_allowed, 
         `Rate Gap` = transition_rate_gap, `FG Gap` = transition_fg_gap))

cat("\n=== TRANSITION DEFENSIVE SPECIALISTS ===\n")
best_transition_defense <- team_defensive_combined %>%
  arrange(defensive_fg_diff) %>%
  head(5)

cat("Teams that defend transition nearly as well as halfcourt:\n")
for(i in 1:nrow(best_transition_defense)) {
  team <- best_transition_defense[i,]
  cat(sprintf("  %s: Only %.1f pp worse in transition defense\n", 
              team$opponent_team, team$defensive_fg_diff))
}

worst_transition_defense <- team_defensive_combined %>%
  arrange(desc(defensive_fg_diff)) %>%
  head(5)

cat("\nTeams that get destroyed in transition:\n")
for(i in 1:nrow(worst_transition_defense)) {
  team <- worst_transition_defense[i,]
  cat(sprintf("  %s: %.1f pp worse in transition defense\n", 
              team$opponent_team, team$defensive_fg_diff))
}

# League defensive averages
league_def_transition_rate <- sum(team_defensive_combined$opp_transition_shots_allowed, na.rm = TRUE) /
                             sum(team_defensive_combined$opp_total_shots_allowed, na.rm = TRUE) * 100

league_def_transition_fg <- sum(team_defensive_combined$opp_transition_makes_allowed, na.rm = TRUE) /
                           sum(team_defensive_combined$opp_transition_shots_allowed, na.rm = TRUE) * 100

league_def_overall_fg <- sum(team_defensive_combined$opp_total_makes_allowed, na.rm = TRUE) /
                        sum(team_defensive_combined$opp_total_shots_allowed, na.rm = TRUE) * 100

cat(sprintf("\nLeague defensive averages:\n"))
cat(sprintf("  Transition rate allowed: %.1f%%\n", league_def_transition_rate))
cat(sprintf("  Transition FG%% allowed: %.1f%%\n", league_def_transition_fg))
cat(sprintf("  Overall FG%% allowed: %.1f%%\n", league_def_overall_fg))
cat(sprintf("  Defensive disadvantage: +%.1f pp in transition\n", league_def_transition_fg - league_def_overall_fg))

# Save all results
write_csv(team_combined_analysis, "team_transition_offensive_analysis.csv")
write_csv(team_defensive_combined, "team_transition_defensive_analysis.csv")
write_csv(transition_gaps, "team_transition_gaps_analysis.csv")

cat("\nResults saved to:\n")
cat("  - team_transition_offensive_analysis.csv\n")
cat("  - team_transition_defensive_analysis.csv\n") 
cat("  - team_transition_gaps_analysis.csv\n")

cat("\n=== TRANSITION REBOUND ANALYSIS (DEBUGGING WITH HOUSTON vs FLORIDA) ===\n")

# First, let's find the Houston vs Florida national championship game
cat("Finding Houston vs Florida game...\n")
player_info <- read_csv("../data/player_info_table.csv", show_col_types = FALSE)

# Get team IDs for Houston and Florida from the play-by-play data
houston_players <- player_info %>% filter(team_name == "Houston") %>% pull(sq_player_id)
florida_players <- player_info %>% filter(team_name == "Florida") %>% pull(sq_player_id)

houston_id <- pbp24 %>% 
  filter(plays.player_id %in% houston_players) %>% 
  pull(plays.team_id) %>% 
  unique() %>% 
  head(1)

florida_id <- pbp24 %>% 
  filter(plays.player_id %in% florida_players) %>% 
  pull(plays.team_id) %>% 
  unique() %>% 
  head(1)

cat("Houston team ID:", houston_id, "\n")
cat("Florida team ID:", florida_id, "\n")

# Find games with both teams
championship_game <- pbp24 %>%
  filter(plays.team_id %in% c(houston_id, florida_id)) %>%
  group_by(plays.game_id) %>%
  summarise(teams = n_distinct(plays.team_id), .groups = "drop") %>%
  filter(teams == 2) %>%
  pull(plays.game_id) %>%
  head(1)

if(length(championship_game) == 0) {
  cat("No Houston vs Florida game found. Using a different game for debugging...\n")
  # Find any game with both teams present
  test_game <- pbp24 %>%
    group_by(plays.game_id) %>%
    summarise(teams = n_distinct(plays.team_id, na.rm = TRUE), .groups = "drop") %>%
    filter(teams == 2) %>%
    pull(plays.game_id) %>%
    head(1)
  championship_game <- test_game
}

cat("Using game ID:", championship_game, "\n")

# Get all plays from this game for debugging
game_plays <- pbp24 %>%
  filter(plays.game_id == championship_game) %>%
  select(plays.game_id, plays.team_id, plays.player_id, plays.period,
         plays.minutes, plays.seconds, plays.action_type, plays.made,
         transition, assisted, assist_player_id, shot_distance) %>%
  filter(!is.na(plays.minutes), !is.na(plays.seconds)) %>%
  # Create game_seconds for ordering
  mutate(
    game_seconds = plays.period * 1200 + (20 - plays.minutes) * 60 + (60 - plays.seconds)
  ) %>%
  arrange(game_seconds)

cat("Found", nrow(game_plays), "total plays in this game\n")

# Get rebounds from this game
rebounds <- game_plays %>%
  filter(plays.action_type %in% c("dreb", "oreb")) %>%
  filter(!is.na(plays.player_id))

cat("Found", nrow(rebounds), "rebounds in this game\n")

# Get transition shots from this game
transition_shots_timed <- game_plays %>%
  filter(transition == TRUE, plays.action_type %in% c("2pt", "3pt")) %>%
  filter(!is.na(plays.player_id))

cat("Found", nrow(transition_shots_timed), "transition shots in this game\n")

# Debug: Show first few rebounds and shots with timing
cat("\nFirst 5 rebounds:\n")
if(nrow(rebounds) > 0) {
  print(rebounds %>% 
    head(5) %>% 
    select(plays.team_id, plays.player_id, plays.period, plays.minutes, plays.seconds, game_seconds))
}

cat("\nFirst 5 transition shots:\n")
if(nrow(transition_shots_timed) > 0) {
  print(transition_shots_timed %>% 
    head(5) %>% 
    select(plays.team_id, plays.player_id, plays.period, plays.minutes, plays.seconds, game_seconds))
}

# Debug the linking for this single game
cat("\nTesting rebound-to-shot linking...\n")

if(nrow(rebounds) > 0 && nrow(transition_shots_timed) > 0) {
  cat("Looking for potential links...\n")
  
  linked_plays <- tibble()
  
  for(i in 1:min(5, nrow(transition_shots_timed))) {  # Just test first 5 shots
    shot <- transition_shots_timed[i, ]
    cat("\nShot", i, ": Team", shot$plays.team_id, "at", shot$game_seconds, "seconds\n")
    
    # Find potential rebounds from same team, before this shot
    potential_rebounds <- rebounds %>%
      filter(
        plays.team_id == shot$plays.team_id,
        game_seconds < shot$game_seconds,
        game_seconds >= (shot$game_seconds - 10)
      ) %>%
      arrange(desc(game_seconds))
    
    cat("  Found", nrow(potential_rebounds), "potential rebounds within 10 seconds\n")
    
    if(nrow(potential_rebounds) > 0) {
      rebound <- potential_rebounds[1, ]
      time_gap <- shot$game_seconds - rebound$game_seconds
      cat("  LINK: Rebound by player", rebound$plays.player_id, "->", 
          "Shot by player", shot$plays.player_id, "(", time_gap, "sec gap)\n")
      
      linked_play <- tibble(
        game_id = shot$plays.game_id,
        team_id = shot$plays.team_id,
        rebounder_id = rebound$plays.player_id,
        shooter_id = shot$plays.player_id,
        time_gap = time_gap,
        shot_made = shot$plays.made
      )
      
      linked_plays <- bind_rows(linked_plays, linked_play)
    }
  }
  
  cat("\nLinked", nrow(linked_plays), "plays\n")
  if(nrow(linked_plays) > 0) {
    print(linked_plays)
  }
} else {
  cat("No rebounds or transition shots found in this game\n")
}

cat("\nSingle game debug complete!\n")

cat("\n=== PROOF OF CONCEPT: SAMPLE ANALYSIS ===\n")
cat("Testing rebound linking on sample of games to prove concept...\n")

# Sample 1000 games for proof of concept
set.seed(42)
sample_games <- sample(unique(pbp24$plays.game_id), 1000)

# Filter for defensive rebounds in sample games
sample_rebounds <- pbp24 %>%
  filter(plays.game_id %in% sample_games) %>%
  filter(plays.action_type == "dreb") %>%
  filter(!is.na(plays.player_id), !is.na(plays.team_id)) %>%
  mutate(game_seconds = plays.period * 1200 + (20 - plays.minutes) * 60 + (60 - plays.seconds)) %>%
  select(plays.game_id, plays.team_id, plays.player_id, game_seconds)

cat("Sample defensive rebounds:", nrow(sample_rebounds), "\n")

# Filter transition shots in sample games
sample_shots <- transition_shots %>%
  filter(plays.game_id %in% sample_games) %>%
  filter(!is.na(plays.team_id), !is.na(plays.player_id)) %>%
  mutate(game_seconds = plays.period * 1200 + (20 - plays.minutes) * 60 + (60 - plays.seconds)) %>%
  select(plays.game_id, plays.team_id, plays.player_id, plays.made, game_seconds)

cat("Sample transition shots:", nrow(sample_shots), "\n")

# Simple nested loop approach for sample
linked_plays <- tibble()

cat("Linking rebounds to shots in sample games...\n")

for(game in sample_games) {
  game_rebounds <- sample_rebounds %>% filter(plays.game_id == game)
  game_shots <- sample_shots %>% filter(plays.game_id == game)
  
  if(nrow(game_rebounds) == 0 || nrow(game_shots) == 0) next
  
  for(i in 1:nrow(game_shots)) {
    shot <- game_shots[i, ]
    
    # Find potential rebounds from same team within 10 seconds
    potential_rebounds <- game_rebounds %>%
      filter(plays.team_id == shot$plays.team_id) %>%
      filter(game_seconds <= shot$game_seconds) %>%
      filter(game_seconds >= (shot$game_seconds - 10)) %>%
      arrange(desc(game_seconds))
    
    if(nrow(potential_rebounds) > 0) {
      rebound <- potential_rebounds[1, ]
      linked_plays <- bind_rows(linked_plays, tibble(
        game_id = game,
        team_id = shot$plays.team_id,
        rebounder_id = rebound$plays.player_id,
        shooter_id = shot$plays.player_id,
        time_gap = shot$game_seconds - rebound$game_seconds,
        shot_made = shot$plays.made
      ))
    }
  }
}

cat("\n=== SAMPLE LINKING RESULTS ===\n")
cat("Total linked plays:", nrow(linked_plays), "\n")
cat("Coverage:", round(100 * nrow(linked_plays) / nrow(sample_shots), 1), "% of sample transition shots\n")

if(nrow(linked_plays) > 0) {
  # Add player and team names
  linked_with_names <- linked_plays %>%
    left_join(player_info %>% select(sq_player_id, player_name, team_name), 
              by = c("rebounder_id" = "sq_player_id")) %>%
    rename(rebounder_name = player_name, team_name_reb = team_name) %>%
    left_join(player_info %>% select(sq_player_id, player_name), 
              by = c("shooter_id" = "sq_player_id")) %>%
    rename(shooter_name = player_name)
  
  cat("\nTime gap distribution:\n")
  print(summary(linked_plays$time_gap))
  
  cat("\nSample of linked plays:\n")
  print(linked_with_names %>%
    head(10) %>%
    select(team_name_reb, rebounder_name, shooter_name, time_gap, shot_made) %>%
    mutate(time_gap = round(time_gap, 1)))
  
  cat("\n=== TRANSITION SHOT SUCCESS: REBOUND vs NON-REBOUND ===\n")
  
  # Compare transition shot success rates
  linked_shot_ids <- paste(linked_plays$game_id, linked_plays$team_id, linked_plays$shooter_id, linked_plays$shot_seconds)
  sample_shot_ids <- paste(sample_shots$plays.game_id, sample_shots$plays.team_id, sample_shots$plays.player_id, sample_shots$game_seconds)
  
  transition_success_comparison <- sample_shots %>%
    mutate(shot_id = paste(plays.game_id, plays.team_id, plays.player_id, game_seconds)) %>%
    mutate(from_rebound = shot_id %in% linked_shot_ids) %>%
    group_by(from_rebound) %>%
    summarise(
      total_shots = n(),
      made_shots = sum(plays.made),
      fg_pct = round(100 * made_shots / total_shots, 1),
      .groups = "drop"
    )
  
  cat("Transition shot success rates:\n")
  print(transition_success_comparison %>%
    mutate(type = ifelse(from_rebound, "From Rebound", "Not From Rebound")) %>%
    select(Type = type, Shots = total_shots, Made = made_shots, `FG%` = fg_pct))
  
  if(nrow(transition_success_comparison) == 2) {
    rebound_fg <- transition_success_comparison$fg_pct[transition_success_comparison$from_rebound]
    non_rebound_fg <- transition_success_comparison$fg_pct[!transition_success_comparison$from_rebound]
    diff <- rebound_fg - non_rebound_fg
    cat(sprintf("\nTransition shots from rebounds: %.1f%% FG\n", rebound_fg))
    cat(sprintf("Transition shots not from rebounds: %.1f%% FG\n", non_rebound_fg))
    cat(sprintf("Difference: %+.1f pp (%s)\n", diff, ifelse(diff > 0, "rebound shots better", "non-rebound shots better")))
  }
  
  # Basic analysis of who creates transition opportunities
  cat("\n=== COAST-TO-COAST ANALYSIS ===\n")
  coast_to_coast <- linked_with_names %>%
    filter(rebounder_id == shooter_id) %>%
    count(team_name_reb, rebounder_name, sort = TRUE)
  
  cat("Top coast-to-coast players (rebound + score):\n")
  print(head(coast_to_coast, 10))
  
  cat("\n=== OUTLET PASS ASSIST ANALYSIS ===\n")
  
  # Get assist data for sample games
  sample_assists <- pbp24 %>%
    filter(plays.game_id %in% sample_games) %>%
    filter(plays.action_type == "assist") %>%
    filter(!is.na(plays.player_id), !is.na(plays.team_id)) %>%
    mutate(game_seconds = plays.period * 1200 + (20 - plays.minutes) * 60 + (60 - plays.seconds)) %>%
    select(plays.game_id, plays.team_id, plays.player_id, game_seconds) %>%
    rename(assist_player_id = plays.player_id, assist_seconds = game_seconds, assist_team_id = plays.team_id)
  
  cat("Sample assists:", nrow(sample_assists), "\n")
  
  # Link rebounds to assists (outlet passes)
  outlet_passes <- tibble()
  
  for(game in sample_games) {
    game_rebounds <- sample_rebounds %>% filter(plays.game_id == game)
    game_assists <- sample_assists %>% filter(plays.game_id == game)
    
    if(nrow(game_rebounds) == 0 || nrow(game_assists) == 0) next
    
    for(i in 1:nrow(game_assists)) {
      assist <- game_assists[i, ]
      
      # Find potential rebounds from same team within 8 seconds before assist
      potential_rebounds <- game_rebounds %>%
        filter(plays.team_id == assist$assist_team_id) %>%
        filter(game_seconds <= assist$assist_seconds) %>%
        filter(game_seconds >= (assist$assist_seconds - 8)) %>%
        arrange(desc(game_seconds))
      
      if(nrow(potential_rebounds) > 0) {
        rebound <- potential_rebounds[1, ]
        outlet_passes <- bind_rows(outlet_passes, tibble(
          game_id = game,
          team_id = assist$assist_team_id,
          rebounder_id = rebound$plays.player_id,
          assist_player_id = assist$assist_player_id,
          time_gap = assist$assist_seconds - rebound$game_seconds
        ))
      }
    }
  }
  
  if(nrow(outlet_passes) > 0) {
    # Add player names for outlet analysis
    outlet_with_names <- outlet_passes %>%
      left_join(player_info %>% select(sq_player_id, player_name, team_name), 
                by = c("rebounder_id" = "sq_player_id")) %>%
      rename(rebounder_name = player_name, rebounder_team = team_name) %>%
      left_join(player_info %>% select(sq_player_id, player_name), 
                by = c("assist_player_id" = "sq_player_id")) %>%
      rename(assist_player_name = player_name)
    
    cat("Outlet passes found:", nrow(outlet_passes), "\n")
    cat("Time gap distribution:\n")
    print(summary(outlet_passes$time_gap))
    
    # Top outlet passers (rebound then assist)
    outlet_passers <- outlet_with_names %>%
      filter(rebounder_id == assist_player_id) %>%
      count(rebounder_team, rebounder_name, sort = TRUE)
    
    cat("\nTop outlet passers (rebound + assist):\n")
    print(head(outlet_passers, 10))
    
    # Top rebounders who create assists for others
    assist_creators <- outlet_with_names %>%
      filter(rebounder_id != assist_player_id) %>%
      count(rebounder_team, rebounder_name, sort = TRUE)
    
    cat("\nTop assist creators (rebound -> others assist):\n")
    print(head(assist_creators, 10))
    
  } else {
    cat("No outlet passes found in sample\n")
  }
  
  cat("\n=== MISSED SHOT ANALYSIS ===\n")
  cat("Analyzing what types of missed shots led to transition rebounds...\n")
  
  # For each rebound that led to transition, find the preceding missed shot
  transition_miss_context <- tibble()
  
  # Get only rebounds that led to transition
  transition_rebounds <- linked_plays %>%
    select(game_id, team_id, rebounder_id, shot_seconds) %>%
    rename(rebound_team_id = team_id, rebound_seconds = shot_seconds) %>%
    # Subtract time gap to get approximate rebound time
    left_join(linked_plays %>% select(game_id, rebounder_id, time_gap), by = c("game_id", "rebounder_id")) %>%
    mutate(rebound_time = rebound_seconds - time_gap) %>%
    distinct()
  
  for(i in 1:min(nrow(transition_rebounds), 100)) {  # Limit to 100 for speed
    tr <- transition_rebounds[i, ]
    
    # Find missed shots in this game right before this rebound
    game_misses <- pbp24 %>%
      filter(plays.game_id == tr$game_id) %>%
      filter(plays.action_type %in% c("2pt", "3pt")) %>%
      filter(!plays.made) %>%
      filter(plays.team_id != tr$rebound_team_id) %>%  # Opposing team
      mutate(miss_time = plays.period * 1200 + (20 - plays.minutes) * 60 + (60 - plays.seconds)) %>%
      filter(miss_time <= tr$rebound_time) %>%
      filter(miss_time >= (tr$rebound_time - 3)) %>%  # Within 3 seconds
      arrange(desc(miss_time))
    
    if(nrow(game_misses) > 0) {
      miss <- game_misses[1, ]
      transition_miss_context <- bind_rows(transition_miss_context, tibble(
        game_id = tr$game_id,
        rebound_team_id = tr$rebound_team_id,
        rebounder_id = tr$rebounder_id,
        miss_shot_type = miss$plays.action_type,
        miss_team_id = miss$plays.team_id
      ))
    }
  }
  
  if(nrow(transition_miss_context) > 0) {
    cat("Analyzed", nrow(transition_miss_context), "transition rebounds with context\n")
    
    miss_breakdown <- transition_miss_context %>%
      count(miss_shot_type, sort = TRUE) %>%
      mutate(pct = round(100 * n / sum(n), 1))
    
    cat("\nMissed shots that led to transition rebounds:\n")
    print(miss_breakdown %>% rename(`Shot Type` = miss_shot_type, Count = n, `%` = pct))
    
  } else {
    cat("Could not link transition rebounds to preceding missed shots\n")
  }

cat("\n=== TRANSITION ANALYSIS BY EXISTING ARCHETYPES ===\n")
cat("Loading your existing archetype classifications...\n")

# Load existing archetype data
player_archetypes <- read_csv("../data/combined_player_archetypes.csv", show_col_types = FALSE)

# Calculate individual player transition stats from our sample
player_transition_stats <- sample_shots %>%
  group_by(plays.player_id) %>%
  summarise(
    total_transition_shots = n(),
    transition_makes = sum(plays.made),
    transition_fg_pct = round(100 * transition_makes / total_transition_shots, 1),
    .groups = "drop"
  ) %>%
  filter(total_transition_shots >= 8)  # Minimum threshold for meaningful analysis

# Add rebound creation stats
player_rebound_creation <- linked_plays %>%
  group_by(rebounder_id) %>%
  summarise(
    rebounds_to_transition = n(),
    avg_time_to_shot = round(mean(time_gap), 1),
    .groups = "drop"
  )

# Add coast-to-coast stats  
player_coast_to_coast <- linked_plays %>%
  filter(rebounder_id == shooter_id) %>%
  group_by(rebounder_id) %>%
  summarise(
    coast_to_coast_plays = n(),
    coast_to_coast_makes = sum(shot_made),
    .groups = "drop"
  )

# Combine transition stats with existing archetypes
transition_with_archetypes <- player_transition_stats %>%
  left_join(player_rebound_creation, by = c("plays.player_id" = "rebounder_id")) %>%
  left_join(player_coast_to_coast, by = c("plays.player_id" = "rebounder_id")) %>%
  replace_na(list(rebounds_to_transition = 0, coast_to_coast_plays = 0, coast_to_coast_makes = 0,
                  avg_time_to_shot = 0)) %>%
  left_join(player_archetypes %>% 
            select(plays.player_id, player_name, team_name, 
                   offensive_primary_archetype, defensive_primary_archetype,
                   combined_primary_archetype, offensive_classification, defensive_classification), 
            by = "plays.player_id") %>%
  filter(!is.na(player_name))

cat("Mapped", nrow(transition_with_archetypes), "players with transition stats to existing archetypes\n")

# Analyze transition performance by OFFENSIVE archetype
cat("\n=== TRANSITION PERFORMANCE BY OFFENSIVE ARCHETYPE ===\n")
offensive_transition_performance <- transition_with_archetypes %>%
  group_by(offensive_primary_archetype) %>%
  summarise(
    players = n(),
    total_shots = sum(total_transition_shots),
    avg_shots_per_player = round(mean(total_transition_shots), 1),
    avg_fg_pct = round(mean(transition_fg_pct), 1),
    total_rebounds_created = sum(rebounds_to_transition, na.rm = TRUE),
    total_coast_to_coast = sum(coast_to_coast_plays, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_fg_pct))

print(offensive_transition_performance %>%
  rename(Archetype = offensive_primary_archetype, Players = players, `Total Shots` = total_shots,
         `Avg Shots/Player` = avg_shots_per_player, `Avg FG%` = avg_fg_pct,
         `Rebounds→Transition` = total_rebounds_created, `Coast-to-Coast` = total_coast_to_coast))

# Analyze transition performance by DEFENSIVE archetype  
cat("\n=== TRANSITION PERFORMANCE BY DEFENSIVE ARCHETYPE ===\n")
defensive_transition_performance <- transition_with_archetypes %>%
  group_by(defensive_primary_archetype) %>%
  summarise(
    players = n(),
    total_shots = sum(total_transition_shots),
    avg_shots_per_player = round(mean(total_transition_shots), 1),
    avg_fg_pct = round(mean(transition_fg_pct), 1),
    total_rebounds_created = sum(rebounds_to_transition, na.rm = TRUE),
    total_coast_to_coast = sum(coast_to_coast_plays, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_rebounds_created))

print(defensive_transition_performance %>%
  rename(Archetype = defensive_primary_archetype, Players = players, `Total Shots` = total_shots,
         `Avg Shots/Player` = avg_shots_per_player, `Avg FG%` = avg_fg_pct,
         `Rebounds→Transition` = total_rebounds_created, `Coast-to-Coast` = total_coast_to_coast))

# Top performers by archetype combination
cat("\n=== TOP TRANSITION PERFORMERS BY ARCHETYPE COMBO ===\n")
top_transition_performers <- transition_with_archetypes %>%
  arrange(desc(transition_fg_pct)) %>%
  filter(total_transition_shots >= 12) %>%  # Higher threshold for top performers
  head(15)

print(top_transition_performers %>%
  select(player_name, team_name, offensive_primary_archetype, defensive_primary_archetype,
         total_transition_shots, transition_fg_pct, rebounds_to_transition, coast_to_coast_plays) %>%
  rename(Player = player_name, Team = team_name, `Off Archetype` = offensive_primary_archetype,
         `Def Archetype` = defensive_primary_archetype, Shots = total_transition_shots, 
         `FG%` = transition_fg_pct, `Reb→Trans` = rebounds_to_transition, `C2C` = coast_to_coast_plays))

# Team-level archetype analysis using existing classifications
cat("\n=== TEAM ARCHETYPE COMPOSITION ANALYSIS ===\n")
team_archetype_compositions <- transition_with_archetypes %>%
  group_by(team_name) %>%
  summarise(
    players = n(),
    total_shots = sum(total_transition_shots),
    avg_fg_pct = round(mean(transition_fg_pct), 1),
    # Offensive archetype distribution
    primary_options = sum(offensive_primary_archetype == "Primary_Option", na.rm = TRUE),
    facilitators = sum(offensive_primary_archetype == "Facilitator", na.rm = TRUE),
    shot_creators = sum(offensive_primary_archetype == "Perimeter_Shot_Creator", na.rm = TRUE),
    interior_finishers = sum(offensive_primary_archetype == "Interior_Finisher", na.rm = TRUE),
    spot_shooters = sum(offensive_primary_archetype == "Spot_Up_Shooter", na.rm = TRUE),
    # Defensive archetype distribution  
    rim_protectors = sum(defensive_primary_archetype == "Rim_Protector", na.rm = TRUE),
    versatile_defenders = sum(defensive_primary_archetype == "Versatile_Defender", na.rm = TRUE),
    poa_defenders = sum(defensive_primary_archetype == "Point_of_Attack_Defender", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(players >= 3, total_shots >= 40) %>%  # Teams with meaningful samples
  arrange(desc(avg_fg_pct))

cat("Top transition teams by archetype composition:\n")
print(team_archetype_compositions %>%
  head(10) %>%
  select(team_name, players, total_shots, avg_fg_pct, primary_options, facilitators, 
         shot_creators, rim_protectors, versatile_defenders) %>%
  rename(Team = team_name, Players = players, Shots = total_shots, `FG%` = avg_fg_pct,
         `Primary Opt` = primary_options, Facilitators = facilitators, `Shot Creators` = shot_creators,
         `Rim Protect` = rim_protectors, `Versatile Def` = versatile_defenders))

# Which offensive archetype combinations work best in transition?
cat("\n=== BEST OFFENSIVE ARCHETYPE COMBINATIONS ===\n")
best_offensive_combos <- transition_with_archetypes %>%
  filter(!is.na(offensive_primary_archetype)) %>%
  group_by(team_name) %>%
  summarise(
    offensive_composition = paste(sort(unique(offensive_primary_archetype)), collapse = " + "),
    players = n(),
    avg_fg_pct = round(mean(transition_fg_pct), 1),
    total_shots = sum(total_transition_shots),
    .groups = "drop"
  ) %>%
  filter(players >= 3, total_shots >= 30) %>%
  group_by(offensive_composition) %>%
  summarise(
    teams = n(),
    avg_team_fg_pct = round(mean(avg_fg_pct), 1),
    total_shots_all_teams = sum(total_shots),
    .groups = "drop"
  ) %>%
  filter(teams >= 2) %>%  # Need multiple teams with same combo
  arrange(desc(avg_team_fg_pct))

print(head(best_offensive_combos, 8) %>%
  rename(`Offensive Archetype Mix` = offensive_composition, Teams = teams, 
         `Avg FG%` = avg_team_fg_pct, `Total Shots` = total_shots_all_teams))

# Which defensive archetypes create the most transition opportunities?
cat("\n=== DEFENSIVE ARCHETYPES CREATING TRANSITION ===\n")
defensive_transition_creation <- transition_with_archetypes %>%
  filter(!is.na(defensive_primary_archetype)) %>%
  group_by(defensive_primary_archetype) %>%
  summarise(
    players = n(),
    total_rebounds_to_transition = sum(rebounds_to_transition, na.rm = TRUE),
    avg_rebounds_per_player = round(mean(rebounds_to_transition, na.rm = TRUE), 1),
    total_coast_to_coast = sum(coast_to_coast_plays, na.rm = TRUE),
    transition_creation_rate = round(total_rebounds_to_transition / players, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_rebounds_per_player))

print(defensive_transition_creation %>%
  rename(Archetype = defensive_primary_archetype, Players = players, 
         `Total Reb→Trans` = total_rebounds_to_transition, `Avg/Player` = avg_rebounds_per_player,
         `Coast-to-Coast` = total_coast_to_coast, `Creation Rate` = transition_creation_rate))

cat("\nKey Archetype Insights:\n")
cat("- Which offensive archetypes score best in transition\n")
cat("- Which defensive archetypes create most transition opportunities\n") 
cat("- Best team archetype combinations for transition success\n")

cat("\nArchetype analysis complete!\n")
  
} else {
  cat("No linked plays found in sample!\n")
}
