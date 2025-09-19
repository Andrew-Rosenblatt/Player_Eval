library(tidyverse)

print("Player Archetype Performance Analysis")
print("====================================")
print("Linking SPM/RAPM results with player archetypes to analyze performance by style")

# Read in the data
spm_data <- read_csv("../outputs/college_basketball_SPM_2024.csv", show_col_types = FALSE)
archetype_data <- read_csv("../data/combined_player_archetypes.csv", show_col_types = FALSE)

print(paste0("SPM data: ", nrow(spm_data), " players"))
print(paste0("Archetype data: ", nrow(archetype_data), " players"))

# Join the datasets on player_id
combined_analysis <- spm_data %>%
  inner_join(archetype_data, by = c("player_id" = "plays.player_id")) %>%
  # Remove duplicate name/team columns from archetype data
  select(-player_name.y, -team_name.y) %>%
  rename(player_name = player_name.x, team_name = team_name.x)

print(paste0("Combined dataset: ", nrow(combined_analysis), " players with both SPM and archetype data"))

if(nrow(combined_analysis) == 0) {
  stop("No matching players found between datasets. Check player ID alignment.")
}

# Analysis 1: Top performers by Primary Archetype
print("\n=== TOP 10 PLAYERS BY PRIMARY ARCHETYPE (RAPM) ===")

top_by_archetype_rapm <- combined_analysis %>%
  group_by(combined_primary_archetype) %>%
  arrange(desc(RAPM)) %>%
  slice_head(n = 10) %>%
  select(combined_primary_archetype, player_name, team_name, RAPM, SPM, `O-RAPM`, `D-RAPM`) %>%
  ungroup()

# Show top performers for each archetype
archetype_types <- unique(combined_analysis$combined_primary_archetype)

for(archetype in archetype_types) {
  cat("\n", archetype, ":\n")
  top_players <- top_by_archetype_rapm %>%
    filter(combined_primary_archetype == archetype) %>%
    head(5) %>%
    mutate(
      RAPM = round(RAPM, 2),
      SPM = round(SPM, 2),
      `O-RAPM` = round(`O-RAPM`, 2),
      `D-RAPM` = round(`D-RAPM`, 2)
    )
  print(top_players)
}

# Analysis 2: Average performance by archetype
print("\n=== AVERAGE PERFORMANCE BY PRIMARY ARCHETYPE ===")

archetype_performance <- combined_analysis %>%
  group_by(combined_primary_archetype) %>%
  summarise(
    player_count = n(),
    avg_RAPM = mean(RAPM, na.rm = TRUE),
    avg_SPM = mean(SPM, na.rm = TRUE),
    avg_O_RAPM = mean(`O-RAPM`, na.rm = TRUE),
    avg_D_RAPM = mean(`D-RAPM`, na.rm = TRUE),
    median_RAPM = median(RAPM, na.rm = TRUE),
    sd_RAPM = sd(RAPM, na.rm = TRUE),
    top_25_pct_RAPM = quantile(RAPM, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_RAPM)) %>%
  mutate(
    across(where(is.numeric) & !player_count, ~round(.x, 3))
  )

print(archetype_performance)

# Analysis 3: Performance distribution by archetype (Elite vs Role players)
print("\n=== ELITE PLAYERS (TOP 10% RAPM) BY ARCHETYPE ===")

rapm_90th_percentile <- quantile(combined_analysis$RAPM, 0.9, na.rm = TRUE)
print(paste0("90th percentile RAPM threshold: ", round(rapm_90th_percentile, 2)))

elite_by_archetype <- combined_analysis %>%
  filter(RAPM >= rapm_90th_percentile) %>%
  group_by(combined_primary_archetype) %>%
  summarise(
    elite_players = n(),
    avg_elite_RAPM = mean(RAPM, na.rm = TRUE),
    top_player = first(player_name[which.max(RAPM)]),
    top_player_RAPM = max(RAPM, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(elite_players)) %>%
  mutate(
    avg_elite_RAPM = round(avg_elite_RAPM, 2),
    top_player_RAPM = round(top_player_RAPM, 2)
  )

print(elite_by_archetype)

# Analysis 4: Offensive vs Defensive archetype analysis
print("\n=== PERFORMANCE BY OFFENSIVE ARCHETYPE ===")

offensive_performance <- combined_analysis %>%
  group_by(offensive_primary_archetype) %>%
  summarise(
    player_count = n(),
    avg_O_RAPM = mean(`O-RAPM`, na.rm = TRUE),
    avg_SPM = mean(SPM, na.rm = TRUE),
    top_player = first(player_name[which.max(`O-RAPM`)]),
    top_O_RAPM = max(`O-RAPM`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(player_count >= 10) %>%  # Only archetypes with 10+ players
  arrange(desc(avg_O_RAPM)) %>%
  mutate(
    avg_O_RAPM = round(avg_O_RAPM, 2),
    avg_SPM = round(avg_SPM, 2),
    top_O_RAPM = round(top_O_RAPM, 2)
  )

print(offensive_performance)

print("\n=== PERFORMANCE BY DEFENSIVE ARCHETYPE ===")

defensive_performance <- combined_analysis %>%
  filter(!is.na(defensive_primary_archetype)) %>%
  group_by(defensive_primary_archetype) %>%
  summarise(
    player_count = n(),
    avg_D_RAPM = mean(`D-RAPM`, na.rm = TRUE),
    avg_SPM = mean(SPM, na.rm = TRUE),
    top_player = first(player_name[which.max(`D-RAPM`)]),
    top_D_RAPM = max(`D-RAPM`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(player_count >= 10) %>%  # Only archetypes with 10+ players
  arrange(desc(avg_D_RAPM)) %>%
  mutate(
    avg_D_RAPM = round(avg_D_RAPM, 2),
    avg_SPM = round(avg_SPM, 2),
    top_D_RAPM = round(top_D_RAPM, 2)
  )

print(defensive_performance)

# Analysis 5: Player tier analysis
print("\n=== PERFORMANCE BY PLAYER TIER ===")

tier_performance <- combined_analysis %>%
  group_by(player_tier) %>%
  summarise(
    player_count = n(),
    avg_RAPM = mean(RAPM, na.rm = TRUE),
    avg_SPM = mean(SPM, na.rm = TRUE),
    median_RAPM = median(RAPM, na.rm = TRUE),
    top_75_pct = quantile(RAPM, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_RAPM)) %>%
  mutate(
    across(where(is.numeric) & !player_count, ~round(.x, 2))
  )

print(tier_performance)

# Analysis 6: Classification analysis (Specialist vs Balanced)
print("\n=== PERFORMANCE BY CLASSIFICATION TYPE ===")

classification_performance <- combined_analysis %>%
  group_by(combined_classification) %>%
  summarise(
    player_count = n(),
    avg_RAPM = mean(RAPM, na.rm = TRUE),
    avg_SPM = mean(SPM, na.rm = TRUE),
    avg_archetype_strength = mean(archetype_strength, na.rm = TRUE),
    elite_players = sum(RAPM >= rapm_90th_percentile, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_RAPM)) %>%
  mutate(
    avg_RAPM = round(avg_RAPM, 2),
    avg_SPM = round(avg_SPM, 2),
    avg_archetype_strength = round(avg_archetype_strength, 3)
  )

print(classification_performance)

# Save detailed results for further analysis
write_csv(combined_analysis, "../outputs/player_archetype_performance_full.csv")
write_csv(archetype_performance, "archetype_performance_summary.csv")
write_csv(elite_by_archetype, "elite_players_by_archetype.csv")

# Key insights summary
print("\n=== KEY INSIGHTS SUMMARY ===")
print(paste0("1. Best performing primary archetype (avg RAPM): ", archetype_performance$combined_primary_archetype[1]))
print(paste0("   - Average RAPM: ", archetype_performance$avg_RAPM[1]))
print(paste0("   - Player count: ", archetype_performance$player_count[1]))

print(paste0("2. Most elite players by archetype: ", elite_by_archetype$combined_primary_archetype[1]))
print(paste0("   - Elite players (top 10%): ", elite_by_archetype$elite_players[1]))

best_offensive <- offensive_performance$offensive_primary_archetype[1]
best_defensive <- defensive_performance$defensive_primary_archetype[1]
print(paste0("3. Best offensive archetype: ", best_offensive, " (", offensive_performance$avg_O_RAPM[1], " avg O-RAPM)"))
print(paste0("4. Best defensive archetype: ", best_defensive, " (", defensive_performance$avg_D_RAPM[1], " avg D-RAPM)"))

best_classification <- classification_performance$combined_classification[1]
print(paste0("5. Best classification type: ", best_classification, " (", classification_performance$avg_RAPM[1], " avg RAPM)"))

print("\nResults saved:")
print("- player_archetype_performance_full.csv (complete data)")
print("- archetype_performance_summary.csv (averages by archetype)")
print("- elite_players_by_archetype.csv (top 10% players)")
print("\nArchetype Performance Analysis Complete!")