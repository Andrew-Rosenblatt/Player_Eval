library(tidyverse)
library(ggplot2)

print("Creating Archetype Performance Visualizations")
print("============================================")

# Read the combined data
combined_analysis <- read_csv("../outputs/player_archetype_performance_full.csv", show_col_types = FALSE)
archetype_summary <- read_csv("archetype_performance_summary.csv", show_col_types = FALSE)

print(paste0("Data loaded: ", nrow(combined_analysis), " players"))

# Visualization 1: RAPM vs SPM by Primary Archetype (Top 10 archetypes by count)
print("Creating Visualization 1: RAPM vs SPM by Archetype")

top_archetypes <- archetype_summary %>%
  arrange(desc(player_count)) %>%
  head(10) %>%
  pull(combined_primary_archetype)

vis1_data <- combined_analysis %>%
  filter(combined_primary_archetype %in% top_archetypes)

p1 <- vis1_data %>%
  ggplot(aes(x = RAPM, y = SPM, color = combined_primary_archetype)) +
  geom_point(alpha = 0.6, size = 1.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black", alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, size = 0.8) +
  facet_wrap(~ combined_primary_archetype, scales = "free", ncol = 3) +
  labs(
    title = "RAPM vs SPM by Player Archetype",
    subtitle = "Top 10 archetypes by player count - shows how well SPM predicts RAPM",
    x = "RAPM (Actual Impact)",
    y = "SPM (Box Score Prediction)",
    caption = "Perfect prediction would follow the diagonal line"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    strip.text = element_text(size = 8),
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11)
  )

ggsave("archetype_rapm_vs_spm.png", p1, width = 12, height = 8, dpi = 300)

# Visualization 2: Average RAPM by Archetype (All archetypes)
print("Creating Visualization 2: Average RAPM by Archetype")

p2 <- archetype_summary %>%
  arrange(avg_RAPM) %>%
  mutate(
    archetype_short = str_wrap(combined_primary_archetype, width = 20),
    archetype_short = fct_reorder(archetype_short, avg_RAPM)
  ) %>%
  ggplot(aes(x = archetype_short, y = avg_RAPM, fill = avg_RAPM)) +
  geom_col() +
  geom_text(aes(label = paste0(round(avg_RAPM, 2), "\n(n=", player_count, ")")), 
            hjust = -0.1, size = 2.5) +
  scale_fill_gradient2(low = "red", mid = "white", high = "blue", midpoint = 0) +
  coord_flip() +
  labs(
    title = "Average RAPM by Player Archetype",
    subtitle = "Higher RAPM = Better Overall Impact (Offense + Defense)",
    x = "Player Archetype",
    y = "Average RAPM",
    fill = "Avg RAPM"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    axis.text.y = element_text(size = 8)
  )

ggsave("average_rapm_by_archetype.png", p2, width = 12, height = 10, dpi = 300)

# Visualization 3: Offensive vs Defensive RAPM by Archetype Classification
print("Creating Visualization 3: Offensive vs Defensive Impact")

p3 <- combined_analysis %>%
  filter(!is.na(combined_classification)) %>%
  ggplot(aes(x = `O-RAPM`, y = `D-RAPM`, color = combined_classification)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.5) +
  facet_wrap(~ combined_classification) +
  labs(
    title = "Offensive vs Defensive RAPM by Player Classification",
    subtitle = "Shows balance between offensive and defensive impact",
    x = "Offensive RAPM",
    y = "Defensive RAPM",
    color = "Classification"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11)
  )

ggsave("offensive_vs_defensive_rapm.png", p3, width = 10, height = 6, dpi = 300)

# Visualization 4: Top Players by Archetype (Houston bias check)
print("Creating Visualization 4: Top Players by Team and Archetype")

# Get top 5 archetypes by average RAPM
top_rapm_archetypes <- archetype_summary %>%
  arrange(desc(avg_RAPM)) %>%
  head(5) %>%
  pull(combined_primary_archetype)

top_players_viz <- combined_analysis %>%
  filter(combined_primary_archetype %in% top_rapm_archetypes) %>%
  group_by(combined_primary_archetype) %>%
  slice_max(RAPM, n = 8) %>%
  ungroup() %>%
  mutate(
    is_houston = ifelse(team_name == "Houston", "Houston", "Other"),
    archetype_short = str_wrap(combined_primary_archetype, width = 25)
  )

p4 <- top_players_viz %>%
  ggplot(aes(x = reorder(player_name, RAPM), y = RAPM, fill = is_houston)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ archetype_short, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("Houston" = "red", "Other" = "steelblue")) +
  labs(
    title = "Top Players by High-Performing Archetypes",
    subtitle = "Red bars = Houston players (checking for team bias)",
    x = "Player",
    y = "RAPM",
    fill = "Team"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    axis.text.y = element_text(size = 7),
    strip.text = element_text(size = 8)
  )

ggsave("top_players_by_archetype.png", p4, width = 12, height = 10, dpi = 300)

# Visualization 5: Player Tier Performance
print("Creating Visualization 5: Performance by Player Tier")

tier_data <- combined_analysis %>%
  filter(!is.na(player_tier)) %>%
  group_by(player_tier) %>%
  summarise(
    count = n(),
    avg_RAPM = mean(RAPM, na.rm = TRUE),
    median_RAPM = median(RAPM, na.rm = TRUE),
    top_25_pct = quantile(RAPM, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

p5 <- combined_analysis %>%
  filter(!is.na(player_tier)) %>%
  ggplot(aes(x = factor(player_tier, levels = c("Undefined", "Defined_Role", "Elite_Specialist")), 
             y = RAPM, fill = player_tier)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.3, size = 0.5) +
  stat_summary(fun = mean, geom = "point", color = "red", size = 3, shape = 18) +
  labs(
    title = "RAPM Distribution by Player Tier",
    subtitle = "Red diamonds = mean RAPM. Shows tier system aligns with performance",
    x = "Player Tier",
    y = "RAPM",
    fill = "Tier"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    legend.position = "none"
  )

ggsave("rapm_by_player_tier.png", p5, width = 8, height = 6, dpi = 300)

# Visualization 6: Specialist vs Balanced Player Performance
print("Creating Visualization 6: Specialist vs Balanced Players")

p6 <- combined_analysis %>%
  filter(!is.na(combined_classification)) %>%
  ggplot(aes(x = combined_classification, y = RAPM, fill = combined_classification)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.3, alpha = 0.4, size = 0.5) +
  stat_summary(fun = mean, geom = "point", color = "red", size = 3, shape = 18) +
  labs(
    title = "Performance by Player Classification Type",
    subtitle = "Red diamonds = mean. Do specialists outperform balanced players?",
    x = "Classification Type",
    y = "RAPM",
    fill = "Classification"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave("specialist_vs_balanced.png", p6, width = 10, height = 6, dpi = 300)

# Create summary statistics table
print("Creating Summary Statistics")

summary_stats <- tibble(
  Metric = c("Total Players", "Houston Players", "Houston % of Top 10%", 
             "Best Archetype (Avg RAPM)", "Worst Archetype (Avg RAPM)",
             "Elite Specialists vs Balanced"),
  Value = c(
    nrow(combined_analysis),
    sum(combined_analysis$team_name == "Houston", na.rm = TRUE),
    round(100 * sum(combined_analysis$team_name == "Houston" & 
                   combined_analysis$RAPM >= quantile(combined_analysis$RAPM, 0.9, na.rm = TRUE), na.rm = TRUE) /
          sum(combined_analysis$RAPM >= quantile(combined_analysis$RAPM, 0.9, na.rm = TRUE), na.rm = TRUE), 1),
    paste0(archetype_summary$combined_primary_archetype[1], " (", 
           round(archetype_summary$avg_RAPM[1], 2), ")"),
    paste0(tail(archetype_summary$combined_primary_archetype, 1), " (", 
           round(tail(archetype_summary$avg_RAPM, 1), 2), ")"),
    paste0("Elite: ", round(mean(combined_analysis$RAPM[combined_analysis$combined_classification == "Elite_Specialist"], na.rm = TRUE), 2),
           " vs Balanced: ", round(mean(combined_analysis$RAPM[combined_analysis$combined_classification == "Balanced_Player"], na.rm = TRUE), 2))
  )
)

write_csv(summary_stats, "archetype_analysis_summary.csv")

print("\nVisualization Results:")
print("===================")
print("6 plots saved as PNG files:")
print("1. archetype_rapm_vs_spm.png - Shows SPM prediction accuracy by archetype")
print("2. average_rapm_by_archetype.png - Rankings of all archetypes")
print("3. offensive_vs_defensive_rapm.png - O-RAPM vs D-RAPM balance")
print("4. top_players_by_archetype.png - Houston bias visualization")
print("5. rapm_by_player_tier.png - Tier system validation")
print("6. specialist_vs_balanced.png - Classification performance")
print("\nSummary statistics saved to: archetype_analysis_summary.csv")

# Quick insights
print("\n=== QUICK INSIGHTS FROM VISUALIZATIONS ===")
houston_in_top10 <- sum(combined_analysis$team_name == "Houston" & 
                       combined_analysis$RAPM >= quantile(combined_analysis$RAPM, 0.9, na.rm = TRUE), na.rm = TRUE)
total_top10 <- sum(combined_analysis$RAPM >= quantile(combined_analysis$RAPM, 0.9, na.rm = TRUE), na.rm = TRUE)

print(paste0("1. Houston represents ", round(100 * houston_in_top10 / total_top10, 1), 
             "% of top 10% RAPM players (", houston_in_top10, " of ", total_top10, ")"))

elite_specialist_avg <- mean(combined_analysis$RAPM[combined_analysis$combined_classification == "Elite_Specialist"], na.rm = TRUE)
balanced_avg <- mean(combined_analysis$RAPM[combined_analysis$combined_classification == "Balanced_Player"], na.rm = TRUE)

print(paste0("2. Elite Specialists avg RAPM: ", round(elite_specialist_avg, 2)))
print(paste0("3. Balanced Players avg RAPM: ", round(balanced_avg, 2)))

if(elite_specialist_avg > balanced_avg) {
  print("4. Elite Specialists outperform Balanced Players - specialization matters!")
} else {
  print("4. Balanced Players outperform Elite Specialists - versatility wins!")
}

print("\nAll visualizations complete! Check the PNG files to see the patterns.")