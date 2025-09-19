library(tidyverse)
library(ggplot2)

print("Creating Simple, Clear Archetype Visualizations")
print("==============================================")

# Read the combined data
combined_analysis <- read_csv("../outputs/player_archetype_performance_full.csv", show_col_types = FALSE)

print(paste0("Data loaded: ", nrow(combined_analysis), " players"))

# Visualization 1: Average O-RAPM by Offensive Archetype
print("Creating Visualization 1: Offensive Archetype Performance")

offensive_performance <- combined_analysis %>%
  filter(!is.na(offensive_primary_archetype)) %>%
  group_by(offensive_primary_archetype) %>%
  summarise(
    player_count = n(),
    avg_O_RAPM = mean(`O-RAPM`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(player_count >= 15) %>%  # Only archetypes with meaningful sample size
  arrange(desc(avg_O_RAPM)) %>%
  mutate(
    archetype_clean = str_replace_all(offensive_primary_archetype, "_", " "),
    archetype_clean = fct_reorder(archetype_clean, avg_O_RAPM)
  )

p1 <- offensive_performance %>%
  ggplot(aes(x = archetype_clean, y = avg_O_RAPM, fill = avg_O_RAPM)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(avg_O_RAPM, 2), "\n(n=", player_count, ")")), 
            hjust = -0.1, size = 3, fontface = "bold") +
  scale_fill_gradient2(low = "red", mid = "white", high = "darkgreen", midpoint = 0) +
  coord_flip() +
  labs(
    title = "Offensive Impact by Archetype",
    subtitle = "Average O-RAPM (Higher = Better Offensive Impact)",
    x = "Offensive Archetype",
    y = "Average Offensive RAPM",
    caption = "Only archetypes with 15+ players shown"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.text.y = element_text(size = 10),
    axis.title = element_text(size = 11),
    legend.position = "none"
  )
p1
ggsave("offensive_archetype_performance.png", p1, width = 10, height = 6, dpi = 300)

# Visualization 2: Average D-RAPM by Defensive Archetype  
print("Creating Visualization 2: Defensive Archetype Performance")

defensive_performance <- combined_analysis %>%
  filter(!is.na(defensive_primary_archetype)) %>%
  group_by(defensive_primary_archetype) %>%
  summarise(
    player_count = n(),
    avg_D_RAPM = mean(`D-RAPM`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(player_count >= 15) %>%  # Only archetypes with meaningful sample size
  arrange(desc(avg_D_RAPM)) %>%
  mutate(
    archetype_clean = str_replace_all(defensive_primary_archetype, "_", " "),
    archetype_clean = fct_reorder(archetype_clean, avg_D_RAPM)
  )

p2 <- defensive_performance %>%
  ggplot(aes(x = archetype_clean, y = avg_D_RAPM, fill = avg_D_RAPM)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(avg_D_RAPM, 2), "\n(n=", player_count, ")")), 
            hjust = -0.1, size = 3, fontface = "bold") +
  scale_fill_gradient2(low = "red", mid = "white", high = "darkblue", midpoint = 0) +
  coord_flip() +
  labs(
    title = "Defensive Impact by Archetype",
    subtitle = "Average D-RAPM (Higher = Better Defensive Impact)",
    x = "Defensive Archetype", 
    y = "Average Defensive RAPM",
    caption = "Only archetypes with 15+ players shown"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.text.y = element_text(size = 10),
    axis.title = element_text(size = 11),
    legend.position = "none"
  )
p2
ggsave("defensive_archetype_performance.png", p2, width = 10, height = 6, dpi = 300)

# Visualization 3: RAPM vs SPM Scatter Plot (All Players)
print("Creating Visualization 3: RAPM vs SPM Correlation")

# Calculate correlation
correlation <- cor(combined_analysis$RAPM, combined_analysis$SPM, use = "complete.obs")
r_squared <- correlation^2

p3 <- combined_analysis %>%
  ggplot(aes(x = RAPM, y = SPM)) +
  geom_point(alpha = 0.5, size = 1.2, color = "steelblue") +
  geom_smooth(method = "lm", color = "red", linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black", alpha = 0.5) +
  labs(
    title = "Box Score Prediction vs Actual Impact",
    subtitle = paste0("SPM (Box Score) vs RAPM (Actual) | Correlation: ", round(correlation, 3), 
                     " | R² = ", round(r_squared, 3)),
    x = "RAPM (Actual Impact from Play-by-Play)",
    y = "SPM (Predicted Impact from Box Score)",
    caption = "Perfect prediction would follow diagonal line | Red line = actual relationship"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 11)
  )
p3
ggsave("rapm_vs_spm_correlation.png", p3, width = 10, height = 7, dpi = 300)

# Visualization 4: Top vs Bottom Performers by Combined Archetype
print("Creating Visualization 4: Best vs Worst Combined Archetypes")

combined_archetype_performance <- combined_analysis %>%
  # Filter out "OFF_ONLY:" and "DEF_ONLY:" archetypes
  filter(
    !str_detect(combined_primary_archetype, "OFF_ONLY:"),
    !str_detect(combined_primary_archetype, "DEF_ONLY:")
  ) %>%
  group_by(combined_primary_archetype) %>%
  summarise(
    player_count = n(),
    avg_RAPM = mean(RAPM, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(player_count >= 8) %>%  # Archetypes with decent sample size
  arrange(desc(avg_RAPM)) %>%
  mutate(
    rank = row_number(),
    category = case_when(
      rank <= 5 ~ "Top 5",
      rank > n() - 5 ~ "Bottom 5", 
      TRUE ~ "Middle"
    )
  ) %>%
  filter(category != "Middle") %>%
  mutate(
    archetype_short = str_wrap(str_replace_all(combined_primary_archetype, "_", " "), width = 25),
    archetype_short = fct_reorder(archetype_short, avg_RAPM)
  )

p4 <- combined_archetype_performance %>%
  ggplot(aes(x = archetype_short, y = avg_RAPM, fill = category)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(avg_RAPM, 2), "\n(n=", player_count, ")")), 
            hjust = ifelse(combined_archetype_performance$avg_RAPM > 0, -0.1, 1.1), 
            size = 3, fontface = "bold") +
  scale_fill_manual(values = c("Top 5" = "darkgreen", "Bottom 5" = "darkred")) +
  coord_flip() +
  labs(
    title = "Best vs Worst Combined Archetypes",
    subtitle = "Average RAPM for Top 5 and Bottom 5 performing archetype combinations",
    x = "Combined Archetype (Offense + Defense)",
    y = "Average RAPM",
    fill = "Performance Tier"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.text.y = element_text(size = 9),
    axis.title = element_text(size = 11),
    legend.position = "bottom"
  )
p4
ggsave("best_vs_worst_archetypes.png", p4, width = 12, height = 8, dpi = 300)

# Summary table for easy reference
print("Creating Summary Table")

summary_results <- tibble(
  Category = c("Best Offensive Archetype", "Worst Offensive Archetype", 
               "Best Defensive Archetype", "Worst Defensive Archetype",
               "SPM-RAPM Correlation", "Players Analyzed"),
  Value = c(
    paste0(offensive_performance$offensive_primary_archetype[1], " (+", 
           round(offensive_performance$avg_O_RAPM[1], 2), ")"),
    paste0(tail(offensive_performance$offensive_primary_archetype, 1), " (", 
           round(tail(offensive_performance$avg_O_RAPM, 1), 2), ")"),
    paste0(defensive_performance$defensive_primary_archetype[1], " (+", 
           round(defensive_performance$avg_D_RAPM[1], 2), ")"),
    paste0(tail(defensive_performance$defensive_primary_archetype, 1), " (", 
           round(tail(defensive_performance$avg_D_RAPM, 1), 2), ")"),
    paste0("r = ", round(correlation, 3), " (R² = ", round(r_squared, 3), ")"),
    nrow(combined_analysis)
  )
)

write_csv(summary_results, "simple_archetype_summary.csv")

print("\nSimple Visualization Results:")
print("============================")
print("4 clean visualizations created:")
print("1. offensive_archetype_performance.png")
print("2. defensive_archetype_performance.png") 
print("3. rapm_vs_spm_correlation.png")
print("4. best_vs_worst_archetypes.png")
print("\nSummary table: simple_archetype_summary.csv")

print("\n=== KEY TAKEAWAYS ===")
print(paste0("Best offensive archetype: ", offensive_performance$offensive_primary_archetype[1], 
             " (", round(offensive_performance$avg_O_RAPM[1], 2), " O-RAPM)"))
print(paste0("Best defensive archetype: ", defensive_performance$defensive_primary_archetype[1], 
             " (", round(defensive_performance$avg_D_RAPM[1], 2), " D-RAPM)"))
print(paste0("SPM explains ", round(100 * r_squared, 1), "% of RAPM variance"))
print("Visualizations show clear differences between player types!")