library(tidyverse)
library(ggplot2)

print("Year-over-Year Correlation Analysis: 2023-24 vs 2024-25")
print("======================================================")

# Read in both seasons' data
print("Loading data from both seasons...")
rapm_2023_24 <- read_csv("../outputs/college_basketball_RAPM_23_24_season.csv", show_col_types = FALSE)
rapm_2024_25 <- read_csv("../outputs/college_basketball_RAPM_2024.csv", show_col_types = FALSE)
spm_2023_24 <- read_csv("college_basketball_SPM_23_24_season.csv", show_col_types = FALSE)
spm_2024_25 <- read_csv("college_basketball_SPM_2025.csv", show_col_types = FALSE)

print(paste0("2023-24 RAPM players: ", nrow(rapm_2023_24)))
print(paste0("2024-25 RAPM players: ", nrow(rapm_2024_25)))
print(paste0("2023-24 SPM players: ", nrow(spm_2023_24)))
print(paste0("2024-25 SPM players: ", nrow(spm_2024_25)))

# Find players who appear in both seasons for RAPM
print("\nFinding players who appear in both seasons...")
rapm_yoy <- rapm_2023_24 %>%
  select(player_id, player_name = Player, team_name = Team, 
         RAPM_2023_24 = RAPM, O_RAPM_2023_24 = O_RAPM, D_RAPM_2023_24 = D_RAPM,
         Possessions_2023_24 = Possessions) %>%
  inner_join(
    rapm_2024_25 %>%
      select(player_id, 
             RAPM_2024_25 = RAPM, O_RAPM_2024_25 = O_RAPM, D_RAPM_2024_25 = D_RAPM,
             Possessions_2024_25 = Possessions, team_name_2025 = Team),
    by = "player_id"
  )

print(paste0("Players with RAPM in both seasons: ", nrow(rapm_yoy)))

# Find players who appear in both seasons for SPM
spm_yoy <- spm_2023_24 %>%
  select(player_id, player_name, team_name,
         SPM_2023_24 = SPM, RAPM_2023_24 = RAPM) %>%
  inner_join(
    spm_2024_25 %>%
      select(player_id,
             SPM_2024_25 = SPM, RAPM_2024_25 = RAPM, team_name_2025 = team_name),
    by = "player_id"
  )

print(paste0("Players with SPM in both seasons: ", nrow(spm_yoy)))

# Calculate correlations for RAPM
print("\n=== RAPM YEAR-OVER-YEAR CORRELATIONS ===")
rapm_corr <- cor(rapm_yoy$RAPM_2023_24, rapm_yoy$RAPM_2024_25, use = "complete.obs")
o_rapm_corr <- cor(rapm_yoy$O_RAPM_2023_24, rapm_yoy$O_RAPM_2024_25, use = "complete.obs")
d_rapm_corr <- cor(rapm_yoy$D_RAPM_2023_24, rapm_yoy$D_RAPM_2024_25, use = "complete.obs")

print(paste0("Overall RAPM correlation: ", round(rapm_corr, 3), " (R² = ", round(rapm_corr^2, 3), ")"))
print(paste0("Offensive RAPM correlation: ", round(o_rapm_corr, 3), " (R² = ", round(o_rapm_corr^2, 3), ")"))
print(paste0("Defensive RAPM correlation: ", round(d_rapm_corr, 3), " (R² = ", round(d_rapm_corr^2, 3), ")"))

# Calculate correlations for SPM
print("\n=== SPM YEAR-OVER-YEAR CORRELATIONS ===")
spm_corr <- cor(spm_yoy$SPM_2023_24, spm_yoy$SPM_2024_25, use = "complete.obs")
spm_rapm_2023_corr <- cor(spm_yoy$RAPM_2023_24, spm_yoy$RAPM_2024_25, use = "complete.obs")

print(paste0("SPM correlation: ", round(spm_corr, 3), " (R² = ", round(spm_corr^2, 3), ")"))
print(paste0("RAPM correlation (from SPM datasets): ", round(spm_rapm_2023_corr, 3), " (R² = ", round(spm_rapm_2023_corr^2, 3), ")"))

# Create visualizations
print("\nCreating visualizations...")

# RAPM YoY correlation plot
yoy_p1 <- rapm_yoy %>%
  ggplot(aes(x = RAPM_2023_24, y = RAPM_2024_25)) +
  geom_point(alpha = 0.6, size = 1.5, color = "steelblue") +
  geom_smooth(method = "lm", color = "red", linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", alpha = 0.5) +
  labs(
    title = "RAPM Year-over-Year Correlation",
    subtitle = paste0("2023-24 vs 2024-25 | r = ", round(rapm_corr, 3), " | R² = ", round(rapm_corr^2, 3), " | n = ", nrow(rapm_yoy)),
    x = "2023-24 RAPM",
    y = "2024-25 RAPM",
    caption = "Dashed line = perfect correlation | Red line = actual relationship"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11)
  )
yoy_p1
ggsave("rapm_year_over_year_correlation.png", yoy_p1, width = 10, height = 8, dpi = 300)

# SPM YoY correlation plot
yoy_p2 <- spm_yoy %>%
  ggplot(aes(x = SPM_2023_24, y = SPM_2024_25)) +
  geom_point(alpha = 0.6, size = 1.5, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red", linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", alpha = 0.5) +
  labs(
    title = "SPM Year-over-Year Correlation", 
    subtitle = paste0("2023-24 vs 2024-25 | r = ", round(spm_corr, 3), " | R² = ", round(spm_corr^2, 3), " | n = ", nrow(spm_yoy)),
    x = "2023-24 SPM",
    y = "2024-25 SPM",
    caption = "Dashed line = perfect correlation | Red line = actual relationship"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11)
  )
yoy_p2
ggsave("spm_year_over_year_correlation.png", yoy_p2, width = 10, height = 8, dpi = 300)

# Combined offensive vs defensive RAPM plot
yoy_p3_o <- rapm_yoy %>%
  filter(!is.na(O_RAPM_2023_24), !is.na(O_RAPM_2024_25)) %>%
  ggplot(aes(x = O_RAPM_2023_24, y = O_RAPM_2024_25)) +
  geom_point(alpha = 0.6, size = 1.5, color = "red") +
  geom_smooth(method = "lm", linewidth = 1, color = "darkred") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", alpha = 0.5, color = "black") +
  labs(
    title = "Offensive RAPM Year-over-Year Correlation",
    subtitle = paste0("r = ", round(o_rapm_corr, 3), " | R² = ", round(o_rapm_corr^2, 3)),
    x = "2023-24 O-RAPM",
    y = "2024-25 O-RAPM"
  ) +
  theme_minimal()

yoy_p3_d <- rapm_yoy %>%
  filter(!is.na(D_RAPM_2023_24), !is.na(D_RAPM_2024_25)) %>%
  ggplot(aes(x = D_RAPM_2023_24, y = D_RAPM_2024_25)) +
  geom_point(alpha = 0.6, size = 1.5, color = "blue") +
  geom_smooth(method = "lm", linewidth = 1, color = "darkblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", alpha = 0.5, color = "black") +
  labs(
    title = "Defensive RAPM Year-over-Year Correlation", 
    subtitle = paste0("r = ", round(d_rapm_corr, 3), " | R² = ", round(d_rapm_corr^2, 3)),
    x = "2023-24 D-RAPM",
    y = "2024-25 D-RAPM"
  ) +
  theme_minimal()

yoy_p3_o
yoy_p3_d
ggsave("rapm_offense_yoy_correlation.png", yoy_p3_o, width = 10, height = 8, dpi = 300)
ggsave("rapm_defense_yoy_correlation.png", yoy_p3_d, width = 10, height = 8, dpi = 300)

# Show most improved and most declined players
print("\n=== MOST IMPROVED PLAYERS (RAPM) ===")
most_improved_rapm <- rapm_yoy %>%
  mutate(
    RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  ) %>%
  arrange(desc(RAPM_improvement)) %>%
  head(15) %>%
  select(player_name, team_name, team_name_2025, team_change, 
         RAPM_2023_24, RAPM_2024_25, RAPM_improvement) %>%
  mutate(
    RAPM_2023_24 = round(RAPM_2023_24, 2),
    RAPM_2024_25 = round(RAPM_2024_25, 2),
    RAPM_improvement = round(RAPM_improvement, 2)
  )

print(most_improved_rapm)

print("\n=== MOST DECLINED PLAYERS (RAPM) ===")
most_declined_rapm <- rapm_yoy %>%
  mutate(
    RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  ) %>%
  arrange(RAPM_improvement) %>%
  head(15) %>%
  select(player_name, team_name, team_name_2025, team_change,
         RAPM_2023_24, RAPM_2024_25, RAPM_improvement) %>%
  mutate(
    RAPM_2023_24 = round(RAPM_2023_24, 2),
    RAPM_2024_25 = round(RAPM_2024_25, 2),
    RAPM_improvement = round(RAPM_improvement, 2)
  )

print(most_declined_rapm)

# Show most improved and most declined players for SPM
print("\n=== MOST IMPROVED PLAYERS (SPM) ===")
most_improved_spm <- spm_yoy %>%
  mutate(
    SPM_improvement = SPM_2024_25 - SPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  ) %>%
  arrange(desc(SPM_improvement)) %>%
  head(15) %>%
  select(player_name, team_name, team_name_2025, team_change,
         SPM_2023_24, SPM_2024_25, SPM_improvement) %>%
  mutate(
    SPM_2023_24 = round(SPM_2023_24, 2),
    SPM_2024_25 = round(SPM_2024_25, 2),
    SPM_improvement = round(SPM_improvement, 2)
  )

print(most_improved_spm)

print("\n=== MOST DECLINED PLAYERS (SPM) ===")
most_declined_spm <- spm_yoy %>%
  mutate(
    SPM_improvement = SPM_2024_25 - SPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  ) %>%
  arrange(SPM_improvement) %>%
  head(15) %>%
  select(player_name, team_name, team_name_2025, team_change,
         SPM_2023_24, SPM_2024_25, SPM_improvement) %>%
  mutate(
    SPM_2023_24 = round(SPM_2023_24, 2),
    SPM_2024_25 = round(SPM_2024_25, 2),
    SPM_improvement = round(SPM_improvement, 2)
  )

print(most_declined_spm)

# Save results
write_csv(rapm_yoy %>%
            mutate(
              RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
              O_RAPM_improvement = O_RAPM_2024_25 - O_RAPM_2023_24,
              D_RAPM_improvement = D_RAPM_2024_25 - D_RAPM_2023_24,
              team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
            ) %>%
            arrange(desc(RAPM_improvement)), 
          "rapm_year_over_year_comparison.csv")

write_csv(spm_yoy %>%
            mutate(
              SPM_improvement = SPM_2024_25 - SPM_2023_24,
              RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
              team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
            ) %>%
            arrange(desc(SPM_improvement)),
          "spm_year_over_year_comparison.csv")

# Summary statistics
print("\n=== SUMMARY STATISTICS ===")
print(paste0("Players in both RAPM datasets: ", nrow(rapm_yoy)))
print(paste0("Players in both SPM datasets: ", nrow(spm_yoy)))
print(paste0("RAPM year-over-year correlation: ", round(rapm_corr, 3)))
print(paste0("SPM year-over-year correlation: ", round(spm_corr, 3)))
print(paste0("Offensive RAPM correlation: ", round(o_rapm_corr, 3)))
print(paste0("Defensive RAPM correlation: ", round(d_rapm_corr, 3)))

print("\nFiles created:")
print("- rapm_year_over_year_correlation.png")
print("- spm_year_over_year_correlation.png") 
print("- rapm_offense_yoy_correlation.png")
print("- rapm_defense_yoy_correlation.png")
print("- rapm_year_over_year_comparison.csv")
print("- spm_year_over_year_comparison.csv")

# Transfer vs Returning Player Analysis
print("\n=== TRANSFER VS RETURNING PLAYER ANALYSIS ===")

# RAPM Transfer Analysis
rapm_transfer_analysis <- rapm_yoy %>%
  mutate(
    RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
    O_RAPM_improvement = O_RAPM_2024_25 - O_RAPM_2023_24,
    D_RAPM_improvement = D_RAPM_2024_25 - D_RAPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  ) %>%
  group_by(team_change) %>%
  summarise(
    players = n(),
    avg_rapm_change = mean(RAPM_improvement, na.rm = TRUE),
    median_rapm_change = median(RAPM_improvement, na.rm = TRUE),
    avg_o_rapm_change = mean(O_RAPM_improvement, na.rm = TRUE),
    avg_d_rapm_change = mean(D_RAPM_improvement, na.rm = TRUE),
    sd_rapm_change = sd(RAPM_improvement, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric) & !players, ~round(.x, 3)))

print("RAPM Changes by Transfer Status:")
print(rapm_transfer_analysis)

# SPM Transfer Analysis
spm_transfer_analysis <- spm_yoy %>%
  mutate(
    SPM_improvement = SPM_2024_25 - SPM_2023_24,
    RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  ) %>%
  group_by(team_change) %>%
  summarise(
    players = n(),
    avg_spm_change = mean(SPM_improvement, na.rm = TRUE),
    median_spm_change = median(SPM_improvement, na.rm = TRUE),
    avg_rapm_change = mean(RAPM_improvement, na.rm = TRUE),
    sd_spm_change = sd(SPM_improvement, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric) & !players, ~round(.x, 3)))

print("\nSPM Changes by Transfer Status:")
print(spm_transfer_analysis)

# Statistical significance test
print("\n=== STATISTICAL TESTS ===")

# T-tests for RAPM changes
rapm_transfers <- rapm_yoy %>%
  mutate(
    RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
    team_change = ifelse(team_name != team_name_2025, "Transfer", "Returning")
  )

transfer_rapm <- rapm_transfers %>% filter(team_change == "Transfer") %>% pull(RAPM_improvement)
returning_rapm <- rapm_transfers %>% filter(team_change == "Returning") %>% pull(RAPM_improvement)

rapm_ttest <- t.test(transfer_rapm, returning_rapm)
print(paste0("RAPM Change T-test p-value: ", round(rapm_ttest$p.value, 4)))
print(paste0("Transfer players avg change: ", round(mean(transfer_rapm, na.rm = TRUE), 3)))
print(paste0("Returning players avg change: ", round(mean(returning_rapm, na.rm = TRUE), 3)))

# Now let's try to define "transfer up" vs "transfer down"
# We can use team average RAPM as a proxy for program strength
print("\n=== TRANSFER DIRECTION ANALYSIS ===")

# Calculate team strength based on average RAPM of qualified players
team_strength_2023 <- rapm_yoy %>%
  group_by(team_name) %>%
  summarise(
    players_2023 = n(),
    avg_team_rapm_2023 = mean(RAPM_2023_24, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(players_2023 >= 3)  # Only teams with 3+ players in our dataset

team_strength_2025 <- rapm_yoy %>%
  group_by(team_name_2025) %>%
  summarise(
    players_2025 = n(),
    avg_team_rapm_2025 = mean(RAPM_2024_25, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(players_2025 >= 3)

# Analyze transfer direction
transfer_direction_analysis <- rapm_yoy %>%
  filter(team_name != team_name_2025) %>%  # Only transfers
  left_join(team_strength_2023, by = "team_name") %>%
  left_join(team_strength_2025, by = "team_name_2025") %>%
  filter(!is.na(avg_team_rapm_2023), !is.na(avg_team_rapm_2025)) %>%
  mutate(
    RAPM_improvement = RAPM_2024_25 - RAPM_2023_24,
    team_strength_change = avg_team_rapm_2025 - avg_team_rapm_2023,
    transfer_direction = case_when(
      team_strength_change > 0.5 ~ "Transfer Up",
      team_strength_change < -0.5 ~ "Transfer Down", 
      TRUE ~ "Lateral Transfer"
    )
  )

transfer_direction_summary <- transfer_direction_analysis %>%
  group_by(transfer_direction) %>%
  summarise(
    players = n(),
    avg_rapm_improvement = mean(RAPM_improvement, na.rm = TRUE),
    median_rapm_improvement = median(RAPM_improvement, na.rm = TRUE),
    avg_team_strength_change = mean(team_strength_change, na.rm = TRUE),
    sd_rapm_improvement = sd(RAPM_improvement, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric) & !players, ~round(.x, 3)))

print("Transfer Direction Analysis (based on team strength):")
print(transfer_direction_summary)

# Show some examples
print("\n=== TRANSFER UP EXAMPLES ===")
transfer_up_examples <- transfer_direction_analysis %>%
  filter(transfer_direction == "Transfer Up") %>%
  arrange(desc(RAPM_improvement)) %>%
  head(10) %>%
  select(player_name, team_name, team_name_2025, RAPM_2023_24, RAPM_2024_25, RAPM_improvement, team_strength_change) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))

print(transfer_up_examples)

print("\n=== TRANSFER DOWN EXAMPLES ===")
transfer_down_examples <- transfer_direction_analysis %>%
  filter(transfer_direction == "Transfer Down") %>%
  arrange(desc(RAPM_improvement)) %>%
  head(10) %>%
  select(player_name, team_name, team_name_2025, RAPM_2023_24, RAPM_2024_25, RAPM_improvement, team_strength_change) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))

print(transfer_down_examples)

# Alternative approach: Using team win percentage or some other metric
# For now, let's stick with RAPM-based team strength

print("\nYear-over-year correlation analysis complete!")