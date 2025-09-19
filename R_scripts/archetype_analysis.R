library(tidyverse)

cat("Loading data files...\n")
pbp_data <- read_csv("../outputs/pbp24_plays_with_lineups_FULL.csv")
player_info <- read_csv("../data/player_info_table.csv")
load("../pbp24_processed.RData")
archetype_data <- read_csv("../data/combined_player_archetypes.csv")

cat("Joining data...\n")
pbp_joined <- pbp24 %>%
  left_join(pbp_data, 
            by = c("plays.game_id", "plays.play_id", "plays.team_id", 
                   "plays.player_id", "plays.period", "plays.minutes", 
                   "plays.seconds", "plays.action_type", "plays.made"),
            relationship = "many-to-many")

pick_roll_plays <- pbp_joined %>% filter(pick_and_roll == TRUE)

# Sample for comprehensive analysis
set.seed(42)
sample_pnr <- pick_roll_plays %>%
  filter(!is.na(plays.made)) %>%
  sample_n(min(20000, nrow(.)))

cat("Sample size:", nrow(sample_pnr), "pick and roll plays\n")

# Quick analysis function
quick_archetype_test <- function(data, arch_name, is_off = TRUE) {
  arch_col <- ifelse(is_off, "offensive_primary_archetype", "defensive_primary_archetype")
  
  # Join archetype data for key positions
  arch_data <- data %>%
    left_join(archetype_data %>% 
              select(plays.player_id, all_of(arch_col)) %>%
              rename(arch_h1 = !!arch_col), 
              by = c("home_player1_id" = "plays.player_id")) %>%
    left_join(archetype_data %>% 
              select(plays.player_id, all_of(arch_col)) %>%
              rename(arch_h2 = !!arch_col), 
              by = c("home_player2_id" = "plays.player_id")) %>%
    left_join(archetype_data %>% 
              select(plays.player_id, all_of(arch_col)) %>%
              rename(arch_a1 = !!arch_col), 
              by = c("away_player1_id" = "plays.player_id")) %>%
    left_join(archetype_data %>% 
              select(plays.player_id, all_of(arch_col)) %>%
              rename(arch_a2 = !!arch_col), 
              by = c("away_player2_id" = "plays.player_id")) %>%
    mutate(
      possession_is_home = (possession_team_id == home_team_id),
      has_archetype = if(is_off) {
        case_when(
          possession_is_home ~ (arch_h1 == arch_name | arch_h2 == arch_name),
          !possession_is_home ~ (arch_a1 == arch_name | arch_a2 == arch_name),
          TRUE ~ FALSE
        )
      } else {
        case_when(
          possession_is_home ~ (arch_a1 == arch_name | arch_a2 == arch_name),
          !possession_is_home ~ (arch_h1 == arch_name | arch_h2 == arch_name),
          TRUE ~ FALSE
        )
      }
    )
  
  # Calculate impact
  impact <- arch_data %>%
    mutate(
      points = case_when(
        plays.action_type == "3pt" & plays.made == TRUE ~ 3,
        plays.action_type == "2pt" & plays.made == TRUE ~ 2,
        TRUE ~ 0
      ),
      is_3pt = (plays.action_type == "3pt"),
      shot_zone = case_when(
        is_3pt ~ "3PT",
        shot_distance <= 5 ~ "Rim",
        shot_distance > 5 & !is_3pt ~ "Mid",
        TRUE ~ "Other"
      )
    ) %>%
    group_by(has_archetype) %>%
    summarise(
      n = n(),
      ppp = round(sum(points) / n(), 3),
      fg_pct = round(sum(plays.made) / n() * 100, 1),
      rim_rate = round(sum(shot_zone == "Rim") / n() * 100, 1),
      mid_rate = round(sum(shot_zone == "Mid") / n() * 100, 1),
      three_rate = round(sum(shot_zone == "3PT") / n() * 100, 1),
      .groups = 'drop'
    ) %>%
    filter(!is.na(has_archetype))
  
  if(nrow(impact) == 2) {
    with_arch <- impact[impact$has_archetype == TRUE, ]
    without_arch <- impact[impact$has_archetype == FALSE, ]
    
    if(nrow(with_arch) > 0 & nrow(without_arch) > 0) {
      return(data.frame(
        archetype = arch_name,
        side = ifelse(is_off, "OFF", "DEF"),
        sample_with = with_arch$n,
        sample_without = without_arch$n,
        ppp_impact = round(with_arch$ppp - without_arch$ppp, 3),
        fg_impact = round(with_arch$fg_pct - without_arch$fg_pct, 1),
        rim_impact = round(with_arch$rim_rate - without_arch$rim_rate, 1),
        mid_impact = round(with_arch$mid_rate - without_arch$mid_rate, 1),
        three_impact = round(with_arch$three_rate - without_arch$three_rate, 1)
      ))
    }
  }
  return(NULL)
}

cat("Testing offensive archetypes...\n")
off_archetypes <- c("Facilitator", "Primary_Option", "Perimeter_Shot_Creator", 
                   "Spot_Up_Shooter", "Paint_Player", "Balanced_Role_Scorer")

off_impacts <- map_dfr(off_archetypes, ~quick_archetype_test(sample_pnr, .x, TRUE))

cat("Testing defensive archetypes...\n")
def_archetypes <- c("Point_of_Attack_Defender", "Versatile_Defender", 
                   "Perimeter_Pest", "Rim_Protector", "Interior_Helper")

def_impacts <- map_dfr(def_archetypes, ~quick_archetype_test(sample_pnr, .x, FALSE))

# Combine and rank
all_impacts <- bind_rows(off_impacts, def_impacts) %>%
  mutate(abs_ppp = abs(ppp_impact), abs_rim = abs(rim_impact)) %>%
  arrange(desc(abs_ppp))

cat("\n=== TOP EFFICIENCY IMPACTS ===\n")
print(all_impacts %>% head(8))

cat("\n=== TOP SHOT SELECTION IMPACTS ===\n")
print(all_impacts %>% arrange(desc(abs_rim)) %>% head(6))

if(nrow(all_impacts) > 0) {
  top <- all_impacts[1, ]
  cat("\n🏆 MOST IMPACTFUL ARCHETYPE:\n")
  cat("  ", top$archetype, "(", top$side, ")\n")
  cat("   PPP Impact:", top$ppp_impact, "\n")  
  cat("   FG Impact:", top$fg_impact, "pp\n")
  cat("   Sample:", top$sample_with, "vs", top$sample_without, "\n")
  
  shot_top <- all_impacts %>% arrange(desc(abs_rim)) %>% slice(1)
  cat("\n🎯 BIGGEST SHOT SELECTION IMPACT:\n")
  cat("  ", shot_top$archetype, "(", shot_top$side, ")\n")
  cat("   Rim Impact:", shot_top$rim_impact, "pp\n")
  cat("   Mid Impact:", shot_top$mid_impact, "pp\n")
}

cat("\nDone!\n")
