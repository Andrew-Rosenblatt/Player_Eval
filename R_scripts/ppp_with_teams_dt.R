# MEMORY-EFFICIENT PPP ANALYSIS WITH TEAM TRACKING - DATA.TABLE VERSION
# ======================================================================
# Single pass through all games, tracking both overall and team-level PPP

library(data.table)

cat("Loading data...\n")
load("../pbp24_processed.RData")

# Convert to data.table
pbp24 <- as.data.table(pbp24)
setkey(pbp24, plays.game_id, plays.play_id)

# Load team info for team names
if(file.exists("../data/team_info_table.csv")) {
  team_info <- fread("../data/team_info_table.csv")
  # Rename columns to match our data
  setnames(team_info, "teamId", "team_id")
  setnames(team_info, "espnTeamName", "team_name")
  setkey(team_info, team_id)
  cat("Loaded team_info_table.csv with", nrow(team_info), "teams\n")
} else {
  cat("Warning: team_info_table.csv not found, will use team_id only\n")
  team_info <- NULL
}

total_games <- length(unique(pbp24$plays.game_id))
cat("Processing", format(total_games, big.mark = ","), "games with team tracking\n")

# Initialize aggregation results using data.table
overall_possession_totals <- data.table(
  possession_start_description = character(),
  possessions = integer()
)

overall_points_totals <- data.table(
  possession_starting_action = character(),
  total_points = integer(),
  scoring_plays = integer()
)

team_possession_totals <- data.table(
  team_id = integer(),
  possession_start_description = character(),
  possessions = integer()
)

team_points_totals <- data.table(
  team_id = integer(),
  possession_starting_action = character(),
  total_points = integer(),
  scoring_plays = integer()
)

# Efficient functions using data.table
detect_turnover_type_game <- function(turnover_play_id, game_data) {
  turnover_event <- game_data[plays.play_id == turnover_play_id]
  if(nrow(turnover_event) == 0) return("Dead_Ball")

  parent_id <- turnover_event$plays.parent_play_id[1]
  if(is.na(parent_id)) return("Dead_Ball")

  has_steal <- any(game_data[plays.parent_play_id == parent_id & plays.action_type == "steal", .N] > 0, na.rm = TRUE)

  return(ifelse(has_steal, "Live_Ball", "Dead_Ball"))
}

detect_dreb_source_game <- function(dreb_play_id, game_data) {
  dreb_event <- game_data[plays.play_id == dreb_play_id]
  if(nrow(dreb_event) == 0) return("Unknown")

  parent_id <- dreb_event$plays.parent_play_id[1]
  if(is.na(parent_id)) return("Unknown")

  missed_shot <- game_data[plays.parent_play_id == parent_id &
                          plays.action_type %in% c("2pt", "3pt", "freethrow") &
                          plays.made == FALSE][1]

  if (nrow(missed_shot) > 0 && !is.na(missed_shot$plays.action_type)) {
    return(missed_shot$plays.action_type)
  } else {
    return("Unknown")
  }
}

# FULL DATASET ANALYSIS
all_games <- unique(pbp24$plays.game_id)
games_list <- all_games  # Full dataset
start_time <- Sys.time()

cat("Processing full dataset:", length(games_list), "games\n")

for (game_num in 1:length(games_list)) {
  game_id <- games_list[game_num]

  # Progress every 50 games for better tracking
  if (game_num %% 50 == 0) {
    elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
    rate <- game_num / elapsed
    remaining_time <- (length(games_list) - game_num) / rate
    cat(sprintf("Game %d/%d (%.1f%%) - %.1f min elapsed, %.1f min remaining [%.1f games/min]\n",
                game_num, length(games_list), 100*game_num/length(games_list),
                elapsed, remaining_time, rate))
    gc(verbose = FALSE)
  }

  # Get this game's data
  game_data <- pbp24[plays.game_id == game_id][order(plays.play_id)]

  if(nrow(game_data) == 0) next

  # Enhanced possession detection using data.table
  game_data[, `:=`(
    is_made_shot = (plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE),
    is_made_ft = (plays.action_type == "freethrow" & plays.made == TRUE),
    is_turnover = (plays.action_type == "turnover"),
    is_dreb = (plays.action_type == "dreb")
  )]

  game_data[, `:=`(
    next_play_id = shift(plays.play_id, type = "lead"),
    next_team_id = shift(plays.team_id, type = "lead"),
    next_action = shift(plays.action_type, type = "lead")
  )]

  game_data[, is_non_final_ft := (is_made_ft &
                                  !is.na(next_play_id) &
                                  next_play_id == plays.play_id + 1 &
                                  next_team_id == plays.team_id &
                                  next_action == "freethrow")]

  game_data[, `:=`(
    is_possession_change = (is_made_shot | is_made_ft | is_turnover | is_dreb),
    is_final_possession_change = (is_made_shot | is_made_ft | is_turnover | is_dreb) & !is_non_final_ft
  )]

  # Create possession start descriptions
  game_data[, possession_start_description := fcase(
    !is_final_possession_change, NA_character_,
    is_made_shot, paste0("After_Made_", plays.action_type),
    is_made_ft & !is_non_final_ft, "After_Made_FT",
    is_turnover, paste0("After_", sapply(plays.play_id, function(x) detect_turnover_type_game(x, game_data)), "_Turnover"),
    is_dreb, paste0("After_DREB_from_", sapply(plays.play_id, function(x) detect_dreb_source_game(x, game_data)), "_Miss"),
    default = "Unknown"
  )]

  game_data[, next_possession_type := fifelse(is_final_possession_change, possession_start_description, NA_character_)]
  game_data[, possession_starting_action := shift(next_possession_type, fill = "Game_Start")]

  # Fill down possession_starting_action for character data
  for(i in 2:nrow(game_data)) {
    if(is.na(game_data$possession_starting_action[i])) {
      game_data$possession_starting_action[i] <- game_data$possession_starting_action[i-1]
    }
  }

  # Determine which team gets each possession
  game_data[, possession_team := fcase(
    # Made shots -> other team gets possession
    is_final_possession_change & plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE, {
      opponent_teams <- unique(game_data[!is.na(plays.team_id) & plays.team_id != .BY$plays.team_id, plays.team_id])
      if(length(opponent_teams) > 0) opponent_teams[1] else NA_integer_
    },
    # Made FTs -> other team gets possession
    is_final_possession_change & plays.action_type == "freethrow" & plays.made == TRUE, {
      opponent_teams <- unique(game_data[!is.na(plays.team_id) & plays.team_id != .BY$plays.team_id, plays.team_id])
      if(length(opponent_teams) > 0) opponent_teams[1] else NA_integer_
    },
    # Turnovers -> other team gets possession
    is_final_possession_change & plays.action_type == "turnover", {
      opponent_teams <- unique(game_data[!is.na(plays.team_id) & plays.team_id != .BY$plays.team_id, plays.team_id])
      if(length(opponent_teams) > 0) opponent_teams[1] else NA_integer_
    },
    # DREBs -> rebounding team gets possession
    is_final_possession_change & plays.action_type == "dreb", plays.team_id,
    default = NA_integer_
  ), by = plays.team_id]

  # Simpler approach - get opponent team once for the whole game
  all_teams <- unique(game_data[!is.na(plays.team_id), plays.team_id])
  if(length(all_teams) == 2) {
    team1 <- all_teams[1]
    team2 <- all_teams[2]

    game_data[, possession_team := fcase(
      is_final_possession_change & plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE & plays.team_id == team1, team2,
      is_final_possession_change & plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE & plays.team_id == team2, team1,
      is_final_possession_change & plays.action_type == "freethrow" & plays.made == TRUE & plays.team_id == team1, team2,
      is_final_possession_change & plays.action_type == "freethrow" & plays.made == TRUE & plays.team_id == team2, team1,
      is_final_possession_change & plays.action_type == "turnover" & plays.team_id == team1, team2,
      is_final_possession_change & plays.action_type == "turnover" & plays.team_id == team2, team1,
      is_final_possession_change & plays.action_type == "dreb", plays.team_id,
      default = NA_integer_
    )]
  }

  # OVERALL aggregation
  game_possessions <- game_data[is_final_possession_change == TRUE & !is.na(possession_start_description),
                               .(possessions = .N), by = possession_start_description]

  game_points <- game_data[!is.na(possession_starting_action) &
                          ((plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE) |
                           (plays.action_type == "freethrow" & plays.made == TRUE))]

  game_points[, points := fcase(
    plays.action_type == "2pt" & plays.made == TRUE, 2L,
    plays.action_type == "3pt" & plays.made == TRUE, 3L,
    plays.action_type == "freethrow" & plays.made == TRUE, 1L,
    default = 0L
  )]

  game_points <- game_points[, .(total_points = sum(points), scoring_plays = .N), by = possession_starting_action]

  # TEAM-LEVEL aggregation
  game_team_possessions <- game_data[is_final_possession_change == TRUE &
                                    !is.na(possession_start_description) &
                                    !is.na(possession_team),
                                    .(possessions = .N),
                                    by = .(team_id = possession_team, possession_start_description)]

  game_team_points <- game_data[!is.na(possession_starting_action) &
                               !is.na(plays.team_id) &
                               ((plays.action_type %in% c("2pt", "3pt") & plays.made == TRUE) |
                                (plays.action_type == "freethrow" & plays.made == TRUE))]

  game_team_points[, points := fcase(
    plays.action_type == "2pt" & plays.made == TRUE, 2L,
    plays.action_type == "3pt" & plays.made == TRUE, 3L,
    plays.action_type == "freethrow" & plays.made == TRUE, 1L,
    default = 0L
  )]

  game_team_points <- game_team_points[, .(total_points = sum(points), scoring_plays = .N),
                                      by = .(team_id = plays.team_id, possession_starting_action)]

  # Aggregate into running totals - OVERALL
  if(nrow(game_possessions) > 0) {
    overall_possession_totals <- rbindlist(list(overall_possession_totals, game_possessions))
    overall_possession_totals <- overall_possession_totals[, .(possessions = sum(possessions)),
                                                          by = possession_start_description]
  }

  if(nrow(game_points) > 0) {
    overall_points_totals <- rbindlist(list(overall_points_totals, game_points))
    overall_points_totals <- overall_points_totals[, .(total_points = sum(total_points),
                                                       scoring_plays = sum(scoring_plays)),
                                                   by = possession_starting_action]
  }

  # Aggregate into running totals - TEAMS
  if(nrow(game_team_possessions) > 0) {
    team_possession_totals <- rbindlist(list(team_possession_totals, game_team_possessions))
    team_possession_totals <- team_possession_totals[, .(possessions = sum(possessions)),
                                                    by = .(team_id, possession_start_description)]
  }

  if(nrow(game_team_points) > 0) {
    team_points_totals <- rbindlist(list(team_points_totals, game_team_points))
    team_points_totals <- team_points_totals[, .(total_points = sum(total_points),
                                                scoring_plays = sum(scoring_plays)),
                                            by = .(team_id, possession_starting_action)]
  }
}

# Final calculations
cat("\n=== Calculating final results ===\n")

# Overall PPP
setkey(overall_possession_totals, possession_start_description)
setkey(overall_points_totals, possession_starting_action)

overall_ppp <- merge(overall_possession_totals, overall_points_totals,
                    by.x = "possession_start_description", by.y = "possession_starting_action",
                    all.x = TRUE)

overall_ppp[is.na(total_points), total_points := 0L]
overall_ppp[is.na(scoring_plays), scoring_plays := 0L]
overall_ppp[, ppp := round(total_points / possessions, 3)]
setorder(overall_ppp, -ppp)

# Team-level PPP
setkey(team_possession_totals, team_id, possession_start_description)
setkey(team_points_totals, team_id, possession_starting_action)

team_ppp <- merge(team_possession_totals, team_points_totals,
                 by.x = c("team_id", "possession_start_description"),
                 by.y = c("team_id", "possession_starting_action"),
                 all.x = TRUE)

team_ppp[is.na(total_points), total_points := 0L]
team_ppp[is.na(scoring_plays), scoring_plays := 0L]
team_ppp[, ppp := round(total_points / possessions, 3)]

# Add team names if available
if(!is.null(team_info)) {
  team_ppp <- merge(team_ppp, team_info[, .(team_id, team_name)], by = "team_id", all.x = TRUE)
  team_ppp <- team_ppp[, .(team_id, team_name, possession_start_description, ppp, possessions, total_points, scoring_plays)]
} else {
  team_ppp <- team_ppp[, .(team_id, possession_start_description, ppp, possessions, total_points, scoring_plays)]
}

setorder(team_ppp, team_id, -ppp)

# Results and export
total_points <- sum(overall_ppp$total_points)
total_possessions <- sum(overall_ppp$possessions)

cat("\n=== FULL DATASET RESULTS ===\n")
cat("Total points:", format(total_points, big.mark = ","), "\n")
cat("Total possessions:", format(total_possessions, big.mark = ","), "\n")
cat("Overall PPP:", round(total_points / total_possessions, 3), "\n")
cat("Teams analyzed:", length(unique(team_ppp$team_id)), "\n\n")

cat("=== OVERALL PPP BY POSSESSION TYPE ===\n")
print(overall_ppp)

cat("\n=== TEAM PPP BREAKDOWN ===\n")
cat("Possession types tracked for teams:", length(unique(team_ppp$possession_start_description)), "\n")
cat("Unique possession types:\n")
print(unique(team_ppp$possession_start_description))

cat("\n=== FULL TEAM RESULTS ===\n")
print(team_ppp)

# Export both datasets
fwrite(overall_ppp, "overall_ppp_summary.csv")
fwrite(team_ppp, "team_ppp_by_possession_type.csv")

elapsed_total <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
cat(sprintf("\n✅ Analysis complete in %.1f minutes!\n", elapsed_total))
cat("Files saved:\n")
cat("- overall_ppp_summary.csv (overall season results)\n")
cat("- team_ppp_by_possession_type.csv (team breakdown in your desired format)\n")