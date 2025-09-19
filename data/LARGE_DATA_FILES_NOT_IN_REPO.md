# Large Data Files Not Included in Repository

Due to GitHub file size limitations, the following essential data files are **NOT** included in this repository but are required for some scripts to run:

## Required Large Files (stored locally):

### Play-by-Play Data:
- `pbp23_plays_with_lineups_2023_24.csv` (763MB)
  - Required by: `college_basketball_RAPM_23_24_season.R`
  - Contains 2023-24 season play-by-play with lineup data

- `pbp24_plays_with_lineups_FULL.csv` (786MB)
  - Required by: `college_basketball_RAPM.R`, `Pick and Roll Analysis.R`
  - Contains 2024-25 season play-by-play with lineup data

- `pbp24_processed.RData` (155MB)
  - Required by: `oreb_ultra_fast.R`, `ppp_vectorized.R`, `ppp_with_teams_dt.R`, `Transition Analysis.R`
  - Processed play-by-play data optimized for analysis

### Lineup Data:
- `lineup_summary_FULL.csv` (95MB)
  - Required by: `college_basketball_RAPM.R`
  - Aggregated lineup performance data

## Script Dependencies:

### Will work with included data:
- `archetype_*.R` scripts
- `college_basketball_SPM_*.R` scripts
- `simple_archetype_visuals.R`
- `year_over_year_correlation_analysis.R`

### Require large data files:
- `oreb_ultra_fast.R` → needs `pbp24_processed.RData`
- `ppp_*.R` scripts → need `pbp24_processed.RData`
- `college_basketball_RAPM*.R` → need `pbp*.csv` files
- `Pick and Roll Analysis.R` → needs `pbp24_plays_with_lineups_FULL.csv`
- `Transition Analysis.R` → needs `pbp24_processed.RData`

## To restore full functionality:
1. Copy large data files from backup: `basketball_analytics_backup_20250919_145107.tar.gz`
2. Place them in the `data/` directory
3. Update script paths as needed