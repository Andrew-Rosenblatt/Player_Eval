# Basketball Analytics - Player Evaluation and Projections

Comprehensive basketball analytics project featuring advanced player ratings, situational analysis, and economic value functions.

## 🏀 Project Overview

This repository contains sophisticated basketball analytics including:
- **Player Rating Systems** (RAPM, SPM)
- **Player Archetypes** and performance analysis
- **Situational Analytics** (Pick & Roll, Transition)
- **Economic Value Functions** (Offensive Rebounds, Points per Possession)

## 📁 Repository Structure

```
├── R_scripts/           # 15 essential analysis scripts
├── outputs/             # Results, visualizations, and medium data files
├── data/                # Essential data files (<100MB)
└── docs/                # Documentation and analysis summaries
```

## 🔥 Key Analysis Highlights

### Offensive Rebound Value Function
- **Framework:** OREB Value = Direct PPP + (DREB Counterfactual - Expected Opponent PPP)
- **Results:** 1.045 PPP with realistic outcome frequencies
- **Processing:** 118,803 OREBs analyzed in 1 minute

### Player Rating Systems
- **RAPM:** Regularized Adjusted Plus-Minus for 2023-24 and 2024-25 seasons
- **SPM:** Statistical Plus-Minus with comprehensive coefficients
- **Year-over-year correlation analysis** for rating stability

### Situational Analysis
- **Pick & Roll Analysis:** Performance by player archetypes
- **Transition Analysis:** Shot selection and efficiency metrics
- **Player Archetypes:** Offensive and defensive role classifications

## 🚀 Getting Started

### Prerequisites
```r
library(tidyverse)
library(data.table)
library(Matrix)
library(glmnet)
library(ggplot2)
```

### Essential Scripts
- **OREB Analysis:** `R_scripts/oreb_ultra_fast.R`
- **PPP Analysis:** `R_scripts/ppp_vectorized.R`, `R_scripts/ppp_with_teams_dt.R`
- **Player Ratings:** `R_scripts/college_basketball_RAPM.R`, `R_scripts/college_basketball_SPM.R`
- **Situational:** `R_scripts/Pick and Roll Analysis.R`, `R_scripts/Transition Analysis.R`

### Large Data Files (Not in Repo)
Some scripts require large data files (>100MB) that are stored locally:
- `pbp24_processed.RData` (155MB) - Processed play-by-play data
- `pbp24_plays_with_lineups_FULL.csv` (786MB) - 2024-25 season data
- `pbp23_plays_with_lineups_2023_24.csv` (763MB) - 2023-24 season data

See `data/LARGE_DATA_FILES_NOT_IN_REPO.md` for complete list and script dependencies.

## 📊 Key Results

### OREB Value Analysis
- **Overall OREB PPP:** 1.045 points per possession
- **Top Efficiency Teams:** High Point (0.525), Winthrop (0.428), Yale (0.415)
- **Outcome Breakdown:** 27.9% made 2pt, 19.1% fouls drawn, 8.9% turnovers

### Performance Metrics
- **Processing Speed:** 118k+ OREBs in ~1 minute
- **Data Coverage:** 2.95M+ plays across 5,735 games
- **Analysis Scope:** 367 teams with comprehensive metrics

## 🛠️ Development

### Running Analysis
```bash
# From R_scripts directory
Rscript oreb_ultra_fast.R          # OREB value analysis
Rscript ppp_vectorized.R           # Points per possession
Rscript college_basketball_RAPM.R  # Player ratings
```

### Output Structure
- **CSV files:** Numerical results and team/player metrics
- **PNG files:** Visualizations and correlation plots
- **Analysis summaries:** Key findings and performance metrics

## 📚 Documentation

- **Script Dependencies:** See `data/LARGE_DATA_FILES_NOT_IN_REPO.md`
- **Backup Information:** Complete project backup available locally
- **Analysis Summaries:** Individual script documentation in progress

## 🎯 Future Enhancements

- Player projection models
- Advanced lineup analysis
- Real-time data integration
- Interactive visualizations

---

**Note:** This repository contains the cleaned, production-ready version of a comprehensive basketball analytics project. All analysis code is fully functional with proper file path management and optimized performance.