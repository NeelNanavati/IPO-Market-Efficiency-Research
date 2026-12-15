# Reproduction guide

## Status
The public repository contains the original available R analysis scripts and selected output tables and figures. **A clean-machine end-to-end rerun has not been validated.** The uploaded archive lacked standalone Stage 7 and Stage 8 source R scripts. Those outputs are archived, but should not be misrepresented as independently reproducible solely from this code repository.

## Environment
Install R and RStudio. Packages used at different stages include tidyverse utilities, fixest, sandwich, lmtest, quantreg, lubridate, and quantmod; exact requirements are in each script. Capture actual installed versions with sessionInfo() before publishing a reproducible release.

## Stages
The original R files were mapped as:

| Stage | Script |
|---|---|
| 1 | scripts/01_preliminary_analysis.R |
| 1 supplementary | scripts/01_initial_ipo_analysis.R |
| 2 | scripts/02_data_validation.R |
| 3 | scripts/03_hypothesis_testing.R |
| 4 | scripts/04_econometrics.R |
| 5 | scripts/05_subscription_demand.R |
| 6 | scripts/06_market_adjusted_returns.R |
| 6B | scripts/06B_us_return_reconstruction.R |
| 6C | scripts/06C_sample_harmonization.R |
| 7 | Original script not in uploaded archive |
| 8 | Original script not in uploaded archive |

**Important:** Several original files contain an absolute macOS setwd() path with a trailing space in the folder name. They have been preserved as authored, without silently rewriting analytical logic. Before running, update setwd() and source filenames to your local directories. Stage scripts may require output folders and CSVs generated in preceding stages. The `data/README.md` file explains how external input sources are handled.

## Quality checklist for a future reproducible release
- Recover or reimplement, then test Stage 7 and Stage 8 scripts.
- Replace hard-coded working directories with project-relative paths.
- Record exact package versions with renv.
- Create deterministic run_all.R or Makefile orchestration.
- Verify raw input hashes and licenses.
- Reproduce all publication tables from scratch in a clean R environment.
- Provide an explicit definition of each return and sample screen.
