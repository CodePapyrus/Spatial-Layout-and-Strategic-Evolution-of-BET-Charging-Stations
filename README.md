# Spatial Layout and Strategic Evolution of BET Charging Stations

This repository contains data preprocessing scripts, the IMCM and IFDLM optimization models, sensitivity analyses, and plotting scripts for the tripartite evolutionary game figures.

## 1. Overview

The workflow consists of:

1. Spatial preprocessing: candidate stations, road-segment discretization, demand weighting, and downtown/suburban division.
2. IMCM: improved maximal covering location model.
3. IFDLM: improved flow demand location model.
4. Spatial layout comparison, marginal contribution analysis, and downtown–suburban heterogeneity analysis.
5. Tripartite evolutionary game: replicator dynamics and ESS analysis (Appendix A).
6. Figure generation for station-budget sensitivity and evolutionary trajectories.

## 2. Repository Structure

```text
bet-charging-location-game/
├── README.md
├── code/
│   ├── R/
│   │   ├── 01_preprocess/
│   │   │   ├── determine_K_suburban_districts.R
│   │   │   ├── determine_K_downtown_districts.R
│   │   │   ├── weighted_demand_suburban.R
│   │   │   ├── weighted_demand_downtown.R
│   │   │   ├── road_segment_discretization_weighting.R
│   │   │   ├── coverage_matrix.R
│   │   │   └── coverage_rate_at_least_one_station.R
│   │   ├── 02_IMCM/
│   │   │   ├── solve_IMCM.R
│   │   │   ├── IMCM_marginal_contribution.R
│   │   │   └── IMCM_downtown_suburban_heterogeneity.R
│   │   ├── 03_IFDLM/
│   │   │   ├── IFDLM_build_OD_network.R
│   │   │   ├── IFDLM_generate_path_coverage_records.R
│   │   │   ├── solve_IFDLM.R
│   │   │   └── verify_9_stations.R
│   │   ├── 04_results_and_maps/
│   │   │   └── plot_selected_stations_on_map.R
│   │   └── 05_figures/
│   │       └── code_for_fig4.R
│   └── MATLAB/
│       └── evolutionary_game_figures/
│           ├── code_for_Fig8(a).m      % Figure 8(a)
│           ├── code_for_Fig8(b).m      % Figure 8(b)
│           ├── code_for_Fig9(a).m      % Figure 9(a)
│           ├── code_for_Fig9(b).m      % Figure 9(b)
│           ├── code_for_Fig10(a).m     % Figure 10(a)
│           ├── code_for_Fig10(b).m     % Figure 10(b)
│           ├── code_for_Fig11(a).m     % Figure 11(a)
│           ├── code_for_Fig11(b).m     % Figure 11(b)
│           ├── code_for_Fig12(a).m     % Figure 12(a)
│           ├── code_for_Fig12(b).m     % Figure 12(b)
│           ├── code_for_Fig13(a).m     % Figure 13(a)
│           ├── code_for_Fig13(b).m     % Figure 13(b)
│           └── code_for_Fig14.m        % Figure 14
├── data/
│   ├── figure4_IMCM_sensitivity.csv
│   ├── figure4_IFDLM_sensitivity.csv
│   ├── IDFLM_Marginal_Contribution.csv
│   └── IMCM_Marginal_Contribution.csv
└── README.md

```

- `code/R/01_preprocess/`: road discretization, coverage matrix, weighted demand, K-value preparation.
- `code/R/02_IMCM/`: IMCM solution, marginal contribution, downtown–suburban heterogeneity.
- `code/R/03_IFDLM/`: OD network generation, path coverage records, IFDLM solution, 9-station verification.
- `code/R/04_results_and_maps/`: map visualization of selected stations.
- `code/R/05_figures/`: R figure scripts for station-budget sensitivity (Fig. 4) and Fig. 5(a).
  `code_for_fig4.R` supersedes and combines `IMCM_sensitivity_figure.R` and `IFDLM_station_budget_sensitivity.R`.
- `code/MATLAB/evolutionary_game_figures/`: MATLAB scripts for Figures 8–14.
- `data/sample/`: synthetic/anonymized sample data with the same schema as the original dataset.
- `data/processed/`: aggregated model outputs and figure data without exact coordinates or raw OD records.
- `docs/`: data dictionary, figure mapping, workflow notes.
- `archive/`: exploratory scripts and legacy MATLAB figure versions; not required to reproduce the final paper.

Some legacy script filenames originally used `IDFLM`; the model is referred to as `IFDLM` in the paper.

## 3. Requirements

This repository uses both R and MATLAB. The tested environment is:

- **R**: version 4.3.1 (Windows)
  - Required packages: `ggplot2`, `scales`, `patchwork`, `ggrepel`, `dplyr`, `readr`, `sf`, `deSolve`, `Rsymphony`
- **MATLAB**: version R2020a (Windows)
  - Required toolbox: Base MATLAB for `ode45`, `plot3`, `scatter3`, and `exportgraphics`
- **SYMPHONY solver**: accessed via R package `Rsymphony`

Install R packages:

```r
install.packages(c(
  "ggplot2", "scales", "patchwork", "ggrepel",
  "dplyr", "readr", "sf", "deSolve", "Rsymphony"
))
```

Note: `exportgraphics` is available in MATLAB R2020a and later. If an older MATLAB version is used, replace it with `print(..., '-dpdf', '-painters')`.

## 4. Data Availability

The full Shanghai freight OD dataset and exact candidate station coordinates cannot be publicly released due to commercial and privacy restrictions.

This repository provides:

- `data/sample/`: synthetic/anonymized sample data with the same schema as the original dataset, for code demonstration only.
- `data/processed/`: aggregated model outputs and figure data that do not contain exact coordinates or raw OD records.
- `data/sample/parameters_table4.csv`: baseline parameter settings used in the evolutionary game simulations.

The original raw data may be available from the corresponding author upon reasonable request and subject to data-use restrictions.

## 5. Execution Order

Run scripts in the following order:

1. `code/R/01_preprocess/`:
   - K-value preparation
   - weighted demand
   - road-segment discretization and weighting
   - coverage matrix construction
   - at-least-one-station coverage rate
2. `code/R/02_IMCM/solve_IMCM.R`
3. `code/R/02_IMCM/IMCM_marginal_contribution.R`
4. `code/R/02_IMCM/IMCM_downtown_suburban_heterogeneity.R`
5. `code/R/03_IFDLM/IFDLM_build_OD_network.R`
6. `code/R/03_IFDLM/IFDLM_generate_path_coverage_records.R`
7. `code/R/03_IFDLM/solve_IFDLM.R`
8. `code/R/03_IFDLM/verify_9_stations.R`
9. `code/R/04_results_and_maps/plot_selected_stations_on_map.R`
10. `code/R/05_figures/code_for_fig4.R`
11. MATLAB scripts in `code/MATLAB/evolutionary_game_figures/`

Set the working directory to the repository root before running. Absolute local paths in the original scripts should be replaced with relative paths.
