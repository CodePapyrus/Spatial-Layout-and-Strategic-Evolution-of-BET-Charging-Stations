# Spatial Layout and Strategic Evolution of BET Charging Stations

This repository contains the data preprocessing, optimization models (IMCM and IFDLM), sensitivity analyses, and plotting scripts for the tripartite evolutionary game figures.

## 1. Overview

The workflow consists of:

1. Spatial preprocessing: candidate stations, road-segment discretization, demand weighting, downtown/suburban division.
2. IMCM: improved maximal covering location model.
3. IFDLM: improved flow demand location model.
4. Spatial layout comparison and marginal contribution analysis.
5. Tripartite evolutionary game: replicator dynamics and ESS analysis (Appendix A).
6. Figure generation for sensitivity analyses and evolutionary trajectories.

## 2. Repository Structure

- `code/R/01_preprocess/`: road discretization, coverage matrix, weighted demand, K-value preparation.
- `code/R/02_IMCM/`: IMCM solution, marginal contribution, urban–suburban heterogeneity.
- `code/R/03_IFDLM/`: OD network generation, coverage records, IFDLM solution, 9-station verification.
- `code/R/04_results_and_maps/`: map visualization of selected stations.
- `code/R/05_figures/`: R figure scripts (station budget sensitivity, Fig. 4; Fig. 5a).
- `code/MATLAB/evolutionary_game_figures/`: MATLAB scripts for Figures 8–14.
- `data/sample/`: anonymized sample data and parameter table.
- `docs/`: data dictionary, figure mapping, workflow notes.

## 3. Requirements

This repository uses both R and MATLAB. The tested environment is:

- **R**: version 4.3.1 (Windows)
  - Required packages: `ggplot2`, `scales`, `patchwork`, `ggrepel`, `dplyr`, `readr`, `sf`, `deSolve`, `Rsymphony`
- **MATLAB**: version R2020a (Windows)
  - Required toolbox: Base MATLAB for `ode45`, `plot3`, `scatter3`, and `exportgraphics`
  - If your scripts use Optimization Toolbox / Statistics and Machine Learning Toolbox, list them here explicitly.
- **SYMPHONY solver**: accessed via R package `Rsymphony`

Install R packages:

```r
install.packages(c(
  "ggplot2", "scales", "patchwork", "ggrepel",
  "dplyr", "readr", "sf", "deSolve", "Rsymphony"
))
