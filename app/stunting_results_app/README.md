# Stunting Results Shiny App

## Purpose
This app visualizes district-level stunting results from the study in interactive map and table form.

## Structure
This folder is self-contained for deployment. `app.R` reads all required data relative to its own directory.

Required local files bundled in this folder:
- `Indonesia.rds`
- `outputs/cleaned_stunting_panel.csv`
- `outputs/forecast_results.csv`
- `outputs/spatiotemporal_clusters.csv`
- `outputs/forecast_exceedance_clusters.csv`
- `outputs/annual_weighted_prevalence.csv`
- `outputs/main_spatiotemporal_factors.csv`
- `outputs/variable_selection_results.csv`
- `outputs/ml_residual_importance.csv`
- `outputs/hybrid_model_objects.rds`
- `papua_focus_outputs/tables/Table_05_Papua_Forecast_Summary.csv`
- `papua_focus_outputs/tables/Table_06_Papua_Priority_Districts.csv`

## Main views
- `Results Explorer`: national and Papua-focused interactive district maps for observed, fitted, risk, probability, cluster, and forecast layers
- `Papua Dashboard`: dedicated Papua tab with Papua map, weighted trend comparison, and priority district table
- Clickable district polygons with detail summaries and 2022-2027 trajectories
- Exportable tables with copy / CSV / Excel buttons
- Downloadable current map layer data and static PNG map snapshots

## Run locally
From R:

```r
shiny::runApp('.')
```

Or:

```r
shiny::runApp('/Users/mindra/@HIBAHLPDP/Olah/stunting_results_app')
```

## Deploy to shinyapps.io
Upload this entire folder as the application directory. Do not remove the `outputs/` or `papua_focus_outputs/tables/` subfolders.

## Required packages
- shiny
- leaflet
- sf
- dplyr
- tidyr
- DT
- ggplot2
- scales
- htmltools
