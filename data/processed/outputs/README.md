## outputs

This directory contains the core processed outputs used by:

- `code/manuscripts/Hybrid_Stunting_Indonesia.Rmd`
- `code/manuscripts/Papua_Stunting_Focus.Rmd`
- `code/manuscripts/Papua_Stunting_Policy_Brief.Rmd`
- `app/stunting_results_app/app.R`

Key files:

- `cleaned_stunting_panel.csv`
  District-year analytical panel.
- `forecast_results.csv`
  Bayesian, hybrid, and AR-only forecast outputs.
- `spatiotemporal_clusters.csv`
  Historical spatiotemporal cluster assignments.
- `forecast_exceedance_clusters.csv`
  Forecast cluster assignments.
- `main_spatiotemporal_factors.csv`
  Main structural factors from the final model.
- `variable_selection_results.csv`
  Posterior screening results for pre-refit selection.
- `ml_residual_importance.csv`
  Residual learner feature importance for the hybrid stage.
- `hybrid_model_objects.rds`
  Derived objects needed by the app and companion analyses.

Omitted from the standard GitHub package:

- `inla_bayes_model.rds`
  The full fitted Bayesian model object was excluded because it exceeds GitHub's normal file-size limits. Recreate it by running:

```sh
Rscript code/scripts/run_all.R production
```
