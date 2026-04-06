# Contributing

## Scope

This repository is organized as a reproducibility package for the stunting paper. Changes should preserve:

- manuscript reproducibility
- dashboard functionality
- stable relative paths from the repository root
- GitHub-friendly file sizes

## Repository layout

- `data/`: raw, geometry, and processed analytical data
- `code/`: manuscript sources, scripts, templates, styles, and utilities
- `app/`: Shiny dashboard
- `reports/`: rendered artifacts and submission packages

## Local workflow

Install packages:

```r
source("code/scripts/install_packages.R")
```

Run the full pipeline:

```sh
Rscript code/scripts/run_all.R production
```

Launch the dashboard:

```r
shiny::runApp("app/stunting_results_app")
```

## Contribution rules

- Run commands from the repository root.
- Keep manuscript, script, and app paths relative to the repository root.
- Do not hardcode local absolute paths.
- Do not introduce files larger than standard GitHub limits.
- If a generated artifact exceeds normal GitHub limits, exclude it and document the regeneration step.
- Preserve the current `data/`, `code/`, `app/`, `reports/` structure.

## Large files

The fitted Bayesian object `data/processed/outputs/inla_bayes_model.rds` is intentionally omitted from the GitHub package.

- Do not add it directly unless you also configure Git LFS.
- If a new artifact exceeds GitHub limits, add a regeneration note to `README.md`.

## Before opening a PR

- Verify the app still launches.
- Verify the main scripts still parse and run from the repo root.
- Update `FILE_MANIFEST.csv` if files were added, removed, or moved.
- Rebuild `/Users/mindra/@HIBAHLPDP/Olah/Paper Stunting.zip` for distribution if the repository contents changed.
- Update `README.md`, `CITATION.cff`, or `LICENSE` if the change affects repository metadata.

## Style

- Use ASCII unless the file already requires otherwise.
- Keep documentation direct and operational.
- Prefer small, auditable script changes over large structural rewrites.
