# Paper Stunting

This repository packages the code, data, processed outputs, rendered reports, and Shiny dashboard used for the paper:

_Mapping and Forecasting Stunting Dynamics in Indonesia toward the SDGs: A Hybrid Bayesian-XGBoost Spatiotemporal Analysis at the District Level_

## Structure

- `data/`
  - `raw/`: original analytical workbooks
  - `geometry/`: district geometry used for mapping and spatial analysis
  - `processed/`: processed outputs, Papua-focused outputs, and submission-ready assets
- `code/`
  - `manuscripts/`: R Markdown manuscript sources and bibliography
  - `scripts/`: reproducibility entry points
  - `styles/`: CSS used by HTML outputs
  - `templates/`: Word template for manuscript rendering
  - `utils/`: helper utilities such as DOCX post-processing
- `app/`
  - `stunting_results_app/`: interactive dashboard
- `reports/`
  - rendered manuscript and companion outputs
- `LICENSE`
  - repository licensing terms
- `CITATION.cff`
  - citation metadata for GitHub and citation managers
- `CONTRIBUTING.md`
  - contributor workflow and repository rules
- `RELEASE_CHECKLIST.md`
  - pre-release validation checklist for GitHub upload
- `COMMIT_MESSAGES.md`
  - suggested initial commit messages and tag
- `GITHUB_UPLOAD_STEPS.md`
  - exact GitHub upload steps for web UI and CLI
- `.github/`
  - issue templates and pull-request template for GitHub collaboration
- `GITHUB_RELEASE_DRAFT.md`
  - suggested release notes text
- `GITHUB_METADATA.md`
  - suggested repository name, description, and topics
- `Paper Stunting.Rproj`
  - minimal RStudio project file
- `SESSION_INFO.txt`
  - captured session information from package assembly
- `FILE_MANIFEST.csv`
  - file-level inventory of the repository contents

## Reproducibility entry points

Install required R packages:

```r
source("code/scripts/install_packages.R")
```

Render the main manuscript only:

```sh
Rscript code/scripts/render_report.R production
```

Run the full pipeline:

```sh
Rscript code/scripts/run_all.R production
```

For a faster rerender that reuses shipped model outputs:

```sh
Rscript code/scripts/run_all.R draft
```

Build the journal submission package:

```sh
Rscript code/scripts/build_submission_package.R sustainability
```

This writes the package to:

```text
reports/submission_package_sustainability/
```

## Shiny app

Launch the dashboard from the repository root:

```r
shiny::runApp("app/stunting_results_app")
```

## Key reproducibility files

- `data/raw/Data.xlsx`
- `data/geometry/Indonesia.rds`
- `code/manuscripts/Hybrid_Stunting_Indonesia.Rmd`
- `code/manuscripts/references.bib`
- `code/styles/style.css`
- `code/templates/Paper Sustainability.docx`
- `code/scripts/install_packages.R`
- `code/scripts/run_all.R`

## Large-file note

The fitted object `data/processed/outputs/inla_bayes_model.rds` is intentionally omitted from the GitHub package because it exceeds standard GitHub file-size limits. Recreate it with:

```sh
Rscript code/scripts/run_all.R production
```

If you want to version that object directly, use Git LFS.

## Notes for collaborators

- All scripts assume the repository is run from its root directory.
- The shipped CSV and RDS outputs in `data/processed/outputs/` are retained so users can inspect intermediate results without rerunning the full Bayesian workflow.
- Third-party source data may carry their own upstream terms in addition to the repository license notice.
- Repository code is released under MIT; original manuscript and documentation content are released under CC BY 4.0 unless a specific file states otherwise.
