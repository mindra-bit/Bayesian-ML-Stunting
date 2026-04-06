# Release Checklist

Use this checklist before pushing to GitHub or creating a release archive.

## Repository metadata

- [ ] `README.md` matches the current repository structure.
- [ ] `LICENSE` is present and still appropriate.
- [ ] `CITATION.cff` is present and the author metadata is current.
- [ ] `CONTRIBUTING.md` reflects the current workflow.

## Structure and paths

- [ ] Top-level structure remains `data/`, `code/`, `app/`, `reports/`.
- [ ] No script or app file contains stale absolute local paths.
- [ ] The app resolves data from `data/geometry/` and `data/processed/`.

## Reproducibility

- [ ] `code/scripts/install_packages.R` parses.
- [ ] `code/scripts/run_all.R` parses.
- [ ] `code/scripts/render_report.R` parses.
- [ ] `code/scripts/render_papua_focus.R` parses.
- [ ] `code/scripts/render_papua_policy_brief.R` parses.
- [ ] `code/scripts/export_manuscript_assets.R` parses.
- [ ] `code/scripts/build_submission_package.R` parses.
- [ ] `app/stunting_results_app/app.R` parses.

## Key artifacts

- [ ] `reports/Hybrid_Stunting_Indonesia.docx` exists.
- [ ] `reports/Hybrid_Stunting_Indonesia.html` exists.
- [ ] `reports/Papua_Stunting_Focus.html` exists.
- [ ] `reports/Papua_Stunting_Policy_Brief.docx` exists.
- [ ] `reports/Papua_Stunting_Policy_Brief.html` exists.

## Data package integrity

- [ ] `data/raw/Data.xlsx` exists.
- [ ] `data/geometry/Indonesia.rds` exists.
- [ ] `data/processed/outputs/cleaned_stunting_panel.csv` exists.
- [ ] `data/processed/outputs/forecast_results.csv` exists.
- [ ] `data/processed/outputs/hybrid_model_objects.rds` exists.

## File-size checks

- [ ] No repository file exceeds standard GitHub limits.
- [ ] Large omitted objects are still documented in `README.md`.
- [ ] `.gitignore` still excludes `data/processed/outputs/inla_bayes_model.rds`.

## Final packaging

- [ ] `FILE_MANIFEST.csv` has been regenerated.
- [ ] `/Users/mindra/@HIBAHLPDP/Olah/Paper Stunting.zip` has been rebuilt.
- [ ] Zip contents reflect the latest repository state.
