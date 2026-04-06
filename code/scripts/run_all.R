args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1) tolower(args[[1]]) else "production"

if (!mode %in% c("draft", "production")) {
  stop("Usage: Rscript run_all.R [draft|production]", call. = FALSE)
}

script_dir <- tryCatch(
  normalizePath(dirname(sys.frame(1)$ofile), mustWork = TRUE),
  error = function(e) normalizePath(getwd(), mustWork = TRUE)
)
base_dir <- normalizePath(file.path(script_dir, "..", ".."), mustWork = TRUE)
setwd(base_dir)

if (identical(mode, "draft") && !file.exists(file.path("data", "processed", "outputs", "inla_bayes_model.rds"))) {
  stop(
    "Draft mode requires `data/processed/outputs/inla_bayes_model.rds`, which is not included in this GitHub package. ",
    "Run `Rscript run_all.R production` first, or restore the file via Git LFS.",
    call. = FALSE
  )
}

pandoc_candidates <- c(
  Sys.getenv("RSTUDIO_PANDOC", unset = ""),
  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64",
  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin"
)

for (candidate in pandoc_candidates) {
  if (nzchar(candidate) && dir.exists(candidate)) {
    Sys.setenv(RSTUDIO_PANDOC = candidate)
    break
  }
}

render_main_docx <- function(render_mode) {
  reference_docx <- file.path(base_dir, "code", "templates", "Paper Sustainability.docx")
  if (!file.exists(reference_docx)) {
    stop("Template file not found: ", reference_docx, call. = FALSE)
  }

  out_file <- file.path(base_dir, "reports", "Hybrid_Stunting_Indonesia.docx")
  rmarkdown::render(
    input = file.path("code", "manuscripts", "Hybrid_Stunting_Indonesia.Rmd"),
    output_format = rmarkdown::word_document(
      toc = FALSE,
      toc_depth = 3,
      number_sections = TRUE,
      reference_docx = reference_docx
    ),
    output_file = basename(out_file),
    output_dir = dirname(out_file),
    params = list(render_mode = render_mode),
    knit_root_dir = base_dir,
    quiet = FALSE
  )

  python_bin <- Sys.which("python3")
  if (nzchar(python_bin) && file.exists(file.path(base_dir, "code", "utils", "apply_mdpi_docx_styles.py"))) {
    system2(
      python_bin,
      c(
        file.path(base_dir, "code", "utils", "apply_mdpi_docx_styles.py"),
        out_file,
        "--article-type=Research_Article",
        "--document-kind=manuscript"
      )
    )
  }
}

run_script <- function(script, args = character()) {
  rscript_bin <- file.path(R.home("bin"), "Rscript")
  status <- system2(rscript_bin, c(file.path(base_dir, "code", "scripts", script), args))
  if (!identical(status, 0L)) {
    stop("Failed while running: ", script, call. = FALSE)
  }
}

cat("Rendering main manuscript in", mode, "mode...\n")
rmarkdown::render(
  input = file.path("code", "manuscripts", "Hybrid_Stunting_Indonesia.Rmd"),
  output_format = "html_document",
  output_file = "Hybrid_Stunting_Indonesia.html",
  output_dir = file.path(base_dir, "reports"),
  params = list(render_mode = mode),
  knit_root_dir = base_dir,
  quiet = FALSE
)

cat("Rendering manuscript DOCX...\n")
render_main_docx(mode)

cat("Rendering Papua focus report...\n")
run_script("render_papua_focus.R")

cat("Rendering Papua policy brief...\n")
run_script("render_papua_policy_brief.R")

cat("Exporting manuscript figure and table assets...\n")
run_script("export_manuscript_assets.R", base_dir)

cat("Completed.\n")
cat("Main manuscript HTML:", file.path(base_dir, "reports", "Hybrid_Stunting_Indonesia.html"), "\n")
cat("Main manuscript DOCX:", file.path(base_dir, "reports", "Hybrid_Stunting_Indonesia.docx"), "\n")
cat("Papua outputs:", file.path(base_dir, "data", "processed", "papua_focus_outputs"), "\n")
