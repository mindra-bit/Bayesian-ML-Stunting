script_dir <- tryCatch(normalizePath(dirname(sys.frame(1)$ofile), mustWork = TRUE), error = function(e) normalizePath(getwd(), mustWork = TRUE))
base_dir <- normalizePath(file.path(script_dir, "..", ".."), mustWork = TRUE)
setwd(base_dir)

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

python_bin <- Sys.which("python3")
if (!nzchar(python_bin)) {
  stop("python3 is required to post-process DOCX styles.")
}

out_dir <- file.path("data", "processed", "papua_policy_brief_outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(base_dir, "reports"), showWarnings = FALSE, recursive = TRUE)

html_file <- rmarkdown::render(
  input = file.path("code", "manuscripts", "Papua_Stunting_Policy_Brief.Rmd"),
  output_format = "html_document",
  output_file = "Papua_Stunting_Policy_Brief.html",
  output_dir = file.path(base_dir, out_dir),
  params = list(papua_dir = file.path("data", "processed", "papua_focus_outputs")),
  knit_root_dir = base_dir
)

docx_file <- rmarkdown::render(
  input = file.path("code", "manuscripts", "Papua_Stunting_Policy_Brief.Rmd"),
  output_format = "word_document",
  output_file = "Papua_Stunting_Policy_Brief.docx",
  output_dir = file.path(base_dir, out_dir),
  params = list(papua_dir = file.path("data", "processed", "papua_focus_outputs")),
  knit_root_dir = base_dir
)

status <- system2(
  python_bin,
  c(
    file.path(base_dir, "code", "utils", "apply_mdpi_docx_styles.py"),
    docx_file,
    "--article-type=Policy_Brief",
    "--document-kind=brief"
  )
)
if (!identical(status, 0L)) {
  stop("DOCX post-processing failed for Papua policy brief.")
}

file.copy(html_file, file.path(base_dir, "reports", basename(html_file)), overwrite = TRUE)
file.copy(docx_file, file.path(base_dir, "reports", basename(docx_file)), overwrite = TRUE)

cat('HTML:', html_file, '\n')
cat('DOCX:', docx_file, '\n')
