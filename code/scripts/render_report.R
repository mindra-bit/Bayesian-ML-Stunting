args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1) args[[1]] else "draft"

if (!mode %in% c("draft", "production")) {
  stop("Usage: Rscript render_report.R [draft|production]")
}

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

rmarkdown::render(
  input = file.path("code", "manuscripts", "Hybrid_Stunting_Indonesia.Rmd"),
  output_format = "html_document",
  output_file = "Hybrid_Stunting_Indonesia.html",
  output_dir = file.path(base_dir, "reports"),
  knit_root_dir = base_dir,
  params = list(render_mode = mode)
)
