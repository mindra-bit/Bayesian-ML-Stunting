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

out_dir <- file.path("data", "processed", "papua_focus_outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(base_dir, "reports"), showWarnings = FALSE, recursive = TRUE)

out_file <- rmarkdown::render(
  input = file.path("code", "manuscripts", "Papua_Stunting_Focus.Rmd"),
  output_format = "html_document",
  output_file = "Papua_Stunting_Focus.html",
  output_dir = file.path(base_dir, out_dir),
  params = list(output_dir = out_dir),
  knit_root_dir = base_dir
)

file.copy(out_file, file.path(base_dir, "reports", basename(out_file)), overwrite = TRUE)
if (dir.exists(file.path(base_dir, out_dir, "Papua_Stunting_Focus_files"))) {
  unlink(file.path(base_dir, "reports", "Papua_Stunting_Focus_files"), recursive = TRUE, force = TRUE)
  file.copy(file.path(base_dir, out_dir, "Papua_Stunting_Focus_files"), file.path(base_dir, "reports"), recursive = TRUE)
}
if (dir.exists(file.path(base_dir, out_dir, "site_libs"))) {
  unlink(file.path(base_dir, "reports", "site_libs"), recursive = TRUE, force = TRUE)
  file.copy(file.path(base_dir, out_dir, "site_libs"), file.path(base_dir, "reports"), recursive = TRUE)
}
if (file.exists(file.path("code", "styles", "style.css"))) {
  file.copy(file.path("code", "styles", "style.css"), file.path(out_dir, "style.css"), overwrite = TRUE)
}
