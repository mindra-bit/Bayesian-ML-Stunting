args <- commandArgs(trailingOnly = TRUE)
target_journal <- if (length(args) >= 1) tolower(args[[1]]) else "sustainability"

script_dir <- tryCatch(
  normalizePath(dirname(sys.frame(1)$ofile), mustWork = TRUE),
  error = function(e) normalizePath(getwd(), mustWork = TRUE)
)
base_dir <- normalizePath(file.path(script_dir, "..", ".."), mustWork = TRUE)

if (!dir.exists(base_dir)) {
  stop("Base directory does not exist: ", base_dir, call. = FALSE)
}

safe_slug <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

target_slug <- safe_slug(target_journal)
target_label <- gsub("_", " ", target_slug)
target_label <- paste0(toupper(substring(target_label, 1, 1)), substring(target_label, 2))

for (candidate in c(
  Sys.getenv("RSTUDIO_PANDOC", unset = ""),
  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64",
  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin"
)) {
  if (nzchar(candidate) && dir.exists(candidate)) {
    Sys.setenv(RSTUDIO_PANDOC = candidate)
    break
  }
}

suppressPackageStartupMessages({
  library(openxlsx)
  library(rmarkdown)
})

python_bin <- Sys.which("python3")
if (!nzchar(python_bin)) {
  stop("python3 is required to post-process DOCX styles.", call. = FALSE)
}

run_docx_postprocess <- function(docx_path, article_type = "Research_Article", document_kind = "manuscript") {
  args <- c(
    file.path(base_dir, "code", "utils", "apply_mdpi_docx_styles.py"),
    docx_path,
    paste0("--article-type=", article_type),
    paste0("--document-kind=", document_kind)
  )
  status <- system2(python_bin, args)
  identical(status, 0L)
}

setwd(base_dir)

manuscript_rmd <- file.path(base_dir, "code", "manuscripts", "Hybrid_Stunting_Indonesia.Rmd")
references_bib <- file.path(base_dir, "code", "manuscripts", "references.bib")
stylesheet <- file.path(base_dir, "code", "styles", "style.css")
reference_docx <- file.path(base_dir, "code", "templates", "Paper Sustainability.docx")
reports_dir <- file.path(base_dir, "reports")
submission_assets_dir <- file.path(base_dir, "data", "processed", "submission_ready_assets")

if (!file.exists(manuscript_rmd)) stop("Manuscript source not found: ", manuscript_rmd, call. = FALSE)
if (!file.exists(references_bib)) stop("Bibliography not found: ", references_bib, call. = FALSE)
if (!file.exists(stylesheet)) stop("Stylesheet not found: ", stylesheet, call. = FALSE)
if (!file.exists(reference_docx)) stop("Template file not found: ", reference_docx, call. = FALSE)
if (!dir.exists(submission_assets_dir)) {
  stop(
    "Submission-ready assets not found: ", submission_assets_dir,
    ". Run `Rscript code/scripts/export_manuscript_assets.R <repo_root>` first.",
    call. = FALSE
  )
}

dir.create(reports_dir, showWarnings = FALSE, recursive = TRUE)

html_out <- file.path(reports_dir, "Hybrid_Stunting_Indonesia.html")
docx_out <- file.path(reports_dir, "Hybrid_Stunting_Indonesia.docx")

if (!file.exists(html_out) || !file.exists(docx_out)) {
  rmarkdown::render(
    input = manuscript_rmd,
    output_format = "html_document",
    output_file = basename(html_out),
    output_dir = dirname(html_out),
    params = list(render_mode = "draft"),
    knit_root_dir = base_dir,
    quiet = TRUE
  )

  rmarkdown::render(
    input = manuscript_rmd,
    output_format = rmarkdown::word_document(
      toc = FALSE,
      toc_depth = 3,
      number_sections = TRUE,
      reference_docx = reference_docx
    ),
    output_file = basename(docx_out),
    output_dir = dirname(docx_out),
    params = list(render_mode = "draft"),
    knit_root_dir = base_dir,
    quiet = TRUE
  )

  if (!run_docx_postprocess(docx_out, article_type = "Research_Article", document_kind = "manuscript")) {
    stop("DOCX post-processing failed for manuscript.", call. = FALSE)
  }
}

required_asset_files <- c(
  file.path(submission_assets_dir, "audit", "figure_caption_audit.csv"),
  file.path(submission_assets_dir, "audit", "table_caption_audit.csv")
)
if (!all(file.exists(required_asset_files))) {
  system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(base_dir, "code", "scripts", "export_manuscript_assets.R"), base_dir),
    stdout = FALSE,
    stderr = FALSE
  )
}

submission_dir <- file.path(reports_dir, paste0("submission_package_", target_slug))
manuscript_dir <- file.path(submission_dir, "manuscript")
figure_dir <- file.path(submission_dir, "figures")
table_dir <- file.path(submission_dir, "tables")
metadata_dir <- file.path(submission_dir, "metadata")
dir.create(manuscript_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(table_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(metadata_dir, showWarnings = FALSE, recursive = TRUE)

file.copy(html_out, file.path(manuscript_dir, paste0("Manuscript_", target_slug, ".html")), overwrite = TRUE)
file.copy(docx_out, file.path(manuscript_dir, paste0("Manuscript_", target_slug, ".docx")), overwrite = TRUE)
file.copy(manuscript_rmd, file.path(manuscript_dir, "Hybrid_Stunting_Indonesia.Rmd"), overwrite = TRUE)
file.copy(references_bib, file.path(manuscript_dir, "references.bib"), overwrite = TRUE)
file.copy(stylesheet, file.path(manuscript_dir, "style.css"), overwrite = TRUE)

if (!run_docx_postprocess(
  file.path(manuscript_dir, paste0("Manuscript_", target_slug, ".docx")),
  article_type = "Research_Article",
  document_kind = "manuscript"
)) {
  stop("DOCX post-processing failed for packaged manuscript.", call. = FALSE)
}

fig_src_dir <- file.path(submission_assets_dir, "figures")
tab_src_dir <- file.path(submission_assets_dir, "tables")
audit_dir <- file.path(submission_assets_dir, "audit")

fig_files <- sort(list.files(fig_src_dir, pattern = "^Fig[0-9]+\\.png$", full.names = TRUE))
tab_files <- sort(list.files(tab_src_dir, pattern = "^Tab[0-9]+\\.xlsx$", full.names = TRUE))

old_fig_files <- list.files(figure_dir, pattern = "^Fig[0-9]+\\.png$", full.names = TRUE)
old_tab_files <- list.files(table_dir, pattern = "^Tab[0-9]+\\.xlsx$", full.names = TRUE)
stale_figs <- setdiff(basename(old_fig_files), basename(fig_files))
stale_tabs <- setdiff(basename(old_tab_files), basename(tab_files))
if (length(stale_figs) > 0) unlink(file.path(figure_dir, stale_figs))
if (length(stale_tabs) > 0) unlink(file.path(table_dir, stale_tabs))

file.copy(fig_files, file.path(figure_dir, basename(fig_files)), overwrite = TRUE)
file.copy(tab_files, file.path(table_dir, basename(tab_files)), overwrite = TRUE)

fig_audit <- read.csv(file.path(audit_dir, "figure_caption_audit.csv"), stringsAsFactors = FALSE)
tab_audit <- read.csv(file.path(audit_dir, "table_caption_audit.csv"), stringsAsFactors = FALSE)

caption_index_wb <- createWorkbook()
addWorksheet(caption_index_wb, "Figures")
writeDataTable(caption_index_wb, "Figures", fig_audit[, c("number", "caption", "submission_ready_file")])
setColWidths(caption_index_wb, "Figures", cols = 1:3, widths = "auto")
addWorksheet(caption_index_wb, "Tables")
writeDataTable(caption_index_wb, "Tables", tab_audit[, c("number", "caption", "submission_ready_file")])
setColWidths(caption_index_wb, "Tables", cols = 1:3, widths = "auto")

combined_index <- rbind(
  data.frame(type = "Figure", number = fig_audit$number, caption = fig_audit$caption, file_name = fig_audit$submission_ready_file, stringsAsFactors = FALSE),
  data.frame(type = "Table", number = tab_audit$number, caption = tab_audit$caption, file_name = tab_audit$submission_ready_file, stringsAsFactors = FALSE)
)
combined_index <- combined_index[order(combined_index$type, combined_index$number), ]
addWorksheet(caption_index_wb, "Combined")
writeDataTable(caption_index_wb, "Combined", combined_index)
setColWidths(caption_index_wb, "Combined", cols = 1:4, widths = "auto")
saveWorkbook(caption_index_wb, file.path(metadata_dir, "caption_index.xlsx"), overwrite = TRUE)
write.csv(combined_index, file.path(metadata_dir, "caption_index.csv"), row.names = FALSE)

manifest_tbl <- data.frame(
  component = c(
    "Manuscript HTML", "Manuscript DOCX", "Source Rmd", "Bibliography", "Stylesheet",
    paste("Figure", sprintf("%02d", seq_along(fig_files))),
    paste("Table", sprintf("%02d", seq_along(tab_files)))
  ),
  file_name = c(
    paste0("Manuscript_", target_slug, ".html"),
    paste0("Manuscript_", target_slug, ".docx"),
    "Hybrid_Stunting_Indonesia.Rmd",
    "references.bib",
    "style.css",
    basename(fig_files),
    basename(tab_files)
  ),
  folder = c(
    rep("manuscript", 5),
    rep("figures", length(fig_files)),
    rep("tables", length(tab_files))
  ),
  status = "Included",
  stringsAsFactors = FALSE
)

checklist_wb <- createWorkbook()
addWorksheet(checklist_wb, "FileChecklist")
writeDataTable(checklist_wb, "FileChecklist", manifest_tbl)
setColWidths(checklist_wb, "FileChecklist", cols = 1:ncol(manifest_tbl), widths = "auto")
saveWorkbook(checklist_wb, file.path(metadata_dir, "submission_file_checklist.xlsx"), overwrite = TRUE)
write.csv(manifest_tbl, file.path(metadata_dir, "submission_file_checklist.csv"), row.names = FALSE)

readme_lines <- c(
  paste("Submission Package for", target_label),
  "",
  "Contents:",
  "- manuscript/: HTML manuscript, DOCX manuscript, Rmd source, bibliography, and stylesheet",
  "- figures/: journal-ready figure files named Fig01.png, Fig02.png, ...",
  "- tables/: journal-ready table files named Tab01.xlsx, Tab02.xlsx, ...",
  "- metadata/: caption index and file checklist",
  "",
  "Key files:",
  paste0("- manuscript/Manuscript_", target_slug, ".docx"),
  paste0("- manuscript/Manuscript_", target_slug, ".html"),
  "- metadata/caption_index.xlsx",
  "- metadata/submission_file_checklist.xlsx"
)
writeLines(readme_lines, file.path(submission_dir, "README_submission.txt"))

cat("Submission package created at:", submission_dir, "\n")
