args <- commandArgs(trailingOnly = TRUE)

base_dir <- if (length(args) >= 1) normalizePath(args[[1]], mustWork = TRUE) else getwd()
html_path <- file.path(base_dir, "reports", "Hybrid_Stunting_Indonesia.html")
if (!file.exists(html_path)) {
  stop("HTML report not found: ", html_path)
}

suppressPackageStartupMessages({
  library(xml2)
  library(rvest)
  library(openxlsx)
})

sanitize_filename <- function(x) {
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&[^;]+;", "", x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x <- gsub("_+", "_", x)
  x
}

write_table_workbook <- function(df, caption, file_path, sheet_name) {
  wb <- createWorkbook()
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, caption, startRow = 1, startCol = 1)
  writeDataTable(wb, sheet_name, df, startRow = 3, startCol = 1, tableStyle = "TableStyleLight9")
  setColWidths(wb, sheet_name, cols = 1:ncol(df), widths = "auto")
  saveWorkbook(wb, file_path, overwrite = TRUE)
}

asset_dir <- file.path(base_dir, "data", "processed", "submission_assets")
figure_dir <- file.path(asset_dir, "figures_png_300dpi")
table_dir <- file.path(asset_dir, "tables_xlsx")
audit_dir <- file.path(asset_dir, "audit")
submission_ready_dir <- file.path(base_dir, "data", "processed", "submission_ready_assets")
submission_ready_figure_dir <- file.path(submission_ready_dir, "figures")
submission_ready_table_dir <- file.path(submission_ready_dir, "tables")
submission_ready_audit_dir <- file.path(submission_ready_dir, "audit")
dir.create(asset_dir, showWarnings = FALSE)
dir.create(figure_dir, showWarnings = FALSE)
dir.create(table_dir, showWarnings = FALSE)
dir.create(audit_dir, showWarnings = FALSE)
dir.create(submission_ready_dir, showWarnings = FALSE)
dir.create(submission_ready_figure_dir, showWarnings = FALSE)
dir.create(submission_ready_table_dir, showWarnings = FALSE)
dir.create(submission_ready_audit_dir, showWarnings = FALSE)

doc <- read_html(html_path)

figure_nodes <- html_elements(doc, "div.figure")
figure_records <- vector("list", length(figure_nodes))
for (i in seq_along(figure_nodes)) {
  node <- figure_nodes[[i]]
  img_node <- html_element(node, "img")
  caption_node <- html_element(node, "p.caption")
  if (inherits(img_node, "xml_missing") || inherits(caption_node, "xml_missing")) next

  caption_text <- gsub("\\s+", " ", html_text2(caption_node))
  figure_no <- sub("^Figure\\s+([0-9]+)\\..*$", "\\1", caption_text)
  figure_title <- sub("^Figure\\s+[0-9]+\\.\\s*", "", caption_text)
  src_rel <- xml_attr(img_node, "src")
  src_abs <- normalizePath(file.path(dirname(html_path), src_rel), mustWork = TRUE)
  out_name <- sprintf("Figure_%02d_%s.png", as.integer(figure_no), sanitize_filename(figure_title))
  out_path <- file.path(figure_dir, out_name)
  short_out_name <- sprintf("Fig%02d.png", as.integer(figure_no))
  short_out_path <- file.path(submission_ready_figure_dir, short_out_name)

  file.copy(src_abs, out_path, overwrite = TRUE)
  system2("/usr/bin/sips", c("-s", "dpiWidth", "300", "-s", "dpiHeight", "300", out_path), stdout = FALSE, stderr = FALSE)
  file.copy(src_abs, short_out_path, overwrite = TRUE)
  system2("/usr/bin/sips", c("-s", "dpiWidth", "300", "-s", "dpiHeight", "300", short_out_path), stdout = FALSE, stderr = FALSE)

  dpi_info <- suppressWarnings(system2("/usr/bin/sips", c("-g", "dpiWidth", "-g", "dpiHeight", out_path), stdout = TRUE, stderr = FALSE))
  figure_records[[i]] <- data.frame(
    number = as.integer(figure_no),
    caption = figure_title,
    source_file = basename(src_abs),
    export_file = basename(out_path),
    submission_ready_file = basename(short_out_path),
    dpi_info = paste(dpi_info, collapse = " | "),
    stringsAsFactors = FALSE
  )
}
figure_audit <- do.call(rbind, figure_records)
figure_audit <- figure_audit[order(figure_audit$number), , drop = FALSE]
figure_audit$status <- ifelse(figure_audit$number == seq_len(nrow(figure_audit)), "OK", "Check numbering")

table_nodes <- html_elements(doc, "table")
table_records <- vector("list", length(table_nodes))
all_tables_wb <- createWorkbook()

for (i in seq_along(table_nodes)) {
  node <- table_nodes[[i]]
  caption_node <- html_element(node, "caption")
  if (inherits(caption_node, "xml_missing")) next

  caption_text <- gsub("\\s+", " ", html_text2(caption_node))
  table_no <- sub("^Table\\s+([0-9]+)\\..*$", "\\1", caption_text)
  table_title <- sub("^Table\\s+[0-9]+\\.\\s*", "", caption_text)
  df <- html_table(node, header = TRUE, fill = TRUE)

  file_name <- sprintf("Table_%02d_%s.xlsx", as.integer(table_no), sanitize_filename(table_title))
  out_path <- file.path(table_dir, file_name)
  sheet_name <- sprintf("Table_%02d", as.integer(table_no))
  short_out_name <- sprintf("Tab%02d.xlsx", as.integer(table_no))
  short_out_path <- file.path(submission_ready_table_dir, short_out_name)

  write_table_workbook(df, caption_text, out_path, sheet_name)
  write_table_workbook(df, caption_text, short_out_path, sheet_name)

  addWorksheet(all_tables_wb, sheet_name)
  writeData(all_tables_wb, sheet_name, caption_text, startRow = 1, startCol = 1)
  writeDataTable(all_tables_wb, sheet_name, df, startRow = 3, startCol = 1, tableStyle = "TableStyleLight9")
  setColWidths(all_tables_wb, sheet_name, cols = 1:ncol(df), widths = "auto")

  table_records[[i]] <- data.frame(
    number = as.integer(table_no),
    caption = table_title,
    export_file = basename(out_path),
    submission_ready_file = basename(short_out_path),
    n_rows = nrow(df),
    n_cols = ncol(df),
    stringsAsFactors = FALSE
  )
}

table_audit <- do.call(rbind, table_records)
table_audit <- table_audit[order(table_audit$number), , drop = FALSE]
table_audit$status <- ifelse(table_audit$number == seq_len(nrow(table_audit)), "OK", "Check numbering")

saveWorkbook(all_tables_wb, file.path(table_dir, "All_Tables.xlsx"), overwrite = TRUE)

audit_wb <- createWorkbook()
addWorksheet(audit_wb, "Figures")
writeDataTable(audit_wb, "Figures", figure_audit)
setColWidths(audit_wb, "Figures", cols = 1:ncol(figure_audit), widths = "auto")
addWorksheet(audit_wb, "Tables")
writeDataTable(audit_wb, "Tables", table_audit)
setColWidths(audit_wb, "Tables", cols = 1:ncol(table_audit), widths = "auto")
saveWorkbook(audit_wb, file.path(audit_dir, "caption_audit.xlsx"), overwrite = TRUE)
saveWorkbook(audit_wb, file.path(submission_ready_audit_dir, "caption_audit.xlsx"), overwrite = TRUE)

write.csv(figure_audit, file.path(audit_dir, "figure_caption_audit.csv"), row.names = FALSE)
write.csv(table_audit, file.path(audit_dir, "table_caption_audit.csv"), row.names = FALSE)
write.csv(figure_audit, file.path(submission_ready_audit_dir, "figure_caption_audit.csv"), row.names = FALSE)
write.csv(table_audit, file.path(submission_ready_audit_dir, "table_caption_audit.csv"), row.names = FALSE)

cat("Export completed to:", asset_dir, "\n")
cat("Submission-ready export completed to:", submission_ready_dir, "\n")
cat("Figures:", nrow(figure_audit), "\n")
cat("Tables:", nrow(table_audit), "\n")
