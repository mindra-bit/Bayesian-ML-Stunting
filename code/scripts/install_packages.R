cran_pkgs <- c(
  "rmarkdown", "readxl", "readr", "dplyr", "tidyr", "purrr", "stringr", "janitor",
  "tibble", "sf", "spdep", "Matrix", "ggplot2", "patchwork", "scales", "ggspatial",
  "zoo", "Metrics", "xgboost", "ranger", "glmnet", "knitr", "brinla", "openxlsx",
  "xml2", "rvest", "shiny", "leaflet", "DT", "htmltools"
)

missing_cran <- cran_pkgs[!vapply(cran_pkgs, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_cran) > 0) {
  install.packages(missing_cran, repos = "https://cloud.r-project.org")
}

if (!requireNamespace("INLA", quietly = TRUE)) {
  install.packages(
    "INLA",
    repos = c(getOption("repos"), INLA = "https://inla.r-inla-download.org/R/stable")
  )
}

cat("Package installation check complete.\n")
