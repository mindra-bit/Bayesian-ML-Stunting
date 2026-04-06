suppressPackageStartupMessages({
  library(shiny)
  library(leaflet)
  library(sf)
  library(dplyr)
  library(tidyr)
  library(DT)
  library(ggplot2)
  library(scales)
  library(htmltools)
})

required_packages <- c("shiny", "leaflet", "sf", "dplyr", "tidyr", "DT", "ggplot2", "scales", "htmltools")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop(
    "Missing required packages: ",
    paste(missing_packages, collapse = ", "),
    ". Install them before launching the app.",
    call. = FALSE
  )
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

label_map <- c(
  mother_education = "Mother Education",
  poverty_rate = "Poverty Rate",
  pus_bnpt_coverage = "PUS BNPT Coverage",
  maternal_kek_supplement = "Maternal KEK Supplement",
  maternal_ifa_90 = "Maternal IFA Coverage",
  exclusive_breastfeeding = "Exclusive Breastfeeding",
  mpasi_coverage = "Complementary Feeding Coverage",
  growth_monitoring = "Growth Monitoring",
  undernourished_supplement = "Undernourished Supplement",
  basic_immunization = "Basic Immunization",
  stop_open_defecation = "Stop Open Defecation",
  safe_drinking_water = "Safe Drinking Water",
  proper_sanitation = "Proper Sanitation"
)

cluster_palette <- c(
  "Persistent hotspot" = "#8f1d14",
  "Emerging hotspot" = "#c7582b",
  "Isolated high-risk" = "#e5a04c",
  "Transition / uncertain" = "#f7f7f2",
  "Isolated low-risk" = "#a7d08f",
  "Emerging coldspot" = "#4f9764",
  "Persistent coldspot" = "#1d5b3a"
)

metric_palettes <- list(
  prevalence = colorBin(
    palette = c("#1d5b3a", "#85bc84", "#f7f7f2", "#e8a669", "#8f1d14"),
    bins = c(0, 2, 4, 6, 10, 20, 100),
    na.color = "#dedbd4"
  ),
  rr = colorBin(
    palette = c("#1d5b3a", "#85bc84", "#f7f7f2", "#e8a669", "#8f1d14"),
    bins = c(0, 0.5, 0.75, 1, 1.5, 2.5, 6),
    na.color = "#dedbd4"
  ),
  prob = colorBin(
    palette = c("#1d5b3a", "#85bc84", "#f7f7f2", "#e8a669", "#8f1d14"),
    bins = c(0, 0.2, 0.4, 0.6, 0.8, 1),
    na.color = "#dedbd4"
  )
)

prevalence_class_levels <- c(
  "<2.5%: very low",
  "2.5 to <10%: low",
  "10 to <20%: medium",
  "20 to <30%: high",
  ">=30%: very high"
)

prevalence_class_palette <- c(
  "<2.5%: very low" = "#1a9850",
  "2.5 to <10%: low" = "#91cf60",
  "10 to <20%: medium" = "#fee08b",
  "20 to <30%: high" = "#fc8d59",
  ">=30%: very high" = "#d73027"
)

classify_prevalence <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x < 2.5 ~ "<2.5%: very low",
    x >= 2.5 & x < 10 ~ "2.5 to <10%: low",
    x >= 10 & x < 20 ~ "10 to <20%: medium",
    x >= 20 & x < 30 ~ "20 to <30%: high",
    x >= 30 ~ ">=30%: very high",
    TRUE ~ NA_character_
  )
}

rr_class_levels <- c(
  "<0.75: below national baseline",
  "0.75 to <1.00: slightly below baseline",
  "1.00 to <1.25: slightly above baseline",
  "1.25 to <1.50: elevated",
  ">=1.50: high relative risk"
)

rr_class_palette <- c(
  "<0.75: below national baseline" = "#1a9850",
  "0.75 to <1.00: slightly below baseline" = "#91cf60",
  "1.00 to <1.25: slightly above baseline" = "#fee08b",
  "1.25 to <1.50: elevated" = "#fc8d59",
  ">=1.50: high relative risk" = "#d73027"
)

classify_rr <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x < 0.75 ~ "<0.75: below national baseline",
    x >= 0.75 & x < 1.00 ~ "0.75 to <1.00: slightly below baseline",
    x >= 1.00 & x < 1.25 ~ "1.00 to <1.25: slightly above baseline",
    x >= 1.25 & x < 1.50 ~ "1.25 to <1.50: elevated",
    x >= 1.50 ~ ">=1.50: high relative risk",
    TRUE ~ NA_character_
  )
}

prob_class_levels <- c(
  "<0.20: strong low-risk evidence",
  "0.20 to <0.40: low-risk leaning",
  "0.40 to <0.60: uncertain",
  "0.60 to <0.80: high-risk leaning",
  ">=0.80: strong high-risk evidence"
)

prob_class_palette <- c(
  "<0.20: strong low-risk evidence" = "#1a9850",
  "0.20 to <0.40: low-risk leaning" = "#91cf60",
  "0.40 to <0.60: uncertain" = "#fee08b",
  "0.60 to <0.80: high-risk leaning" = "#fc8d59",
  ">=0.80: strong high-risk evidence" = "#d73027"
)

classify_prob <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x < 0.20 ~ "<0.20: strong low-risk evidence",
    x >= 0.20 & x < 0.40 ~ "0.20 to <0.40: low-risk leaning",
    x >= 0.40 & x < 0.60 ~ "0.40 to <0.60: uncertain",
    x >= 0.60 & x < 0.80 ~ "0.60 to <0.80: high-risk leaning",
    x >= 0.80 ~ ">=0.80: strong high-risk evidence",
    TRUE ~ NA_character_
  )
}

humanize_code <- function(x) {
  if (is.na(x) || !nzchar(x)) {
    return(NA_character_)
  }

  if (x %in% c("eta_hat_bayes", "Bayesian Linear Predictor")) {
    return("Bayesian Linear Predictor")
  }
  if (x %in% c("spatial_field_hat", "Estimated Spatial Field")) {
    return("Estimated Spatial Field")
  }
  if (x %in% c("t_index", "Temporal Index")) {
    return("Temporal Index")
  }

  x <- sub("^z_", "", x)

  if (grepl("^W_", x)) {
    base <- sub("^W_", "", x)
    return(paste(label_map[[base]] %||% tools::toTitleCase(gsub("_", " ", base)), "Spatial Lag"))
  }

  if (grepl("_lag\\d+$", x)) {
    base <- sub("_lag\\d+$", "", x)
    return(paste(label_map[[base]] %||% tools::toTitleCase(gsub("_", " ", base)), "Temporal Lag"))
  }

  label_map[[x]] %||% tools::toTitleCase(gsub("_", " ", x))
}

safe_row_value <- function(row, name) {
  if (!(name %in% names(row))) {
    return(NA_real_)
  }
  value <- row[[name]]
  if (length(value) == 0) {
    return(NA_real_)
  }
  value[[1]]
}

safe_row_text <- function(row, name) {
  if (!(name %in% names(row))) {
    return(NA_character_)
  }
  value <- row[[name]]
  if (length(value) == 0) {
    return(NA_character_)
  }
  as.character(value[[1]])
}

classify_feature <- function(x) {
  if (x %in% c("eta_hat_bayes", "spatial_field_hat", "t_index")) {
    return("Derived Bayesian Feature")
  }
  if (grepl("^W_", x) || grepl("^z_W_", x)) {
    return("Covariate-Based Spatial Lag")
  }
  if (grepl("_lag\\d+$", x) || grepl("_lag\\d+$", sub("^z_", "", x))) {
    return("Covariate-Based Temporal Lag")
  }
  "Covariate-Based Current Term"
}

format_pct <- function(x, digits = 2, suffix = "%") {
  ifelse(is.na(x), "-", paste0(number(x, accuracy = 10^(-digits), big.mark = ".", decimal.mark = ",", trim = TRUE), suffix))
}

format_num <- function(x, digits = 3) {
  ifelse(is.na(x), "-", number(x, accuracy = 10^(-digits), big.mark = ".", decimal.mark = ",", trim = TRUE))
}

format_prob <- function(x, digits = 3) {
  ifelse(is.na(x), "-", number(x, accuracy = 10^(-digits), decimal.mark = ",", trim = TRUE))
}

weighted_prevalence_pct <- function(df, value_col = "y", weight_col = "n") {
  100 * sum(df[[value_col]], na.rm = TRUE) / sum(df[[weight_col]], na.rm = TRUE)
}

datatable_export <- function(data, page_length = 10, selection = "none", dom = "Bfrtip") {
  datatable(
    data,
    rownames = FALSE,
    selection = selection,
    class = "compact stripe hover",
    extensions = "Buttons",
    options = list(
      pageLength = page_length,
      scrollX = TRUE,
      dom = dom,
      buttons = c("copy", "csv", "excel")
    )
  )
}

resolve_paths <- function() {
  frame_path <- tryCatch(normalizePath(dirname(sys.frame(1)$ofile), mustWork = FALSE), error = function(e) NA_character_)
  cwd_path <- normalizePath(getwd(), mustWork = FALSE)
  candidates <- unique(c(
    frame_path,
    cwd_path,
    normalizePath(file.path(cwd_path, "stunting_results_app"), mustWork = FALSE)
  ))
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]

  app_dir <- candidates[file.exists(file.path(candidates, "app.R"))][1] %||% cwd_path
  list(app_dir = app_dir)
}

paths <- resolve_paths()
app_dir <- paths$app_dir

load_csv <- function(...) {
  path <- file.path(...)
  if (!file.exists(path)) {
    stop("Required file not found: ", path, call. = FALSE)
  }
  read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
}

if (!file.exists(file.path(app_dir, "Indonesia.rds"))) {
  stop(
    "Cannot find `Indonesia.rds` in app directory: ",
    app_dir,
    call. = FALSE
  )
}

indo <- readRDS(file.path(app_dir, "Indonesia.rds"))
indo <- sf::st_make_valid(indo)

panel <- load_csv(app_dir, "outputs", "cleaned_stunting_panel.csv")
forecast <- load_csv(app_dir, "outputs", "forecast_results.csv")
clusters_current <- load_csv(app_dir, "outputs", "spatiotemporal_clusters.csv")
clusters_forecast <- load_csv(app_dir, "outputs", "forecast_exceedance_clusters.csv")
annual_prev <- load_csv(app_dir, "outputs", "annual_weighted_prevalence.csv")
factors_tbl <- load_csv(app_dir, "outputs", "main_spatiotemporal_factors.csv")
selection_tbl <- load_csv(app_dir, "outputs", "variable_selection_results.csv")
importance_tbl <- load_csv(app_dir, "outputs", "ml_residual_importance.csv")
papua_priority_tbl <- load_csv(app_dir, "papua_focus_outputs", "tables", "Table_06_Papua_Priority_Districts.csv")
papua_forecast_summary <- load_csv(app_dir, "papua_focus_outputs", "tables", "Table_05_Papua_Forecast_Summary.csv")
hybrid_objects <- readRDS(file.path(app_dir, "outputs", "hybrid_model_objects.rds"))

panel_map <- panel %>%
  transmute(
    id,
    year,
    province,
    district_city,
    observed_pct = prevalence_obs_pct,
    bayes_pct = fitted_prevalence_pct,
    hybrid_pct = 100 * p_hat_hybrid,
    rr_bayes = RR_hat,
    rr_hybrid = RR_hat_hybrid,
    prob_rr_gt1 = prob_RR_gt1,
    cluster_label = NA_character_
  ) %>%
  left_join(
    clusters_current %>% select(id, year, cluster_label),
    by = c("id", "year"),
    relationship = "many-to-one"
  ) %>%
  mutate(cluster_label = coalesce(cluster_label.y, cluster_label.x)) %>%
  select(-cluster_label.x, -cluster_label.y)

forecast_map <- forecast %>%
  transmute(
    id,
    year,
    province,
    district_city,
    bayes_pct = prevalence_bayes_pct,
    hybrid_pct = prevalence_hybrid_pct,
    ar_only_pct = prevalence_ar_only_pct,
    prob_rr_gt1 = prob_RR_gt1,
    cluster_label = NA_character_,
    rr_bayes = NA_real_
  ) %>%
  left_join(
    clusters_forecast %>% select(id, year, cluster_label, RR_hat_bayes),
    by = c("id", "year"),
    relationship = "many-to-one"
  ) %>%
  mutate(
    cluster_label = coalesce(cluster_label.y, cluster_label.x),
    rr_bayes = coalesce(RR_hat_bayes, rr_bayes)
  ) %>%
  select(-cluster_label.x, -cluster_label.y, -RR_hat_bayes)

district_lookup <- panel %>%
  distinct(id, province, district_city) %>%
  arrange(province, district_city)

province_choices <- sort(unique(district_lookup$province))

indo <- indo %>%
  left_join(district_lookup, by = "id") %>%
  mutate(
    district_label = coalesce(district_city, KAB_KOTA),
    is_papua = grepl("^Papua", province, ignore.case = TRUE)
  )

panel_years <- sort(unique(panel_map$year))
forecast_years <- sort(unique(forecast_map$year))
all_years <- sort(unique(c(panel_years, forecast_years)))

papua_ids <- district_lookup %>% filter(grepl("^Papua", province, ignore.case = TRUE)) %>% pull(id)
default_id <- panel_map %>%
  filter(year == max(panel_years, na.rm = TRUE)) %>%
  arrange(desc(observed_pct)) %>%
  slice(1) %>%
  pull(id)
if (length(default_id) == 0 || is.na(default_id)) default_id <- district_lookup$id[[1]]

current_papua_2024 <- panel %>%
  filter(year == max(panel_years), grepl("^Papua", province, ignore.case = TRUE)) %>%
  summarise(value = weighted_prevalence_pct(pick(everything()))) %>%
  pull(value)

summary_cards <- list(
  national_2024 = annual_prev %>% filter(year == max(year)) %>% pull(prevalence_weighted_pct) %>% .[[1]],
  papua_2024 = current_papua_2024,
  selected_weight = hybrid_objects$selected_weight_label %||% "-",
  best_hybrid = c(xgboost = "XGBoost", random_forest = "Random Forest", elastic_net = "Elastic Net")[[hybrid_objects$best_hybrid_method]] %||% hybrid_objects$best_hybrid_method,
  forecast_papua_2027 = papua_forecast_summary %>% filter(Year == max(Year)) %>% pull(`Hybrid forecast (%)`) %>% .[[1]]
)

papua_annual_tbl <- panel %>%
  filter(grepl("^Papua", province, ignore.case = TRUE)) %>%
  group_by(year) %>%
  summarise(
    stunting_cases = sum(y, na.rm = TRUE),
    under5_population = sum(n, na.rm = TRUE),
    papua_prevalence_pct = 100 * stunting_cases / under5_population,
    .groups = "drop"
  )

national_vs_papua_tbl <- annual_prev %>%
  select(year, national_prevalence_pct = prevalence_weighted_pct) %>%
  left_join(papua_annual_tbl %>% select(year, papua_prevalence_pct), by = "year")

papua_default_id <- papua_priority_tbl %>%
  slice(1) %>%
  pull(District)
papua_default_id <- district_lookup %>%
  filter(district_city == papua_default_id, grepl("^Papua", province, ignore.case = TRUE)) %>%
  pull(id) %>%
  .[[1]] %||% papua_ids[[1]]

layer_meta <- function(layer_key) {
  switch(
    layer_key,
    observed = list(title = "Observed prevalence", type = "prevalence", years = panel_years, value_col = "observed_pct", legend = "Prevalence class"),
    bayes_fit = list(title = "Bayesian fitted prevalence", type = "prevalence", years = panel_years, value_col = "bayes_pct", legend = "Prevalence class"),
    hybrid_fit = list(title = "Hybrid fitted prevalence", type = "prevalence", years = panel_years, value_col = "hybrid_pct", legend = "Prevalence class"),
    rr = list(title = "Bayesian relative risk", type = "rr", years = panel_years, value_col = "rr_bayes", legend = "Relative risk class"),
    prob = list(title = "Posterior exceedance probability", type = "prob", years = panel_years, value_col = "prob_rr_gt1", legend = "Exceedance class"),
    cluster = list(title = "Spatiotemporal cluster", type = "cluster", years = panel_years, value_col = "cluster_label", legend = "Cluster"),
    bayes_fc = list(title = "Bayesian forecast", type = "prevalence", years = forecast_years, value_col = "bayes_pct", legend = "Prevalence class"),
    hybrid_fc = list(title = "Hybrid forecast", type = "prevalence", years = forecast_years, value_col = "hybrid_pct", legend = "Prevalence class"),
    ar_fc = list(title = "AR-only forecast", type = "prevalence", years = forecast_years, value_col = "ar_only_pct", legend = "Prevalence class"),
    cluster_fc = list(title = "Forecast cluster", type = "cluster", years = forecast_years, value_col = "cluster_label", legend = "Cluster")
  )
}

legend_spec <- function(layer_info) {
  if (identical(layer_info$type, "cluster")) {
    return(list(
      colors = unname(cluster_palette),
      labels = names(cluster_palette),
      title = layer_info$legend
    ))
  }

  if (identical(layer_info$type, "prevalence")) {
    return(list(
      colors = unname(prevalence_class_palette),
      labels = prevalence_class_levels,
      title = layer_info$legend
    ))
  }

  if (identical(layer_info$type, "rr")) {
    return(list(
      colors = unname(rr_class_palette),
      labels = rr_class_levels,
      title = layer_info$legend
    ))
  }

  list(
    colors = unname(prob_class_palette),
    labels = prob_class_levels,
    title = layer_info$legend
  )
}

legend_html <- function(layer_info) {
  spec <- legend_spec(layer_info)

  rows <- lapply(seq_along(spec$labels), function(i) {
    div(
      class = "paper-legend__row",
      span(
        class = "paper-legend__swatch",
        style = paste0("background:", spec$colors[[i]], ";")
      ),
      span(class = "paper-legend__label", spec$labels[[i]])
    )
  })

  as.character(
    div(
      class = "paper-legend",
      div(class = "paper-legend__title", spec$title),
      div(class = "paper-legend__body", rows)
    )
  )
}

map_caption_content <- function(layer_info, year_value, scope_label) {
  scope_text <- if (identical(scope_label, "Papua")) {
    paste0("Papua map, ", year_value)
  } else {
    paste0("Indonesia map, ", year_value)
  }

  body <- switch(
    layer_info$type,
    prevalence = HTML(paste0(
      "<strong>Active class intervals for ", layer_info$title, " (", scope_text, "):</strong> ",
      "&lt;2.5% = very low; 2.5 to &lt;10% = low; 10 to &lt;20% = medium; 20 to &lt;30% = high; &ge;30% = very high."
    )),
    rr = HTML(paste0(
      "<strong>Active class intervals for ", layer_info$title, " (", scope_text, "):</strong> ",
      "&lt;0.75 = below national baseline; 0.75 to &lt;1.00 = slightly below baseline; 1.00 to &lt;1.25 = slightly above baseline; 1.25 to &lt;1.50 = elevated; &ge;1.50 = high relative risk."
    )),
    prob = HTML(paste0(
      "<strong>Active class intervals for ", layer_info$title, " (", scope_text, "):</strong> ",
      "&lt;0.20 = strong low-risk evidence; 0.20 to &lt;0.40 = low-risk leaning; 0.40 to &lt;0.60 = uncertain; 0.60 to &lt;0.80 = high-risk leaning; &ge;0.80 = strong high-risk evidence."
    )),
    cluster = HTML(paste0(
      "<strong>Active classification rules for ", layer_info$title, " (", scope_text, "):</strong> ",
      "hotspot evidence requires P(RR &gt; 1 | data) &ge; 0.80, coldspot evidence requires P(RR &gt; 1 | data) &le; 0.20; persistent classes also require spatial support &ge; 0.50 and temporal support &ge; 2/3; emerging classes require spatial support &ge; 0.50 but temporal support &lt; 2/3; isolated classes have spatial support &lt; 0.50."
    ))
  )

  div(class = "map-caption", body)
}

get_layer_data <- function(layer_key, year_value) {
  if (layer_key %in% c("observed", "bayes_fit", "hybrid_fit", "rr", "prob", "cluster")) {
    panel_map %>% filter(year == year_value)
  } else {
    forecast_map %>% filter(year == year_value)
  }
}

build_popup <- function(row, layer_key) {
  layer_info <- layer_meta(layer_key)
  metric_col <- layer_info$value_col
  metric_value <- safe_row_value(row, metric_col)
  observed_value <- safe_row_value(row, "observed_pct")
  bayes_value <- safe_row_value(row, "bayes_pct")
  hybrid_value <- safe_row_value(row, "hybrid_pct")
  ar_only_value <- safe_row_value(row, "ar_only_pct")
  rr_value <- safe_row_value(row, "rr_bayes")
  prob_value <- safe_row_value(row, "prob_rr_gt1")
  cluster_value <- safe_row_text(row, "cluster_label")
  district_label <- safe_row_text(row, "district_label")
  province_name <- safe_row_text(row, "province")
  year_value <- safe_row_value(row, "year")

  metric_display <- switch(
    layer_info$type,
    prevalence = format_pct(metric_value),
    rr = format_num(metric_value, 3),
    prob = format_prob(metric_value, 3),
    cluster = metric_value %||% "-",
    "-"
  )

  htmltools::HTML(paste0(
    "<div style='min-width:220px;font-family:IBM Plex Sans,Segoe UI,sans-serif;'>",
    "<div style='font-size:13px;font-weight:700;color:#24160f;'>", district_label, "</div>",
    "<div style='font-size:11px;color:#6e6257;margin:2px 0 8px 0;'>", province_name, "</div>",
    "<div style='font-size:11px;line-height:1.5;'>",
    "<b>Year:</b> ", year_value, "<br/>",
    "<b>", layer_info$title, ":</b> ", metric_display, "<br/>",
    if (!is.na(observed_value)) paste0("<b>Observed:</b> ", format_pct(observed_value), "<br/>") else "",
    if (!is.na(bayes_value)) paste0("<b>Bayesian:</b> ", format_pct(bayes_value), "<br/>") else "",
    if (!is.na(hybrid_value)) paste0("<b>Hybrid:</b> ", format_pct(hybrid_value), "<br/>") else "",
    if (!is.na(ar_only_value)) paste0("<b>AR-only:</b> ", format_pct(ar_only_value), "<br/>") else "",
    if (!is.na(rr_value)) paste0("<b>RR:</b> ", format_num(rr_value), "<br/>") else "",
    if (!is.na(prob_value)) paste0("<b>P(RR &gt; 1):</b> ", format_prob(prob_value), "<br/>") else "",
    if (!is.na(cluster_value)) paste0("<b>Cluster:</b> ", cluster_value) else "",
    "</div></div>"
  ))
}

build_detail_table <- function(id_value) {
  hist_tbl <- panel_map %>%
    filter(id == id_value) %>%
    transmute(
      Year = year,
      `Observed (%)` = round(observed_pct, 2),
      `Bayesian fitted (%)` = round(bayes_pct, 2),
      `Hybrid fitted (%)` = round(hybrid_pct, 2),
      `RR` = round(rr_bayes, 3),
      `P(RR>1)` = round(prob_rr_gt1, 3),
      Cluster = cluster_label
    )

  fc_tbl <- forecast_map %>%
    filter(id == id_value) %>%
    transmute(
      Year = year,
      `Observed (%)` = NA_real_,
      `Bayesian fitted (%)` = round(bayes_pct, 2),
      `Hybrid fitted (%)` = round(hybrid_pct, 2),
      `AR-only (%)` = round(ar_only_pct, 2),
      `RR` = round(rr_bayes, 3),
      `P(RR>1)` = round(prob_rr_gt1, 3),
      Cluster = cluster_label
    )

  hist_tbl <- hist_tbl %>% mutate(`AR-only (%)` = NA_real_, .after = `Hybrid fitted (%)`)
  bind_rows(hist_tbl, fc_tbl) %>% arrange(Year)
}

build_trajectory_data <- function(id_value) {
  hist_part <- panel_map %>%
    filter(id == id_value) %>%
    transmute(
      year,
      Observed = observed_pct,
      `Bayesian fitted` = bayes_pct,
      `Hybrid fitted` = hybrid_pct
    )

  fc_part <- forecast_map %>%
    filter(id == id_value) %>%
    transmute(
      year,
      `Bayesian forecast` = bayes_pct,
      `Hybrid forecast` = hybrid_pct,
      `AR-only forecast` = ar_only_pct
    )

  anchor <- hist_part %>% filter(year == max(year, na.rm = TRUE))

  bind_rows(
    hist_part %>% pivot_longer(-year, names_to = "series", values_to = "value"),
    bind_rows(
      anchor %>% transmute(year, `Bayesian forecast` = `Bayesian fitted`) %>% pivot_longer(-year, names_to = "series", values_to = "value"),
      fc_part %>% select(year, `Bayesian forecast`) %>% pivot_longer(-year, names_to = "series", values_to = "value"),
      anchor %>% transmute(year, `Hybrid forecast` = `Hybrid fitted`) %>% pivot_longer(-year, names_to = "series", values_to = "value"),
      fc_part %>% select(year, `Hybrid forecast`) %>% pivot_longer(-year, names_to = "series", values_to = "value"),
      anchor %>% transmute(year, `AR-only forecast` = Observed) %>% pivot_longer(-year, names_to = "series", values_to = "value"),
      fc_part %>% select(year, `AR-only forecast`) %>% pivot_longer(-year, names_to = "series", values_to = "value")
    )
  ) %>%
    filter(!is.na(value))
}

apply_map_colors <- function(sf_data, layer_info) {
  out <- sf_data
  out$map_value <- out[[layer_info$value_col]]

  if (layer_info$type == "cluster") {
    out$map_fill <- unname(cluster_palette[as.character(out$map_value)])
    out$map_fill[is.na(out$map_fill)] <- "#dedbd4"
    out$map_class <- as.character(out$map_value)
  } else if (identical(layer_info$type, "prevalence")) {
    out$map_class <- classify_prevalence(out$map_value)
    out$map_fill <- unname(prevalence_class_palette[out$map_class])
    out$map_fill[is.na(out$map_fill)] <- "#dedbd4"
  } else if (identical(layer_info$type, "rr")) {
    out$map_class <- classify_rr(out$map_value)
    out$map_fill <- unname(rr_class_palette[out$map_class])
    out$map_fill[is.na(out$map_fill)] <- "#dedbd4"
  } else {
    out$map_class <- classify_prob(out$map_value)
    out$map_fill <- unname(prob_class_palette[out$map_class])
    out$map_fill[is.na(out$map_fill)] <- "#dedbd4"
  }

  out
}

build_static_map_plot <- function(sf_data, layer_info, title_text, subtitle_text = NULL) {
  base_theme <- theme_minimal(base_family = "IBM Plex Sans") +
    theme(
      plot.background = element_rect(fill = "#f7f7f2", color = NA),
      panel.background = element_rect(fill = "#f7f7f2", color = NA),
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      plot.title = element_text(face = "bold", family = "Space Grotesk", size = 16),
      plot.subtitle = element_text(color = "#5e534a", size = 10)
    )

  if (layer_info$type == "cluster") {
    ggplot(sf_data) +
      geom_sf(aes(fill = factor(map_class, levels = names(cluster_palette))), color = "#7a7a78", linewidth = 0.18) +
      scale_fill_manual(values = cluster_palette, breaks = names(cluster_palette), limits = names(cluster_palette), na.value = "#d8d1c7", drop = FALSE, name = layer_info$legend) +
      labs(title = title_text, subtitle = subtitle_text) +
      base_theme
  } else if (layer_info$type == "prevalence") {
    ggplot(sf_data) +
      geom_sf(aes(fill = factor(map_class, levels = prevalence_class_levels)), color = "#7a7a78", linewidth = 0.18) +
      scale_fill_manual(values = prevalence_class_palette, breaks = prevalence_class_levels, limits = prevalence_class_levels, na.value = "#d8d1c7", drop = FALSE, name = layer_info$legend) +
      labs(title = title_text, subtitle = subtitle_text) +
      base_theme
  } else if (layer_info$type == "rr") {
    ggplot(sf_data) +
      geom_sf(aes(fill = factor(map_class, levels = rr_class_levels)), color = "#7a7a78", linewidth = 0.18) +
      scale_fill_manual(values = rr_class_palette, breaks = rr_class_levels, limits = rr_class_levels, na.value = "#d8d1c7", drop = FALSE, name = layer_info$legend) +
      labs(title = title_text, subtitle = subtitle_text) +
      base_theme
  } else {
    ggplot(sf_data) +
      geom_sf(aes(fill = factor(map_class, levels = prob_class_levels)), color = "#7a7a78", linewidth = 0.18) +
      scale_fill_manual(values = prob_class_palette, breaks = prob_class_levels, limits = prob_class_levels, na.value = "#d8d1c7", drop = FALSE, name = layer_info$legend) +
      labs(title = title_text, subtitle = subtitle_text) +
      base_theme
  }
}

results_table_current <- function(layer_key, year_value, province_filter = "All Indonesia") {
  if (length(year_value) != 1 || is.na(year_value)) {
    return(data.frame())
  }

  if (layer_key %in% c("observed", "bayes_fit", "hybrid_fit", "rr", "prob", "cluster")) {
    out <- panel_map %>%
      filter(year == year_value) %>%
      transmute(
        id,
        Province = province,
        District = district_city,
        `Observed (%)` = round(observed_pct, 2),
        `Bayesian fitted (%)` = round(bayes_pct, 2),
        `Hybrid fitted (%)` = round(hybrid_pct, 2),
        `Relative risk` = round(rr_bayes, 3),
        `P(RR>1)` = round(prob_rr_gt1, 3),
        Cluster = cluster_label
      ) %>%
      arrange(desc(`Observed (%)`))
  } else {
    out <- forecast_map %>%
      filter(year == year_value) %>%
      transmute(
        id,
        Province = province,
        District = district_city,
        `Bayesian forecast (%)` = round(bayes_pct, 2),
        `Hybrid forecast (%)` = round(hybrid_pct, 2),
        `AR-only forecast (%)` = round(ar_only_pct, 2),
        `Relative risk` = round(rr_bayes, 3),
        `P(RR>1)` = round(prob_rr_gt1, 3),
        Cluster = cluster_label
      ) %>%
      arrange(desc(`Bayesian forecast (%)`))
  }

  if (!identical(province_filter, "All Indonesia")) {
    out <- out %>% filter(Province == province_filter)
  }

  out
}

factors_tbl <- factors_tbl %>%
  mutate(
    Term = vapply(term, humanize_code, character(1)),
    `Odds ratio` = round(odds_ratio, 3),
    `95% CrI lower` = round(or_lcl, 3),
    `95% CrI upper` = round(or_ucl, 3),
    `Posterior mean` = round(mean, 3)
  ) %>%
  transmute(
    `Factor group` = factor_group,
    Term,
    `Posterior mean`,
    `Odds ratio`,
    `95% CrI lower`,
    `95% CrI upper`,
    Direction = direction
  )

selection_tbl <- selection_tbl %>%
  mutate(
    Predictor = vapply(predictor, humanize_code, character(1)),
    `Posterior mean` = round(posterior_mean, 3),
    `95% CrI lower` = round(posterior_lcl, 3),
    `95% CrI upper` = round(posterior_ucl, 3)
  ) %>%
  transmute(
    Predictor,
    Component = component,
    `Posterior mean`,
    `95% CrI lower`,
    `95% CrI upper`,
    Status = status,
    `Selection rule` = selection_rule,
    Basis = basis
  )

importance_tbl <- importance_tbl %>%
  mutate(
    `Feature class` = vapply(feature, classify_feature, character(1)),
    Feature = vapply(feature, humanize_code, character(1)),
    Model = model,
    `Importance value` = round(importance_value, 3)
  ) %>%
  transmute(Model, `Feature class`, Feature, `Importance value`) %>%
  arrange(Model, desc(`Importance value`))

papua_priority_tbl <- papua_priority_tbl %>%
  mutate(
    `RR 2024` = round(`RR 2024`, 3),
    `P(RR>1 | data)` = round(`P(RR>1 | data)`, 3),
    `Bayesian 2027 (%)` = round(`Bayesian 2027 (%)`, 2),
    `Hybrid 2027 (%)` = round(`Hybrid 2027 (%)`, 2),
    `Hybrid - Bayesian (pp)` = round(`Hybrid - Bayesian (pp)`, 2)
  )

ui <- fluidPage(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = ""),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:wght@300;400;500;600;700&family=Space+Grotesk:wght@500;700&display=swap"),
    tags$style(HTML(" 
      :root {
        --ink:#17314d;
        --paper:#f7fbff;
        --panel:rgba(255,255,255,0.82);
        --line:rgba(255,255,255,0.96);
        --muted:#4c6480;
        --accent:#ff8a23;
        --accent-soft:#ffd873;
        --pink:#ff8bc2;
        --purple:#8f83ff;
        --cyan:#5ecfff;
        --teal:#59d8c6;
        --yellow:#ffe67a;
        --sand:rgba(255,255,255,0.44);
        --navy:#1a5ea8;
        --navy-soft:#4c8cde;
      }
      html, body {
        background:
          radial-gradient(circle at 12% 10%, rgba(255,255,255,0.50) 0, rgba(255,255,255,0) 18%),
          radial-gradient(circle at 84% 12%, rgba(255,214,115,0.28) 0, rgba(255,214,115,0) 18%),
          radial-gradient(circle at 78% 78%, rgba(94,207,255,0.20) 0, rgba(94,207,255,0) 24%),
          linear-gradient(180deg, #dff6ff 0%, #9ce0ff 38%, #61bff5 100%);
        color: var(--ink);
        font-family: 'IBM Plex Sans', sans-serif;
      }
      .container-fluid { padding: 14px 18px 24px 18px; position:relative; }
      .title-wrap {
        display:flex; justify-content:space-between; gap:12px; align-items:flex-end;
        margin-bottom:12px; flex-wrap:wrap;
      }
      .title-block h1 {
        margin:0; font-family:'Space Grotesk', sans-serif; font-size:28px; font-weight:700; letter-spacing:-0.03em;
        color:#162033;
        text-shadow:0 1px 0 rgba(255,255,255,0.35);
      }
      .title-block p {
        margin:4px 0 0 0; max-width:760px; color:var(--muted); font-size:12px; line-height:1.45;
      }
      .badge-strip { display:flex; gap:8px; flex-wrap:wrap; }
      .meta-badge {
        padding:7px 10px; border-radius:999px; border:2px solid rgba(255,255,255,.98);
        background:linear-gradient(135deg, rgba(255,255,255,.86), rgba(255,255,255,.70));
        color:var(--ink); font-size:11px; font-weight:700;
        box-shadow:0 10px 20px rgba(23,49,77,.08);
      }
      .badge-strip .meta-badge:nth-child(1) { background:linear-gradient(135deg, rgba(94,207,255,.22), rgba(255,255,255,.82)); }
      .badge-strip .meta-badge:nth-child(2) { background:linear-gradient(135deg, rgba(255,139,194,.16), rgba(255,255,255,.82)); }
      .badge-strip .meta-badge:nth-child(3) { background:linear-gradient(135deg, rgba(255,138,35,.18), rgba(255,255,255,.82)); }
      .metric-grid {
        display:grid; grid-template-columns:repeat(5, minmax(0,1fr)); gap:8px; margin-bottom:10px;
      }
      .metric-card {
        border:2px solid rgba(255,255,255,.95);
        border-radius:18px; padding:9px 11px;
        box-shadow:0 12px 22px rgba(23,49,77,.08);
        backdrop-filter: blur(10px);
      }
      .metric-label { font-size:11px; text-transform:uppercase; letter-spacing:.08em; color:#111827; font-weight:700; }
      .metric-value { margin-top:4px; font-family:'Space Grotesk', sans-serif; font-size:22px; font-weight:700; line-height:1; }
      .metric-foot { margin-top:3px; font-size:9px; color:var(--muted); }
      .metric-grid .metric-card:nth-child(1) { background:linear-gradient(160deg, rgba(255,255,255,.92), rgba(255,243,191,.92)); }
      .metric-grid .metric-card:nth-child(2) { background:linear-gradient(160deg, rgba(255,255,255,.92), rgba(213,243,255,.92)); }
      .metric-grid .metric-card:nth-child(3) { background:linear-gradient(160deg, rgba(255,255,255,.92), rgba(255,230,244,.90)); }
      .metric-grid .metric-card:nth-child(4) { background:linear-gradient(160deg, rgba(255,255,255,.92), rgba(225,251,246,.92)); }
      .metric-grid .metric-card:nth-child(5) { background:linear-gradient(160deg, rgba(255,255,255,.92), rgba(236,235,255,.92)); }
      .panel-card {
        background:linear-gradient(180deg, rgba(255,255,255,.88), rgba(255,255,255,.74));
        border:2px solid rgba(255,255,255,.96); border-radius:24px; padding:18px;
        box-shadow:0 18px 34px rgba(23,49,77,.10); margin-bottom:16px;
        backdrop-filter: blur(12px);
      }
      .panel-title {
        margin:0 0 12px 0; font-family:'Space Grotesk', sans-serif; font-size:18px; font-weight:700;
        color:#15223a;
      }
      .panel-note { color:var(--muted); font-size:12px; line-height:1.55; margin-top:10px; }
      .help-block {
        margin-top:10px;
        border:1px solid rgba(160, 198, 235, 0.72);
        border-radius:14px;
        background:linear-gradient(180deg, rgba(244,250,255,.92), rgba(255,255,255,.86));
        overflow:hidden;
      }
      .help-block summary {
        list-style:none;
        cursor:pointer;
        padding:10px 12px;
        font-size:12px;
        font-weight:700;
        color:#1a4d7f;
        display:flex;
        align-items:center;
        justify-content:space-between;
      }
      .help-block summary::-webkit-details-marker {
        display:none;
      }
      .help-block summary::after {
        content:'+';
        font-size:16px;
        line-height:1;
        color:#ff8a23;
      }
      .help-block[open] summary::after {
        content:'-';
      }
      .help-copy {
        padding:0 12px 12px 12px;
        color:var(--muted);
        font-size:11px;
        line-height:1.55;
      }
      .help-copy p {
        margin:0 0 8px 0;
      }
      .help-copy p:last-child {
        margin-bottom:0;
      }
      .sidebar-stack .panel-card {
        padding:14px 15px;
        margin-bottom:12px;
      }
      .sidebar-stack .panel-title {
        font-size:16px;
        margin-bottom:10px;
      }
      .sidebar-stack .panel-note {
        font-size:11px;
        line-height:1.45;
        margin-top:8px;
      }
      .sidebar-stack .detail-grid {
        gap:8px;
        margin-top:10px;
      }
      .sidebar-stack .detail-item {
        padding:8px 10px;
      }
      .sidebar-stack .detail-val {
        font-size:13px;
      }
      .sidebar-stack .download-row {
        gap:6px;
      }
      .map-frame {
        position: relative;
      }
      .detail-grid {
        display:grid; grid-template-columns:1fr 1fr; gap:10px; margin-top:12px;
      }
      .detail-item {
        background:linear-gradient(180deg, rgba(245,250,255,.92), rgba(255,247,223,.82));
        border:1px solid rgba(200,225,245,.75); border-radius:16px; padding:10px 12px;
      }
      .detail-key { font-size:10px; text-transform:uppercase; letter-spacing:.08em; color:#5a3411; font-weight:700; }
      .detail-val { margin-top:6px; font-size:14px; font-weight:600; color:var(--ink); }
      #map { height:800px !important; border-radius:24px; overflow:hidden; }
      #papua_map { height:720px !important; border-radius:24px; overflow:hidden; }
      .leaflet-container { background:#f3ebdf; }
      .leaflet-container { background:#eef2f7; }
      .leaflet-control-attribution { background:rgba(255,255,255,.92) !important; }
      .leaflet-popup-content-wrapper { border-radius:16px; }
      .paper-legend {
        background:rgba(255,255,255,.98);
        border:2px solid rgba(255,255,255,.98);
        border-radius:12px;
        box-shadow:0 16px 28px rgba(23,49,77,.12);
        padding:10px 12px;
        min-width:220px;
      }
      .paper-legend__title {
        font-size:12px;
        font-weight:700;
        color:var(--ink);
        margin-bottom:8px;
      }
      .paper-legend__body {
        display:grid;
        gap:5px;
      }
      .paper-legend__row {
        display:flex;
        align-items:center;
        gap:8px;
      }
      .paper-legend__swatch {
        width:16px;
        height:16px;
        border:1px solid rgba(31,28,24,.12);
        flex:0 0 16px;
      }
      .paper-legend__label {
        font-size:11px;
        line-height:1.3;
        color:var(--ink);
      }
      .map-caption {
        margin-top:12px;
        padding:10px 12px;
        border-radius:14px;
        background:linear-gradient(180deg, rgba(255,255,255,.95), rgba(244,250,255,.88));
        border:2px solid rgba(255,255,255,.96);
        color:var(--muted);
        font-size:11px;
        line-height:1.55;
        box-shadow:0 12px 24px rgba(23,49,77,.08);
      }
      .map-caption strong {
        color:var(--ink);
      }
      .tabs-card .nav-tabs {
        border-bottom:2px solid rgba(255,255,255,.9);
      }
      .tabs-card .nav-tabs > li > a {
        color:#111827; font-weight:700; border:none; border-bottom:3px solid transparent;
        background:linear-gradient(180deg, rgba(255,162,77,.92), rgba(255,214,115,.90));
        border:2px solid rgba(255,255,255,.94) !important;
        border-bottom:none !important;
        border-radius:16px 16px 0 0;
        margin-right:8px;
        box-shadow:0 8px 18px rgba(23,49,77,.08);
        padding:8px 12px !important;
      }
      .tabs-card .nav-tabs > li.active > a,
      .tabs-card .nav-tabs > li.active > a:focus,
      .tabs-card .nav-tabs > li.active > a:hover {
        color:#ffffff; border-bottom:3px solid #fff; background:linear-gradient(180deg, rgba(26,94,168,.96), rgba(76,140,222,.90));
      }
      .tabs-card .tab-content {
        padding-top:4px;
      }
      .dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select,
      .form-control, .selectize-input, .selectize-control.single .selectize-input {
        border-radius:14px !important; border:2px solid rgba(255,255,255,.94) !important; background:linear-gradient(180deg, rgba(255,255,255,.86), rgba(255,245,209,.84)) !important; color:#111827 !important;
      }
      .selectize-dropdown, .selectize-dropdown-content {
        background:#fff !important; color:#08284f !important;
      }
      .selectize-input input {
        color:#111827 !important;
      }
      .form-group label { font-size:12px; font-weight:700; color:#111827; text-transform:uppercase; letter-spacing:.06em; }
      .hint-text { font-size:12px; color:var(--muted); line-height:1.5; }
      .district-flag {
        display:inline-block; padding:6px 10px; border-radius:999px; font-size:11px; font-weight:700; margin-top:8px;
        background:linear-gradient(135deg, rgba(94,207,255,.20), rgba(255,255,255,.88)); color:#17314d; border:2px solid rgba(255,255,255,.94);
      }
      .selection-badge {
        display:flex;
        align-items:center;
        gap:8px;
        margin-top:8px;
        padding:8px 10px;
        border-radius:14px;
        border:1px solid rgba(160,198,235,.78);
        background:linear-gradient(180deg, rgba(244,250,255,.96), rgba(255,255,255,.88));
        color:#17314d;
      }
      .selection-badge__dot {
        width:10px;
        height:10px;
        border-radius:50%;
        background:linear-gradient(180deg, rgba(26,94,168,.96), rgba(255,138,35,.96));
        flex:0 0 10px;
      }
      .selection-badge__label {
        font-size:10px;
        text-transform:uppercase;
        letter-spacing:.08em;
        font-weight:700;
        color:#5f6f84;
      }
      .selection-badge__value {
        font-size:12px;
        font-weight:700;
        color:#17314d;
      }
      .panel-head {
        display:flex; justify-content:space-between; align-items:flex-start; gap:12px; flex-wrap:wrap;
      }
      .download-row {
        display:flex; gap:8px; flex-wrap:wrap; align-items:center;
      }
      .btn, .btn-default, .btn-primary {
        border-radius:14px !important;
        border:2px solid rgba(255,255,255,.94) !important;
        background:linear-gradient(180deg, rgba(255,148,58,.98), rgba(255,198,92,.96)) !important;
        color:#17314d !important;
        font-weight:700;
        box-shadow:0 10px 18px rgba(23,49,77,.10) !important;
      }
      .btn:hover, .btn-default:hover, .btn-primary:hover {
        background:linear-gradient(180deg, rgba(255,170,86,.98), rgba(255,210,110,.96)) !important;
      }
      .papua-grid {
        display:grid; grid-template-columns:1.05fr .95fr; gap:16px;
      }
      .papua-metric-grid {
        display:grid; grid-template-columns:repeat(4, minmax(0,1fr)); gap:12px; margin-bottom:16px;
      }
      .footer-note {
        margin-top:14px; color:var(--muted); font-size:12px; line-height:1.55;
      }
      .dataTables_wrapper .dataTables_info,
      .dataTables_wrapper .dataTables_paginate,
      .dataTables_wrapper .dataTables_filter,
      .dataTables_wrapper .dataTables_length,
      .dataTables_wrapper table.dataTable thead th,
      .dataTables_wrapper table.dataTable tbody td {
        color:#111827 !important;
      }
      .dataTables_wrapper table.dataTable tbody tr {
        background:rgba(255,255,255,.38) !important;
      }
      .dataTables_wrapper table.dataTable tbody tr.selected {
        background:rgba(94,207,255,.18) !important;
      }
      @media (max-width: 1200px) {
        .metric-grid { grid-template-columns:repeat(2, minmax(0,1fr)); }
        .papua-metric-grid { grid-template-columns:repeat(2, minmax(0,1fr)); }
      }
      @media (max-width: 900px) {
        #map { height:540px !important; }
        .papua-grid { grid-template-columns:1fr; }
      }
      @media (max-width: 640px) {
        .metric-grid { grid-template-columns:1fr; }
        .detail-grid { grid-template-columns:1fr; }
        .papua-metric-grid { grid-template-columns:1fr; }
      }
    "))
  ),
  div(
    class = "title-wrap",
    div(
      class = "title-block",
      h1("Indonesia Stunting Analysis Dashboard"),
      p("Interactive district-level results for observed prevalence, Bayesian and hybrid estimates, relative risk, exceedance probability, spatiotemporal clusters, and short-horizon forecasts.")
    ),
    div(
      class = "badge-strip",
      div(class = "meta-badge", paste("Selected spatial weights:", summary_cards$selected_weight)),
      div(class = "meta-badge", paste("Best hybrid learner:", summary_cards$best_hybrid)),
      div(class = "meta-badge", "Panel 2022-2024 + Forecast 2025-2027")
    )
  ),
  div(
    class = "metric-grid",
    div(class = "metric-card", div(class = "metric-label", "National prevalence 2024"), div(class = "metric-value", format_pct(summary_cards$national_2024)), div(class = "metric-foot", "Weighted prevalence from district panel")),
    div(class = "metric-card", div(class = "metric-label", "Papua prevalence 2024"), div(class = "metric-value", format_pct(summary_cards$papua_2024)), div(class = "metric-foot", "Weighted prevalence across Papua provinces")),
    div(class = "metric-card", div(class = "metric-label", "Papua hybrid 2027"), div(class = "metric-value", format_pct(summary_cards$forecast_papua_2027)), div(class = "metric-foot", "Papua subset forecast summary")),
    div(class = "metric-card", div(class = "metric-label", "Districts / cities"), div(class = "metric-value", scales::comma(nrow(indo), accuracy = 1)), div(class = "metric-foot", "National coverage")),
    div(class = "metric-card", div(class = "metric-label", "Forecast horizons"), div(class = "metric-value", length(forecast_years)), div(class = "metric-foot", "Years 2025-2027"))
  ),
  tabsetPanel(
    id = "main_sections",
    tabPanel(
      "Results Explorer",
      fluidRow(
        column(
          width = 3,
          class = "sidebar-stack",
          div(
            class = "panel-card",
            h3("Map Controls", class = "panel-title"),
            selectInput(
              "map_layer",
              "Result layer",
              choices = list(
                "Historical layers (2022-2024)" = c(
                  "Observed prevalence" = "observed",
                  "Bayesian fitted prevalence" = "bayes_fit",
                  "Hybrid fitted prevalence" = "hybrid_fit",
                  "Bayesian relative risk" = "rr",
                  "Posterior exceedance probability" = "prob",
                  "Spatiotemporal cluster" = "cluster"
                ),
                "Forecast layers (2025-2027)" = c(
                  "Bayesian forecast" = "bayes_fc",
                  "Hybrid forecast" = "hybrid_fc",
                  "AR-only forecast" = "ar_fc",
                  "Forecast cluster" = "cluster_fc"
                )
              ),
              selected = "observed"
            ),
            uiOutput("year_input_ui"),
            selectInput("province_pick", "Province", choices = c("All Indonesia" = "All Indonesia", setNames(province_choices, province_choices)), selected = "All Indonesia"),
            selectizeInput("district_pick", "District / city", choices = NULL, selected = "", options = list(placeholder = "None selected. Search district or city")),
            uiOutput("selected_district_badge"),
            tags$details(
              class = "help-block",
              tags$summary("How to use this view"),
              div(
                class = "help-copy",
                tags$p("The app opens on the full Indonesia map with no district selected."),
                tags$p("Historical layers cover 2022-2024, while forecast layers cover 2025-2027."),
                tags$p("Use Province to narrow the map, then select a district/city or click a polygon to inspect district-level results.")
              )
            )
          ),
          div(
            class = "panel-card",
            h3("Selected District Summary", class = "panel-title"),
            uiOutput("selected_summary"),
            plotOutput("district_trajectory", height = 220),
            div(class = "download-row", downloadButton("download_district_csv", "Download district table"))
          )
        ),
        column(
          width = 9,
          div(
            class = "panel-card",
            div(
              class = "panel-head",
              h3("Interactive Map", class = "panel-title"),
              div(
                class = "download-row",
                downloadButton("download_map_data", "Download layer data"),
                downloadButton("download_map_snapshot", "Download map snapshot")
              )
            ),
            div(
              class = "map-frame",
              leafletOutput("map", width = "100%", height = 800)
            ),
            uiOutput("map_caption_ui"),
            tags$details(
              class = "help-block",
              tags$summary("Map help"),
              div(
                class = "help-copy",
                tags$p("Click a district polygon to update the summary panel and trajectory plot."),
                tags$p("Map snapshots are exported as static PNG images from the currently active layer.")
              )
            )
          )
        )
      ),
      div(
        class = "panel-card tabs-card",
        tabsetPanel(
          id = "result_tabs",
          tabPanel("Selected District History", DTOutput("district_detail_table")),
          tabPanel("District Results", DTOutput("results_table")),
          tabPanel("Structural Factors", DTOutput("factors_table")),
          tabPanel("Variable Selection", DTOutput("selection_table")),
          tabPanel("Hybrid Features", DTOutput("importance_table")),
          tabPanel("Papua Priority", DTOutput("papua_table"))
        )
      )
    ),
    tabPanel(
      "Papua Dashboard",
      div(
        class = "papua-metric-grid",
        uiOutput("papua_metric_cards")
      ),
      div(
        class = "papua-grid",
        div(
          div(
            class = "panel-card",
            h3("Papua Controls", class = "panel-title"),
            selectInput(
              "papua_layer",
              "Papua layer",
              choices = list(
                "Historical layers (2022-2024)" = c(
                  "Observed prevalence" = "observed",
                  "Bayesian fitted prevalence" = "bayes_fit",
                  "Hybrid fitted prevalence" = "hybrid_fit",
                  "Spatiotemporal cluster" = "cluster"
                ),
                "Forecast layers (2025-2027)" = c(
                  "Bayesian forecast" = "bayes_fc",
                  "Hybrid forecast" = "hybrid_fc",
                  "Forecast cluster" = "cluster_fc"
                )
              ),
              selected = "cluster"
            ),
            uiOutput("papua_year_ui"),
            selectizeInput("papua_district_pick", "Papua district", choices = NULL, selected = as.character(papua_default_id), options = list(placeholder = "Search Papua district or city")),
            div(class = "download-row", downloadButton("download_papua_map_data", "Download Papua data"), downloadButton("download_papua_snapshot", "Download Papua snapshot")),
            tags$details(
              class = "help-block",
              tags$summary("Why Papua is separated"),
              div(
                class = "help-copy",
                tags$p("This tab isolates Papua because it is a policy-critical readout in the study."),
                tags$p("Historical layers cover 2022-2024, while forecast layers cover 2025-2027.")
              )
            )
          ),
          div(
            class = "panel-card",
            h3("Papua District Summary", class = "panel-title"),
            uiOutput("papua_selected_summary"),
            plotOutput("papua_compare_plot", height = 280)
          )
        ),
        div(
          div(
            class = "panel-card",
            h3("Papua Map", class = "panel-title"),
            div(
              class = "map-frame",
              leafletOutput("papua_map", width = "100%", height = 720)
            ),
            uiOutput("papua_map_caption_ui"),
            tags$details(
              class = "help-block",
              tags$summary("Papua map help"),
              div(
                class = "help-copy",
                tags$p("Click a Papua polygon to update the summary panel."),
                tags$p("The priority table below follows the policy classification used in the paper.")
              )
            )
          ),
          div(
            class = "panel-card",
            h3("Papua Priority Districts", class = "panel-title"),
            DTOutput("papua_priority_table_tab")
          )
        )
      ),
      div(class = "footer-note", "The Papua tab combines weighted Papua prevalence, district priority classification, and observed/forecast layers in one focused view for policy interpretation.")
    )
  ),
  tags$script(HTML(
    "Shiny.addCustomMessageHandler('openDistrictPopup', function(x) {
      var map = HTMLWidgets.find('#map').getMap();
      if (!map || !map._layers) return;
      Object.keys(map._layers).forEach(function(k) {
        var lyr = map._layers[k];
        if (lyr && lyr.options && String(lyr.options.layerId) === String(x.id) && lyr.openPopup) {
          lyr.openPopup();
        }
      });
    });
    Shiny.addCustomMessageHandler('openPapuaPopup', function(x) {
      var map = HTMLWidgets.find('#papua_map').getMap();
      if (!map || !map._layers) return;
      Object.keys(map._layers).forEach(function(k) {
        var lyr = map._layers[k];
        if (lyr && lyr.options && String(lyr.options.layerId) === String(x.id) && lyr.openPopup) {
          lyr.openPopup();
        }
      });
    });"
  ))
)

server <- function(input, output, session) {
  selected_id <- reactiveVal(NA_integer_)
  papua_selected_id <- reactiveVal(papua_default_id)
  allow_main_district_zoom <- reactiveVal(FALSE)
  allow_papua_district_zoom <- reactiveVal(FALSE)

  available_districts <- reactive({
    if (identical(input$province_pick %||% "All Indonesia", "All Indonesia")) {
      district_lookup
    } else {
      district_lookup %>% filter(province == (input$province_pick %||% "All Indonesia"))
    }
  })

  observe({
    districts <- available_districts()
    choices <- setNames(
      c("", as.character(districts$id)),
      c("None selected", paste0(districts$district_city, " — ", districts$province))
    )

    current_selected <- selected_id()
    if (!(current_selected %in% districts$id)) {
      current_selected <- NA_integer_
      selected_id(NA_integer_)
    }

    updateSelectizeInput(
      session,
      "district_pick",
      choices = choices,
      selected = if (is.na(current_selected)) "" else as.character(current_selected),
      server = TRUE
    )
  })

  observe({
    papua_districts <- district_lookup %>% filter(grepl("^Papua", province, ignore.case = TRUE))
    papua_choices <- setNames(
      as.character(papua_districts$id),
      paste0(papua_districts$district_city, " — ", papua_districts$province)
    )

    current_papua_selected <- papua_selected_id()
    if (!(current_papua_selected %in% papua_districts$id)) {
      current_papua_selected <- papua_districts$id[[1]]
      papua_selected_id(current_papua_selected)
    }

    updateSelectizeInput(
      session,
      "papua_district_pick",
      choices = papua_choices,
      selected = as.character(current_papua_selected),
      server = TRUE
    )
  })

  observeEvent(input$district_pick, {
    if (!is.null(input$district_pick) && nzchar(input$district_pick)) {
      allow_main_district_zoom(TRUE)
      selected_id(as.integer(input$district_pick))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$papua_district_pick, {
    if (!is.null(input$papua_district_pick) && nzchar(input$papua_district_pick)) {
      allow_papua_district_zoom(TRUE)
      papua_selected_id(as.integer(input$papua_district_pick))
      selected_id(as.integer(input$papua_district_pick))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$map_layer, {
    years <- layer_meta(input$map_layer)$years
    selected_year <- input$map_year %||% years[[1]]
    if (!(selected_year %in% years)) {
      selected_year <- years[[1]]
    }
    updateSelectInput(session, "map_year", choices = years, selected = selected_year)
  }, ignoreInit = FALSE)

  output$year_input_ui <- renderUI({
    selectInput("map_year", "Year", choices = layer_meta(input$map_layer)$years, selected = tail(layer_meta(input$map_layer)$years, 1))
  })

  observeEvent(input$papua_layer, {
    years <- layer_meta(input$papua_layer)$years
    selected_year <- input$papua_year %||% years[[1]]
    if (!(selected_year %in% years)) {
      selected_year <- years[[1]]
    }
    updateSelectInput(session, "papua_year", choices = years, selected = selected_year)
  }, ignoreInit = FALSE)

  output$papua_year_ui <- renderUI({
    selectInput("papua_year", "Papua year", choices = layer_meta(input$papua_layer)$years, selected = tail(layer_meta(input$papua_layer)$years, 1))
  })

  output$map_caption_ui <- renderUI({
    req(input$map_layer, input$map_year)
    map_caption_content(layer_meta(input$map_layer), input$map_year, "Indonesia")
  })

  output$selected_district_badge <- renderUI({
    id_val <- selected_id()

    if (is.null(id_val) || is.na(id_val)) {
      return(
        div(
          class = "selection-badge",
          span(class = "selection-badge__dot"),
          div(
            div(class = "selection-badge__label", "Active district"),
            div(class = "selection-badge__value", "None selected")
          )
        )
      )
    }

    district_row <- district_lookup %>% filter(id == id_val) %>% slice(1)
    req(nrow(district_row) == 1)

    div(
      class = "selection-badge",
      span(class = "selection-badge__dot"),
      div(
        div(class = "selection-badge__label", "Active district"),
        div(class = "selection-badge__value", paste0(district_row$district_city[[1]], " — ", district_row$province[[1]]))
      )
    )
  })

  output$papua_map_caption_ui <- renderUI({
    req(input$papua_layer, input$papua_year)
    map_caption_content(layer_meta(input$papua_layer), input$papua_year, "Papua")
  })

  selected_region_sf <- reactive({
    if (identical(input$province_pick %||% "All Indonesia", "All Indonesia")) {
      indo
    } else {
      indo %>% filter(province == (input$province_pick %||% "All Indonesia"))
    }
  })

  current_map_data <- reactive({
    req(input$map_layer, input$map_year)
    layer_info <- layer_meta(input$map_layer)
    df <- get_layer_data(input$map_layer, as.integer(input$map_year))

    joined <- indo %>%
      left_join(df, by = "id") %>%
      mutate(
        province = coalesce(province.y, province.x),
        district_city = coalesce(district_city.y, district_city.x),
        district_label = coalesce(district_city, district_label),
        year = as.integer(input$map_year)
      ) %>%
      select(-any_of(c("province.x", "province.y", "district_city.x", "district_city.y")))

    joined$popup <- vapply(
      seq_len(nrow(joined)),
      function(i) as.character(build_popup(joined[i, ], input$map_layer)),
      character(1)
    )

    if (!identical(input$province_pick %||% "All Indonesia", "All Indonesia")) {
      joined <- joined %>% filter(province == (input$province_pick %||% "All Indonesia"))
    }

    joined <- apply_map_colors(joined, layer_info)

    list(data = joined, layer = layer_info)
  })

  current_papua_map_data <- reactive({
    req(input$papua_layer, input$papua_year)
    layer_info <- layer_meta(input$papua_layer)
    df <- get_layer_data(input$papua_layer, as.integer(input$papua_year))

    joined <- indo %>%
      filter(is_papua) %>%
      left_join(df, by = "id") %>%
      mutate(
        province = coalesce(province.y, province.x),
        district_city = coalesce(district_city.y, district_city.x),
        district_label = coalesce(district_city, district_label),
        year = as.integer(input$papua_year)
      ) %>%
      select(-any_of(c("province.x", "province.y", "district_city.x", "district_city.y")))

    joined$popup <- vapply(
      seq_len(nrow(joined)),
      function(i) as.character(build_popup(joined[i, ], input$papua_layer)),
      character(1)
    )

    joined <- apply_map_colors(joined, layer_info)

    list(data = joined, layer = layer_info)
  })

  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 4, zoomControl = TRUE)) %>%
      addProviderTiles(providers$CartoDB.Positron, options = providerTileOptions(noWrap = TRUE)) %>%
      setView(lng = 118, lat = -2.5, zoom = 5)
  })

  output$papua_map <- renderLeaflet({
    papua_sf <- indo %>% filter(is_papua)
    bb <- sf::st_bbox(papua_sf)
    leaflet(options = leafletOptions(minZoom = 4, zoomControl = TRUE)) %>%
      addProviderTiles(providers$CartoDB.Positron, options = providerTileOptions(noWrap = TRUE)) %>%
      fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  })

  observe({
    map_info <- current_map_data()
    sf_data <- map_info$data
    layer_info <- map_info$layer
    proxy <- leafletProxy("map")

    req(nrow(sf_data) > 0)

    proxy %>%
      clearShapes() %>%
      clearControls() %>%
      addPolygons(
        data = sf_data,
        layerId = ~id,
        color = "#7a7a78",
        weight = 0.9,
        fillColor = ~map_fill,
        fillOpacity = 0.9,
        label = ~district_label,
        popup = ~popup,
        highlightOptions = highlightOptions(weight = 1.6, color = "#23160f", fillOpacity = 0.95, bringToFront = TRUE)
      ) %>%
      addControl(
        html = legend_html(layer_info),
        position = "bottomright"
      )
  })

  observe({
    map_info <- current_papua_map_data()
    sf_data <- map_info$data
    layer_info <- map_info$layer
    proxy <- leafletProxy("papua_map")

    req(nrow(sf_data) > 0)

    proxy %>%
      clearShapes() %>%
      clearControls() %>%
      addPolygons(
        data = sf_data,
        layerId = ~id,
        color = "#7a7a78",
        weight = 0.9,
        fillColor = ~map_fill,
        fillOpacity = 0.9,
        label = ~district_label,
        popup = ~popup,
        highlightOptions = highlightOptions(weight = 1.6, color = "#23160f", fillOpacity = 0.95, bringToFront = TRUE)
      ) %>%
      addControl(
        html = legend_html(layer_info),
        position = "bottomright"
      )
  })

  observeEvent(input$province_pick, {
    allow_main_district_zoom(FALSE)
    selected_id(NA_integer_)
    target <- selected_region_sf()
    bb <- sf::st_bbox(target)
    leafletProxy("map") %>% fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  }, ignoreInit = FALSE)

  observeEvent(input$map_shape_click, {
    click <- input$map_shape_click
    req(click$id)
    allow_main_district_zoom(TRUE)
    selected_id(as.integer(click$id))
    updateSelectizeInput(session, "district_pick", selected = as.character(click$id), server = TRUE)
  })

  observeEvent(input$papua_map_shape_click, {
    click <- input$papua_map_shape_click
    req(click$id)
    allow_papua_district_zoom(TRUE)
    papua_selected_id(as.integer(click$id))
    selected_id(as.integer(click$id))
    updateSelectizeInput(session, "papua_district_pick", selected = as.character(click$id), server = TRUE)
    updateSelectizeInput(session, "district_pick", selected = as.character(click$id), server = TRUE)
  })

  observeEvent(selected_id(), {
    req(isTRUE(allow_main_district_zoom()), !is.na(selected_id()))
    district_sf <- indo %>% filter(id == selected_id())
    req(nrow(district_sf) == 1)
    bb <- sf::st_bbox(district_sf)
    leafletProxy("map") %>% fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    session$sendCustomMessage("openDistrictPopup", list(id = as.character(selected_id())))
  }, ignoreInit = TRUE)

  observeEvent(papua_selected_id(), {
    req(isTRUE(allow_papua_district_zoom()))
    district_sf <- indo %>% filter(id == papua_selected_id())
    req(nrow(district_sf) == 1)
    bb <- sf::st_bbox(district_sf)
    leafletProxy("papua_map") %>% fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    session$sendCustomMessage("openPapuaPopup", list(id = as.character(papua_selected_id())))
  }, ignoreInit = TRUE)

  selected_snapshot <- reactive({
    req(input$map_year, input$map_layer)
    if (is.null(selected_id()) || length(selected_id()) != 1 || is.na(selected_id())) {
      return(panel_map[0, ])
    }
    layer_key <- input$map_layer
    year_value <- as.integer(input$map_year)

    if (layer_key %in% c("observed", "bayes_fit", "hybrid_fit", "rr", "prob", "cluster")) {
      panel_map %>% filter(id == selected_id(), year == year_value) %>% slice(1)
    } else {
      forecast_map %>% filter(id == selected_id(), year == year_value) %>% slice(1)
    }
  })

  output$selected_summary <- renderUI({
    row <- selected_snapshot()
    if (nrow(row) != 1) {
      return(tagList(
        div(style = "font-family:'Space Grotesk',sans-serif;font-size:24px;font-weight:700;line-height:1.1;", "No district selected"),
        div(style = "margin-top:4px;color:#d7e4f3;font-size:13px;", "The map is currently showing the national view."),
        div(class = "panel-note", "Select a district/city from the map or the menu to display district-specific prevalence, relative risk, exceedance probability, cluster class, and forecast trajectory.")
      ))
    }

    district_name <- safe_row_text(row, "district_city")
    province_name <- safe_row_text(row, "province")
    priority_hit <- papua_priority_tbl %>% filter(District == district_name)
    latest_observed_row <- panel_map %>% filter(id == selected_id(), year == max(panel_years)) %>% slice(1)

    observed_value <- safe_row_value(row, "observed_pct")
    if (is.na(observed_value)) observed_value <- safe_row_value(latest_observed_row, "observed_pct")

    bayes_value <- safe_row_value(row, "bayes_pct")
    hybrid_value <- safe_row_value(row, "hybrid_pct")
    rr_value <- safe_row_value(row, "rr_bayes")
    prob_value <- safe_row_value(row, "prob_rr_gt1")
    cluster_value <- safe_row_text(row, "cluster_label")

    tagList(
      div(style = "font-family:'Space Grotesk',sans-serif;font-size:24px;font-weight:700;line-height:1.1;", district_name),
      div(style = "margin-top:4px;color:#73675b;font-size:13px;", province_name),
      if (nrow(priority_hit) > 0) {
        div(class = "district-flag", paste("Papua priority district:", priority_hit$`Policy action`[[1]]))
      },
      div(
        class = "detail-grid",
        div(class = "detail-item", div(class = "detail-key", "Year"), div(class = "detail-val", safe_row_value(row, "year"))),
        div(class = "detail-item", div(class = "detail-key", "Observed prevalence"), div(class = "detail-val", format_pct(observed_value))),
        div(class = "detail-item", div(class = "detail-key", "Bayesian prevalence"), div(class = "detail-val", format_pct(bayes_value))),
        div(class = "detail-item", div(class = "detail-key", "Hybrid prevalence"), div(class = "detail-val", format_pct(hybrid_value))),
        div(class = "detail-item", div(class = "detail-key", "Relative risk"), div(class = "detail-val", format_num(rr_value))),
        div(class = "detail-item", div(class = "detail-key", "P(RR > 1 | data)"), div(class = "detail-val", format_prob(prob_value))),
        div(class = "detail-item", div(class = "detail-key", "Cluster"), div(class = "detail-val", cluster_value %||% "-")),
        div(class = "detail-item", div(class = "detail-key", "Time window"), div(class = "detail-val", if (safe_row_value(row, "year") %in% forecast_years) "Forecast" else "Observed period"))
      ),
      div(class = "panel-note", "Substantive interpretation still comes from the Bayesian-SPDE model. The hybrid component is included here as predictive refinement, not as a new structural coefficient layer.")
    )
  })

  output$district_trajectory <- renderPlot({
    if (is.null(selected_id()) || is.na(selected_id())) {
      plot.new()
      text(0.5, 0.55, "No district selected", cex = 1.2, font = 2, col = "#ffffff")
      text(0.5, 0.45, "Select a district/city from the map or menu to view the trajectory.", cex = 0.95, col = "#d7e4f3")
      return(invisible(NULL))
    }
    traj <- build_trajectory_data(selected_id())
    req(nrow(traj) > 0)

    series_levels <- c("Observed", "Bayesian fitted", "Hybrid fitted", "Bayesian forecast", "Hybrid forecast", "AR-only forecast")
    traj$series <- factor(traj$series, levels = series_levels)

    ggplot(traj, aes(x = year, y = value, color = series, linetype = series)) +
      geom_line(linewidth = 0.9) +
      geom_point(size = 1.9) +
      scale_x_continuous(breaks = all_years) +
      scale_color_manual(values = c(
        "Observed" = "#23160f",
        "Bayesian fitted" = "#1f5fa9",
        "Hybrid fitted" = "#c7582b",
        "Bayesian forecast" = "#1f5fa9",
        "Hybrid forecast" = "#c7582b",
        "AR-only forecast" = "#6e6257"
      )) +
      scale_linetype_manual(values = c(
        "Observed" = "solid",
        "Bayesian fitted" = "solid",
        "Hybrid fitted" = "solid",
        "Bayesian forecast" = "22",
        "Hybrid forecast" = "22",
        "AR-only forecast" = "22"
      )) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Prevalence (%)", color = NULL, linetype = NULL) +
      theme_minimal(base_family = "IBM Plex Sans") +
      theme(
        plot.background = element_rect(fill = "#fffaf4", color = NA),
        panel.background = element_rect(fill = "#fffaf4", color = NA),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "#51453c"),
        axis.title = element_text(color = "#51453c"),
        legend.position = "bottom",
        legend.text = element_text(size = 9),
        legend.spacing.x = unit(0.25, "cm")
      )
  })

  output$papua_metric_cards <- renderUI({
    priority_2024 <- papua_priority_tbl %>% slice(1)
    highest_hybrid_2027 <- papua_priority_tbl %>% arrange(desc(`Hybrid 2027 (%)`)) %>% slice(1)

    tagList(
      div(class = "metric-card", div(class = "metric-label", "Papua weighted prevalence 2024"), div(class = "metric-value", format_pct(summary_cards$papua_2024)), div(class = "metric-foot", "Observed weighted prevalence")),
      div(class = "metric-card", div(class = "metric-label", "Priority districts"), div(class = "metric-value", nrow(papua_priority_tbl)), div(class = "metric-foot", "Policy priority subset")),
      div(class = "metric-card", div(class = "metric-label", "Highest RR district 2024"), div(class = "metric-value", priority_2024$District[[1]]), div(class = "metric-foot", paste("RR", format_num(priority_2024$`RR 2024`[[1]], 3)))),
      div(class = "metric-card", div(class = "metric-label", "Highest hybrid 2027"), div(class = "metric-value", highest_hybrid_2027$District[[1]]), div(class = "metric-foot", format_pct(highest_hybrid_2027$`Hybrid 2027 (%)`[[1]])))
    )
  })

  output$papua_selected_summary <- renderUI({
    id_val <- papua_selected_id()
    district_row <- district_lookup %>% filter(id == id_val) %>% slice(1)
    req(nrow(district_row) == 1)

    current_row <- panel_map %>% filter(id == id_val, year == max(panel_years)) %>% slice(1)
    forecast_row <- forecast_map %>% filter(id == id_val, year == max(forecast_years)) %>% slice(1)
    priority_hit <- papua_priority_tbl %>% filter(District == district_row$district_city[[1]])

    tagList(
      div(style = "font-family:'Space Grotesk',sans-serif;font-size:24px;font-weight:700;line-height:1.1;", district_row$district_city[[1]]),
      div(style = "margin-top:4px;color:#73675b;font-size:13px;", district_row$province[[1]]),
      if (nrow(priority_hit) > 0) {
        div(class = "district-flag", paste("Policy action:", priority_hit$`Policy action`[[1]]))
      },
      div(
        class = "detail-grid",
        div(class = "detail-item", div(class = "detail-key", "Observed 2024"), div(class = "detail-val", format_pct(current_row$observed_pct[[1]]))),
        div(class = "detail-item", div(class = "detail-key", "Bayesian 2024"), div(class = "detail-val", format_pct(current_row$bayes_pct[[1]]))),
        div(class = "detail-item", div(class = "detail-key", "Cluster 2024"), div(class = "detail-val", current_row$cluster_label[[1]] %||% "-")),
        div(class = "detail-item", div(class = "detail-key", "RR 2024"), div(class = "detail-val", format_num(current_row$rr_bayes[[1]], 3))),
        div(class = "detail-item", div(class = "detail-key", "Bayesian 2027"), div(class = "detail-val", format_pct(forecast_row$bayes_pct[[1]]))),
        div(class = "detail-item", div(class = "detail-key", "Hybrid 2027"), div(class = "detail-val", format_pct(forecast_row$hybrid_pct[[1]]))),
        div(class = "detail-item", div(class = "detail-key", "AR-only 2027"), div(class = "detail-val", format_pct(forecast_row$ar_only_pct[[1]]))),
        div(class = "detail-item", div(class = "detail-key", "P(RR > 1) 2027"), div(class = "detail-val", format_prob(forecast_row$prob_rr_gt1[[1]])))
      )
    )
  })

  output$papua_compare_plot <- renderPlot({
    papua_forecast_long <- papua_forecast_summary %>%
      transmute(
        year = Year,
        `Papua Bayesian forecast` = `Bayesian forecast (%)`,
        `Papua Hybrid forecast` = `Hybrid forecast (%)`,
        `Papua AR-only forecast` = `AR-only forecast (%)`
      ) %>%
      pivot_longer(-year, names_to = "series", values_to = "value")

    observed_long <- national_vs_papua_tbl %>%
      transmute(
        year,
        `National observed` = national_prevalence_pct,
        `Papua observed` = papua_prevalence_pct
      ) %>%
      pivot_longer(-year, names_to = "series", values_to = "value")

    plot_df <- bind_rows(observed_long, papua_forecast_long)

    ggplot(plot_df, aes(x = year, y = value, color = series, linetype = series)) +
      geom_line(linewidth = 0.95) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = all_years) +
      scale_color_manual(values = c(
        "National observed" = "#23160f",
        "Papua observed" = "#1f5fa9",
        "Papua Bayesian forecast" = "#1f5fa9",
        "Papua Hybrid forecast" = "#c7582b",
        "Papua AR-only forecast" = "#6e6257"
      )) +
      scale_linetype_manual(values = c(
        "National observed" = "solid",
        "Papua observed" = "solid",
        "Papua Bayesian forecast" = "22",
        "Papua Hybrid forecast" = "22",
        "Papua AR-only forecast" = "22"
      )) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Prevalence (%)", color = NULL, linetype = NULL) +
      theme_minimal(base_family = "IBM Plex Sans") +
      theme(
        plot.background = element_rect(fill = "#fffaf4", color = NA),
        panel.background = element_rect(fill = "#fffaf4", color = NA),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(color = "#51453c"),
        axis.title = element_text(color = "#51453c"),
        legend.position = "bottom",
        legend.text = element_text(size = 9)
      )
  })

  output$district_detail_table <- renderDT({
    if (is.null(selected_id()) || is.na(selected_id())) {
      return(datatable(
        data.frame(Message = "Select a district/city from the map or menu to display the district history and forecast table."),
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, searching = FALSE, info = FALSE)
      ))
    }
    datatable_export(build_detail_table(selected_id()), page_length = 6, dom = "Bfrtip")
  })

  output$results_table <- renderDT({
    req(input$map_layer, input$map_year)
    tbl <- results_table_current(input$map_layer, as.integer(input$map_year), input$province_pick %||% "All Indonesia")
    datatable(
      tbl,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover",
      extensions = "Buttons",
      options = list(
        pageLength = 12,
        scrollX = TRUE,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel"),
        columnDefs = list(list(visible = FALSE, targets = 0))
      )
    )
  })

  observeEvent(list(input$map_layer, input$map_year, input$province_pick), {
    DT::selectRows(DT::dataTableProxy("results_table"), NULL)
  }, ignoreInit = TRUE)

  observe({
    req(input$map_layer, input$map_year)
    tbl <- results_table_current(input$map_layer, as.integer(input$map_year), input$province_pick %||% "All Indonesia")
    id_val <- selected_id()

    if (is.null(id_val) || is.na(id_val) || nrow(tbl) == 0) {
      DT::selectRows(DT::dataTableProxy("results_table"), NULL)
    } else {
      idx <- which(tbl$id == id_val)
      DT::selectRows(DT::dataTableProxy("results_table"), if (length(idx)) idx[[1]] else NULL)
    }
  })

  observeEvent(input$results_table_rows_selected, {
    req(input$map_layer, input$map_year)
    tbl <- results_table_current(input$map_layer, as.integer(input$map_year), input$province_pick %||% "All Indonesia")
    idx <- input$results_table_rows_selected
    if (length(idx) == 1 && idx <= nrow(tbl)) {
      allow_main_district_zoom(TRUE)
      selected_id(tbl$id[[idx]])
      updateSelectizeInput(session, "district_pick", selected = as.character(tbl$id[[idx]]), server = TRUE)
    }
  })

  output$factors_table <- renderDT({
    datatable_export(factors_tbl, page_length = 10)
  })

  output$selection_table <- renderDT({
    datatable_export(selection_tbl, page_length = 10)
  })

  output$importance_table <- renderDT({
    datatable_export(importance_tbl, page_length = 10)
  })

  output$papua_table <- renderDT({
    datatable_export(papua_priority_tbl, page_length = 9)
  })

  output$papua_priority_table_tab <- renderDT({
    datatable_export(papua_priority_tbl, page_length = 9)
  })

  output$download_map_data <- downloadHandler(
    filename = function() {
      scope_name <- if (identical(input$province_pick %||% "All Indonesia", "All Indonesia")) "indonesia" else gsub("[^A-Za-z0-9]+", "_", tolower(input$province_pick))
      paste0("stunting_map_", input$map_layer, "_", input$map_year, "_", scope_name, ".csv")
    },
    content = function(file) {
      map_df <- st_drop_geometry(current_map_data()$data)
      write.csv(map_df, file, row.names = FALSE)
    }
  )

  output$download_papua_map_data <- downloadHandler(
    filename = function() {
      paste0("stunting_papua_", input$papua_layer, "_", input$papua_year, ".csv")
    },
    content = function(file) {
      map_df <- st_drop_geometry(current_papua_map_data()$data)
      write.csv(map_df, file, row.names = FALSE)
    }
  )

  output$download_district_csv <- downloadHandler(
    filename = function() {
      if (is.null(selected_id()) || is.na(selected_id())) {
        return("district_profile_none_selected.csv")
      }
      district_name <- district_lookup %>% filter(id == selected_id()) %>% pull(district_city) %>% .[[1]]
      safe_name <- gsub("[^A-Za-z0-9]+", "_", district_name)
      paste0("district_profile_", safe_name, ".csv")
    },
    content = function(file) {
      if (is.null(selected_id()) || is.na(selected_id())) {
        write.csv(
          data.frame(Message = "No district selected. Select a district/city from the map or menu and try again."),
          file,
          row.names = FALSE
        )
      } else {
        write.csv(build_detail_table(selected_id()), file, row.names = FALSE)
      }
    }
  )

  output$download_map_snapshot <- downloadHandler(
    filename = function() {
      scope_name <- if (identical(input$province_pick %||% "All Indonesia", "All Indonesia")) "indonesia" else gsub("[^A-Za-z0-9]+", "_", tolower(input$province_pick))
      paste0("stunting_map_snapshot_", input$map_layer, "_", input$map_year, "_", scope_name, ".png")
    },
    content = function(file) {
      map_info <- current_map_data()
      plot_obj <- build_static_map_plot(
        map_info$data,
        map_info$layer,
        title_text = paste("Stunting map:", map_info$layer$title),
        subtitle_text = paste("Year", input$map_year, "| Province", input$province_pick %||% "All Indonesia")
      )
      ggsave(file, plot = plot_obj, width = 11, height = 8, dpi = 220, bg = "#fffaf4")
    }
  )

  output$download_papua_snapshot <- downloadHandler(
    filename = function() {
      paste0("papua_map_snapshot_", input$papua_layer, "_", input$papua_year, ".png")
    },
    content = function(file) {
      map_info <- current_papua_map_data()
      plot_obj <- build_static_map_plot(
        map_info$data,
        map_info$layer,
        title_text = paste("Papua:", map_info$layer$title),
        subtitle_text = paste("Year", input$papua_year)
      )
      ggsave(file, plot = plot_obj, width = 10, height = 9, dpi = 220, bg = "#fffaf4")
    }
  )
}

shinyApp(ui, server)
