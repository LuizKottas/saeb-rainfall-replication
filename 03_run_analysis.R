suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})

options(warn = 1, scipen = 999)
setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))

run_started_at <- Sys.time()

path_pretest <- file.path("data", "processed", "pretest_analysis_data.csv")
path_official_input <- file.path("data", "processed", "official_window_analysis_data.csv")

results_dir <- file.path("output", "results")
audit_dir <- file.path("output", "audit")
log_dir <- file.path("output", "logs", "03_run_analysis")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)

msg <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "-", ..., "\n")
}

required_master_cols <- c(
  "model_id",
  "analysis_family",
  "outcome_group",
  "outcome_variable",
  "grade",
  "subject",
  "window",
  "treatment",
  "term",
  "estimate",
  "standard_error",
  "statistic",
  "p_value",
  "ci_low",
  "ci_high",
  "significance_code",
  "significance_label",
  "direction",
  "n_observations",
  "n_municipalities",
  "n_clusters",
  "cluster_variable",
  "fixed_effects",
  "years_included",
  "excluded_year",
  "formula",
  "sample_definition",
  "model_status",
  "error_message"
)

require_columns <- function(dt, cols, label) {
  missing_cols <- setdiff(cols, names(dt))
  if (length(missing_cols) > 0L) {
    stop(sprintf(
      "%s is missing required column(s): %s",
      label,
      paste(missing_cols, collapse = ", ")
    ), call. = FALSE)
  }
}

significance_code <- function(p) {
  fifelse(
    is.na(p), NA_character_,
    fifelse(p < 0.01, "***",
      fifelse(p < 0.05, "**",
        fifelse(p < 0.10, "*", "")
      )
    )
  )
}

significance_label <- function(p) {
  fifelse(
    is.na(p), "not estimated",
    fifelse(p < 0.01, "p < 0.01",
      fifelse(p < 0.05, "p < 0.05",
        fifelse(p < 0.10, "p < 0.10", "not significant")
      )
    )
  )
}

direction_label <- function(x) {
  fifelse(
    is.na(x), NA_character_,
    fifelse(x > 0, "positive", fifelse(x < 0, "negative", "zero"))
  )
}

window_short <- function(window) {
  sub("^pretest_", "", sub("official_window", "official", window))
}

outcome_groups <- data.table(
  outcome_group = c("G5_LP", "G5_MT", "G9_LP", "G9_MT"),
  grade = c(5L, 5L, 9L, 9L),
  subject = c("LP", "MT", "LP", "MT")
)

pretest_windows <- c("pretest_30d", "pretest_60d", "pretest_90d")
treatments <- c("rainfall_z", "shock_1sd", "shock_1_5sd", "shock_2sd")
years <- c(2011L, 2013L, 2015L, 2017L, 2019L, 2021L, 2023L)
composition_outcomes_core <- c(
  "media",
  "share_low_0_2",
  "share_mid_3_6",
  "share_high_7_10",
  "share_top_9_10"
)
composition_outcomes_supplemental <- "share_top_level_10"

msg("Reading prepared analytical datasets")
if (!file.exists(path_pretest) || !file.exists(path_official_input)) {
  stop("Prepared datasets from 02_prepare_data.R are missing.", call. = FALSE)
}

char_cols <- c(
  "id_municipio",
  "disciplina",
  "rede",
  "localizacao",
  "window_type",
  "ibge_intermediate_region_id",
  "ibge_immediate_region_id",
  "sigla_uf"
)
pretest <- fread(path_pretest, colClasses = list(character = char_cols))
official <- fread(path_official_input, colClasses = list(character = char_cols))

required_input_cols <- c(
  "id_municipio",
  "ano",
  "serie",
  "disciplina",
  "media",
  "window_type",
  "rainfall_z",
  "shock_1sd",
  "shock_1_5sd",
  "shock_2sd",
  "ibge_intermediate_region_id",
  composition_outcomes_core,
  composition_outcomes_supplemental
)
require_columns(pretest, required_input_cols, "Pretest analysis dataset")
require_columns(official, required_input_cols, "Official-window analysis dataset")

for (dt in list(pretest, official)) {
  dt[, id_municipio := trimws(as.character(id_municipio))]
  dt[, ibge_intermediate_region_id := trimws(as.character(ibge_intermediate_region_id))]
  dt[, ano := as.integer(ano)]
  dt[, serie := as.integer(serie)]
  for (col in unique(c("media", composition_outcomes_core, composition_outcomes_supplemental, treatments))) {
    dt[, (col) := as.numeric(get(col))]
  }
}

pretest_key_dupes <- nrow(pretest) - uniqueN(pretest[, .(id_municipio, ano, serie, disciplina, window_type)])
official_key_dupes <- nrow(official) - uniqueN(official[, .(id_municipio, ano, serie, disciplina)])
if (pretest_key_dupes != 0L) {
  stop("Pretest analysis dataset has duplicate analytical keys.", call. = FALSE)
}
if (official_key_dupes != 0L) {
  stop("Official-window analysis dataset has duplicate analytical keys.", call. = FALSE)
}
if (!identical(sort(unique(pretest$window_type)), sort(pretest_windows))) {
  stop("Pretest analysis dataset does not contain exactly the required pretest windows.", call. = FALSE)
}
if (!identical(unique(official$window_type), "official_window")) {
  stop("Official-window analysis dataset does not contain exactly official_window.", call. = FALSE)
}

make_specs <- function() {
  specs <- list()

  for (window in pretest_windows) {
    for (g in seq_len(nrow(outcome_groups))) {
      for (treatment in treatments) {
        group <- outcome_groups[g]
        specs[[length(specs) + 1L]] <- data.table(
          model_id = sprintf(
            "pretest_main__%s__%s__%s",
            window_short(window),
            group$outcome_group,
            treatment
          ),
          analysis_family = "pretest_main",
          outcome_group = group$outcome_group,
          outcome_variable = "media",
          grade = group$grade,
          subject = group$subject,
          window = window,
          treatment = treatment,
          cluster_variable = "id_municipio",
          excluded_year = NA_character_,
          sample_definition = "Pretest window score model; municipality and year fixed effects; municipality-clustered SE."
        )
      }
    }
  }

  for (window in pretest_windows) {
    for (g in seq_len(nrow(outcome_groups))) {
      group <- outcome_groups[g]
      specs[[length(specs) + 1L]] <- data.table(
        model_id = sprintf(
          "pretest_loyo__%s__%s__rainfall_z__all_years_reference",
          window_short(window),
          group$outcome_group
        ),
        analysis_family = "pretest_loyo",
        outcome_group = group$outcome_group,
        outcome_variable = "media",
        grade = group$grade,
        subject = group$subject,
        window = window,
        treatment = "rainfall_z",
        cluster_variable = "id_municipio",
        excluded_year = NA_character_,
        sample_definition = "All-years continuous-treatment reference for leave-one-year-out robustness."
      )
      for (excluded in years) {
        specs[[length(specs) + 1L]] <- data.table(
          model_id = sprintf(
            "pretest_loyo__%s__%s__rainfall_z__exclude_%s",
            window_short(window),
            group$outcome_group,
            excluded
          ),
          analysis_family = "pretest_loyo",
          outcome_group = group$outcome_group,
          outcome_variable = "media",
          grade = group$grade,
          subject = group$subject,
          window = window,
          treatment = "rainfall_z",
          cluster_variable = "id_municipio",
          excluded_year = as.character(excluded),
          sample_definition = sprintf("Leave-one-year-out continuous-treatment model excluding %s.", excluded)
        )
      }
    }
  }

  for (window in pretest_windows) {
    for (g in seq_len(nrow(outcome_groups))) {
      for (treatment in treatments) {
        group <- outcome_groups[g]
        specs[[length(specs) + 1L]] <- data.table(
          model_id = sprintf(
            "pretest_ibge_cluster__%s__%s__%s",
            window_short(window),
            group$outcome_group,
            treatment
          ),
          analysis_family = "pretest_ibge_cluster",
          outcome_group = group$outcome_group,
          outcome_variable = "media",
          grade = group$grade,
          subject = group$subject,
          window = window,
          treatment = treatment,
          cluster_variable = "ibge_intermediate_region_id",
          excluded_year = NA_character_,
          sample_definition = "Pretest score model with unchanged fixed effects and IBGE Intermediate Region-clustered SE."
        )
      }
    }
  }

  for (g in seq_len(nrow(outcome_groups))) {
    for (treatment in treatments) {
      group <- outcome_groups[g]
      specs[[length(specs) + 1L]] <- data.table(
        model_id = sprintf("official_window__%s__%s", group$outcome_group, treatment),
        analysis_family = "official_window",
        outcome_group = group$outcome_group,
        outcome_variable = "media",
        grade = group$grade,
        subject = group$subject,
        window = "official_window",
        treatment = treatment,
        cluster_variable = "id_municipio",
        excluded_year = NA_character_,
        sample_definition = "Official-window score model; municipality and year fixed effects; municipality-clustered SE."
      )
    }
  }

  composition_outcomes <- c(composition_outcomes_core, composition_outcomes_supplemental)
  for (g in seq_len(nrow(outcome_groups))) {
    for (outcome in composition_outcomes) {
      group <- outcome_groups[g]
      supplemental_note <- if (outcome == composition_outcomes_supplemental) {
        " Supplemental diagnostic outcome."
      } else {
        ""
      }
      specs[[length(specs) + 1L]] <- data.table(
        model_id = sprintf(
          "official_composition__%s__%s__rainfall_z",
          group$outcome_group,
          outcome
        ),
        analysis_family = "official_window_composition",
        outcome_group = group$outcome_group,
        outcome_variable = outcome,
        grade = group$grade,
        subject = group$subject,
        window = "official_window",
        treatment = "rainfall_z",
        cluster_variable = "id_municipio",
        excluded_year = NA_character_,
        sample_definition = paste0(
          "Official-window composition model with continuous rainfall_z treatment.",
          supplemental_note
        )
      )
    }
  }

  rbindlist(specs, use.names = TRUE)
}

specs <- make_specs()
specs[, term := treatment]
specs[, fixed_effects := "id_municipio + ano"]
specs[, formula := sprintf("%s ~ %s | id_municipio + ano", outcome_variable, treatment)]
if (anyDuplicated(specs$model_id)) {
  stop("Internal error: duplicate model_id values in specification inventory.", call. = FALSE)
}

sample_log_rows <- list()

fit_one_model <- function(spec) {
  source_data <- if (spec$window == "official_window") official else pretest
  model_data <- source_data[
    window_type == spec$window &
      serie == spec$grade &
      disciplina == spec$subject
  ]
  rows_initial <- nrow(model_data)

  if (!is.na(spec$excluded_year)) {
    model_data <- model_data[ano != as.integer(spec$excluded_year)]
  }
  rows_after_year_filter <- nrow(model_data)

  needed_cols <- c(
    spec$outcome_variable,
    spec$treatment,
    "id_municipio",
    "ano",
    spec$cluster_variable
  )
  model_data <- model_data[complete.cases(model_data[, ..needed_cols])]
  rows_complete <- nrow(model_data)
  years_included <- if (rows_complete > 0L) paste(sort(unique(model_data$ano)), collapse = "|") else NA_character_
  n_municipalities <- if (rows_complete > 0L) uniqueN(model_data$id_municipio) else 0L
  n_clusters <- if (rows_complete > 0L) uniqueN(model_data[[spec$cluster_variable]]) else 0L
  treatment_values <- unique(model_data[[spec$treatment]])
  n_treatment_values <- length(treatment_values)
  is_binary_treatment <- spec$treatment %in% c("shock_1sd", "shock_1_5sd", "shock_2sd")
  binary_has_zero <- if (is_binary_treatment) any(model_data[[spec$treatment]] == 0) else NA
  binary_has_one <- if (is_binary_treatment) any(model_data[[spec$treatment]] == 1) else NA

  precheck_messages <- character()
  if (rows_complete < 10L) {
    precheck_messages <- c(precheck_messages, "fewer than 10 complete observations")
  }
  if (length(unique(model_data$ano)) < 2L) {
    precheck_messages <- c(precheck_messages, "fewer than two years with complete data")
  }
  if (n_municipalities < 2L) {
    precheck_messages <- c(precheck_messages, "fewer than two municipalities")
  }
  if (n_clusters < 2L) {
    precheck_messages <- c(precheck_messages, "fewer than two clusters")
  }
  if (n_treatment_values < 2L) {
    precheck_messages <- c(precheck_messages, "treatment has no complete-case variation")
  }
  if (is_binary_treatment && (!isTRUE(binary_has_zero) || !isTRUE(binary_has_one))) {
    precheck_messages <- c(precheck_messages, "binary treatment does not include both treated and control observations")
  }

  sample_log_rows[[length(sample_log_rows) + 1L]] <<- data.table(
    model_id = spec$model_id,
    analysis_family = spec$analysis_family,
    outcome_group = spec$outcome_group,
    outcome_variable = spec$outcome_variable,
    grade = spec$grade,
    subject = spec$subject,
    window = spec$window,
    treatment = spec$treatment,
    cluster_variable = spec$cluster_variable,
    excluded_year = spec$excluded_year,
    rows_initial = rows_initial,
    rows_after_year_filter = rows_after_year_filter,
    rows_complete_case = rows_complete,
    n_municipalities_complete_case = n_municipalities,
    n_clusters_complete_case = n_clusters,
    years_included = years_included,
    n_treatment_values = n_treatment_values,
    binary_has_zero = binary_has_zero,
    binary_has_one = binary_has_one,
    precheck_passed = length(precheck_messages) == 0L,
    precheck_message = if (length(precheck_messages) == 0L) NA_character_ else paste(precheck_messages, collapse = "; ")
  )

  base_row <- data.table(
    model_id = spec$model_id,
    analysis_family = spec$analysis_family,
    outcome_group = spec$outcome_group,
    outcome_variable = spec$outcome_variable,
    grade = spec$grade,
    subject = spec$subject,
    window = spec$window,
    treatment = spec$treatment,
    term = spec$treatment,
    estimate = NA_real_,
    standard_error = NA_real_,
    statistic = NA_real_,
    p_value = NA_real_,
    ci_low = NA_real_,
    ci_high = NA_real_,
    significance_code = NA_character_,
    significance_label = "not estimated",
    direction = NA_character_,
    n_observations = rows_complete,
    n_municipalities = n_municipalities,
    n_clusters = n_clusters,
    cluster_variable = spec$cluster_variable,
    fixed_effects = spec$fixed_effects,
    years_included = years_included,
    excluded_year = spec$excluded_year,
    formula = spec$formula,
    sample_definition = spec$sample_definition,
    model_status = "skipped_precheck",
    error_message = if (length(precheck_messages) == 0L) NA_character_ else paste(precheck_messages, collapse = "; ")
  )

  if (length(precheck_messages) > 0L) {
    return(base_row)
  }

  fml <- as.formula(spec$formula)
  cluster_fml <- as.formula(sprintf("~%s", spec$cluster_variable))
  fit <- tryCatch(
    feols(fml, data = model_data, cluster = cluster_fml, notes = FALSE, warn = FALSE),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    base_row[, model_status := "failed_estimation"]
    base_row[, error_message := conditionMessage(fit)]
    return(base_row)
  }

  ct <- tryCatch(coeftable(fit), error = function(e) e)
  if (inherits(ct, "error")) {
    base_row[, model_status := "failed_estimation"]
    base_row[, error_message := paste("Unable to extract coefficient table:", conditionMessage(ct))]
    return(base_row)
  }
  if (!spec$treatment %in% rownames(ct)) {
    base_row[, model_status := "failed_estimation"]
    base_row[, error_message := "Treatment coefficient was not estimated, likely due to collinearity."]
    base_row[, n_observations := nobs(fit)]
    return(base_row)
  }

  estimate_value <- unname(ct[spec$treatment, "Estimate"])
  standard_error_value <- unname(ct[spec$treatment, "Std. Error"])
  statistic_value <- unname(ct[spec$treatment, "t value"])
  p_value_value <- unname(ct[spec$treatment, "Pr(>|t|)"])
  ci_low_value <- estimate_value - qnorm(0.975) * standard_error_value
  ci_high_value <- estimate_value + qnorm(0.975) * standard_error_value

  base_row[, `:=`(
    estimate = estimate_value,
    standard_error = standard_error_value,
    statistic = statistic_value,
    p_value = p_value_value,
    ci_low = ci_low_value,
    ci_high = ci_high_value,
    significance_code = significance_code(p_value_value),
    significance_label = significance_label(p_value_value),
    direction = direction_label(estimate_value),
    n_observations = nobs(fit),
    model_status = "estimated",
    error_message = NA_character_
  )]
  base_row
}

msg(sprintf("Estimating %s intended model rows", nrow(specs)))
result_rows <- vector("list", nrow(specs))
for (i in seq_len(nrow(specs))) {
  if (i %% 25L == 0L || i == 1L || i == nrow(specs)) {
    msg(sprintf("Estimating model %s of %s", i, nrow(specs)))
  }
  result_rows[[i]] <- fit_one_model(specs[i])
}

master <- rbindlist(result_rows, use.names = TRUE, fill = TRUE)
setcolorder(master, required_master_cols)

sample_by_model <- rbindlist(sample_log_rows, use.names = TRUE, fill = TRUE)

expected_counts <- data.table(
  analysis_family = c(
    "pretest_main",
    "pretest_loyo",
    "pretest_ibge_cluster",
    "official_window",
    "official_window_composition"
  ),
  expected_models = c(48L, 96L, 48L, 16L, 24L),
  expected_core_models = c(48L, 84L, 48L, 16L, 20L),
  expected_reference_or_supplemental_models = c(0L, 12L, 0L, 0L, 4L),
  result_output_path = file.path(results_dir, c(
    "pretest_main_results.csv",
    "pretest_loyo_results.csv",
    "pretest_ibge_cluster_results.csv",
    "official_window_results.csv",
    "official_window_composition_results.csv"
  ))
)
inventory_detail <- copy(master)
inventory_detail[, inventory_role := fifelse(
  analysis_family == "pretest_loyo" & is.na(excluded_year),
  "reference",
  fifelse(
    analysis_family == "official_window_composition" &
      outcome_variable == composition_outcomes_supplemental,
    "supplemental",
    "core"
  )
)]
actual_counts <- inventory_detail[, .(
  actual_models = .N,
  actual_core_models = sum(inventory_role == "core"),
  actual_reference_or_supplemental_models = sum(inventory_role != "core"),
  estimated_models = sum(model_status == "estimated"),
  estimated_core_models = sum(inventory_role == "core" & model_status == "estimated"),
  estimated_reference_or_supplemental_models = sum(inventory_role != "core" & model_status == "estimated"),
  failed_or_skipped_models = sum(model_status != "estimated"),
  failed_or_skipped_core_models = sum(inventory_role == "core" & model_status != "estimated"),
  failed_or_skipped_reference_or_supplemental_models = sum(inventory_role != "core" & model_status != "estimated"),
  skipped_precheck_models = sum(model_status == "skipped_precheck"),
  failed_estimation_models = sum(model_status == "failed_estimation")
), by = analysis_family]
model_inventory <- merge(expected_counts, actual_counts, by = "analysis_family", all.x = TRUE, sort = FALSE)
model_inventory[is.na(actual_models), `:=`(
  actual_models = 0L,
  actual_core_models = 0L,
  actual_reference_or_supplemental_models = 0L,
  estimated_models = 0L,
  estimated_core_models = 0L,
  estimated_reference_or_supplemental_models = 0L,
  failed_or_skipped_models = 0L,
  failed_or_skipped_core_models = 0L,
  failed_or_skipped_reference_or_supplemental_models = 0L,
  skipped_precheck_models = 0L,
  failed_estimation_models = 0L
)]
model_inventory[, count_check_passed := actual_models == expected_models]

if (model_inventory[count_check_passed != TRUE, .N] > 0L) {
  stop("Generated model count does not match expected specification inventory.", call. = FALSE)
}

msg("Writing master results and family result files")
path_master <- file.path(results_dir, "regression_results_master.csv")
path_pretest_main <- file.path(results_dir, "pretest_main_results.csv")
path_pretest_loyo <- file.path(results_dir, "pretest_loyo_results.csv")
path_pretest_ibge <- file.path(results_dir, "pretest_ibge_cluster_results.csv")
path_official_result <- file.path(results_dir, "official_window_results.csv")
path_official_comp <- file.path(results_dir, "official_window_composition_results.csv")

fwrite(master, path_master, na = "NA")
fwrite(master[analysis_family == "pretest_main"], path_pretest_main, na = "NA")
fwrite(master[analysis_family == "pretest_loyo"], path_pretest_loyo, na = "NA")
fwrite(master[analysis_family == "pretest_ibge_cluster"], path_pretest_ibge, na = "NA")
fwrite(master[analysis_family == "official_window"], path_official_result, na = "NA")
fwrite(master[analysis_family == "official_window_composition"], path_official_comp, na = "NA")

add_display_cols <- function(dt) {
  out <- copy(dt)
  out[, estimate_display := ifelse(is.na(estimate), NA_character_, sprintf("%.4f", estimate))]
  out[, standard_error_display := ifelse(is.na(standard_error), NA_character_, sprintf("%.4f", standard_error))]
  out[, p_value_display := ifelse(is.na(p_value), NA_character_, sprintf("%.4f", p_value))]
  out
}

comparison_cols <- c(
  "model_id",
  "analysis_family",
  "outcome_group",
  "outcome_variable",
  "grade",
  "subject",
  "window",
  "treatment",
  "estimate",
  "standard_error",
  "p_value",
  "significance_code",
  "significance_label",
  "direction",
  "n_observations",
  "n_municipalities",
  "n_clusters",
  "cluster_variable",
  "years_included",
  "excluded_year",
  "model_status",
  "error_message",
  "estimate_display",
  "standard_error_display",
  "p_value_display"
)

msg("Writing mechanically derived comparison views")
pretest_main_view <- add_display_cols(master[analysis_family == "pretest_main"])[, ..comparison_cols]
setorder(pretest_main_view, window, outcome_group, treatment)
fwrite(pretest_main_view, file.path(audit_dir, "pretest_main_comparison_view.csv"), na = "NA")

pretest_loyo_view <- add_display_cols(master[analysis_family == "pretest_loyo"])[, ..comparison_cols]
setorder(pretest_loyo_view, window, outcome_group, excluded_year)
fwrite(pretest_loyo_view, file.path(audit_dir, "pretest_loyo_comparison_view.csv"), na = "NA")

municipality_cluster <- master[
  analysis_family == "pretest_main",
  .(
    outcome_group,
    outcome_variable,
    grade,
    subject,
    window,
    treatment,
    municipality_estimate = estimate,
    municipality_standard_error = standard_error,
    municipality_p_value = p_value,
    municipality_significance_code = significance_code,
    municipality_significance_label = significance_label,
    municipality_model_status = model_status,
    municipality_error_message = error_message
  )
]
ibge_cluster <- master[
  analysis_family == "pretest_ibge_cluster",
  .(
    outcome_group,
    outcome_variable,
    grade,
    subject,
    window,
    treatment,
    ibge_estimate = estimate,
    ibge_standard_error = standard_error,
    ibge_p_value = p_value,
    ibge_significance_code = significance_code,
    ibge_significance_label = significance_label,
    ibge_model_status = model_status,
    ibge_error_message = error_message
  )
]
ibge_comparison <- merge(
  municipality_cluster,
  ibge_cluster,
  by = c("outcome_group", "outcome_variable", "grade", "subject", "window", "treatment"),
  all = TRUE,
  sort = FALSE
)
ibge_comparison[, ibge_to_municipality_se_ratio := ibge_standard_error / municipality_standard_error]
setorder(ibge_comparison, window, outcome_group, treatment)
fwrite(ibge_comparison, file.path(audit_dir, "pretest_ibge_comparison_view.csv"), na = "NA")

official_view <- add_display_cols(master[analysis_family == "official_window"])[, ..comparison_cols]
setorder(official_view, outcome_group, treatment)
fwrite(official_view, file.path(audit_dir, "official_window_comparison_view.csv"), na = "NA")

official_comp_view <- add_display_cols(master[
  analysis_family == "official_window_composition" &
    outcome_variable %in% composition_outcomes_core
])[, ..comparison_cols]
setorder(official_comp_view, outcome_group, outcome_variable)
fwrite(official_comp_view, file.path(audit_dir, "official_composition_comparison_view.csv"), na = "NA")

msg("Writing analysis logs")
failed_models <- master[model_status != "estimated"]
fwrite(model_inventory, file.path(log_dir, "model_inventory.csv"), na = "NA")
fwrite(sample_by_model, file.path(log_dir, "sample_by_model.csv"), na = "NA")
fwrite(failed_models, file.path(log_dir, "failed_models.csv"), na = "NA")

all_output_paths <- c(
  path_master,
  path_pretest_main,
  path_pretest_loyo,
  path_pretest_ibge,
  path_official_result,
  path_official_comp,
  file.path(audit_dir, "pretest_main_comparison_view.csv"),
  file.path(audit_dir, "pretest_loyo_comparison_view.csv"),
  file.path(audit_dir, "pretest_ibge_comparison_view.csv"),
  file.path(audit_dir, "official_window_comparison_view.csv"),
  file.path(audit_dir, "official_composition_comparison_view.csv"),
  file.path(log_dir, "model_inventory.csv"),
  file.path(log_dir, "sample_by_model.csv"),
  file.path(log_dir, "failed_models.csv"),
  file.path(log_dir, "output_inventory.csv"),
  file.path(log_dir, "run_summary.txt")
)

count_csv_rows <- function(path) {
  if (!file.exists(path) || !grepl("\\.csv$", path, ignore.case = TRUE)) {
    return(NA_integer_)
  }
  nrow(fread(path, showProgress = FALSE))
}

output_inventory <- data.table(path = all_output_paths)
output_inventory[, exists := file.exists(path)]
output_inventory[, bytes := ifelse(exists, as.numeric(file.info(path)$size), NA_real_)]
output_inventory[, rows := vapply(path, count_csv_rows, integer(1L))]
fwrite(output_inventory, file.path(log_dir, "output_inventory.csv"), na = "NA")
output_inventory[path == file.path(log_dir, "output_inventory.csv"), `:=`(
  exists = TRUE,
  bytes = as.numeric(file.info(file.path(log_dir, "output_inventory.csv"))$size),
  rows = nrow(output_inventory)
)]
fwrite(output_inventory, file.path(log_dir, "output_inventory.csv"), na = "NA")

run_finished_at <- Sys.time()
model_count_lines <- model_inventory[, sprintf(
  "- %s: expected=%s actual=%s estimated=%s failed_or_skipped=%s",
  analysis_family,
  expected_models,
  actual_models,
  estimated_models,
  failed_or_skipped_models
)]
output_lines <- output_inventory[, sprintf(
  "- %s rows=%s bytes=%s",
  path,
  ifelse(is.na(rows), "NA", rows),
  ifelse(is.na(bytes), "NA", as.character(bytes))
)]

summary_lines <- c(
  "03_run_analysis.R run summary",
  sprintf("Started: %s", format(run_started_at, "%Y-%m-%d %H:%M:%S %Z")),
  sprintf("Finished: %s", format(run_finished_at, "%Y-%m-%d %H:%M:%S %Z")),
  sprintf("Elapsed seconds: %.2f", as.numeric(difftime(run_finished_at, run_started_at, units = "secs"))),
  "Status: completed successfully; expected process exit code 0.",
  "",
  "Input datasets read:",
  sprintf("- %s rows=%s", path_pretest, nrow(pretest)),
  sprintf("- %s rows=%s", path_official_input, nrow(official)),
  "",
  "Model counts by analysis family:",
  model_count_lines,
  "",
  sprintf("Failed or skipped models: %s", nrow(failed_models)),
  "",
  "Generated files:",
  output_lines
)
writeLines(summary_lines, file.path(log_dir, "run_summary.txt"), useBytes = TRUE)

output_inventory[path == file.path(log_dir, "run_summary.txt"), `:=`(
  exists = TRUE,
  bytes = as.numeric(file.info(file.path(log_dir, "run_summary.txt"))$size),
  rows = NA_integer_
)]
fwrite(output_inventory, file.path(log_dir, "output_inventory.csv"), na = "NA")

msg("03_run_analysis.R completed successfully")
