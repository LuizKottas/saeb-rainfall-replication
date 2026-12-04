suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
})

options(warn = 1, scipen = 999)
setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))

run_started_at <- Sys.time()

raw_dir <- file.path("data", "raw")
processed_dir <- file.path("data", "processed")
log_dir <- file.path("output", "logs", "02_prepare_data")

path_rainfall_station_day <- file.path(raw_dir, "inmet_bdmep_monthly_parts_unified_J_A_S.csv")
path_station_metadata <- file.path(raw_dir, "inmet_bdmep_estacoes.csv")
path_saeb <- file.path(raw_dir, "bd_saeb_municipio_2011_2023.csv")
path_exam_calendar <- file.path(raw_dir, "saeb_exam_windows_2011_2023.csv")
path_region_crosswalk <- file.path(raw_dir, "regioes_geograficas_composicao_por_municipios_2017_20180911.xlsx")

out_pretest <- file.path(processed_dir, "pretest_analysis_data.csv")
out_official <- file.path(processed_dir, "official_window_analysis_data.csv")

dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)

msg <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "-", ..., "\n")
}

standardize_municipality_id <- function(x) {
  x <- trimws(as.character(x))
  x[x == "" | is.na(x)] <- NA_character_
  digit_rows <- !is.na(x) & grepl("^[0-9]+$", x)
  x[digit_rows] <- sprintf("%07d", as.integer(x[digit_rows]))
  x
}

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

sum_or_na <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    sum(x, na.rm = TRUE)
  }
}

mean_or_na <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    mean(x, na.rm = TRUE)
  }
}

sd_min2_or_na <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 2L) {
    NA_real_
  } else {
    sd(x)
  }
}

inventory_rows <- list()
record_inventory <- function(role, path, dt = NULL, note = "") {
  info <- file.info(path)
  inventory_rows[[length(inventory_rows) + 1L]] <<- data.table(
    input_role = role,
    path = path,
    exists = file.exists(path),
    bytes = if (file.exists(path)) as.numeric(info$size) else NA_real_,
    rows_read = if (is.null(dt)) NA_integer_ else nrow(dt),
    columns_read = if (is.null(dt)) NA_integer_ else ncol(dt),
    column_names = if (is.null(dt)) NA_character_ else paste(names(dt), collapse = "|"),
    note = note
  )
}

key_check_rows <- list()
add_key_check <- function(check_name, dt, keys, expected_unique = TRUE, notes = "") {
  unique_keys <- if (nrow(dt) == 0L) 0L else uniqueN(dt[, ..keys])
  duplicate_rows <- nrow(dt) - unique_keys
  passed <- if (expected_unique) duplicate_rows == 0L else TRUE
  key_check_rows[[length(key_check_rows) + 1L]] <<- data.table(
    check_name = check_name,
    keys = paste(keys, collapse = "+"),
    rows = nrow(dt),
    unique_keys = unique_keys,
    duplicate_rows = duplicate_rows,
    passed = passed,
    notes = notes
  )
  if (expected_unique && !passed) {
    stop(sprintf("%s has duplicate key rows for %s", check_name, paste(keys, collapse = "+")), call. = FALSE)
  }
}

add_general_check <- function(check_name, rows, unique_keys = NA_integer_, duplicate_rows = NA_integer_,
                              passed = TRUE, notes = "") {
  key_check_rows[[length(key_check_rows) + 1L]] <<- data.table(
    check_name = check_name,
    keys = NA_character_,
    rows = rows,
    unique_keys = unique_keys,
    duplicate_rows = duplicate_rows,
    passed = passed,
    notes = notes
  )
  if (!isTRUE(passed)) {
    stop(sprintf("%s failed: %s", check_name, notes), call. = FALSE)
  }
}

check_files <- c(
  path_rainfall_station_day,
  path_station_metadata,
  path_saeb,
  path_exam_calendar,
  path_region_crosswalk
)
missing_files <- check_files[!file.exists(check_files)]
if (length(missing_files) > 0L) {
  stop(sprintf("Missing required source file(s): %s", paste(missing_files, collapse = ", ")), call. = FALSE)
}

msg("Reading station-day rainfall source")
rainfall_cols <- c(
  "source_file",
  "ano",
  "mes",
  "data",
  "id_estacao",
  "rainfall_station_day",
  "n_total_hourly_records",
  "n_non_missing_rainfall_hours",
  "n_missing_rainfall_hours",
  "n_zero_rainfall_hours",
  "n_positive_rainfall_hours",
  "all_rainfall_missing",
  "has_partial_missing",
  "all_observed_rainfall_zero"
)
station_day <- fread(
  path_rainfall_station_day,
  select = rainfall_cols,
  colClasses = list(character = c("source_file", "id_estacao"))
)
record_inventory(
  "INMET/BDMEP rainfall station-day source with hourly audit counts",
  path_rainfall_station_day,
  station_day,
  "Explicit source chosen because it contains complete July-December coverage needed by SAEB windows."
)
require_columns(station_day, rainfall_cols, "Rainfall station-day source")

station_day[, data := as.IDate(data)]
station_day[, id_estacao := trimws(id_estacao)]
setnames(station_day, c("ano", "mes", "data"), c("year", "calendar_month", "date"))
station_day <- station_day[
  date >= as.IDate("2000-07-01") &
    date <= as.IDate("2023-12-31") &
    calendar_month %in% 7:12
]

if (station_day[is.na(id_estacao) | id_estacao == "", .N] > 0L) {
  stop("Rainfall station-day source contains missing station IDs.", call. = FALSE)
}
if (station_day[is.na(date), .N] > 0L) {
  stop("Rainfall station-day source contains unparseable dates.", call. = FALSE)
}

negative_station_day_count <- station_day[!is.na(rainfall_station_day) & rainfall_station_day < 0, .N]
if (negative_station_day_count > 0L) {
  station_day[!is.na(rainfall_station_day) & rainfall_station_day < 0, rainfall_station_day := NA_real_]
}

invalid_all_missing_rows <- station_day[
  !is.na(n_non_missing_rainfall_hours) &
    n_non_missing_rainfall_hours == 0L &
    !is.na(rainfall_station_day),
  .N
]
if (invalid_all_missing_rows > 0L) {
  stop("Station-day rows with zero valid hourly rainfall records have non-missing rainfall totals.", call. = FALSE)
}

add_key_check("station_day_rainfall", station_day, c("id_estacao", "date"))
add_general_check(
  "negative_station_day_rainfall_values_flagged",
  rows = negative_station_day_count,
  passed = TRUE,
  notes = sprintf("Negative precipitation values set to NA before aggregation: %s", negative_station_day_count)
)
add_general_check(
  "zero_and_missing_station_day_rainfall_preserved",
  rows = nrow(station_day),
  passed = station_day[!is.na(rainfall_station_day) & rainfall_station_day == 0, .N] > 0L &&
    station_day[is.na(rainfall_station_day), .N] > 0L,
  notes = sprintf(
    "zero rainfall rows=%s; missing rainfall rows=%s",
    station_day[!is.na(rainfall_station_day) & rainfall_station_day == 0, .N],
    station_day[is.na(rainfall_station_day), .N]
  )
)

msg("Reading station metadata and aggregating to municipality-day")
stations <- fread(
  path_station_metadata,
  colClasses = list(character = c("id_municipio", "id_estacao"))
)
record_inventory("INMET station metadata", path_station_metadata, stations)
require_columns(stations, c("id_municipio", "id_estacao"), "Station metadata")
stations[, id_estacao := trimws(id_estacao)]
stations[, id_municipio := standardize_municipality_id(id_municipio)]
if (stations[is.na(id_estacao) | id_estacao == "", .N] > 0L) {
  stop("Station metadata contains missing station IDs.", call. = FALSE)
}
if (stations[is.na(id_municipio), .N] > 0L) {
  stop("Station metadata contains missing municipality IDs.", call. = FALSE)
}
add_key_check("station_metadata", stations, c("id_estacao"))

station_day_joined <- merge(
  station_day,
  stations[, .(id_estacao, id_municipio)],
  by = "id_estacao",
  all.x = TRUE,
  sort = FALSE
)
unmatched_station_rows <- station_day_joined[is.na(id_municipio), .N]
unmatched_station_ids <- station_day_joined[is.na(id_municipio), uniqueN(id_estacao)]
unmatched_station_id_list <- paste(sort(unique(station_day_joined[is.na(id_municipio), id_estacao])), collapse = "|")
add_general_check(
  "station_day_to_station_metadata_unmatched",
  rows = unmatched_station_rows,
  unique_keys = unmatched_station_ids,
  passed = TRUE,
  notes = sprintf(
    "Unmatched station-day rows=%s; unmatched station IDs=%s; station IDs=%s. These station-days are excluded from municipality-day aggregation.",
    unmatched_station_rows,
    unmatched_station_ids,
    unmatched_station_id_list
  )
)

municipality_day <- station_day_joined[!is.na(id_municipio), .(
  rainfall_municipality_day = mean_or_na(rainfall_station_day),
  rainfall_total_municipality_day = sum_or_na(rainfall_station_day),
  n_station_day_rows = .N,
  n_stations_total = uniqueN(id_estacao),
  n_stations_with_valid_rainfall = sum(!is.na(rainfall_station_day)),
  n_station_days_missing_rainfall = sum(is.na(rainfall_station_day)),
  n_station_days_zero_rainfall = sum(!is.na(rainfall_station_day) & rainfall_station_day == 0),
  n_station_days_positive_rainfall = sum(!is.na(rainfall_station_day) & rainfall_station_day > 0)
), by = .(id_municipio, date, year, calendar_month)]
add_key_check("municipality_day_rainfall", municipality_day, c("id_municipio", "date"))

msg("Constructing municipality-month historical rainfall references")
historical_dates <- data.table(date = seq(as.IDate("2000-07-01"), as.IDate("2023-12-31"), by = "day"))
historical_dates[, calendar_month := as.integer(format(date, "%m"))]
historical_dates <- historical_dates[calendar_month %in% 7:12]
expected_days <- historical_dates[, .(n_expected_municipality_days = .N), by = calendar_month]
municipality_skeleton <- CJ(
  id_municipio = sort(unique(stations$id_municipio)),
  calendar_month = 7:12
)
historical_stats <- municipality_day[, .(
  historical_mean_daily_rainfall = mean_or_na(rainfall_municipality_day),
  historical_sd_daily_rainfall = sd_min2_or_na(rainfall_municipality_day),
  n_municipality_day_rows = .N,
  n_observed_municipality_days = sum(!is.na(rainfall_municipality_day)),
  n_zero_rain_days = sum(!is.na(rainfall_municipality_day) & rainfall_municipality_day == 0),
  n_positive_rain_days = sum(!is.na(rainfall_municipality_day) & rainfall_municipality_day > 0)
), by = .(id_municipio, calendar_month)]

historical_ref <- merge(municipality_skeleton, expected_days, by = "calendar_month", all.x = TRUE, sort = FALSE)
historical_ref <- merge(
  historical_ref,
  historical_stats,
  by = c("id_municipio", "calendar_month"),
  all.x = TRUE,
  sort = FALSE
)
count_cols <- c(
  "n_municipality_day_rows",
  "n_observed_municipality_days",
  "n_zero_rain_days",
  "n_positive_rain_days"
)
for (col in count_cols) {
  historical_ref[is.na(get(col)), (col) := 0L]
}
historical_ref[, observed_day_coverage_share := fifelse(
  n_expected_municipality_days > 0,
  n_observed_municipality_days / n_expected_municipality_days,
  NA_real_
)]
historical_ref[, coverage_ge_50pct := observed_day_coverage_share >= 0.5]
add_key_check("historical_municipality_month_reference", historical_ref, c("id_municipio", "calendar_month"))

msg("Constructing official and pretest exposure windows")
exam_calendar <- fread(path_exam_calendar)
record_inventory("Official SAEB application calendar", path_exam_calendar, exam_calendar)
require_columns(
  exam_calendar,
  c("ano_saeb", "test_window_start", "test_window_end", "test_window_n_days_inclusive"),
  "SAEB application calendar"
)
setnames(
  exam_calendar,
  c("ano_saeb", "test_window_start", "test_window_end", "test_window_n_days_inclusive"),
  c("ano", "official_start", "official_end", "official_n_days")
)
exam_calendar[, ano := as.integer(ano)]
exam_calendar[, official_start := as.IDate(official_start)]
exam_calendar[, official_end := as.IDate(official_end)]
target_years <- c(2011L, 2013L, 2015L, 2017L, 2019L, 2021L, 2023L)
exam_calendar <- exam_calendar[ano %in% target_years]
add_key_check("saeb_application_calendar", exam_calendar, c("ano"))
if (exam_calendar[, any(is.na(official_start) | is.na(official_end))]) {
  stop("SAEB application calendar contains unparseable official window dates.", call. = FALSE)
}
exam_calendar[, computed_official_n_days := as.integer(official_end - official_start) + 1L]
if (exam_calendar[official_n_days != computed_official_n_days, .N] > 0L) {
  stop("SAEB application calendar inclusive day counts do not match start/end dates.", call. = FALSE)
}

official_windows <- exam_calendar[, .(
  ano,
  window_type = "official_window",
  window_start = official_start,
  window_end = official_end,
  n_window_days = computed_official_n_days
)]
pretest_windows <- rbindlist(lapply(c(30L, 60L, 90L), function(k) {
  exam_calendar[, .(
    ano,
    window_type = paste0("pretest_", k, "d"),
    window_start = as.IDate(official_start - k),
    window_end = as.IDate(official_start - 1L),
    n_window_days = k
  )]
}))
windows <- rbindlist(list(official_windows, pretest_windows), use.names = TRUE)
windows[, computed_n_window_days := as.integer(window_end - window_start) + 1L]
if (windows[n_window_days != computed_n_window_days, .N] > 0L) {
  stop("Constructed exposure window day counts are invalid.", call. = FALSE)
}
if (windows[grepl("^pretest_", window_type), any(as.integer(window_end - window_start) + 1L != n_window_days)]) {
  stop("Pretest windows do not contain exactly 30, 60, or 90 calendar days.", call. = FALSE)
}
windows[, computed_n_window_days := NULL]
add_key_check("exposure_windows", windows, c("ano", "window_type"))

msg("Joining rainfall to window dates and computing treatments")
treatment_base <- CJ(
  id_municipio = sort(unique(municipality_day$id_municipio)),
  ano = target_years
)
treatment_base <- merge(treatment_base, windows, by = "ano", allow.cartesian = TRUE, sort = FALSE)
window_dates <- treatment_base[, .(
  date = seq(window_start, window_end, by = "day")
), by = .(id_municipio, ano, window_type, window_start, window_end, n_window_days)]
window_dates[, calendar_month := as.integer(format(date, "%m"))]
date_count_check <- window_dates[, .(expanded_days = .N), by = .(
  id_municipio,
  ano,
  window_type,
  window_start,
  window_end,
  n_window_days
)]
if (date_count_check[expanded_days != n_window_days, .N] > 0L) {
  stop("Exposure window date expansion produced incorrect day counts.", call. = FALSE)
}
if (window_dates[!calendar_month %in% 7:12, .N] > 0L) {
  stop("Exposure windows include calendar months outside July-December.", call. = FALSE)
}

window_dates <- merge(
  window_dates,
  municipality_day[, .(
    id_municipio,
    date,
    rainfall_municipality_day,
    n_stations_total,
    n_stations_with_valid_rainfall
  )],
  by = c("id_municipio", "date"),
  all.x = TRUE,
  sort = FALSE
)
window_dates <- merge(
  window_dates,
  historical_ref[, .(
    id_municipio,
    calendar_month,
    historical_mean_daily_rainfall,
    historical_sd_daily_rainfall,
    observed_day_coverage_share,
    coverage_ge_50pct
  )],
  by = c("id_municipio", "calendar_month"),
  all.x = TRUE,
  sort = FALSE
)

treatments <- window_dates[, {
  observed <- !is.na(rainfall_municipality_day)
  n_observed <- sum(observed)
  missing_hist_mean_days <- sum(observed & is.na(historical_mean_daily_rainfall))
  missing_or_nonpositive_hist_sd_days <- sum(
    observed &
      (is.na(historical_sd_daily_rainfall) | historical_sd_daily_rainfall <= 0)
  )
  rainfall_total <- if (n_observed == 0L) NA_real_ else sum(rainfall_municipality_day[observed])
  expected <- if (n_observed == 0L || missing_hist_mean_days > 0L) {
    NA_real_
  } else {
    sum(historical_mean_daily_rainfall[observed])
  }
  sd_window <- if (n_observed == 0L || missing_or_nonpositive_hist_sd_days > 0L) {
    NA_real_
  } else {
    sqrt(sum(historical_sd_daily_rainfall[observed]^2))
  }
  anomaly <- if (is.na(rainfall_total) || is.na(expected)) {
    NA_real_
  } else {
    rainfall_total - expected
  }
  z <- if (is.na(anomaly) || is.na(sd_window) || sd_window <= 0) {
    NA_real_
  } else {
    anomaly / sd_window
  }
  .(
    n_observed_rainfall_days = n_observed,
    share_observed_rainfall_days = n_observed / unique(n_window_days),
    rainfall_window_total = rainfall_total,
    expected_rainfall = expected,
    rainfall_anomaly = anomaly,
    sd_window = sd_window,
    rainfall_z = z,
    n_observed_days_missing_historical_mean = missing_hist_mean_days,
    n_observed_days_missing_or_nonpositive_historical_sd = missing_or_nonpositive_hist_sd_days,
    min_baseline_coverage_share = suppressWarnings(min(observed_day_coverage_share[observed], na.rm = TRUE)),
    any_baseline_coverage_below_50pct = any(!is.na(coverage_ge_50pct[observed]) & !coverage_ge_50pct[observed]),
    mean_stations_total_on_observed_days = if (n_observed == 0L) NA_real_ else mean(n_stations_total[observed], na.rm = TRUE),
    mean_stations_valid_on_observed_days = if (n_observed == 0L) NA_real_ else mean(n_stations_with_valid_rainfall[observed], na.rm = TRUE)
  )
}, by = .(id_municipio, ano, window_type, window_start, window_end, n_window_days)]
treatments[is.infinite(min_baseline_coverage_share), min_baseline_coverage_share := NA_real_]
treatments[, shock_1sd := fifelse(is.na(rainfall_z), NA_integer_, as.integer(rainfall_z >= 1))]
treatments[, shock_1_5sd := fifelse(is.na(rainfall_z), NA_integer_, as.integer(rainfall_z >= 1.5))]
treatments[, shock_2sd := fifelse(is.na(rainfall_z), NA_integer_, as.integer(rainfall_z >= 2))]
add_key_check("rainfall_treatments", treatments, c("id_municipio", "ano", "window_type"))

msg("Reading and filtering SAEB municipal outcomes")
saeb <- fread(
  path_saeb,
  colClasses = list(
    character = c("rede", "localizacao", "sigla_uf", "id_municipio", "disciplina")
  )
)
record_inventory("Municipal SAEB outcomes", path_saeb, saeb)
require_columns(
  saeb,
  c(
    "ano",
    "rede",
    "localizacao",
    "id_municipio",
    "disciplina",
    "serie",
    "media",
    paste0("nivel_", 0:10)
  ),
  "SAEB outcomes"
)
saeb[, id_municipio := standardize_municipality_id(id_municipio)]
saeb[, ano := as.integer(ano)]
saeb[, serie := as.integer(serie)]
score_cols <- c("media", paste0("nivel_", 0:10))
for (col in score_cols) {
  saeb[, (col) := as.numeric(get(col))]
}

target_network <- "total - federal, estadual e municipal"
saeb_sample <- saeb[
  ano %in% target_years &
    serie %in% c(5L, 9L) &
    disciplina %in% c("LP", "MT") &
    localizacao == "total" &
    rede == target_network
]
add_key_check(
  "saeb_analytical_sample",
  saeb_sample,
  c("id_municipio", "ano", "serie", "disciplina", "rede", "localizacao")
)
if (saeb_sample[, any(rede != target_network | localizacao != "total")]) {
  stop("SAEB sample does not use the required network/location aggregates.", call. = FALSE)
}

add_share <- function(dt, out_col, cols) {
  dt[, (out_col) := {
    n_non_missing <- rowSums(!is.na(.SD))
    value <- rowSums(.SD, na.rm = TRUE)
    value[n_non_missing == 0L] <- NA_real_
    value
  }, .SDcols = cols]
}
level_cols <- paste0("nivel_", 0:10)
add_share(saeb_sample, "share_low_0_2", paste0("nivel_", 0:2))
add_share(saeb_sample, "share_mid_3_6", paste0("nivel_", 3:6))
add_share(saeb_sample, "share_high_7_10", paste0("nivel_", 7:10))
add_share(saeb_sample, "share_top_9_10", paste0("nivel_", 9:10))
add_share(saeb_sample, "share_top_level_10", "nivel_10")
add_share(saeb_sample, "share_levels_total", level_cols)

msg("Reading IBGE municipality-region crosswalk")
region_xlsx <- as.data.table(read_excel(path_region_crosswalk, sheet = "Planilha1", col_types = "text"))
record_inventory("IBGE municipality-to-region crosswalk", path_region_crosswalk, region_xlsx)
require_columns(region_xlsx, c("CD_GEOCODI", "cod_rgi", "cod_rgint"), "IBGE region crosswalk")
regions <- region_xlsx[, .(
  id_municipio = standardize_municipality_id(CD_GEOCODI),
  ibge_immediate_region_id = trimws(cod_rgi),
  ibge_intermediate_region_id = trimws(cod_rgint)
)]
if (regions[is.na(id_municipio), .N] > 0L) {
  stop("IBGE region crosswalk contains missing municipality IDs.", call. = FALSE)
}
if (regions[is.na(ibge_intermediate_region_id) | ibge_intermediate_region_id == "", .N] > 0L) {
  stop("IBGE region crosswalk contains missing intermediate region IDs.", call. = FALSE)
}
add_key_check("ibge_region_crosswalk", regions, c("id_municipio"))

msg("Merging SAEB outcomes, rainfall treatments, and regional identifiers")
treatment_cols <- c(
  "id_municipio",
  "ano",
  "window_type",
  "window_start",
  "window_end",
  "n_window_days",
  "n_observed_rainfall_days",
  "share_observed_rainfall_days",
  "rainfall_window_total",
  "expected_rainfall",
  "rainfall_anomaly",
  "sd_window",
  "rainfall_z",
  "shock_1sd",
  "shock_1_5sd",
  "shock_2sd",
  "n_observed_days_missing_historical_mean",
  "n_observed_days_missing_or_nonpositive_historical_sd",
  "min_baseline_coverage_share",
  "any_baseline_coverage_below_50pct",
  "mean_stations_total_on_observed_days",
  "mean_stations_valid_on_observed_days"
)
pretest_window_rows <- windows[window_type %in% c("pretest_30d", "pretest_60d", "pretest_90d")]
official_window_rows <- windows[window_type == "official_window"]

saeb_pretest <- merge(saeb_sample, pretest_window_rows, by = "ano", allow.cartesian = TRUE, sort = FALSE)
pretest_data <- merge(
  saeb_pretest,
  treatments[window_type %in% c("pretest_30d", "pretest_60d", "pretest_90d"), ..treatment_cols],
  by = c("id_municipio", "ano", "window_type", "window_start", "window_end", "n_window_days"),
  all.x = TRUE,
  sort = FALSE
)
pretest_data <- merge(pretest_data, regions, by = "id_municipio", all.x = TRUE, sort = FALSE)

saeb_official <- merge(saeb_sample, official_window_rows, by = "ano", allow.cartesian = TRUE, sort = FALSE)
official_data <- merge(
  saeb_official,
  treatments[window_type == "official_window", ..treatment_cols],
  by = c("id_municipio", "ano", "window_type", "window_start", "window_end", "n_window_days"),
  all.x = TRUE,
  sort = FALSE
)
official_data <- merge(official_data, regions, by = "id_municipio", all.x = TRUE, sort = FALSE)

region_unmatched_pretest <- pretest_data[is.na(ibge_intermediate_region_id), uniqueN(id_municipio)]
region_unmatched_official <- official_data[is.na(ibge_intermediate_region_id), uniqueN(id_municipio)]
add_general_check(
  "saeb_to_ibge_region_unmatched",
  rows = region_unmatched_pretest + region_unmatched_official,
  unique_keys = uniqueN(c(
    pretest_data[is.na(ibge_intermediate_region_id), id_municipio],
    official_data[is.na(ibge_intermediate_region_id), id_municipio]
  )),
  passed = region_unmatched_pretest == 0L && region_unmatched_official == 0L,
  notes = sprintf("Pretest unmatched municipalities=%s; official unmatched municipalities=%s", region_unmatched_pretest, region_unmatched_official)
)

add_general_check(
  "saeb_to_rainfall_treatments_unmatched",
  rows = pretest_data[is.na(rainfall_z), .N] + official_data[is.na(rainfall_z), .N],
  unique_keys = uniqueN(c(
    pretest_data[is.na(rainfall_z), id_municipio],
    official_data[is.na(rainfall_z), id_municipio]
  )),
  passed = TRUE,
  notes = "Rows with missing rainfall_z are retained in the analytical data and reported here."
)

required_output_cols <- c(
  "id_municipio",
  "ano",
  "serie",
  "disciplina",
  "rede",
  "localizacao",
  "media",
  level_cols,
  "share_low_0_2",
  "share_mid_3_6",
  "share_high_7_10",
  "share_top_9_10",
  "share_top_level_10",
  "window_type",
  "window_start",
  "window_end",
  "n_window_days",
  "n_observed_rainfall_days",
  "share_observed_rainfall_days",
  "rainfall_window_total",
  "expected_rainfall",
  "rainfall_anomaly",
  "rainfall_z",
  "shock_1sd",
  "shock_1_5sd",
  "shock_2sd",
  "ibge_intermediate_region_id"
)
for (col in required_output_cols) {
  if (!col %in% names(pretest_data)) {
    stop(sprintf("Pretest output is missing required column: %s", col), call. = FALSE)
  }
  if (!col %in% names(official_data)) {
    stop(sprintf("Official output is missing required column: %s", col), call. = FALSE)
  }
}

preferred_col_order <- c(
  required_output_cols,
  "share_levels_total",
  "sd_window",
  "ibge_immediate_region_id",
  "sigla_uf",
  "n_observed_days_missing_historical_mean",
  "n_observed_days_missing_or_nonpositive_historical_sd",
  "min_baseline_coverage_share",
  "any_baseline_coverage_below_50pct",
  "mean_stations_total_on_observed_days",
  "mean_stations_valid_on_observed_days"
)
setcolorder(pretest_data, c(intersect(preferred_col_order, names(pretest_data)), setdiff(names(pretest_data), preferred_col_order)))
setcolorder(official_data, c(intersect(preferred_col_order, names(official_data)), setdiff(names(official_data), preferred_col_order)))

add_key_check("pretest_analysis_data", pretest_data, c("id_municipio", "ano", "serie", "disciplina", "window_type"))
add_key_check("official_window_analysis_data", official_data, c("id_municipio", "ano", "serie", "disciplina"))

validate_window_set <- function(dt, expected, label) {
  actual <- sort(unique(dt$window_type))
  if (!identical(actual, sort(expected))) {
    stop(sprintf("%s has window types %s, expected %s", label, paste(actual, collapse = ", "), paste(sort(expected), collapse = ", ")), call. = FALSE)
  }
}
validate_window_set(pretest_data, c("pretest_30d", "pretest_60d", "pretest_90d"), "Pretest dataset")
validate_window_set(official_data, "official_window", "Official-window dataset")

validate_shocks <- function(dt, label) {
  checks <- list(
    shock_1sd = 1,
    shock_1_5sd = 1.5,
    shock_2sd = 2
  )
  for (shock_col in names(checks)) {
    threshold <- checks[[shock_col]]
    bad <- dt[
      (is.na(rainfall_z) & !is.na(get(shock_col))) |
        (!is.na(rainfall_z) & rainfall_z >= threshold & get(shock_col) != 1L) |
        (!is.na(rainfall_z) & rainfall_z < threshold & get(shock_col) != 0L),
      .N
    ]
    if (bad > 0L) {
      stop(sprintf("%s has %s rows inconsistent with rainfall_z.", label, shock_col), call. = FALSE)
    }
  }
}
validate_shocks(pretest_data, "Pretest dataset")
validate_shocks(official_data, "Official-window dataset")

if (pretest_data[, any(rede != target_network | localizacao != "total")]) {
  stop("Pretest dataset contains rows outside the required SAEB aggregate.", call. = FALSE)
}
if (official_data[, any(rede != target_network | localizacao != "total")]) {
  stop("Official-window dataset contains rows outside the required SAEB aggregate.", call. = FALSE)
}

msg("Writing analytical datasets and audit logs")
fwrite(pretest_data, out_pretest, na = "NA")
fwrite(official_data, out_official, na = "NA")

rainfall_coverage <- copy(historical_ref)
setorder(rainfall_coverage, id_municipio, calendar_month)
fwrite(rainfall_coverage, file.path(log_dir, "rainfall_coverage.csv"), na = "NA")

summarise_treatment <- function(dt, source_label) {
  out <- dt[, .(
    rows = .N,
    municipalities = uniqueN(id_municipio),
    years = uniqueN(ano),
    nonmissing_rainfall_z = sum(!is.na(rainfall_z)),
    missing_rainfall_z = sum(is.na(rainfall_z)),
    mean_rainfall_z = mean(rainfall_z, na.rm = TRUE),
    sd_rainfall_z = sd(rainfall_z, na.rm = TRUE),
    min_rainfall_z = suppressWarnings(min(rainfall_z, na.rm = TRUE)),
    p05_rainfall_z = as.numeric(quantile(rainfall_z, 0.05, na.rm = TRUE, names = FALSE)),
    p25_rainfall_z = as.numeric(quantile(rainfall_z, 0.25, na.rm = TRUE, names = FALSE)),
    median_rainfall_z = median(rainfall_z, na.rm = TRUE),
    p75_rainfall_z = as.numeric(quantile(rainfall_z, 0.75, na.rm = TRUE, names = FALSE)),
    p95_rainfall_z = as.numeric(quantile(rainfall_z, 0.95, na.rm = TRUE, names = FALSE)),
    max_rainfall_z = suppressWarnings(max(rainfall_z, na.rm = TRUE)),
    shock_1sd_ones = sum(shock_1sd == 1L, na.rm = TRUE),
    shock_1sd_zeros = sum(shock_1sd == 0L, na.rm = TRUE),
    shock_1sd_missing = sum(is.na(shock_1sd)),
    shock_1_5sd_ones = sum(shock_1_5sd == 1L, na.rm = TRUE),
    shock_1_5sd_zeros = sum(shock_1_5sd == 0L, na.rm = TRUE),
    shock_1_5sd_missing = sum(is.na(shock_1_5sd)),
    shock_2sd_ones = sum(shock_2sd == 1L, na.rm = TRUE),
    shock_2sd_zeros = sum(shock_2sd == 0L, na.rm = TRUE),
    shock_2sd_missing = sum(is.na(shock_2sd))
  ), by = window_type]
  out[, source := source_label]
  setcolorder(out, c("source", "window_type"))
  out
}
treatment_summary <- rbindlist(list(
  summarise_treatment(treatments, "municipality_year_window_treatments"),
  summarise_treatment(pretest_data, "pretest_analysis_rows"),
  summarise_treatment(official_data, "official_window_analysis_rows")
), use.names = TRUE, fill = TRUE)
numeric_summary_cols <- setdiff(names(treatment_summary), c("source", "window_type"))
for (col in numeric_summary_cols) {
  treatment_summary[is.infinite(get(col)), (col) := NA_real_]
}
fwrite(treatment_summary, file.path(log_dir, "treatment_summary.csv"), na = "NA")

pretest_sample_summary <- pretest_data[, .(
  rows = .N,
  municipalities = uniqueN(id_municipio),
  nonmissing_media = sum(!is.na(media)),
  nonmissing_rainfall_z = sum(!is.na(rainfall_z)),
  missing_rainfall_z = sum(is.na(rainfall_z)),
  missing_region_id = sum(is.na(ibge_intermediate_region_id)),
  mean_media = mean(media, na.rm = TRUE),
  mean_share_levels_total = mean(share_levels_total, na.rm = TRUE)
), by = .(ano, serie, disciplina, window_type)]
pretest_sample_summary[, dataset := "pretest_analysis_data"]
setcolorder(pretest_sample_summary, c("dataset", "ano", "serie", "disciplina", "window_type"))

official_sample_summary <- official_data[, .(
  rows = .N,
  municipalities = uniqueN(id_municipio),
  nonmissing_media = sum(!is.na(media)),
  nonmissing_rainfall_z = sum(!is.na(rainfall_z)),
  missing_rainfall_z = sum(is.na(rainfall_z)),
  missing_region_id = sum(is.na(ibge_intermediate_region_id)),
  mean_media = mean(media, na.rm = TRUE),
  mean_share_levels_total = mean(share_levels_total, na.rm = TRUE)
), by = .(ano, serie, disciplina, window_type)]
official_sample_summary[, dataset := "official_window_analysis_data"]
setcolorder(official_sample_summary, c("dataset", "ano", "serie", "disciplina", "window_type"))

sample_summary <- rbindlist(list(
  pretest_sample_summary,
  official_sample_summary
), use.names = TRUE)
setorder(sample_summary, dataset, ano, serie, disciplina, window_type)
fwrite(sample_summary, file.path(log_dir, "sample_summary.csv"), na = "NA")

input_inventory <- rbindlist(inventory_rows, use.names = TRUE, fill = TRUE)
fwrite(input_inventory, file.path(log_dir, "input_inventory.csv"), na = "NA")

key_checks <- rbindlist(key_check_rows, use.names = TRUE, fill = TRUE)
fwrite(key_checks, file.path(log_dir, "key_checks.csv"), na = "NA")

generated_files <- data.table(
  path = c(
    out_pretest,
    out_official,
    file.path(log_dir, "input_inventory.csv"),
    file.path(log_dir, "key_checks.csv"),
    file.path(log_dir, "rainfall_coverage.csv"),
    file.path(log_dir, "treatment_summary.csv"),
    file.path(log_dir, "sample_summary.csv"),
    file.path(log_dir, "run_summary.txt")
  ),
  rows = c(
    nrow(pretest_data),
    nrow(official_data),
    nrow(input_inventory),
    nrow(key_checks),
    nrow(rainfall_coverage),
    nrow(treatment_summary),
    nrow(sample_summary),
    NA_integer_
  )
)

run_finished_at <- Sys.time()
summary_lines <- c(
  "02_prepare_data.R run summary",
  sprintf("Started: %s", format(run_started_at, "%Y-%m-%d %H:%M:%S %Z")),
  sprintf("Finished: %s", format(run_finished_at, "%Y-%m-%d %H:%M:%S %Z")),
  sprintf("Elapsed seconds: %.2f", as.numeric(difftime(run_finished_at, run_started_at, units = "secs"))),
  "Status: completed successfully; expected process exit code 0.",
  "",
  "Primary analytical datasets:",
  sprintf("- %s rows=%s", out_pretest, nrow(pretest_data)),
  sprintf("- %s rows=%s", out_official, nrow(official_data)),
  "",
  "Key validation results:",
  sprintf("- Station-day keys unique: %s rows.", nrow(station_day)),
  sprintf("- Negative station-day rainfall values flagged: %s.", negative_station_day_count),
  sprintf(
    "- Station-day zero rainfall rows=%s; missing rainfall rows=%s.",
    station_day[!is.na(rainfall_station_day) & rainfall_station_day == 0, .N],
    station_day[is.na(rainfall_station_day), .N]
  ),
  sprintf("- Municipality-day keys unique: %s rows.", nrow(municipality_day)),
  sprintf("- Historical municipality-month rows: %s.", nrow(historical_ref)),
  sprintf("- Exposure windows present: %s.", paste(sort(unique(windows$window_type)), collapse = ", ")),
  sprintf("- SAEB analytical sample rows before window expansion: %s.", nrow(saeb_sample)),
  sprintf("- Pretest keys unique: %s.", key_checks[check_name == "pretest_analysis_data", passed]),
  sprintf("- Official-window keys unique: %s.", key_checks[check_name == "official_window_analysis_data", passed]),
  sprintf("- Shock indicators consistent with rainfall_z: TRUE."),
  sprintf("- Required SAEB network/location aggregate retained: %s / total.", target_network),
  "",
  "Generated files:",
  paste(sprintf("- %s rows=%s", generated_files$path, ifelse(is.na(generated_files$rows), "NA", generated_files$rows)), collapse = "\n")
)
writeLines(summary_lines, file.path(log_dir, "run_summary.txt"), useBytes = TRUE)

msg("02_prepare_data.R completed successfully")
