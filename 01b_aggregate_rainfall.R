aggregate_station_days <- function(input_dir, output_path,
                                   years = 2000:2023, months = 7:12) {
  expected <- expand.grid(month = sort(unique(months)), year = sort(unique(years)))
  if (nrow(expected) == 0L) {
    stop("At least one climate year and month are required.", call. = FALSE)
  }

  filenames <- sprintf("inmet_bdmep_%04d_%02d.csv", expected$year, expected$month)
  paths <- file.path(input_dir, filenames)
  missing <- !file.exists(paths) | is.na(file.size(paths)) | file.size(paths) == 0
  if (any(missing)) {
    stop("Missing or empty climate files: ", paste(filenames[missing], collapse = ", "),
         call. = FALSE)
  }

  temporary <- tempfile(pattern = ".rainfall-", tmpdir = dirname(output_path))
  on.exit(unlink(temporary), add = TRUE)

  for (i in seq_along(paths)) {
    # Base dos Dados reports the date and the hour in UTC.
    hourly <- data.table::fread(
      paths[i],
      select = c("data", "hora", "id_estacao", "precipitacao_total"),
      colClasses = list(character = c("data", "hora", "id_estacao"),
                        numeric = "precipitacao_total")
    )
    required <- c("data", "hora", "id_estacao", "precipitacao_total")
    if (!all(required %in% names(hourly)) || nrow(hourly) == 0L ||
        !is.numeric(hourly$precipitacao_total)) {
      stop("Invalid hourly rainfall data in ", filenames[i], call. = FALSE)
    }

    hourly[, data := data.table::as.IDate(data, format = "%Y-%m-%d")]
    hourly[, id_estacao := trimws(id_estacao)]
    month_label <- sprintf("%04d-%02d", expected$year[i], expected$month[i])
    if (hourly[is.na(data) | format(data, "%Y-%m") != month_label |
               is.na(id_estacao) | !nzchar(id_estacao) |
               is.na(hora) | !nzchar(trimws(hora)), .N] > 0L) {
      stop("Invalid station, date or hour in ", filenames[i], call. = FALSE)
    }
    if (anyDuplicated(hourly, by = c("id_estacao", "data", "hora"))) {
      stop("Duplicate station/date/hour records in ", filenames[i], call. = FALSE)
    }

    daily <- hourly[, {
      # Negative and non-finite precipitation values are invalid observations.
      observed <- precipitacao_total[is.finite(precipitacao_total) & precipitacao_total >= 0]
      observed_count <- length(observed)
      .(
        rainfall_station_day = if (observed_count > 0L) sum(observed) else NA_real_,
        n_total_hourly_records = .N,
        n_non_missing_rainfall_hours = observed_count,
        n_missing_rainfall_hours = .N - observed_count,
        n_zero_rainfall_hours = sum(observed == 0),
        n_positive_rainfall_hours = sum(observed > 0),
        all_rainfall_missing = observed_count == 0L,
        has_partial_missing = observed_count > 0L && observed_count < .N,
        all_observed_rainfall_zero = observed_count > 0L && all(observed == 0)
      )
    }, by = .(id_estacao, data)]
    daily[, `:=`(source_file = filenames[i], ano = expected$year[i], mes = expected$month[i])]
    data.table::setcolorder(daily, c("source_file", "ano", "mes", "data", "id_estacao"))
    data.table::setorder(daily, data, id_estacao)
    data.table::fwrite(daily, temporary, append = i > 1L, na = "")
    message("Aggregated ", filenames[i], " (", nrow(daily), " station-days)")
  }

  if (!file.rename(temporary, output_path)) {
    stop("Could not write station-day rainfall to ", output_path, call. = FALSE)
  }
  invisible(output_path)
}

if (sys.nframe() == 0L) {
  raw_dir <- file.path("data", "raw")
  aggregate_station_days(
    file.path(raw_dir, "inmet_bdmep_monthly_parts"),
    file.path(raw_dir, "inmet_bdmep_monthly_parts_unified_J_A_S.csv")
  )
}
