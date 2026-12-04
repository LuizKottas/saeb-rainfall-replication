cat("\n============================================================\n")
cat("Script 01: Download principal raw data\n")
cat("============================================================\n\n")

# ------------------------------------------------------------
# 1. User settings
# ------------------------------------------------------------

# Set BIGQUERY_BILLING_PROJECT to the Google Cloud project ID in your shell.
BILLING_PROJECT_ID <- Sys.getenv("BIGQUERY_BILLING_PROJECT")

# Existing valid files are skipped by default.
OVERWRITE_EDUCATION <- FALSE
OVERWRITE_STATIONS  <- FALSE
OVERWRITE_CLIMATE   <- FALSE

# Download ranges.
SAEB_YEARS <- seq.int(2011L, 2023L, by = 2L)

# July-December covers the historical reference months and all
# pre-test / official-window dates used by the final pipeline.
CLIMATE_YEARS  <- 2000:2023
CLIMATE_MONTHS <- 7:12

# Retry settings for temporary connection or BigQuery failures.
MAX_ATTEMPTS <- 3
WAIT_SECONDS <- 20

# If FALSE, a failed climate month is logged and the script moves
# to the next month. The final check will still report it.
STOP_ON_CLIMATE_ERROR <- FALSE

# If TRUE, stop at the end when any required climate month is
# missing or invalid.
STRICT_FINAL_CHECK <- TRUE

# Treat zero-byte files as invalid.
REPAIR_ZERO_BYTE_FILES <- TRUE

# Base dos Dados tables.
BD_TABLE_SAEB       <- "basedosdados.br_inep_saeb.municipio"
BD_TABLE_CLIMATE    <- "basedosdados.br_inmet_bdmep.microdados"
BD_TABLE_STATIONS   <- "basedosdados.br_inmet_bdmep.estacao"

IBGE_CROSSWALK_FILE <- "regioes_geograficas_composicao_por_municipios_2017_20180911.xlsx"
IBGE_CROSSWALK_URL <- paste0(
  "https://geoftp.ibge.gov.br/organizacao_do_territorio/divisao_regional/",
  "divisao_regional_do_brasil/divisao_regional_do_brasil_em_regioes_geograficas_2017/",
  "tabelas/", IBGE_CROSSWALK_FILE
)

# ------------------------------------------------------------
# 2. Required packages
# ------------------------------------------------------------

required_packages <- c("basedosdados", "readr")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(
      "Required package '", pkg, "' is not installed.\n",
      "Run 00_install_packages.R first."
    )
  }
}

# ------------------------------------------------------------
# 3. Validate settings
# ------------------------------------------------------------

BILLING_PROJECT_ID <- trimws(BILLING_PROJECT_ID)

if (!nzchar(BILLING_PROJECT_ID)) {
  stop(
    "BILLING_PROJECT_ID is empty.\n\n",
    "Set BIGQUERY_BILLING_PROJECT to your Google Cloud project ID."
  )
}

if (length(SAEB_YEARS) == 0L || anyNA(SAEB_YEARS)) {
  stop("SAEB_YEARS is empty or contains NA.")
}

if (length(CLIMATE_YEARS) == 0L || anyNA(CLIMATE_YEARS)) {
  stop("CLIMATE_YEARS is empty or contains NA.")
}

if (length(CLIMATE_MONTHS) == 0L || anyNA(CLIMATE_MONTHS)) {
  stop("CLIMATE_MONTHS is empty or contains NA.")
}

if (!all(CLIMATE_MONTHS %in% 1:12)) {
  stop("CLIMATE_MONTHS must contain integers from 1 to 12.")
}

current_year <- as.integer(format(Sys.Date(), "%Y"))

if (min(CLIMATE_YEARS) < 1900L || max(CLIMATE_YEARS) > current_year) {
  stop("CLIMATE_YEARS contains a suspicious year.")
}

if (MAX_ATTEMPTS < 1L || WAIT_SECONDS < 0) {
  stop("MAX_ATTEMPTS must be >= 1 and WAIT_SECONDS must be >= 0.")
}

# ------------------------------------------------------------
# 4. Project paths
# ------------------------------------------------------------

# Run this script from the project root.
raw_dir  <- file.path("data", "raw")
logs_dir <- file.path("output", "logs", "01_download_data")

climate_parts_dir <- file.path(raw_dir, "inmet_bdmep_monthly_parts")

saeb_file     <- file.path(raw_dir, "bd_saeb_municipio_2011_2023.csv")
stations_file <- file.path(raw_dir, "inmet_bdmep_estacoes.csv")

download_log_file <- file.path(logs_dir, "download_log.csv")
file_check_file   <- file.path(logs_dir, "file_check.csv")
run_summary_file  <- file.path(logs_dir, "run_summary.txt")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(climate_parts_dir, recursive = TRUE, showWarnings = FALSE)

cat("SAEB output:\n")
cat(normalizePath(saeb_file, winslash = "/", mustWork = FALSE), "\n\n")

cat("Station metadata output:\n")
cat(normalizePath(stations_file, winslash = "/", mustWork = FALSE), "\n\n")

cat("Climate monthly-parts directory:\n")
cat(normalizePath(climate_parts_dir, winslash = "/", mustWork = FALSE), "\n\n")

# ------------------------------------------------------------
# 5. Shared helpers
# ------------------------------------------------------------

RUN_ID <- format(Sys.time(), "%Y%m%d_%H%M%S")

is_valid_file <- function(path) {
  if (!file.exists(path)) {
    return(FALSE)
  }

  size <- file.info(path)$size

  if (is.na(size)) {
    return(FALSE)
  }

  if (size == 0 && isTRUE(REPAIR_ZERO_BYTE_FILES)) {
    return(FALSE)
  }

  TRUE
}

run_with_retry <- function(expr, label) {
  last_error <- NULL

  for (attempt in seq_len(MAX_ATTEMPTS)) {
    cat("  attempt ", attempt, " of ", MAX_ATTEMPTS, "...\n", sep = "")

    result <- tryCatch(
      eval.parent(substitute(expr)),
      error = function(e) {
        last_error <<- e
        NULL
      }
    )

    if (!is.null(result)) {
      return(result)
    }

    cat("  failed: ", conditionMessage(last_error), "\n", sep = "")

    if (attempt < MAX_ATTEMPTS) {
      cat("  waiting ", WAIT_SECONDS, " seconds before retry...\n", sep = "")
      Sys.sleep(WAIT_SECONDS)
    }
  }

  stop(
    label, " failed after ", MAX_ATTEMPTS, " attempts. Last error: ",
    conditionMessage(last_error)
  )
}

atomic_write_csv <- function(data, final_path, allow_overwrite = FALSE) {
  tmp_path <- paste0(final_path, ".tmp")

  if (file.exists(tmp_path)) {
    file.remove(tmp_path)
  }

  readr::write_csv(data, tmp_path, na = "")

  if (!is_valid_file(tmp_path)) {
    if (file.exists(tmp_path)) {
      file.remove(tmp_path)
    }
    stop("Temporary output is missing or invalid: ", tmp_path)
  }

  if (file.exists(final_path)) {
    if (!isTRUE(allow_overwrite)) {
      file.remove(tmp_path)
      stop("Refusing to overwrite existing file: ", final_path)
    }
    file.remove(final_path)
  }

  renamed <- file.rename(tmp_path, final_path)

  if (!isTRUE(renamed) || !is_valid_file(final_path)) {
    if (file.exists(tmp_path)) {
      file.remove(tmp_path)
    }
    stop("Failed to finalize output file: ", final_path)
  }

  invisible(final_path)
}

download_ibge_crosswalk <- function() {
  path <- file.path(raw_dir, IBGE_CROSSWALK_FILE)
  if (is_valid_file(path)) {
    return(invisible(path))
  }

  temporary <- tempfile(pattern = ".ibge-", tmpdir = raw_dir)
  on.exit(unlink(temporary), add = TRUE)
  status <- utils::download.file(IBGE_CROSSWALK_URL, temporary, mode = "wb")
  if (status != 0L || !is_valid_file(temporary) || !file.rename(temporary, path)) {
    stop("Could not save the IBGE crosswalk to ", path, call. = FALSE)
  }
  invisible(path)
}

ibge_crosswalk <- run_with_retry(download_ibge_crosswalk(), label = "IBGE crosswalk download")

empty_log <- data.frame(
  run_id = character(),
  timestamp = character(),
  source = character(),
  year = integer(),
  month = integer(),
  rows = integer(),
  local_file = character(),
  status = character(),
  error_message = character(),
  stringsAsFactors = FALSE
)

if (file.exists(download_log_file)) {
  download_log <- tryCatch(
    readr::read_csv(download_log_file, show_col_types = FALSE),
    error = function(e) empty_log
  )
} else {
  download_log <- empty_log
}

save_log_row <- function(
    source,
    year = NA_integer_,
    month = NA_integer_,
    rows = NA_integer_,
    local_file,
    status,
    error_message = NA_character_) {

  new_row <- data.frame(
    run_id = RUN_ID,
    timestamp = as.character(Sys.time()),
    source = source,
    year = year,
    month = month,
    rows = rows,
    local_file = local_file,
    status = status,
    error_message = error_message,
    stringsAsFactors = FALSE
  )

  download_log <<- rbind(download_log, new_row)
  readr::write_csv(download_log, download_log_file, na = "")
}

basedosdados::set_billing_id(BILLING_PROJECT_ID)

# ------------------------------------------------------------
# 6. Download SAEB municipality data
# ------------------------------------------------------------

cat("============================================================\n")
cat("A. SAEB municipality data\n")
cat("============================================================\n\n")

if (is_valid_file(saeb_file) && !OVERWRITE_EDUCATION) {
  cat("Skipping SAEB download: valid file already exists.\n\n")

  save_log_row(
    source = "saeb_municipio",
    local_file = saeb_file,
    status = "skipped_existing_valid"
  )

} else {
  if (file.exists(saeb_file) && !is_valid_file(saeb_file)) {
    cat("Existing SAEB file is invalid and will be replaced.\n")
  } else if (file.exists(saeb_file) && OVERWRITE_EDUCATION) {
    cat("OVERWRITE_EDUCATION is TRUE. Rebuilding SAEB raw file.\n")
  }

  saeb_tmp <- paste0(saeb_file, ".tmp")

  if (file.exists(saeb_tmp)) {
    file.remove(saeb_tmp)
  }

  saeb_rows_total <- 0L
  saeb_success <- FALSE

  tryCatch(
    {
      for (yr in SAEB_YEARS) {
        cat("Downloading SAEB year ", yr, "...\n", sep = "")

        query_saeb <- paste0(
          "SELECT * ",
          "FROM `", BD_TABLE_SAEB, "` ",
          "WHERE ano = ", yr
        )

        dat_year <- run_with_retry(
          basedosdados::read_sql(
            query = query_saeb,
            billing_project_id = BILLING_PROJECT_ID
          ),
          label = paste0("SAEB ", yr, " download")
        )

        if (nrow(dat_year) == 0L) {
          stop("SAEB query returned zero rows for year ", yr, ".")
        }

        write_header <- !file.exists(saeb_tmp)

        readr::write_csv(
          x = dat_year,
          file = saeb_tmp,
          append = !write_header,
          col_names = write_header,
          na = ""
        )

        saeb_rows_total <- saeb_rows_total + nrow(dat_year)

        save_log_row(
          source = "saeb_municipio_year",
          year = yr,
          rows = nrow(dat_year),
          local_file = saeb_file,
          status = "downloaded_to_temporary_file"
        )

        cat("  rows: ", nrow(dat_year), "\n", sep = "")
        rm(dat_year)
        gc()
      }

      if (!is_valid_file(saeb_tmp)) {
        stop("Consolidated temporary SAEB file is missing or invalid.")
      }

      if (file.exists(saeb_file)) {
        if (OVERWRITE_EDUCATION || !is_valid_file(saeb_file)) {
          file.remove(saeb_file)
        } else {
          stop("Valid SAEB file appeared during download. Refusing to overwrite it.")
        }
      }

      renamed <- file.rename(saeb_tmp, saeb_file)

      if (!isTRUE(renamed) || !is_valid_file(saeb_file)) {
        stop("Failed to finalize consolidated SAEB file.")
      }

      saeb_success <- TRUE

      save_log_row(
        source = "saeb_municipio_summary",
        rows = saeb_rows_total,
        local_file = saeb_file,
        status = "completed"
      )

      cat("\nSAEB download completed. Total rows: ", saeb_rows_total, "\n\n", sep = "")
    },
    error = function(e) {
      if (file.exists(saeb_tmp)) {
        file.remove(saeb_tmp)
      }

      save_log_row(
        source = "saeb_municipio_summary",
        rows = saeb_rows_total,
        local_file = saeb_file,
        status = "error",
        error_message = conditionMessage(e)
      )

      stop("SAEB download failed: ", conditionMessage(e))
    }
  )

  if (!saeb_success) {
    stop("SAEB download did not complete.")
  }
}

# ------------------------------------------------------------
# 7. Download INMET/BDMEP station metadata
# ------------------------------------------------------------

cat("============================================================\n")
cat("B. INMET/BDMEP station metadata\n")
cat("============================================================\n\n")

if (is_valid_file(stations_file) && !OVERWRITE_STATIONS) {
  cat("Skipping station metadata: valid file already exists.\n\n")

  save_log_row(
    source = "inmet_bdmep_estacao",
    local_file = stations_file,
    status = "skipped_existing_valid"
  )

} else {
  cat("Downloading INMET/BDMEP station metadata...\n")

  query_stations <- paste0(
    "SELECT * ",
    "FROM `", BD_TABLE_STATIONS, "`"
  )

  tryCatch(
    {
      stations <- run_with_retry(
        basedosdados::read_sql(
          query = query_stations,
          billing_project_id = BILLING_PROJECT_ID
        ),
        label = "Station metadata download"
      )

      if (nrow(stations) == 0L) {
        stop("Station metadata query returned zero rows.")
      }

      atomic_write_csv(
        data = stations,
        final_path = stations_file,
        allow_overwrite = OVERWRITE_STATIONS || !is_valid_file(stations_file)
      )

      save_log_row(
        source = "inmet_bdmep_estacao",
        rows = nrow(stations),
        local_file = stations_file,
        status = "downloaded"
      )

      cat("  rows: ", nrow(stations), "\n\n", sep = "")
      rm(stations)
      gc()
    },
    error = function(e) {
      save_log_row(
        source = "inmet_bdmep_estacao",
        local_file = stations_file,
        status = "error",
        error_message = conditionMessage(e)
      )

      stop("Station metadata download failed: ", conditionMessage(e))
    }
  )
}

# ------------------------------------------------------------
# 8. Build climate target inventory
# ------------------------------------------------------------

climate_grid <- expand.grid(
  year = CLIMATE_YEARS,
  month = CLIMATE_MONTHS,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)

climate_grid <- climate_grid[order(climate_grid$year, climate_grid$month), ]
climate_grid$month_label <- sprintf("%02d", climate_grid$month)
climate_grid$file_name <- paste0(
  "inmet_bdmep_",
  climate_grid$year,
  "_",
  climate_grid$month_label,
  ".csv"
)
climate_grid$local_file <- file.path(
  climate_parts_dir,
  climate_grid$file_name
)
climate_grid$valid_before <- vapply(
  climate_grid$local_file,
  is_valid_file,
  logical(1)
)

cat("============================================================\n")
cat("C. INMET/BDMEP monthly climate microdata\n")
cat("============================================================\n\n")

cat("Target years: ", min(CLIMATE_YEARS), "-", max(CLIMATE_YEARS), "\n", sep = "")
cat("Target months: ", paste(sprintf("%02d", CLIMATE_MONTHS), collapse = ", "), "\n", sep = "")
cat("Expected monthly files: ", nrow(climate_grid), "\n", sep = "")
cat("Valid files already present: ", sum(climate_grid$valid_before), "\n", sep = "")
cat("Files requiring download: ", sum(!climate_grid$valid_before | OVERWRITE_CLIMATE), "\n\n", sep = "")

# ------------------------------------------------------------
# 9. Download monthly climate files
# ------------------------------------------------------------

for (i in seq_len(nrow(climate_grid))) {
  yr <- climate_grid$year[i]
  mm <- climate_grid$month[i]
  month_label <- climate_grid$month_label[i]
  output_file <- climate_grid$local_file[i]

  if (is_valid_file(output_file) && !OVERWRITE_CLIMATE) {
    cat("Skipping climate ", yr, "-", month_label, ": valid file exists.\n", sep = "")

    save_log_row(
      source = "inmet_bdmep_microdados_month",
      year = yr,
      month = mm,
      local_file = output_file,
      status = "skipped_existing_valid"
    )

    next
  }

  cat("Downloading climate ", yr, "-", month_label, "...\n", sep = "")

  query_month <- paste0(
    "SELECT * ",
    "FROM `", BD_TABLE_CLIMATE, "` ",
    "WHERE ano = ", yr, " ",
    "AND mes = ", mm
  )

  tryCatch(
    {
      dat_month <- run_with_retry(
        basedosdados::read_sql(
          query = query_month,
          billing_project_id = BILLING_PROJECT_ID
        ),
        label = paste0("Climate ", yr, "-", month_label, " download")
      )

      if (nrow(dat_month) == 0L) {
        stop("Climate query returned zero rows.")
      }

      atomic_write_csv(
        data = dat_month,
        final_path = output_file,
        allow_overwrite = OVERWRITE_CLIMATE || !is_valid_file(output_file)
      )

      save_log_row(
        source = "inmet_bdmep_microdados_month",
        year = yr,
        month = mm,
        rows = nrow(dat_month),
        local_file = output_file,
        status = "downloaded"
      )

      cat("  rows: ", nrow(dat_month), "\n\n", sep = "")
      rm(dat_month)
      gc()
    },
    error = function(e) {
      save_log_row(
        source = "inmet_bdmep_microdados_month",
        year = yr,
        month = mm,
        local_file = output_file,
        status = "error",
        error_message = conditionMessage(e)
      )

      if (STOP_ON_CLIMATE_ERROR) {
        stop(
          "Climate download failed for ",
          yr, "-", month_label, ": ",
          conditionMessage(e)
        )
      } else {
        cat("  ERROR logged. Continuing to next month.\n\n")
      }
    }
  )
}

# ------------------------------------------------------------
# 10. Final file checks
# ------------------------------------------------------------

climate_grid$exists_after <- file.exists(climate_grid$local_file)
climate_grid$size_bytes_after <- ifelse(
  climate_grid$exists_after,
  file.info(climate_grid$local_file)$size,
  NA_real_
)
climate_grid$valid_after <- vapply(
  climate_grid$local_file,
  is_valid_file,
  logical(1)
)
climate_grid$status_after <- ifelse(
  climate_grid$valid_after,
  "available_valid_file",
  "missing_or_invalid_file"
)
climate_grid$run_id <- RUN_ID
climate_grid$checked_at <- as.character(Sys.time())

readr::write_csv(climate_grid, file_check_file, na = "")

missing_climate_files <- climate_grid$file_name[!climate_grid$valid_after]

saeb_ok <- is_valid_file(saeb_file)
stations_ok <- is_valid_file(stations_file)
climate_ok <- length(missing_climate_files) == 0L

summary_lines <- c(
  "01_download_data.R run summary",
  paste0("run_id: ", RUN_ID),
  paste0("completed_at: ", Sys.time()),
  paste0("saeb_file: ", saeb_file),
  paste0("saeb_valid: ", saeb_ok),
  paste0("stations_file: ", stations_file),
  paste0("stations_valid: ", stations_ok),
  paste0("expected_climate_files: ", nrow(climate_grid)),
  paste0("valid_climate_files: ", sum(climate_grid$valid_after)),
  paste0("missing_or_invalid_climate_files: ", length(missing_climate_files)),
  paste0("download_log: ", download_log_file),
  paste0("file_check: ", file_check_file),
  "",
  paste0("ibge_crosswalk: ", ibge_crosswalk),
  "The official SAEB application calendar is supplied in data/raw/."
)

writeLines(summary_lines, run_summary_file)

cat("\n============================================================\n")
cat("Final check\n")
cat("============================================================\n\n")

cat("SAEB file valid: ", saeb_ok, "\n", sep = "")
cat("Station metadata valid: ", stations_ok, "\n", sep = "")
cat("Expected climate files: ", nrow(climate_grid), "\n", sep = "")
cat("Valid climate files: ", sum(climate_grid$valid_after), "\n", sep = "")
cat("Missing or invalid climate files: ", length(missing_climate_files), "\n\n", sep = "")

if (length(missing_climate_files) > 0L) {
  cat("Missing or invalid climate files are listed in:\n")
  cat(normalizePath(file_check_file, winslash = "/", mustWork = FALSE), "\n\n")

  if (STRICT_FINAL_CHECK) {
    stop(
      "Final check failed: some required climate monthly files are missing or invalid."
    )
  }
}

if (!saeb_ok || !stations_ok) {
  stop("Final check failed: a required consolidated raw file is missing or invalid.")
}

cat("Download log:\n")
cat(normalizePath(download_log_file, winslash = "/", mustWork = FALSE), "\n\n")

cat("Run summary:\n")
cat(normalizePath(run_summary_file, winslash = "/", mustWork = FALSE), "\n\n")

cat("Script 01 completed.\n")
cat("Next normal step: 01b_aggregate_rainfall.R\n\n")
