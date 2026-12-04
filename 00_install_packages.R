required_packages <- c(
  "basedosdados",
  "data.table",
  "fixest",
  "readr",
  "readxl"
)

available_before <- required_packages[
  vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
missing_before <- setdiff(required_packages, available_before)

installed_successfully <- character()

if (length(missing_before) > 0L) {
  install.packages(missing_before, repos = "https://cloud.r-project.org")

  installed_successfully <- missing_before[
    vapply(missing_before, requireNamespace, logical(1), quietly = TRUE)
  ]
}

available_after <- required_packages[
  vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
failed_to_install <- setdiff(required_packages, available_after)

cat("Package installation summary\n")
cat("Already available: ",
    if (length(available_before) > 0L) paste(available_before, collapse = ", ") else "none",
    "\n", sep = "")
cat("Installed successfully: ",
    if (length(installed_successfully) > 0L) paste(installed_successfully, collapse = ", ") else "none",
    "\n", sep = "")
cat("Failed to install: ",
    if (length(failed_to_install) > 0L) paste(failed_to_install, collapse = ", ") else "none",
    "\n", sep = "")

if (length(failed_to_install) > 0L) {
  quit(status = 1L, save = "no")
}
