# Installs the R packages listed in requirements.txt.
#
# Run from the project root:
#     Rscript --no-init-file scripts/install_requirements.R
#
# To install only what the dashboard needs (skip the Snowflake packages):
#     dashboard_only <- TRUE; source("scripts/install_requirements.R")

dashboard_only <- exists("dashboard_only") && isTRUE(dashboard_only)

options(repos = c(CRAN = "https://cloud.r-project.org"))

pkgs <- trimws(readLines("requirements.txt"))
pkgs <- pkgs[!grepl("^\\s*(#|$)", pkgs)]

snowflake_pkgs <- c("DBI", "odbc", "tibble")
if (dashboard_only) pkgs <- setdiff(pkgs, snowflake_pkgs)

missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]

if (length(missing_pkgs) == 0) {
  message("All requested packages already installed.")
} else {
  message("Installing: ", paste(missing_pkgs, collapse = ", "))
  for (p in missing_pkgs) {
    tryCatch(install.packages(p),
             error = function(e) message("FAILED to install '", p, "': ", conditionMessage(e)))
  }
}
