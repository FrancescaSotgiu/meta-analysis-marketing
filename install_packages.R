# install_packages.R : everything the pipeline uses (run once)
# Run from the repository folder:  Rscript install_packages.R

# Rscript does not always know which CRAN mirror to use ("trying to use CRAN
# without setting a mirror"). If none is set, use the global CRAN mirror.
repos <- getOption("repos")
if (is.null(repos) || is.na(repos["CRAN"]) || repos["CRAN"] %in% c("", "@CRAN@")) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

pkgs <- c("httr2", "dplyr", "purrr", "readr", "stringr", "tibble", "pdftools",
          "psych", "irr", "metafor", "clubSandwich", "citationchaser")
missing <- setdiff(pkgs, rownames(installed.packages()))

if (length(missing) == 0) {
  message("All packages are already installed.")
} else {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing)
  still_missing <- setdiff(pkgs, rownames(installed.packages()))
  if (length(still_missing) > 0) {
    stop("These packages did not install: ", paste(still_missing, collapse = ", "),
         "\nTry installing them one by one in R, e.g. install.packages(\"",
         still_missing[1], "\"), and read the first error message.")
  }
  message("Done: all packages installed.")
}
