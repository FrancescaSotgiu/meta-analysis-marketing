# install_packages.R : everything the pipeline uses (run once)
pkgs <- c("httr2", "dplyr", "purrr", "readr", "stringr", "tibble", "pdftools",
          "psych", "irr", "metafor", "clubSandwich", "citationchaser")
install.packages(setdiff(pkgs, rownames(installed.packages())))
