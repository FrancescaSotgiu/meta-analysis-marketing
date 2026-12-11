# 08_report.R : results summary for the paper, from the saved outputs of steps 3 to 7
# Input : logs/*.csv and output/*.csv written by the earlier scripts
# Output: output/results_summary.md (text and tables to paste into the manuscript)
library(dplyr); library(readr)

rd  <- function(f) if (file.exists(f)) read_csv(f, show_col_types = FALSE) else NULL
o   <- rd("output/06_overall.csv");      mods <- rd("output/06_moderators.csv")
pb  <- rd("output/06_pub_bias.csv");     sens <- rd("output/07_sensitivity.csv")
rel <- rd("logs/reliability.csv");       routes <- rd("logs/effect_size_routes.csv")
stopifnot(!is.null(o))                   # run 06_models.R first

f2  <- function(x) formatC(x, format = "f", digits = 2)
md_table <- function(d) {
  if (is.null(d)) return("(not available)")
  d <- mutate(d, across(matches("(^p$|_p$)"),
                        ~ ifelse(.x < .001, "< .001", formatC(.x, format = "f", digits = 3))))
  d <- mutate(d, across(where(is.numeric),
                        ~ ifelse(is.na(.x), "", ifelse(.x == round(.x), formatC(.x, format = "d"),
                                                       formatC(.x, format = "f", digits = 3)))))
  c(paste("|", paste(names(d), collapse = " | "), "|"),
    paste("|", paste(rep("---", ncol(d)), collapse = " | "), "|"),
    apply(d, 1, function(r) paste("|", paste(r, collapse = " | "), "|")))
}

txt <- c(
  "# Results summary", "",
  "## Overall effect", "",
  sprintf(paste("The meta-analysis includes %d effect sizes from %d studies in %d papers.",
                "The pooled effect is g = %s, 95%% CI [%s, %s] (CHE model, CR2 standard errors).",
                "True effects vary (tau = %s): the 95%% prediction interval runs from %s to %s.",
                "Of the heterogeneity, %.0f%% lies between papers, %.0f%% between studies",
                "and %.0f%% between effects within studies."),
          o$k, o$studies, o$papers, f2(o$g), f2(o$ci_lb), f2(o$ci_ub), f2(o$tau_total),
          f2(o$pi_lb), f2(o$pi_ub), o$I2_paper, o$I2_study, o$I2_effect), "",
  "## Moderators (one model, CR2 tests)", "", md_table(mods), "",
  "## Publication bias (PET-PEESE, sample-size precision)", "", md_table(pb), "",
  "## Sensitivity analyses", "", md_table(sens), "",
  "## Coding", "", "Effect sizes by formula:", "", md_table(routes), "",
  "Inter-coder reliability:", "", md_table(rel))
dir.create("output", showWarnings = FALSE)
writeLines(txt, "output/results_summary.md")
cat("Written: output/results_summary.md\n")
