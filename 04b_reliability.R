# 04b_reliability.R : agreement between two coders on the double-coded effects
# MANUAL STEP BEFORE THIS SCRIPT (after 04_extract.R) ---------------------
#   Two coders each fill in a copy of data/coding/coding_sheet.csv on their own and save it as
#   data/coding/coding_sheet_coder1.csv and data/coding/coding_sheet_coder2.csv.
# Input : data/coding/coding_sheet_coder1.csv and data/coding/coding_sheet_coder2.csv
#         (the 04_extract.R sheet, filled in independently by each coder, same es_id)
# Output: logs/reliability.csv          kappa / ICC per codebook field
#         data/coding/disagreements.csv  every field the coders disagree on, for reconciliation
#         output/bland_altman.png        agreement on the effect sizes
library(dplyr); library(readr); library(purrr); library(psych)

# Fields to check: edit to match your codebook
cat_vars <- c("design", "iv_label", "dv_label", "sample_type", "direction")
num_vars <- c("N", "n1", "n2", "m1", "sd1", "m2", "sd2", "t_stat", "F_stat", "d_reported", "r")
collapse <- function(x) substr(x, 1, 2)   # coarser level of iv_label, e.g. "CP-I" -> "CP"

if (!all(file.exists(c("data/coding/coding_sheet_coder1.csv", "data/coding/coding_sheet_coder2.csv"))))
  stop("Step 04b needs two independently coded sheets (a manual step):\n",
       "  copy data/coding/coding_sheet.csv (from step 04), let each coder fill it in on their own,\n",
       "  and save them as data/coding/coding_sheet_coder1.csv and coding_sheet_coder2.csv.\n",
       "  No second coder yet? Skip this step and go on with 05.", call. = FALSE)
read_coder <- function(f) read_csv(f, col_types = cols(.default = "c")) |>
  mutate(across(any_of(cat_vars), ~ tolower(trimws(.x))),
         across(any_of(num_vars), as.numeric))
both <- inner_join(read_coder("data/coding/coding_sheet_coder1.csv"),
                   read_coder("data/coding/coding_sheet_coder2.csv"),
                   by = "es_id", suffix = c("_1", "_2"))
cat(nrow(both), "effects coded by both coders\n")
present  <- sub("_1$", "", grep("_1$", names(both), value = TRUE))
cat_vars <- intersect(cat_vars, present); num_vars <- intersect(num_vars, present)

# 1. Categorical fields: Cohen's kappa and raw agreement (convention: kappa >= .80)
kappa_row <- function(a, b, label) {
  ok <- !is.na(a) & !is.na(b)
  if (length(unique(c(a[ok], b[ok]))) < 2) return(NULL)   # kappa undefined for one category
  tibble(field = label, statistic = "kappa", n = sum(ok),
         value = cohen.kappa(cbind(a[ok], b[ok]))$kappa, agreement = mean(a[ok] == b[ok]))
}
rel_cat <- map_dfr(cat_vars, \(v) kappa_row(both[[paste0(v, "_1")]], both[[paste0(v, "_2")]], v))
# Same field at two levels of detail (Section 4): report both
rel_cat <- bind_rows(rel_cat, kappa_row(collapse(both$iv_label_1), collapse(both$iv_label_2),
                                        "iv_label (collapsed)"))

# 2. Numeric fields: ICC, two-way, absolute agreement, single rater (convention: ICC >= .90)
icc_row <- function(v) {
  x <- cbind(both[[paste0(v, "_1")]], both[[paste0(v, "_2")]])
  x <- x[complete.cases(x), , drop = FALSE]
  if (nrow(x) < 5) return(NULL)
  if (sd(c(x)) == 0) return(tibble(field = v, statistic = "ICC(2,1)", n = nrow(x),
                                   value = NA_real_, agreement = 1))   # no variation: ICC undefined
  tibble(field = v, statistic = "ICC(2,1)", n = nrow(x),
         value = ICC(x, lmer = FALSE)$results["Single_random_raters", "ICC"],
         agreement = mean(abs(x[, 1] - x[, 2]) < 1e-8))
}
rel_num <- map_dfr(num_vars, icc_row)

dir.create("logs", showWarnings = FALSE)
reliability <- bind_rows(rel_cat, rel_num) |> mutate(across(c(value, agreement), ~ round(.x, 3)))
write_csv(reliability, "logs/reliability.csv")
print(reliability)

# 3. Disagreements, one row per effect and field, for the reconciliation meeting
fields <- c(cat_vars, num_vars)
disagree <- map_dfr(fields, function(v) {
  a <- as.character(both[[paste0(v, "_1")]]); b <- as.character(both[[paste0(v, "_2")]])
  diff <- xor(is.na(a), is.na(b)) | (!is.na(a) & !is.na(b) & a != b)
  tibble(es_id = both$es_id[diff], field = v, coder1 = a[diff], coder2 = b[diff])
})
write_csv(arrange(disagree, es_id), "data/coding/disagreements.csv")
cat(nrow(disagree), "disagreements written to data/coding/disagreements.csv\n")

# 4. Bland-Altman plot for the effect sizes, if 05_effect_sizes.R was run on each coder's sheet
f1 <- "data/processed/effect_sizes_coder1.csv"; f2 <- "data/processed/effect_sizes_coder2.csv"
if (file.exists(f1) && file.exists(f2)) {
  es <- inner_join(read_csv(f1, show_col_types = FALSE), read_csv(f2, show_col_types = FALSE),
                   by = "es_id", suffix = c("_1", "_2"))
  d <- es$yi_1 - es$yi_2; m <- (es$yi_1 + es$yi_2) / 2
  dir.create("output", showWarnings = FALSE)
  png("output/bland_altman.png", width = 900, height = 650, res = 130)
  plot(m, d, xlab = "Mean g of the two coders", ylab = "Difference (coder 1 - coder 2)",
       main = "Bland-Altman: effect size agreement")
  abline(h = c(mean(d) - 1.96 * sd(d), mean(d), mean(d) + 1.96 * sd(d)), lty = c(2, 1, 2))
  dev.off()
}
