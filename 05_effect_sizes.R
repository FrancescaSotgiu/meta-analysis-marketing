# 05_effect_sizes.R : from the completed coding sheet to effect sizes (yi) and variances (vi)
# MANUAL STEP BEFORE THIS SCRIPT (after 04 / 04b) --------------------------
#   Reconcile the disagreements from 04b, then save the final coding sheet as
#   data/coding/coding_sheet_completed.csv (one row per effect size).
# Input : data/coding/coding_sheet_completed.csv (one row per effect size, Section 4 codebook)
# Output: data/processed/effect_sizes.csv  (read by the Section 6 models)
#         logs/effect_size_routes.csv      (how many effects came from each formula)
library(dplyr); library(readr); library(metafor)

num_cols <- c("n1", "n2", "N", "m1", "sd1", "m2", "sd2", "t_stat", "F_stat", "df_error",
              "d_reported", "r", "r_prepost", "direction", "pct_female", "mean_age")
if (!file.exists("data/coding/coding_sheet_completed.csv"))
  stop("Step 05 needs the completed coding sheet (a manual step):\n",
       "  fill in data/coding/coding_sheet.csv (from step 04), one row per effect size,\n",
       "  and save it as data/coding/coding_sheet_completed.csv. Then run this script again.", call. = FALSE)
dat <- read_csv("data/coding/coding_sheet_completed.csv", col_types = cols(.default = "c"))
for (v in setdiff(num_cols, names(dat))) dat[[v]] <- NA_character_   # columns nobody filled in
dat <- dat |>
  mutate(across(any_of(num_cols), as.numeric),
         across(c(design, iv_label, dv_label), ~ tolower(trimws(.x))))   # "Between " -> "between"

# STEP 1. Checks before any computing -------------------------------------
stopifnot(!anyDuplicated(dat$es_id))                       # every effect has its own ID
bad_design <- setdiff(unique(dat$design), c("between", "within"))
if (length(bad_design) > 0) stop("Unknown design labels: ", paste(bad_design, collapse = ", "))
if (any(!dat$direction %in% c(-1, 1, NA))) stop("direction must be +1 or -1")
# Fill N from the group sizes, and the group sizes from N (equal split) when only N is reported
dat <- dat |>
  mutate(N  = coalesce(N, n1 + n2),
         n_split_assumed = design == "between" & is.na(n1) & !is.na(N),
         n1 = if_else(n_split_assumed, N / 2, n1),
         n2 = if_else(n_split_assumed, N / 2, n2))
mismatch <- with(dat, !is.na(n1) & !is.na(n2) & !is.na(N) & abs(n1 + n2 - N) > 0.5)
if (any(mismatch)) warning(sum(mismatch), " rows where n1 + n2 differs from N: check them")

# STEP 2. Choose one formula (route) per row, best information first --------
dat <- dat |>
  mutate(route = case_when(
    !is.na(r)                                               ~ "correlation",
    design == "between" & !is.na(m1) & !is.na(sd1) & !is.na(m2) & !is.na(sd2) ~ "means_between",
    design == "within"  & !is.na(m1) & !is.na(sd1) & !is.na(m2) & !is.na(sd2) ~ "means_within",
    design == "between" & !is.na(t_stat)                    ~ "t_between",
    design == "between" & !is.na(F_stat) & !is.na(direction) ~ "F_between",
    design == "between" & !is.na(d_reported)               ~ "d_reported",
    TRUE                                                    ~ "no_route"))
if (any(dat$route == "no_route"))
  warning(sum(dat$route == "no_route"), " effects lack the statistics for any formula: see the notes column")

# STEP 3. Compute g and its variance, route by route ------------------------
# Each route is computed only if it has rows ("if (nrow(d))"), so empty routes do no harm
# Means, two independent groups: Hedges' g (SMD includes the small-sample correction J)
d <- filter(dat, route == "means_between")
es_means_b <- if (nrow(d)) escalc("SMD", m1i = m1, sd1i = sd1, n1i = n1,
                                  m2i = m2, sd2i = sd2, n2i = n2, data = d) else d

# Means, within-subject: standardise by the average raw-score SD, so g is on the same
# metric as between-subject g (Morris & DeShon, 2002). The variance needs r between the
# two measures: impute it when not reported (default .5), flag the row, and vary it later.
es_means_w <- filter(dat, route == "means_within") |>
  mutate(r_imputed = is.na(r_prepost), r_prepost = coalesce(r_prepost, 0.5),
         d  = (m1 - m2) / sqrt((sd1^2 + sd2^2) / 2),
         J  = 1 - 3 / (4 * (N - 1) - 1),
         yi = J * d,
         vi = J^2 * (1 / N + d^2 / (2 * N)) * 2 * (1 - r_prepost))   # Borenstein et al. (2021, ch. 4)

# t from two independent groups (sign of t = direction of the effect)
d <- filter(dat, route == "t_between")
es_t <- if (nrow(d)) escalc("SMD", ti = t_stat, n1i = n1, n2i = n2, data = d) else d

# F(1, df) has no sign: take it from the means (direction = +1 or -1)
d <- filter(dat, route == "F_between") |> mutate(t_from_F = direction * sqrt(F_stat))
es_F <- if (nrow(d)) escalc("SMD", ti = t_from_F, n1i = n1, n2i = n2, data = d) else d

# Only a d is reported: apply J and the variance formula by hand
es_d <- filter(dat, route == "d_reported") |>
  mutate(J  = 1 - 3 / (4 * (n1 + n2 - 2) - 1),
         yi = J * d_reported,
         vi = (n1 + n2) / (n1 * n2) + yi^2 / (2 * (n1 + n2)))

# Correlations stay on their own metric (Fisher's z): analyse them separately
d <- filter(dat, route == "correlation")
es_r <- if (nrow(d)) escalc("ZCOR", ri = r, ni = N, data = d) else d
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
write_csv(as.data.frame(es_r), "data/processed/effect_sizes_r.csv")

# STEP 4. Combine the g routes and check the result -----------------------
es <- bind_rows(as.data.frame(es_means_b), es_means_w,
                as.data.frame(es_t), as.data.frame(es_F), es_d) |>
  mutate(yi = as.numeric(yi), vi = as.numeric(vi)) |>
  arrange(paper_id, study_id, es_id)

stopifnot(!any(is.na(es$yi)), all(es$vi > 0))
large <- filter(es, abs(yi) > 2)                         # rare in marketing: re-check by hand
if (nrow(large) > 0) message(nrow(large), " effects with |g| > 2: check these rows: ",
                             paste(large$es_id, collapse = ", "))

dir.create("logs", showWarnings = FALSE)
write_csv(es, "data/processed/effect_sizes.csv")
write_csv(count(dat, route), "logs/effect_size_routes.csv")
print(count(dat, route))
cat(nrow(es), "g effects from", n_distinct(es$paper_id), "papers;",
    nrow(es_r), "correlations stored separately\n")

# Only if you must put g on the r metric (Borenstein et al., 2021, ch. 7):
# a <- (n1 + n2)^2 / (n1 * n2); r_from_d <- d / sqrt(d^2 + a)   # d = 0.5, n = 50/50 -> r = 0.24
