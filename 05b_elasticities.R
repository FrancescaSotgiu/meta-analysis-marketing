# 05b_elasticities.R : elasticities as effect sizes (optional route, e.g. advertising, price, eWOM)
# Use this route when the primary studies are econometric response models (sales on advertising,
# price, social media activity, ...) rather than experiments. Elasticities are unit-free (% change
# in Y for a 1% change in X), so they can be pooled across studies, but never mix them with g.
# Input : data/coding/elasticity_sheet.csv, one row per reported coefficient. Try the example first:
#           Rscript 05b_elasticities.R --example
# Output: data/processed/elasticities.csv (converted, with SEs), output/05b_elasticities.csv
#         (overall, moderators, PET-PEESE, sensitivity), output/05b_elasticity_sentences.txt
#
# Columns of the coding sheet (leave a cell empty when the paper does not report it):
#   paper_id, study_id, es_id   identifiers (a study = one dataset or sample)
#   model      functional form of the response model:
#              log-log (ln Y on ln X), linear (Y on X), log-lin (ln Y on X), lin-log (Y on ln X)
#   b          the coefficient of the marketing variable, as reported
#   se_b, t_b, p_b, df   whichever the paper reports for b (exact p only; see STEP 1)
#   x_mean, y_mean       sample means of X and Y (needed for every model except log-log)
#   lambda, se_lambda    coefficient of the lagged dependent variable (Koyck carry-over), if any
#   n_obs      number of observations in the estimation
#   your moderators, e.g. data_interval (weekly / monthly / annual), endogeneity (corrected: yes / no)
library(dplyr); library(readr); library(metafor); library(clubSandwich)

horizon    <- "short"                          # "short" or "long": analyse one horizon at a time
rho        <- 0.6                              # assumed correlation of estimates from the same data
moderators <- c("data_interval", "endogeneity") # edit: your coded moderators

use_example <- "--example" %in% commandArgs(trailingOnly = TRUE) ||
               (exists("USE_EXAMPLE") && isTRUE(USE_EXAMPLE))   # notebook: example data
f_in <- if (use_example) "example/elasticities_example.csv" else "data/coding/elasticity_sheet.csv"
if (!file.exists(f_in))
  stop("No coding sheet found at ", f_in, ". Code one row per coefficient (columns at the top of ",
       "this script), or try the example first: Rscript 05b_elasticities.R --example", call. = FALSE)
el <- read_csv(f_in, show_col_types = FALSE) |>
  mutate(across(c(paper_id, study_id, es_id), as.character))

# STEP 1. Standard error of b: reported, else from t, else from an exact p ---------
# SE = |b / t|. From a two-sided p: SE = |b| / qt(1 - p/2, df). A bound such as "p < .05"
# is not exact: entering .05 gives an upper bound for the SE (too little weight, not too much).
el <- el |>
  mutate(se_source = case_when(!is.na(se_b) ~ "reported", !is.na(t_b) ~ "from t",
                               !is.na(p_b) & !is.na(df) ~ "from p", TRUE ~ "missing"),
         se_b = case_when(!is.na(se_b) ~ se_b,
                          !is.na(t_b) ~ abs(b / t_b),
                          !is.na(p_b) & !is.na(df) ~ abs(b) / qt(1 - p_b / 2, df),
                          TRUE ~ NA_real_))

# STEP 2. Convert b to an elasticity at the sample means ---------------------------
# log-log: e = b | linear: e = b * x_mean / y_mean | log-lin: e = b * x_mean | lin-log: e = b / y_mean
# (Kremer et al., 2008; Edeling & Fischer, 2016). The means are treated as constants, so the
# SE of e is the SE of b times the same factor (delta method).
el <- el |>
  mutate(factor = case_when(model == "log-log" ~ 1,
                            model == "linear"  ~ x_mean / y_mean,
                            model == "log-lin" ~ x_mean,
                            model == "lin-log" ~ 1 / y_mean),
         e_short = b * factor, se_short = se_b * abs(factor))
bad <- filter(el, is.na(factor))
if (nrow(bad)) stop("Unknown model or missing means in rows: ", paste(bad$es_id, collapse = ", "),
                    ". model must be log-log, linear, log-lin or lin-log; the last three need x_mean and y_mean.",
                    call. = FALSE)

# STEP 3. Long-term elasticities from a lagged dependent variable (Koyck) ----------
# e_long = e_short / (1 - lambda) (Clarke, 1976; Sethuraman et al., 2011). Its SE by the delta
# method, assuming b and lambda are uncorrelated (papers rarely report their covariance).
if (any(el$lambda >= 1, na.rm = TRUE)) stop("lambda >= 1 means no finite long-term effect: check those rows", call. = FALSE)
el <- el |>
  mutate(e_long  = if_else(!is.na(lambda), e_short / (1 - lambda), e_short),
         se_long = if_else(!is.na(lambda),
                           sqrt((se_short / (1 - lambda))^2 + (e_short * coalesce(se_lambda, 0) / (1 - lambda)^2)^2),
                           se_short),
         yi = if (horizon == "long") e_long else e_short,
         se = if (horizon == "long") se_long else se_short)
# Static models (no lambda) say nothing about carry-over: the long-term analysis uses dynamic models only
if (horizon == "long") {
  message(sum(is.na(el$lambda)), " estimates from static models are left out of the long-term analysis")
  el <- filter(el, !is.na(lambda))
}

# STEP 4. Missing standard errors: impute from the sample size, flag, and check later --
# SEs shrink with sqrt(n): use the median of se * sqrt(n_obs) among rows with an SE.
k_se <- with(filter(el, !is.na(se), !is.na(n_obs)), median(se * sqrt(n_obs)))
el <- el |>
  mutate(se_imputed = is.na(se) & !is.na(n_obs),
         se = if_else(se_imputed, k_se / sqrt(n_obs), se))
if (any(is.na(el$se))) {
  warning(sum(is.na(el$se)), " rows have neither an SE nor n_obs and are dropped: ",
          paste(el$es_id[is.na(el$se)], collapse = ", "))
  el <- filter(el, !is.na(se))
}

# STEP 5. Implausible values: flag |z| > 3 (Bijmolt et al., 2005) and check them by hand --
el <- el |> mutate(vi = se^2, outlier = abs(yi - mean(yi)) > 3 * sd(yi)) |>
  arrange(paper_id, study_id, es_id)
if (any(el$outlier)) message("Check these rows by hand (more than 3 SD from the mean): ",
                             paste(el$es_id[el$outlier], collapse = ", "))
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
write_csv(el, "data/processed/elasticities.csv")
print(count(el, model, se_source))

# STEP 6. Pool: estimates in studies in papers, CR2 tests by paper --------------------
fit <- function(d, r = rho, mods = NULL) {
  V <- vcalc(vi, cluster = study_id, obs = es_id, rho = r, data = d, sparse = TRUE)
  m <- if (is.null(mods)) rma.mv(yi, V, random = ~ 1 | paper_id / study_id / es_id, data = d, sparse = TRUE)
       else rma.mv(yi, V, mods = mods, random = ~ 1 | paper_id / study_id / es_id, data = d, sparse = TRUE)
  list(m = m, rob = robust(m, cluster = paper_id, clubSandwich = TRUE))
}
row <- function(check, d, r = rho) {
  f <- fit(d, r); p <- predict(f$rob)
  tibble(part = "overall", term = check, k = f$m$k, papers = n_distinct(d$paper_id),
         estimate = p$pred, se = f$rob$se, ci_lb = p$ci.lb, ci_ub = p$ci.ub,
         pi_lb = p$pi.lb, pi_ub = p$pi.ub, p = f$rob$pval)
}
main <- row(sprintf("%s-term elasticity (rho = %.1f)", horizon, rho), el)

# Moderators in one model (method factors such as data interval matter: Sethuraman et al., 2011)
mods <- intersect(moderators, names(el))
mm <- fit(el, mods = reformulate(mods))$rob
mod_tab <- tibble(part = "moderator", term = rownames(mm$beta), k = mm$k, estimate = mm$beta[, 1],
                  se = mm$se, ci_lb = mm$ci.lb, ci_ub = mm$ci.ub, p = mm$pval)

# PET-PEESE: here the SE is the real standard error of each elasticity
pet   <- robust(rma.mv(yi, vcalc(vi, cluster = study_id, obs = es_id, rho = rho, data = el, sparse = TRUE),
                       mods = ~ se, random = ~ 1 | paper_id / study_id / es_id, data = el, sparse = TRUE),
                cluster = paper_id, clubSandwich = TRUE)
peese <- robust(rma.mv(yi, vcalc(vi, cluster = study_id, obs = es_id, rho = rho, data = el, sparse = TRUE),
                       mods = ~ vi, random = ~ 1 | paper_id / study_id / es_id, data = el, sparse = TRUE),
                cluster = paper_id, clubSandwich = TRUE)
pb_tab <- tibble(part = "PET-PEESE", term = c("PET intercept", "PET slope (SE)", "PEESE intercept", "PEESE slope (variance)"),
                 k = el |> nrow(), estimate = c(pet$beta, peese$beta), se = c(pet$se, peese$se),
                 ci_lb = c(pet$ci.lb, peese$ci.lb), ci_ub = c(pet$ci.ub, peese$ci.ub), p = c(pet$pval, peese$pval))

# Sensitivity: other rho, without imputed SEs, without flagged values
sens <- bind_rows(row("rho = 0.4", el, 0.4), row("rho = 0.8", el, 0.8),
                  if (any(el$se_imputed)) row("without imputed SEs", filter(el, !se_imputed)),
                  if (any(el$outlier)) row("without values > 3 SD", filter(el, !outlier))) |>
  mutate(part = "sensitivity")

res <- bind_rows(main, mod_tab, pb_tab, sens) |> mutate(across(where(is.numeric), ~ round(.x, 4)))
dir.create("output", showWarnings = FALSE)
write_csv(res, "output/05b_elasticities.csv")
print(res, n = Inf)

# Example sentence for the paper (edit X and Y) --------------------------------
f2 <- function(x) formatC(x, format = "f", digits = 2)
s <- paste0(
  sprintf("Across %d %s-term elasticities from %d studies in %d papers, the average elasticity was %s (95%% CI [%s, %s]; ",
          main$k, horizon, n_distinct(el$study_id), main$papers, f2(main$estimate), f2(main$ci_lb), f2(main$ci_ub)),
  "correlated and hierarchical effects model, cluster-robust standard errors): ",
  sprintf("a 1%% increase in X goes with a %s%% %s in Y. ", f2(abs(main$estimate)), if (main$estimate >= 0) "increase" else "decrease"),
  sprintf("The 95%% prediction interval ran from %s to %s. ", f2(main$pi_lb), f2(main$pi_ub)),
  sprintf("Elasticities were converted to a common metric at the sample means; %d of %d standard errors were derived from t or p values and %d were imputed from the sample size.",
          sum(el$se_source %in% c("from t", "from p")), nrow(el), sum(el$se_imputed)))
writeLines(s, "output/05b_elasticity_sentences.txt")
cat("\n", s, "\n")
