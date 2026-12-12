# 08_report.R : results summary for the paper, from the saved outputs of steps 1 to 7
# Input : logs/*.csv, data/processed/effect_sizes*.csv and output/*.csv written by the
#         earlier scripts. Any step not run yet is skipped, so you can run this after each step.
# Output: output/results_summary.md: what each number means, example sentences for the
#         paper (filled in from your results) and the tables. Edit the wording to your study:
#         the sentences say what the numbers allow you to claim, not why the effect occurs.
library(dplyr); library(readr)

rd  <- function(f) if (file.exists(f)) read_csv(f, show_col_types = FALSE) else NULL
o   <- rd("output/06_overall.csv");      mods <- rd("output/06_moderators.csv")
jt  <- rd("output/06_moderators_joint.csv")
pb  <- rd("output/06_pub_bias.csv");     sens <- rd("output/07_sensitivity.csv")
rel <- rd("logs/reliability.csv");       routes <- rd("logs/effect_size_routes.csv")
slog <- rd("logs/search_log.csv");       src  <- rd("logs/records_per_source.csv")
dedup <- rd("logs/dedup_counts.csv");    prisma <- rd("logs/prisma_counts.csv")
es  <- rd("data/processed/effect_sizes.csv"); es_r <- rd("data/processed/effect_sizes_r.csv")

f2  <- function(x) formatC(x, format = "f", digits = 2)
fp  <- function(p) ifelse(p < .001, "p < .001", paste("p =", sub("^0", "", formatC(p, format = "f", digits = 3))))
ci  <- function(lo, hi) sprintf("[%s, %s]", f2(lo), f2(hi))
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

# A. Search (steps 01 and 02) ----------------------------------------------
s_search <- if (is.null(src) || is.null(dedup)) "(run 01_search_all.R and 02_deduplicate.R to get the search sentence)" else {
  when <- if (!is.null(slog)) {
    last <- slog |> group_by(database) |> slice_tail(n = 1) |> ungroup()   # latest run per database
    sprintf("We searched %s on %s, with the search strings in Appendix A. ",
            paste(last$database, collapse = " and "), max(last$date))
  } else "We searched the databases listed in Appendix A (search strings and dates are in logs/search_log.csv). "
  paste0(when,
         sprintf("The searches returned %d records (%s). ", sum(src$records),
                 paste(sprintf("%s: %d", recode(src$source, scopus = "Scopus", wos = "Web of Science"),
                               src$records), collapse = "; ")),
         sprintf("After removing %d duplicates (matched first on DOI, then on normalised title), %d unique records remained for screening.",
                 dedup$records_in - dedup$unique, dedup$unique))
}

# B. Screening (step 03, PRISMA 2020; Page et al., 2021) ----------------------
s_prisma <- if (is.null(prisma)) "(run 03_prisma_diagram.R to get the screening sentence)" else {
  n <- setNames(as.list(prisma$n), prisma$stage)
  paste0(sprintf("We screened the %d records on title and abstract and excluded %d. ", n$screened, n$ta_excl),
         sprintf("Of the %d reports sought for retrieval, %d could not be obtained, and %d full texts were assessed for eligibility. ",
                 n$sought, n$no_pdf, n$assessed),
         sprintf("We excluded %d reports for an ineligible design, %d for insufficient statistics to compute an effect size and %d because the construct was outside the scope of the review, ",
                 n$ex_design, n$ex_stats, n$ex_constr),
         sprintf("leaving %d papers in the meta-analysis (Figure 1 shows the PRISMA 2020 flow diagram).", n$included))
}

# C. Coding reliability (step 04b) ------------------------------------------
# Conventions: kappa .61-.80 substantial, > .80 almost perfect (Landis & Koch, 1977);
# ICC .75-.90 good, > .90 excellent (Koo & Li, 2016). Report the values, not only the labels.
s_rel <- if (is.null(rel)) "(run 04b_reliability.R to get the reliability sentence)" else {
  kap <- filter(rel, statistic == "kappa", !is.na(value))
  icc <- filter(rel, statistic != "kappa", !is.na(value))
  low <- c(kap$field[kap$value < .80], icc$field[icc$value < .90])
  paste0(sprintf("Two coders independently coded %d effect sizes%s. ", max(rel$n),
                 if (!is.null(es) && nrow(es) > max(rel$n)) sprintf(" (%.0f%% of the %d in the dataset)", 100 * max(rel$n) / nrow(es), nrow(es)) else ""),
         if (nrow(kap)) sprintf("Agreement on the categorical fields was %s (Cohen's kappa %s to %s, mean %s; raw agreement %.0f%% to %.0f%%). ",
                                if (min(kap$value) > .80) "almost perfect" else if (min(kap$value) > .60) "substantial to almost perfect" else "mixed",
                                f2(min(kap$value)), f2(max(kap$value)), f2(mean(kap$value)),
                                100 * min(kap$agreement), 100 * max(kap$agreement)) else "",
         if (nrow(icc)) sprintf("For the numeric fields (sample sizes and test statistics), the two-way absolute-agreement ICC %s. ",
                                if (f2(min(icc$value)) == f2(max(icc$value))) paste("was", f2(min(icc$value)), "for every field")
                                else sprintf("ranged from %s to %s", f2(min(icc$value)), f2(max(icc$value)))) else "",
         if (length(low)) sprintf("Agreement was below the usual threshold (kappa .80, ICC .90) for %s; these codes were discussed field by field and the codebook was clarified. ",
                                  paste(unique(low), collapse = ", "))
         else "All fields met the usual thresholds (kappa .80, ICC .90). ",
         "Disagreements were resolved by discussion, and the resolved codes were analysed.")
}

# D. Effect sizes (step 05) ---------------------------------------------------
s_es <- if (is.null(routes) || is.null(es)) "(run 05_effect_sizes.R to get the effect-size sentence)" else {
  rn <- setNames(routes$n, routes$route); g_n <- function(r) if (r %in% names(rn)) rn[[r]] else 0
  n_imp <- if ("r_imputed" %in% names(es)) sum(es$r_imputed %in% TRUE) else 0
  n_w   <- g_n("means_within")
  paste0(sprintf("All effects were converted to Hedges' g, Cohen's d with the small-sample correction (Borenstein et al., 2021); positive values favour %s. ",
                 "[condition 1] over [condition 2] (edit: name your conditions)"),
         { lab <- c(means_between = "means and standard deviations of two independent groups",
                    t_between = "t statistics", F_between = "F(1, df) statistics, signed by the direction of the means",
                    d_reported = "a reported d (corrected by hand)")
           k <- vapply(names(lab), g_n, numeric(1))
           parts <- sprintf("%s (%d effects)", lab, k)[k > 0]
           if (length(parts)) paste0("Between-subject effects were computed from ",
                                     if (length(parts) > 1) paste0(paste(head(parts, -1), collapse = ", "), " and ", tail(parts, 1)) else parts, ". ")
           else "" },
         if (n_w > 0) sprintf("For the %d within-subject effects we standardised the mean difference by the average standard deviation of the two measures, which puts them on the same metric as between-subject effects (Morris & DeShon, 2002)%s. ",
                              n_w, if (n_imp > 0) sprintf("; when the correlation between the repeated measures was not reported (%d effects) we assumed r = .50 and varied it from .30 to .70 in the sensitivity analyses", n_imp) else "") else "",
         if (!is.null(es_r) && nrow(es_r) > 0) sprintf("The %d effects reported only as correlations were kept on the r metric and analysed separately. ", nrow(es_r)) else "",
         sprintf("The final dataset contained %d effect sizes from %d studies in %d papers.",
                 nrow(es), n_distinct(es$study_id), n_distinct(es$paper_id)))
}

# 1. Overall effect and heterogeneity ------------------------------------------
size <- function(g) { a <- abs(g)                       # Cohen's (1988) benchmarks, a rough guide only
  if (a < .2) "negligible" else if (a < .5) "small" else if (a < .8) "medium" else "large" }
s_overall <- if (is.null(o)) "(run 06_models.R to get the overall effect)" else {
pi_text <- if (o$pi_lb < 0 && o$pi_ub > 0) {
  "Because the prediction interval includes zero, the effect is not positive in every setting: in some contexts the true effect may be zero or reversed, which makes the moderator analysis central."
} else "Because the whole prediction interval lies on one side of zero, the effect has the same direction in nearly all settings; settings differ in how strong it is."
s_overall <- paste0(
  sprintf("Across %d effect sizes from %d studies reported in %d papers, the pooled effect was g = %s, 95%% CI %s, %s ",
          o$k, o$studies, o$papers, f2(o$g), ci(o$ci_lb, o$ci_ub), fp(o$p)),
  sprintf("(correlated and hierarchical effects model with cluster-robust standard errors), a %s effect by conventional benchmarks. ", size(o$g)),
  sprintf("True effects varied considerably across studies (tau = %s). The 95%% prediction interval ranged from %s to %s, ",
          f2(o$tau_total), f2(o$pi_lb), f2(o$pi_ub)),
  sprintf("and the 80%% credibility interval from %s to %s. %s ", f2(o$cr80_lb), f2(o$cr80_ub), pi_text),
  sprintf("Of the variance in true effects, %.0f%% lay between papers, %.0f%% between studies within papers and %.0f%% between effect sizes within studies.",
          o$I2_paper, o$I2_study, o$I2_effect))
}

# 2. Moderators ------------------------------------------------------------
s_mods <- if (is.null(mods) || is.null(jt)) "(run 06_models.R to get the moderator results)" else {
  mm <- filter(mods, moderator != "(intercept)")
  one <- function(r) {
    stat <- sprintf("b = %s, SE = %s, %s", f2(r$b), f2(r$se), fp(r$p))
    dir  <- if (r$b > 0) "larger" else "smaller"
    if (r$level == "(per unit)") {
      if (r$p < .05) sprintf("Effects became %s by %s with each one-unit increase in %s (%s).", dir, f2(abs(r$b)), r$moderator, stat)
      else sprintf("Effects did not change reliably with %s (%s).", r$moderator, stat)
    } else {
      if (r$p < .05) sprintf("Effects were %s %s for %s = %s than for %s = %s (%s).", f2(abs(r$b)), dir,
                             r$moderator, r$level, r$moderator, r$reference, stat)
      else sprintf("Effects for %s = %s did not differ reliably from those for %s = %s (%s).",
                   r$moderator, r$level, r$moderator, r$reference, stat)
    }
  }
  paste(c(sprintf("Entered together in one meta-regression (k = %d), the moderators were jointly %s (F(%d, %s) = %s, %s) and accounted for %.0f%% of the heterogeneity in true effects (pseudo-R2).",
                  jt$k, if (jt$p < .05) "significant" else "not significant", jt$df_num, f2(jt$df_den),
                  f2(jt$F), fp(jt$p), 100 * jt$pseudo_R2),
          vapply(split(mm, seq_len(nrow(mm))), one, character(1)),
          "Each coefficient is the difference in g holding the other moderators constant; the intercept is the expected g for the reference levels (and the median year)."),
        collapse = " ")
}

# 3. Publication bias ------------------------------------------------------
s_pb <- if (is.null(pb) || is.null(o)) "(run 06_models.R to get PET-PEESE)" else {
  pet <- filter(pb, model == "PET"); peese <- filter(pb, model == "PEESE")
  rep <- if (pet$intercept_p < .05) peese else pet
  slope_text <- if (pet$slope_p >= .05) {
    "The precision slope was not significant, so smaller studies did not report systematically different effects (no evidence of small-study effects)."
  } else if (pet$slope > 0) {
    "The positive precision slope means that smaller studies reported larger effects, a pattern consistent with publication bias (or with smaller studies differing in design)."
  } else "The negative precision slope means that smaller studies reported smaller, not larger, effects, so there is no sign that selective publication inflated the pooled estimate."
  paste(sprintf("Following Stanley and Doucouliagos (2014), we regressed the effect sizes on a sample-size-based standard error (PET). The PET intercept, the effect expected in a study with infinite precision, was g = %s (%s).",
                f2(pet$intercept), fp(pet$intercept_p)),
        if (pet$intercept_p < .05)
          sprintf("Because it was significant, we report the PEESE estimate, which uses the variance instead and is less biased when a true effect exists: g = %s (%s).", f2(peese$intercept), fp(peese$intercept_p))
        else "Because it was not significant, the PET estimate is reported: after adjusting for small-study effects there is no reliable evidence of an effect.",
        slope_text,
        sprintf("The bias-adjusted estimate (g = %s) compares with the unadjusted pooled effect of g = %s.", f2(rep$intercept), f2(o$g)))
}

# 4. Sensitivity (step 07) ---------------------------------------------------
s_sens <- if (is.null(sens)) "(run 07_sensitivity.R to get the robustness sentence)" else {
  gv  <- function(pat) { x <- sens$g[grepl(pat, sens$check)]; if (length(x)) x[1] else NA }
  main <- gv("^main"); chk <- filter(sens, !grepl("^design|^main", check))   # subgroups are not robustness checks
  rng <- range(chk$g, na.rm = TRUE)
  two <- function(a, b) if (is.na(a)) NULL else sprintf("g = %s and %s", f2(a), f2(b))
  inf  <- filter(sens, grepl("^without influential", check))
  n_inf <- if (nrow(inf)) max(sens$papers, na.rm = TRUE) - inf$papers[1] else 0
  pieces <- c(if (!is.na(gv("^rho = 0.4"))) sprintf("assuming a within-study correlation of .4 or .8 instead of .6 (%s)", two(gv("^rho = 0.4"), gv("^rho = 0.8"))),
              if (n_inf > 0) sprintf("removing the %d influential paper%s flagged by Cook's distance (g = %s)", n_inf, if (n_inf > 1) "s" else "", f2(inf$g[1])),
              if (!is.na(gv("lowest g"))) sprintf("leaving out one paper at a time (g = %s to %s)", f2(gv("lowest g")), f2(gv("highest g"))),
              if (!is.na(gv("N > 100"))) sprintf("excluding samples above 100,000 (g = %s)", f2(gv("N > 100"))),
              if (!is.na(gv("r_prepost = 0.3"))) sprintf("imputing a pre-post correlation of .3 or .7 (%s)", two(gv("r_prepost = 0.3"), gv("r_prepost = 0.7"))))
  main_sig <- sens$ci_lb[grepl("^main", sens$check)][1] > 0
  robust <- max(abs(chk$g - main), na.rm = TRUE) < .10 &&
            all((chk$ci_lb > 0) == main_sig, na.rm = TRUE)          # same size (within .10) and same significance
  verdict <- if (robust) "The conclusion therefore does not depend on any single analytic choice or paper."
  else "Because at least one choice moves the estimate by .10 or more or changes its significance, report that check next to the main result and discuss it."
  paste0(sprintf("The pooled effect (g = %s) %s: it ranged from g = %s to g = %s when ", f2(main),
                 if (robust) "was robust" else "was sensitive to some analytic choices", f2(rng[1]), f2(rng[2])),
         paste(pieces, collapse = "; "), ". ", verdict)
}

guide <- c(
  "## How to read the numbers", "",
  "- **Search and screening counts (PRISMA 2020)**: report every database with its date and number of records, the duplicates removed, and at each stage how many records were excluded and why (Page et al., 2021). Readers use them to judge how complete the search was.",
  "- **Cohen's kappa**: agreement between the two coders on a categorical field, corrected for the agreement expected by chance (Cohen, 1960). Above .80 is almost perfect, .61 to .80 substantial (Landis & Koch, 1977). Raw agreement alone overstates reliability when one category dominates.",
  "- **ICC(2,1)**: agreement on numeric fields (sample sizes, means, test statistics), two-way model, absolute agreement, single coder. Above .90 is excellent, .75 to .90 good (Koo & Li, 2016). Empty when both coders entered identical values everywhere (no variation).",
  "- **Effect-size routes**: which formula produced each g. Within-subject effects are standardised by the average SD of the two measures so they are comparable with between-subject g (Morris & DeShon, 2002); their variance needs the pre-post correlation, imputed at .50 when not reported.",
  "- **Pooled g**: the estimated average true effect, in standard deviation units (Hedges' g corrects Cohen's d for small samples).",
  "- **95% CI (confidence interval)**: the uncertainty about that *average*. It shrinks as more studies are added, even if studies disagree.",
  "- **tau**: the standard deviation of the *true* effects across studies, in g units. It shows how much the effect really varies, after removing sampling error.",
  "- **95% PI (prediction interval)**: where the true effect of a *new* study or setting is expected to fall: roughly g +/- 2 x sqrt(tau^2 + SE^2) (Riley et al., 2011; IntHout et al., 2016).",
  "- **80% credibility interval**: g +/- 1.28 x tau, the middle 80% of the distribution of true effects, the Hunter-Schmidt convention common in management and marketing (Schmidt & Hunter, 2015). Unlike the PI it ignores the uncertainty about the mean.",
  "- **I2**: the share of the observed variance that reflects real differences rather than sampling error, split here by level. It is a proportion, not an amount: with large samples I2 is high even when tau is small, so report tau and the PI as well (Borenstein et al., 2017).",
  "- **Moderator coefficients (b)**: how much g changes for a level of a moderator compared with its reference level (or per unit of a continuous moderator), holding the others constant. Tests use cluster-robust (CR2) standard errors by paper.",
  "- **Sensitivity analyses**: the model refitted under other reasonable choices. The result is robust when the estimates stay close (within about .10) and keep the same significance.",
  "- **PET and PEESE**: regressions of g on a precision term. The intercept estimates the effect in a hypothetical study with infinite precision (no small-study effect); the slope tests whether smaller studies report different effects (Stanley & Doucouliagos, 2014).", "")

txt <- c(
  "# Results summary", "", guide,
  "## Example sentences for the paper (filled in from your results; edit to your study)", "",
  "**Literature search (Method).** ", s_search, "",
  "**Screening (Method).** ", s_prisma, "",
  "**Coding reliability (Method).** ", s_rel, "",
  "**Effect sizes (Method).** ", s_es, "",
  "**Overall effect.** ", s_overall, "",
  "**Moderators.** ", s_mods, "",
  "**Publication bias.** ", s_pb, "",
  "**Robustness.** ", s_sens, "",
  "## Tables", "",
  "### Search", "", md_table(slog), "", md_table(src), "",
  "### Screening (PRISMA counts)", "", md_table(prisma), "",
  "### Overall effect", "", md_table(o), "",
  "### Moderators (one model, CR2 tests)", "", md_table(mods), "",
  "### Publication bias (PET-PEESE, sample-size precision)", "", md_table(pb), "",
  "### Sensitivity analyses", "", md_table(sens), "",
  "### Coding", "", "Effect sizes by formula:", "", md_table(routes), "",
  "Inter-coder reliability:", "", md_table(rel))
dir.create("output", showWarnings = FALSE)
writeLines(txt, "output/results_summary.md")
writeLines(c(s_search, "", s_prisma, "", s_rel, "", s_es, "", s_overall, "", s_mods, "", s_pb, "", s_sens),
           "output/results_sentences.txt")
cat("Written: output/results_summary.md and output/results_sentences.txt\n")
