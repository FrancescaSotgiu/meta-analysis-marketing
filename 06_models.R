# 06_models.R : overall effect, heterogeneity, moderators and publication bias
# Input : data/processed/effect_sizes.csv (from 05_effect_sizes.R)
# Output: output/06_overall.csv, output/06_moderators.csv, output/06_pub_bias.csv,
#         output/forest_by_paper.png, output/funnel.png, output/06_models.rds
library(dplyr); library(readr); library(metafor); library(clubSandwich)

rho        <- 0.6                       # assumed within-study correlation (varied in Step 7)
moderators <- c("design", "pub_status", "year")   # edit: your coded moderators
mega_n     <- 1e5                       # effects with N above this are left out of the funnel plot

dat <- read_csv("data/processed/effect_sizes.csv", show_col_types = FALSE) |>
  mutate(across(c(paper_id, study_id, es_id), as.character),
         across(any_of("year"), ~ .x - median(.x, na.rm = TRUE))) |>   # centred: intercept = typical year
  arrange(paper_id, study_id, es_id)
cat(nrow(dat), "effects,", n_distinct(dat$study_id), "studies,", n_distinct(dat$paper_id), "papers\n")
dir.create("output", showWarnings = FALSE)

# 1. CHE model: effects in studies in papers, CR2 standard errors by paper -----
V <- vcalc(vi, cluster = study_id, obs = es_id, rho = rho, data = dat, sparse = TRUE)
che <- rma.mv(yi, V, random = ~ 1 | paper_id / study_id / es_id,
              data = dat, method = "REML", sparse = TRUE)
che_rob <- robust(che, cluster = paper_id, clubSandwich = TRUE)
pred <- predict(che_rob)

# Is the effect level needed? (likelihood-ratio test)
che_2l <- rma.mv(yi, V, random = ~ 1 | paper_id / study_id, data = dat, sparse = TRUE)
lrt <- anova(che, che_2l)

# Multilevel I-squared (share of variance at each level)
W <- solve(V); X <- model.matrix(che)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
I2 <- 100 * che$sigma2 / (sum(che$sigma2) + (che$k - che$p) / sum(diag(P)))

overall <- tibble(k = che$k, studies = n_distinct(dat$study_id), papers = n_distinct(dat$paper_id),
                  g = pred$pred, ci_lb = pred$ci.lb, ci_ub = pred$ci.ub,
                  pi_lb = pred$pi.lb, pi_ub = pred$pi.ub,
                  tau_total = sqrt(sum(che$sigma2)),
                  I2_paper = I2[1], I2_study = I2[2], I2_effect = I2[3],
                  lrt_effect_level_p = lrt$pval)
write_csv(mutate(overall, across(where(is.numeric), ~ round(.x, 3))), "output/06_overall.csv")
print(overall)

# 2. Forest plot: one line per paper (effects aggregated within paper, for display only)
agg <- aggregate(escalc(yi = yi, vi = vi, data = dat), cluster = paper_id, rho = rho)
png("output/forest_by_paper.png", width = 1000, height = 300 + 18 * nrow(agg), res = 130)
forest(agg$yi, agg$vi, slab = agg$paper_id, xlab = "Hedges' g", header = c("Paper", "g [95% CI]"))
dev.off()

# 3. Meta-regression: all moderators in one model, robust tests ------------
mods_formula <- as.formula(paste("~", paste(moderators, collapse = " + ")))
dat_m <- filter(dat, if_all(all_of(moderators), ~ !is.na(.x)))
V_m <- vcalc(vi, cluster = study_id, obs = es_id, rho = rho, data = dat_m, sparse = TRUE)
m_mod  <- rma.mv(yi, V_m, mods = mods_formula, random = ~ 1 | paper_id / study_id / es_id,
                 data = dat_m, method = "REML", sparse = TRUE)
m_null <- rma.mv(yi, V_m, random = ~ 1 | paper_id / study_id / es_id,
                 data = dat_m, method = "REML", sparse = TRUE)       # same rows as m_mod
coefs <- coef_test(m_mod, vcov = "CR2", cluster = dat_m$paper_id)
joint <- Wald_test(m_mod, constraints = constrain_zero(2:length(coef(m_mod))),
                   vcov = "CR2", cluster = dat_m$paper_id)
pseudo_R2 <- max(0, 1 - sum(m_mod$sigma2) / sum(m_null$sigma2))
write_csv(tibble(term = coefs$Coef, b = coefs$beta, se = coefs$SE, df = coefs$df_Satt,
                 p = coefs$p_Satt) |> mutate(across(where(is.numeric), ~ round(.x, 4))),
          "output/06_moderators.csv")
cat(sprintf("Moderators: joint F = %.2f, p = %.3f, pseudo-R2 = %.1f%%, k = %d\n",
            joint$Fstat, joint$p_val, 100 * pseudo_R2, m_mod$k))

# 4. Publication bias: PET-PEESE with a sample-size precision term ----------
dat <- dat |>
  mutate(v0 = case_when(design == "within" ~ 2 * (1 - coalesce(r_prepost, 0.5)) / N,
                        !is.na(n1) & !is.na(n2) ~ 1 / n1 + 1 / n2,
                        TRUE ~ 4 / N),
         se0 = sqrt(v0))
pet   <- rma.mv(yi, V, mods = ~ se0, random = ~ 1 | paper_id / study_id / es_id,
                data = dat, sparse = TRUE)
peese <- rma.mv(yi, V, mods = ~ v0,  random = ~ 1 | paper_id / study_id / es_id,
                data = dat, sparse = TRUE)
pet_t   <- coef_test(pet,   vcov = "CR2", cluster = dat$paper_id)
peese_t <- coef_test(peese, vcov = "CR2", cluster = dat$paper_id)
use_peese <- pet_t$p_Satt[1] < .05            # conditional rule (Stanley & Doucouliagos, 2014)
pub_bias <- tibble(
  model = c("PET", "PEESE"), intercept = c(pet_t$beta[1], peese_t$beta[1]),
  intercept_p = c(pet_t$p_Satt[1], peese_t$p_Satt[1]),
  slope = c(pet_t$beta[2], peese_t$beta[2]), slope_p = c(pet_t$p_Satt[2], peese_t$p_Satt[2]),
  reported = c(!use_peese, use_peese))
write_csv(mutate(pub_bias, across(where(is.numeric), ~ round(.x, 4))), "output/06_pub_bias.csv")
print(pub_bias)

png("output/funnel.png", width = 900, height = 700, res = 130)
funnel(rma(yi, vi, data = filter(dat, N <= mega_n)), yaxis = "seinv", xlab = "Hedges' g")
dev.off()

saveRDS(list(che = che, che_rob = che_rob, m_mod = m_mod, pet = pet, peese = peese, V = V),
        "output/06_models.rds")
