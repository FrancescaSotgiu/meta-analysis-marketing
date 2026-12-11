# 07_sensitivity.R : does the overall effect survive other reasonable choices?
# Input : data/processed/effect_sizes.csv, output/06_models.rds
# Output: output/07_sensitivity.csv (one row per check), output/07_cooks.png
library(dplyr); library(readr); library(metafor); library(clubSandwich); library(parallel)

cores  <- if (.Platform$OS.type == "windows") 1 else max(1, detectCores() - 1)
mega_n <- 1e5
dat <- read_csv("data/processed/effect_sizes.csv", show_col_types = FALSE) |>
  mutate(across(c(paper_id, study_id, es_id), as.character)) |>
  arrange(paper_id, study_id, es_id)
m   <- readRDS("output/06_models.rds"); che <- m$che; V <- m$V

# Refit the CHE model on any subset or with another rho; returns one table row
fit_row <- function(check, d, rho = 0.6) {
  if (n_distinct(d$paper_id) < 3) return(NULL)
  Vd <- vcalc(vi, cluster = study_id, obs = es_id, rho = rho, data = d, sparse = TRUE)
  f  <- rma.mv(yi, Vd, random = ~ 1 | paper_id / study_id / es_id, data = d, sparse = TRUE)
  p  <- predict(robust(f, cluster = paper_id, clubSandwich = TRUE))
  tibble(check = check, k = f$k, papers = n_distinct(d$paper_id),
         g = p$pred, ci_lb = p$ci.lb, ci_ub = p$ci.ub, pi_lb = p$pi.lb, pi_ub = p$pi.ub)
}
res <- list(fit_row("main model (rho = .6)", dat))

# 1. Assumed within-study correlation
for (r in c(0.4, 0.8)) res[[length(res) + 1]] <- fit_row(sprintf("rho = %.1f", r), dat, r)

# 2. Influence: Cook's distance per paper (slow with many effects: uses several cores)
cd <- cooks.distance(che, cluster = dat$paper_id,
                     parallel = if (cores > 1) "multicore" else "no", ncpus = cores)
png("output/07_cooks.png", width = 900, height = 600, res = 130)
plot(cd, type = "o", xlab = "Paper", ylab = "Cook's distance"); abline(h = 4 / length(cd), lty = 2)
dev.off()
influential <- names(cd)[cd > 4 / length(cd)]
cat(length(influential), "papers above 4/k:", paste(influential, collapse = ", "), "\n")
res[[length(res) + 1]] <- fit_row("without influential papers", filter(dat, !paper_id %in% influential))

# 3. Leave one paper out: range of the estimate
loo <- unlist(mclapply(unique(dat$paper_id), function(p) {
  keep <- dat$paper_id != p
  coef(rma.mv(yi, V[keep, keep], random = ~ 1 | paper_id / study_id / es_id,
              data = dat[keep, ], sparse = TRUE))
}, mc.cores = cores))
cat(sprintf("Leave-one-paper-out: g from %.3f to %.3f\n", min(loo), max(loo)))

# 4. Subgroups by design, and without very large samples
for (dsg in unique(dat$design))
  res[[length(res) + 1]] <- fit_row(paste("design =", dsg), filter(dat, design == dsg))
res[[length(res) + 1]] <- fit_row(paste("without N >", format(mega_n, big.mark = ",", scientific = FALSE)),
                                 filter(dat, N <= mega_n))

# 5. Imputed pre-post correlation for within-subject effects (r = .3 and .7 instead of .5)
if ("r_imputed" %in% names(dat) && any(dat$r_imputed %in% TRUE)) {
  for (r_try in c(0.3, 0.7)) {          # the within-subject variance is proportional to (1 - r)
    d2 <- mutate(dat, vi = if_else(r_imputed %in% TRUE, vi * (1 - r_try) / (1 - 0.5), vi))
    res[[length(res) + 1]] <- fit_row(sprintf("imputed r_prepost = %.1f", r_try), d2)
  }
}

sens <- bind_rows(res,
                  tibble(check = c("leave one paper out: lowest g", "leave one paper out: highest g"),
                         g = c(min(loo), max(loo)))) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))
write_csv(sens, "output/07_sensitivity.csv")
print(sens, n = Inf)
