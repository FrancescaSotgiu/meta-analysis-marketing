# example/make_example_data.R : simulated inputs so the pipeline runs without API keys
# Run from the repository folder:  Rscript example/make_example_data.R
# then:                            Rscript run_all.R --from 02
# Safety: never overwrite a real project. data/EXAMPLE_DATA.txt marks example data.
if (file.exists("data/raw/search/scopus_api.csv") && !file.exists("data/EXAMPLE_DATA.txt"))
  stop("data/raw/search already holds your own search results: not overwriting them. ",
       "Run the example in a fresh copy of the repository instead.", call. = FALSE)
set.seed(2026)
dir.create("data/raw/search", recursive = TRUE, showWarnings = FALSE)
dir.create("data/raw/zotero", recursive = TRUE, showWarnings = FALSE)
dir.create("data/coding", recursive = TRUE, showWarnings = FALSE)
dir.create("logs", showWarnings = FALSE)
writeLines("This data/ folder holds the simulated example (example/make_example_data.R).", "data/EXAMPLE_DATA.txt")

# Step 02 input: what 01_search_all.R would have downloaded (with deliberate duplicates)
titles <- sprintf("Simulated study %03d on consumer responses to automated agents", 1:300)
dois   <- ifelse(runif(300) < .7, sprintf("10.9999/sim.%03d", 1:300), NA)
mk <- function(src, idx, upper = FALSE) data.frame(
  source = src, title = if (upper) toupper(titles[idx]) else titles[idx], doi = dois[idx],
  year = sample(2012:2025, length(idx), TRUE), journal = "Simulated Journal",
  abstract = "", authors = "Author, A.")
write.csv(mk("scopus", 1:220), "data/raw/search/scopus_api.csv", row.names = FALSE, na = "")
write.csv(mk("wos", 120:300, upper = TRUE), "data/raw/search/wos_api.csv", row.names = FALSE, na = "")

# Step 03 input: the Zotero export after screening, with decision tags
n <- 300
tags <- ifelse(runif(n) < .75, "TA_excl", "TA_incl")
inc <- which(tags == "TA_incl"); nopdf <- sample(inc, 3)
tags[nopdf] <- paste(tags[nopdf], "no_pdf", sep = "; ")
rest <- setdiff(inc, nopdf)
tags[rest] <- paste(tags[rest], sample(c("FT_incl", "FT_excl_design", "FT_excl_no_stats",
                    "FT_excl_construct"), length(rest), TRUE, prob = c(.6, .2, .1, .1)), sep = "; ")
write.csv(data.frame(Key = sprintf("K%04d", 1:n), `Item Type` = "journalArticle",
                     `Publication Year` = sample(2012:2025, n, TRUE), Author = "Author, A.",
                     Title = titles, `Publication Title` = "Simulated Journal", DOI = dois,
                     Volume = NA, Issue = NA, Pages = NA, `File Attachments` = NA,
                     `Manual Tags` = tags, check.names = FALSE),
          "data/raw/zotero/zotero_export.csv", row.names = FALSE, na = "")

# Step 05 input: a completed coding sheet, simulated from known values
# true g = 0.30 between-subject, +0.30 for within-subject designs; tau(paper) = .20, tau(study) = .10
rows <- list(); id <- 0
for (p in 1:30) {
  up <- rnorm(1, 0, .2); yr <- sample(2012:2025, 1); ps <- sample(c("journal", "thesis"), 1, prob = c(.8, .2))
  for (s in 1:sample(1:3, 1)) {
    des <- sample(c("between", "within"), 1, prob = c(.75, .25)); N <- sample(c(80, 120, 200, 400), 1)
    us <- rnorm(1, 0, .1)
    for (e in 1:sample(1:3, 1)) {
      id <- id + 1; g <- .30 + up + us + rnorm(1, 0, .1) + ifelse(des == "within", .30, 0)
      r <- list(paper_id = sprintf("P%03d", p), study_id = sprintf("P%03d_S%d", p, s),
                es_id = sprintf("E%03d", id), design = des,
                iv_label = sample(c("CP-I", "CP-II", "MP-I", "MP-II"), 1), dv_label = "trust",
                year = yr, pub_status = ps, N = N)
      if (des == "within") { r$m1 <- 5 + g; r$sd1 <- 1; r$m2 <- 5; r$sd2 <- 1 } else {
        k <- sample(1:3, 1); n1 <- N / 2
        if (k == 1) { r$n1 <- n1; r$n2 <- n1; r$m1 <- 5 + g; r$sd1 <- 1; r$m2 <- 5; r$sd2 <- 1 }
        if (k == 2) r$t_stat <- round(g / sqrt(2 / n1), 2)
        if (k == 3) { r$F_stat <- round((g / sqrt(2 / n1))^2, 2); r$direction <- sign(g) }
      }
      rows[[id]] <- as.data.frame(r)
    }
  }
}
sheet <- do.call(rbind, lapply(rows, function(x) {
  all <- c("paper_id", "study_id", "es_id", "design", "iv_label", "dv_label", "year", "pub_status",
           "N", "n1", "n2", "m1", "sd1", "m2", "sd2", "t_stat", "F_stat", "direction")
  x[setdiff(all, names(x))] <- NA; x[all] }))
write.csv(sheet, "data/coding/coding_sheet_completed.csv", row.names = FALSE, na = "")

# Step 04b input: two coders on the first 40 effects, with a few disagreements
c2 <- sheet[1:40, ]; c2$iv_label[c(3, 9, 17)] <- c("CP-II", "MP-I", "MP-II"); c2$N[5] <- c2$N[5] + 1
write.csv(sheet[1:40, ], "data/coding/coding_sheet_coder1.csv", row.names = FALSE, na = "")
write.csv(c2, "data/coding/coding_sheet_coder2.csv", row.names = FALSE, na = "")
cat("Example data written. Now run: Rscript run_all.R --from 02\n")
