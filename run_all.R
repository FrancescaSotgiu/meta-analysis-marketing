# run_all.R : run the pipeline in order, from the project folder
#   Rscript run_all.R             every step
#   Rscript run_all.R --from 05   resume at step 05
#   Rscript run_all.R --only 06   run one step
steps <- c("01_search_all.R", "02_deduplicate.R", "03_prisma_diagram.R", "04_extract.R",
           "04b_reliability.R", "05_effect_sizes.R", "06_models.R", "07_sensitivity.R",
           "08_report.R")
id   <- sub("_.*", "", steps)                     # "01", ..., "04b", ...
args <- commandArgs(trailingOnly = TRUE)
if ("--from" %in% args) steps <- steps[id >= args[which(args == "--from") + 1]]
if ("--only" %in% args) steps <- steps[id == args[which(args == "--only") + 1]]

dir.create("logs", showWarnings = FALSE)
for (s in steps) {
  # Steps 01 and 04b need inputs you create by hand (API keys, a second coder's sheet)
  if (!file.exists(s)) { message("Skipping ", s, ": file not found"); next }
  if (s == "04b_reliability.R" && !file.exists("data/coding/coding_sheet_coder2.csv")) {
    message("Skipping 04b: no second coder sheet yet"); next
  }
  message("\n==== ", s, " ====")
  t0 <- Sys.time()
  source(s, echo = FALSE, local = new.env())     # each script runs in a clean environment
  message(sprintf("%s done in %.0f s", s, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
writeLines(capture.output(sessionInfo()), "logs/session_info.txt")   # package versions, for the appendix
