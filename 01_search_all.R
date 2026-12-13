# 01_search_all.R : build the query, count the hits, then download and log
#
# IF THE DOWNLOAD DOES NOT WORK -------------------------------------------
# Batch downloading through the APIs is getting harder: publishers restrict it more and
# more, and it depends on your institution's subscription, the VPN and tokens. The hit
# counts (download_now <- FALSE) still give you a fast idea of how many papers each set of
# keywords finds. Then export the records by hand, the old-fashioned way, into data/raw/search/:
#   Scopus: Advanced search > paste the Scopus query this script prints > select all >
#           Export > CSV (tick Abstract) > save as scopus_export.csv (up to 20,000 records)
#   Web of Science: Advanced search > paste the printed query > Export > Tab delimited file,
#           Full Record, records 1-1000 > wos_savedrecs_1.txt; 1001-2000 > wos_savedrecs_2.txt, ...
#   Any other database: export as RIS > <source>_export.ris (e.g. ebsco_export.ris)
# 02_deduplicate.R reads these files automatically, alone or together with API downloads.
# Write down the date and the number of hits of each manual search: they go in the paper.
library(httr2); library(dplyr); library(purrr); library(readr)

# PART 1 · Keywords and limits ------------------------------------------
concept_blocks <- list(
  influencer = c('"virtual influencer*"', '"CGI influencer*"', '"AI influencer*"', '"digital human*"'),
  outcome    = c('"brand attitude*"', '"purchase intention*"', '"credibility"', '"engagement"')
)
year_from <- 2015
year_to   <- 2026

# Journal restriction (example only: the code searches all journals,
# dissertations and other sources when this is FALSE, the recommended setting)
restrict_to_journals <- FALSE
journals <- c("Journal of Marketing", "Journal of Marketing Research", "Journal of Consumer Research")

# Download switch. First run: leave FALSE, the script only counts the hits.
# Check the counts (refine the keywords if needed), then set TRUE and run again.
download_now <- FALSE

# PART 2 · API keys: read from ~/.Renviron, never typed in the script -----
# Your keys live in a small text file, ~/.Renviron, never in this script.
# Set it up once, in the R console (replace the x's by your key: no quotes around
# the key, no full stop at the end):
#   cat("\nSCOPUS_API_KEY=xxxxxxxxxxxxxxxx\n", file = "~/.Renviron", append = TRUE)
#   cat("\nWOS_STARTER_KEY=xxxxxxxxxxxxxxxx\n", file = "~/.Renviron", append = TRUE)   # only if you have one
# To look at the file or fix a typo:  file.edit("~/.Renviron")   (one KEY=value per line, then save)
# No restart needed: the next line re-reads the file every time the script runs.
if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")

# Sys.getenv() takes the NAME of the setting, not the key: keep these lines exactly as they are
scopus_key  <- Sys.getenv("SCOPUS_API_KEY")      # <- the NAME, keep as is
scopus_inst <- Sys.getenv("SCOPUS_INST_TOKEN")   # optional institutional token, if Elsevier gave you one
wos_key     <- Sys.getenv("WOS_STARTER_KEY")     # <- the NAME, keep as is

if (scopus_key == "")
  stop("No Scopus key found in ~/.Renviron. In the R console run:\n",
       '  cat("\\nSCOPUS_API_KEY=your-key\\n", file = "~/.Renviron", append = TRUE)\n',
       "with your own key in place of your-key (no quotes around it, no full stop), then run this script again.\n",
       'Check or fix the file with:  file.edit("~/.Renviron")', call. = FALSE)
use_wos <- wos_key != ""
if (!use_wos) message("No WOS_STARTER_KEY in ~/.Renviron: skipping Web of Science, searching Scopus only.")
`%||%` <- function(a, b) if (is.null(a)) b else a   # built into R from 4.4 only

# Build the queries: OR within a block, AND between blocks
block    <- function(terms) paste0("(", paste(terms, collapse = " OR "), ")")
core     <- paste(map_chr(concept_blocks, block), collapse = " AND ")
q_scopus <- sprintf("TITLE-ABS-KEY(%s) AND PUBYEAR > %d AND PUBYEAR < %d", core, year_from - 1, year_to + 1)
q_wos    <- sprintf("TS=(%s) AND PY=(%d-%d)", core, year_from, year_to)
if (restrict_to_journals) {
  q_scopus <- paste0(q_scopus, " AND (", paste0('EXACTSRCTITLE("', journals, '")', collapse = " OR "), ")")
  q_wos    <- paste0(q_wos, " AND SO=(", paste0('"', journals, '"', collapse = " OR "), ")")
}
cat("Scopus query:\n", q_scopus, "\n\nWeb of Science query:\n", q_wos, "\n\n")

scopus_req <- function(...) request("https://api.elsevier.com/content/search/scopus") |>
  req_headers(`X-ELS-APIKey` = scopus_key, Accept = "application/json",
              `X-ELS-Insttoken` = if (scopus_inst != "") scopus_inst else NULL) |>
  req_url_query(query = q_scopus, ...)
wos_req <- function(...) request("https://api.clarivate.com/apis/wos-starter/v1/documents") |>
  req_headers(`X-ApiKey` = wos_key) |>
  req_url_query(q = q_wos, db = "WOS", ...)

# PART 3a · Count the hits first: one request per database ----------------
# HTTP 401 or 403 from Scopus: the key is wrong, or you are off campus. Scopus only
# accepts the key from the university network: connect to the VU VPN and run again
# (or ask Elsevier for an institutional token, SCOPUS_INST_TOKEN above).
n_scopus <- tryCatch(
  scopus_req(count = 1) |> req_perform() |> resp_body_json() |>
    pluck("search-results", "opensearch:totalResults") |> as.integer(),
  httr2_http_401 = function(e) stop("Scopus refused the key (HTTP 401). Off campus? Connect to the VU VPN. ",
                                    "Otherwise check SCOPUS_API_KEY in ~/.Renviron.", call. = FALSE),
  httr2_http_403 = function(e) stop("Scopus refused access (HTTP 403): usually off campus. ",
                                    "Connect to the VU VPN and run again. Still refused? Count and ",
                                    "export on the Scopus website instead (see the top of this script).", call. = FALSE))
n_wos <- if (use_wos) tryCatch(
  wos_req(limit = 1, page = 1) |> req_perform() |> resp_body_json() |> pluck("metadata", "total"),
  httr2_http_401 = function(e) stop("Web of Science refused the key (HTTP 401): check WOS_STARTER_KEY ",
                                    "in ~/.Renviron (the key, not the API address).", call. = FALSE)) else 0
cat("Hits:     Scopus", n_scopus, "| Web of Science", if (use_wos) n_wos else "skipped", "\n")
cat("Requests: Scopus", ceiling(n_scopus / 25), "(of 20,000 a week) |",
    "Web of Science", ceiling(n_wos / 50), "(of 50 a day on the free plan)\n")

# PART 3b · Download -------------------------------------------------------
if (!download_now) {
  message("Counts only (download_now = FALSE). Happy with the hits? Set download_now <- TRUE ",
          "in PART 1 and run the script again to download the records. If the download does not ",
          "work, export by hand from the Scopus / Web of Science websites (see the top of this script).")
} else {
  # The COMPLETE view (abstracts, all authors) needs the university network or an institutional
  # token. Without it Scopus answers 401/403: fall back to the STANDARD view (no abstracts).
  scopus_view <- tryCatch({ scopus_req(view = "COMPLETE", count = 1) |> req_perform(); "COMPLETE" },
                          httr2_http_401 = function(e) "STANDARD",
                          httr2_http_403 = function(e) "STANDARD")
  if (scopus_view == "STANDARD")
    message("Scopus does not give full records (abstracts) on this network: downloading the STANDARD view ",
            "(titles, DOIs, journals, years, first author; no abstracts). For abstracts, connect to the ",
            "VU VPN and run the script again.")
  # Page through the results with start = 0, 25, 50, ... (offset paging). This works with any
  # key; the faster cursor paging needs a subscriber entitlement and gives HTTP 403 without one.
  # Offset paging stops at 5,000 records per query: split larger searches, e.g. by year.
  get_scopus <- function() {
    n_get <- min(n_scopus, 5000)
    if (n_scopus > 5000) message("Scopus returns at most 5,000 records per query this way: ",
                                 "split the search (e.g. by year range) to get all ", n_scopus, ".")
    out <- list()
    for (start in seq(0, n_get - 1, by = 25)) {
      sr <- tryCatch(
        scopus_req(view = scopus_view, count = 25, start = start) |>
          req_throttle(rate = 5) |> req_perform() |> resp_body_json() |> pluck("search-results"),
        httr2_http_403 = function(e) stop("Scopus refused the download (HTTP 403) after ", length(out),
                                          " records. Connect to the VU VPN and run again, or export by hand ",
                                          "from the Scopus website (see the top of this script).", call. = FALSE))
      if (length(sr$entry) == 0 || !is.null(sr$entry[[1]]$error)) break
      out <- c(out, sr$entry)
      if (start %% 250 == 0) message("Scopus: ", length(out), " of ", n_get, " records")
    }
    map_dfr(out, \(e) tibble(
      source = "scopus", title = e$`dc:title` %||% NA, doi = e$`prism:doi` %||% NA,
      year = substr(e$`prism:coverDate` %||% NA, 1, 4), journal = e$`prism:publicationName` %||% NA,
      abstract = e$`dc:description` %||% NA,               # NA in the STANDARD view
      authors = if (length(e$author)) paste(map_chr(e$author, \(a) a$authname %||% ""), collapse = "; ")
                else e$`dc:creator` %||% NA))                # STANDARD view: first author only
  }
  get_wos <- function() {
    map_dfr(seq_len(ceiling(n_wos / 50)), \(p) {
      hits <- wos_req(limit = 50, page = p) |> req_throttle(rate = 1) |>
        req_perform() |> resp_body_json() |> pluck("hits")
      map_dfr(hits, \(h) tibble(
        source = "wos", title = h$title %||% NA, doi = h$identifiers$doi %||% NA,
        year = as.character(h$source$publishYear %||% NA), journal = h$source$sourceTitle %||% NA,
        abstract = NA_character_,   # the Starter API returns no abstracts
        authors = paste(map_chr(h$names$authors %||% list(), \(a) a$displayName %||% ""), collapse = "; ")))
    })
  }

  dir.create("data/raw/search", recursive = TRUE, showWarnings = FALSE)
  dir.create("logs", showWarnings = FALSE)
  scopus <- get_scopus()
  write_csv(scopus, "data/raw/search/scopus_api.csv")
  wos <- if (use_wos) get_wos() else tibble()
  if (use_wos) write_csv(wos, "data/raw/search/wos_api.csv")

  # Log every query with its date and counts: this is the table for the paper
  log <- tibble(date = as.character(Sys.Date()), database = c("Scopus", "Web of Science"),
                query = c(q_scopus, q_wos), hits = c(n_scopus, n_wos),
                downloaded = c(nrow(scopus), nrow(wos)))
  if (!use_wos) log <- log[1, ]
  write_csv(log, "logs/search_log.csv", append = file.exists("logs/search_log.csv"))
}
