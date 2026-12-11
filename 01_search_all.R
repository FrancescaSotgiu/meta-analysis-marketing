# 01_search_all.R : build the query, count the hits, then download and log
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

# PART 2 · API keys: read from ~/.Renviron, never typed in the script -----
scopus_key <- Sys.getenv("SCOPUS_API_KEY")   # dev.elsevier.com, institutional network
wos_key    <- Sys.getenv("WOS_STARTER_KEY")  # developer.clarivate.com, via your library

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
  req_headers(`X-ELS-APIKey` = scopus_key, Accept = "application/json") |>
  req_url_query(query = q_scopus, ...)
wos_req <- function(...) request("https://api.clarivate.com/apis/wos-starter/v1/documents") |>
  req_headers(`X-ApiKey` = wos_key) |>
  req_url_query(q = q_wos, db = "WOS", ...)

# PART 3a · Count the hits first: one request per database ----------------
n_scopus <- scopus_req(count = 1) |> req_perform() |> resp_body_json() |>
  pluck("search-results", "opensearch:totalResults") |> as.integer()
n_wos    <- wos_req(limit = 1, page = 1) |> req_perform() |> resp_body_json() |>
  pluck("metadata", "total")
cat("Hits:     Scopus", n_scopus, "| Web of Science", n_wos, "\n")
cat("Requests: Scopus", ceiling(n_scopus / 25), "(of 20,000 a week) |",
    "Web of Science", ceiling(n_wos / 50), "(of 50 a day on the free plan)\n")
if (interactive() && !isTRUE(askYesNo("Download these records now?")))
  stop("Stopped before downloading: refine the keywords in PART 1 and run again.")

# PART 3b · Download -------------------------------------------------------
get_scopus <- function() {
  out <- list(); cursor <- "*"
  repeat {
    sr <- scopus_req(view = "COMPLETE", count = 25, cursor = cursor) |>
      req_throttle(rate = 5) |> req_perform() |> resp_body_json() |> pluck("search-results")
    if (length(sr$entry) == 0 || !is.null(sr$entry[[1]]$error)) break
    out <- c(out, sr$entry)
    nxt <- sr$cursor$`@next`
    if (is.null(nxt) || nxt == cursor || length(out) >= n_scopus) break
    cursor <- nxt
  }
  map_dfr(out, \(e) tibble(
    source = "scopus", title = e$`dc:title` %||% NA, doi = e$`prism:doi` %||% NA,
    year = substr(e$`prism:coverDate` %||% NA, 1, 4), journal = e$`prism:publicationName` %||% NA,
    abstract = e$`dc:description` %||% NA,
    authors = paste(map_chr(e$author %||% list(), \(a) a$authname %||% ""), collapse = "; ")))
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
scopus <- get_scopus(); wos <- get_wos()
write_csv(scopus, "data/raw/search/scopus_api.csv")
write_csv(wos,    "data/raw/search/wos_api.csv")

# Log every query with its date and counts: this is the table for the paper
log <- tibble(date = as.character(Sys.Date()), database = c("Scopus", "Web of Science"),
              query = c(q_scopus, q_wos), hits = c(n_scopus, n_wos),
              downloaded = c(nrow(scopus), nrow(wos)))
write_csv(log, "logs/search_log.csv", append = file.exists("logs/search_log.csv"))
