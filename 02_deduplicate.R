# 02_deduplicate.R : combine all sources, remove duplicates, write RIS for Zotero
library(dplyr); library(purrr); library(readr); library(stringr)

dir <- "data/raw/search"
std <- function(d, src) tibble(source = src, title = d$title, doi = d$doi, year = as.character(d$year),
                               journal = d$journal, abstract = d$abstract, authors = d$authors)

# 1. API downloads from 01_search_all.R
api <- map_dfr(list.files(dir, "_api\\.csv$", full.names = TRUE), read_csv, col_types = cols(.default = "c"))

# 2. Website exports, if you used them instead of the APIs
sc_web <- map_dfr(list.files(dir, "^scopus_export.*\\.csv$", full.names = TRUE), \(f) {
  d <- read_csv(f, col_types = cols(.default = "c"))
  std(list(title = d$Title, doi = d$DOI, year = d$Year, journal = d$`Source title`,
           abstract = d$Abstract, authors = d$Authors), "scopus")
})
wos_web <- map_dfr(list.files(dir, "^wos_savedrecs.*\\.txt$", full.names = TRUE), \(f) {
  d <- read_tsv(f, col_types = cols(.default = "c"), quote = "")
  std(list(title = d$TI, doi = d$DI, year = d$PY, journal = d$SO, abstract = d$AB, authors = d$AU), "wos")
})

# 3. Any other source saved as <source>_export.ris (SSRN, PsycInfo, citation chasing, ...)
read_ris <- function(f) {
  x   <- readLines(f, warn = FALSE, encoding = "UTF-8")
  rec <- cumsum(grepl("^TY  -", x))
  tag <- substr(x, 1, 2); val <- trimws(substring(x, 7))
  keep <- rec > 0
  map_dfr(split(seq_along(x)[keep], rec[keep]), \(i) {
    g <- function(t) { v <- val[i][tag[i] %in% t]; if (length(v)) v else NA_character_ }
    tibble(title = g(c("TI", "T1"))[1], doi = g("DO")[1], year = substr(g(c("PY", "Y1"))[1], 1, 4),
           journal = g(c("JO", "T2", "JF"))[1], abstract = g(c("AB", "N2"))[1],
           authors = paste(na.omit(g(c("AU", "A1"))), collapse = "; "))
  })
}
ris_files <- list.files(dir, "_export\\.ris$", full.names = TRUE)
other <- map_dfr(ris_files, \(f) mutate(read_ris(f), source = sub("_export\\.ris$", "", basename(f))))

recs <- bind_rows(api, sc_web, wos_web, other)
if (nrow(recs) == 0 || !"title" %in% names(recs))
  stop("No search results found in data/raw/search. Run 01_search_all.R with download_now <- TRUE ",
       "first, or put website exports there (scopus_export*.csv, wos_savedrecs*.txt, *_export.ris).",
       call. = FALSE)

norm_title <- function(x) x |> str_to_lower() |> str_replace_all("[^a-z0-9 ]", " ") |> str_squish()
recs <- recs |>
  mutate(doi   = str_to_lower(str_remove(doi, "^https?://(dx\\.)?doi\\.org/")),
         doi   = na_if(str_trim(doi), ""),
         title_key = norm_title(title)) |>
  filter(!is.na(title_key), title_key != "")

# Pass 1: same DOI. Pass 2: same normalised title (catches records without a DOI)
merge_groups <- function(d, key) d |>
  group_by(.data[[key]]) |>
  summarise(across(c(title, doi, year, journal, abstract, authors), ~ first(na.omit(.x))),
            sources = paste(sort(unique(unlist(str_split(sources, "; ")))), collapse = "; "),
            n_merged = sum(n_merged), title_key = first(title_key), .groups = "drop")
step1 <- recs |> mutate(sources = source, n_merged = 1L,
                        doi_key = coalesce(doi, paste0("no-doi-", row_number()))) |>
  merge_groups("doi_key")
unique_recs <- merge_groups(step1, "title_key")

cat("Records in:", nrow(recs), "| unique:", nrow(unique_recs),
    "| duplicates removed:", nrow(recs) - nrow(unique_recs), "\n")
per_source <- count(recs, source, name = "records")
print(per_source)
dir.create("logs", showWarnings = FALSE)
write_csv(per_source, "logs/records_per_source.csv")   # used by 03_prisma_diagram.R
write_csv(tibble(records_in = nrow(recs), unique = nrow(unique_recs)), "logs/dedup_counts.csv")

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
write_csv(unique_recs, "data/processed/unique_records.csv")
write_csv(filter(unique_recs, n_merged > 1), "data/processed/merged_groups_to_check.csv")

# RIS file for Zotero (File > Import)
ris <- function(tag, x) ifelse(is.na(x) | x == "", "", paste0(tag, "  - ", x, "\n"))
au  <- function(x) ifelse(is.na(x) | x == "", "",
                          paste0("AU  - ", str_replace_all(x, "; ", "\nAU  - "), "\n"))
txt <- paste0("TY  - JOUR\n", ris("TI", unique_recs$title), au(unique_recs$authors),
              ris("PY", unique_recs$year), ris("JO", unique_recs$journal),
              ris("DO", unique_recs$doi), ris("AB", unique_recs$abstract),
              ris("N1", paste("Sources:", unique_recs$sources)), "ER  - \n")
writeLines(txt, "data/processed/search_results.ris")

# Next: a MANUAL step in Zotero before 03_prisma_diagram.R (see the top of that script)
message("\nNEXT (manual step, in Zotero):\n",
        "  1. File > Import... > data/processed/search_results.ris\n",
        "  2. Screen with the tags TA_incl / TA_excl, then FT_incl / FT_excl_design /\n",
        "     FT_excl_no_stats / FT_excl_construct, and no_pdf (course page, Section 3)\n",
        "  3. Export the collection as CSV to data/raw/zotero/zotero_export.csv\n",
        "  4. Run 03_prisma_diagram.R")
