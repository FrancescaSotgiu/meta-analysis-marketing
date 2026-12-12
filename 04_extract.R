# 04_extract.R : prepare coding. Study identifiers + where the statistics are
# Input : data/raw/zotero/zotero_export.csv (Zotero > Export Collection > CSV,
#         with "Export Files" ticked, so the File Attachments column holds the PDF paths)
# Output: data/coding/study_identifiers.csv  one row per included paper
#         data/coding/extracted_stats.csv    candidate statistics, by paper and page
#         data/coding/coding_sheet.csv       template for the coders, identifiers pre-filled
library(dplyr); library(readr); library(stringr); library(purrr)
library(pdftools)   # install.packages("pdftools")
library(httr2)      # only for the optional DOI lookup in PART 2

# PART 1. Study identifiers from the Zotero export -------------------------
if (!file.exists("data/raw/zotero/zotero_export.csv"))
  stop("Step 04 needs your screening results first (a manual step):\n",
       "  1. Zotero: File > Import... and choose data/processed/search_results.ris (from step 02).\n",
       "  2. Screen every record with the tags on the course page (TA_incl / TA_excl, then\n",
       "     FT_incl / FT_excl_design / FT_excl_no_stats / FT_excl_construct, no_pdf).\n",
       "  3. Right-click the collection > Export Collection..., format CSV (tick 'Export Files'), and save it as\n",
       "     data/raw/zotero/zotero_export.csv. Then run this script again.", call. = FALSE)
zot <- read_csv("data/raw/zotero/zotero_export.csv", col_types = cols(.default = "c"))

included <- zot |>
  filter(str_detect(coalesce(`Manual Tags`, ""), "\\bFT_incl\\b")) |>   # tag from Step 3
  transmute(
    zotero_key = Key,
    authors    = Author,                     # "Last, First; Last, First"
    year       = `Publication Year`,
    title      = Title,
    journal    = `Publication Title`,
    volume     = Volume, issue = Issue, pages = Pages,
    doi        = str_to_lower(str_remove(DOI, "^https?://(dx\\.)?doi\\.org/")),
    item_type  = `Item Type`,                # journalArticle, thesis, report ...
    pdf_path   = str_extract(`File Attachments`, "[^;]+\\.pdf")   # first PDF
  ) |>
  mutate(pdf_path = str_trim(pdf_path),
         first_author = str_extract(authors, "^[^,;]+"),
         paper_id = sprintf("P%03d", row_number()))
cat(nrow(included), "included papers;", sum(is.na(included$pdf_path)), "without a PDF path\n")

# PART 2. Fill gaps --------------------------------------------------------
# (a) DOI printed on the first page of the PDF, when Zotero has none
first_page_doi <- function(f) {
  if (is.na(f) || !file.exists(f)) return(NA_character_)
  p1 <- tryCatch(pdf_text(f)[1], error = function(e) "")
  str_to_lower(str_remove(str_extract(p1, "10\\.\\d{4,9}/[^\\s\"<>]+"), "[.,;)]$"))
}
included <- included |>
  mutate(doi = if_else(is.na(doi) | doi == "", map_chr(pdf_path, first_page_doi), doi))

# (b) Missing journal, year or title: look the DOI up in Crossref (free, no key)
`%||%` <- function(a, b) if (is.null(a)) b else a
crossref <- function(doi) {
  resp <- tryCatch(request(paste0("https://api.crossref.org/works/", doi)) |>
                     req_user_agent("meta-analysis course script") |> req_perform(),
                   error = function(e) NULL)
  if (is.null(resp)) return(tibble(cr_title = NA, cr_journal = NA, cr_year = NA))
  m <- resp_body_json(resp)$message
  tibble(cr_title   = m$title[[1]] %||% NA,
         cr_journal = m$`container-title`[[1]] %||% NA,
         cr_year    = as.character(m$issued$`date-parts`[[1]][[1]] %||% NA))
}
gaps <- which(!is.na(included$doi) &
              (is.na(included$journal) | is.na(included$year) | is.na(included$title)))
if (length(gaps) > 0) {
  cr <- map_dfr(included$doi[gaps], crossref)
  included$title[gaps]   <- coalesce(included$title[gaps],   cr$cr_title)
  included$journal[gaps] <- coalesce(included$journal[gaps], cr$cr_journal)
  included$year[gaps]    <- coalesce(included$year[gaps],    cr$cr_year)
}

# (c) Last resort: the title stored in the PDF's own metadata (often empty or wrong)
pdf_title <- function(f) {
  if (is.na(f) || !file.exists(f)) return(NA_character_)
  t <- tryCatch(pdf_info(f)$keys$Title, error = function(e) NULL)
  if (is.null(t) || t == "") NA_character_ else t
}
included <- included |> mutate(title = coalesce(title, map_chr(pdf_path, pdf_title)))

# Publication status, for the moderator analysis (Section 4 codebook)
included <- included |>
  mutate(pub_status = case_when(item_type == "journalArticle" ~ "journal",
                                item_type == "thesis"         ~ "thesis",
                                item_type == "conferencePaper"~ "conference",
                                TRUE                          ~ "other/working paper"))

dir.create("data/coding", recursive = TRUE, showWarnings = FALSE)
write_csv(select(included, paper_id, zotero_key, first_author, authors, year, title,
                 journal, volume, issue, pages, doi, pub_status, pdf_path),
          "data/coding/study_identifiers.csv", na = "")
cat("Still missing - journal:", sum(is.na(included$journal)),
    "| year:", sum(is.na(included$year)), "| DOI:", sum(is.na(included$doi)), "\n")

# PART 3. Candidate statistics, with the page they are on ------------------
extract_stats <- function(text) {
  text <- gsub("−|–", "-", text)   # PDFs often use a Unicode minus or en dash
  pats <- c(
    t = "t\\s*\\(\\s*\\d+(\\.\\d+)?\\s*\\)\\s*=\\s*-?\\d+(\\.\\d+)?",
    F = "F\\s*\\(\\s*\\d+\\s*,\\s*\\d+(\\.\\d+)?\\s*\\)\\s*=\\s*\\d+(\\.\\d+)?",
    r = "\\br\\s*\\(\\s*\\d+\\s*\\)\\s*=\\s*-?\\.\\d+|\\br\\s*=\\s*-?0?\\.\\d+",
    d = "\\b[dg]\\s*=\\s*-?\\d*\\.\\d+",
    N = "\\b[Nn]\\s*=\\s*\\d{2,6}"
  )
  sapply(pats, function(p) paste(regmatches(text, gregexpr(p, text, perl = TRUE))[[1]],
                                 collapse = " | "))
}
with_pdf <- filter(included, !is.na(pdf_path), file.exists(pdf_path))
if (nrow(with_pdf) == 0) message("No PDFs found: skipping the statistics search")
found <- map_dfr(seq_len(nrow(with_pdf)), function(i) {
  pages <- pdf_text(with_pdf$pdf_path[i])                 # one string per page
  hits  <- t(vapply(pages, extract_stats, character(5)))
  data.frame(paper_id = with_pdf$paper_id[i], page = seq_along(pages), hits, row.names = NULL)
})
if (nrow(found) > 0) found <- found[rowSums(found[, c("t", "F", "r", "d", "N")] != "") > 0, ]  # pages with a hit
write_csv(found, "data/coding/extracted_stats.csv")

# PART 4. Coding sheet: identifiers filled in, the rest is for the coders ---
# One row per paper to start; coders copy a row for every further effect size.
codebook_cols <- c("study_id", "es_id", "coder", "design", "iv_label", "dv_label",
                   "sample_type", "country", "pct_female", "mean_age",
                   "n1", "n2", "N", "m1", "sd1", "m2", "sd2", "t_stat", "F_stat",
                   "df_error", "d_reported", "r", "r_prepost", "direction",
                   "page_found", "notes")
sheet <- included |>
  select(paper_id, first_author, year, journal, doi, pub_status) |>
  bind_cols(as_tibble(setNames(rep(list(NA_character_), length(codebook_cols)), codebook_cols)))
write_csv(sheet, "data/coding/coding_sheet.csv", na = "")
cat("Coding sheet written:", nrow(sheet), "papers. Open it in Excel or Google Sheets.\n")

# Next: MANUAL coding before 04b / 05
message("\nNEXT (manual step, coding):\n",
        "  1. Code the studies in data/coding/coding_sheet.csv (one row per effect size, codebook in Section 4).\n",
        "  2. Double coding: each coder saves a copy as data/coding/coding_sheet_coder1.csv / _coder2.csv,\n",
        "     then run 04b_reliability.R and reconcile the disagreements.\n",
        "  3. Save the final sheet as data/coding/coding_sheet_completed.csv and run 05_effect_sizes.R")
