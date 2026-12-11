# 03_prisma_diagram.R : PRISMA 2020 flow diagram from the logged counts and Zotero tags
library(dplyr); library(readr); library(stringr)

per_source <- read_csv("logs/records_per_source.csv", show_col_types = FALSE)
dedup      <- read_csv("logs/dedup_counts.csv", show_col_types = FALSE)
zot        <- read_csv("data/raw/zotero/zotero_export.csv", show_col_types = FALSE)
tags <- str_split(coalesce(zot$`Manual Tags`, ""), ";\\s*")
has  <- function(t) vapply(tags, \(x) t %in% x, logical(1))

# Checks: every screened record needs exactly one title/abstract decision
n_ta <- has("TA_incl") + has("TA_excl")
if (any(n_ta != 1)) stop(sum(n_ta != 1), " records lack a single TA_incl / TA_excl tag")
ft <- has("FT_incl") + has("FT_excl_design") + has("FT_excl_no_stats") + has("FT_excl_construct")
if (any(has("TA_incl") & !has("no_pdf") & ft != 1)) stop("Some full texts lack a single FT_ decision")

n <- list(
  identified = sum(per_source$records),
  duplicates = dedup$records_in - dedup$unique,
  screened   = nrow(zot),
  ta_excl    = sum(has("TA_excl")),
  sought     = sum(has("TA_incl")),
  no_pdf     = sum(has("TA_incl") & has("no_pdf")),
  assessed   = sum(has("TA_incl") & !has("no_pdf")),
  ex_design  = sum(has("FT_excl_design")),
  ex_stats   = sum(has("FT_excl_no_stats")),
  ex_constr  = sum(has("FT_excl_construct")),
  included   = sum(has("FT_incl"))
)

# Draw the diagram as SVG (opens in any browser; no extra packages)
box <- function(x, y, w, h, lines, bold = FALSE) {
  txt <- paste0(sprintf('<tspan x="%d" dy="%s">%s</tspan>', x + 12,
                        c("1.3em", rep("1.25em", length(lines) - 1)), lines), collapse = "")
  sprintf('<rect x="%d" y="%d" width="%d" height="%d" rx="8" fill="#fff" stroke="#1d1d1f"/>
<text x="%d" y="%d" font-size="13" font-family="Helvetica, Arial, sans-serif"%s>%s</text>',
          x, y, w, h, x + 12, y + 4, if (bold) ' font-weight="600"' else "", txt)
}
arrow <- function(x1, y1, x2, y2)
  sprintf('<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#1d1d1f" marker-end="url(#a)"/>', x1, y1, x2, y2)
stage <- function(y, h, label)
  sprintf('<rect x="0" y="%d" width="28" height="%d" rx="6" fill="#0066cc"/>
<text transform="translate(19,%d) rotate(-90)" text-anchor="middle" fill="#fff" font-size="12" font-family="Helvetica, Arial, sans-serif">%s</text>',
          y, h, y + h / 2, label)

src_lines <- c("Records identified:", sprintf("  %s (n = %d)", per_source$source, per_source$records))
h1 <- 18 * length(src_lines) + 16
y2 <- h1 + 40; y3 <- y2 + 90; y4 <- y3 + 90
svg <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 640 HEIGHT" role="img" aria-label="PRISMA 2020 flow diagram">',
  '<defs><marker id="a" markerWidth="8" markerHeight="8" refX="7" refY="4" orient="auto"><path d="M0,0 L8,4 L0,8 z" fill="#1d1d1f"/></marker></defs>',
  stage(0, h1, "Identification"), stage(y2, y4 - y2 + 60, "Screening"), stage(y4 + 90, 60, "Included"),
  box(40, 0, 280, h1, src_lines),
  box(360, 0, 270, 50, c("Records removed before screening:", sprintf("  duplicates (n = %d)", n$duplicates))),
  arrow(320, 25, 358, 25), arrow(180, h1, 180, y2 - 2),
  box(40, y2, 280, 50, c("Records screened", sprintf("(n = %d)", n$screened))),
  box(360, y2, 270, 50, c("Records excluded at title/abstract", sprintf("(n = %d)", n$ta_excl))),
  arrow(320, y2 + 25, 358, y2 + 25), arrow(180, y2 + 50, 180, y3 - 2),
  box(40, y3, 280, 50, c("Reports sought for retrieval", sprintf("(n = %d)", n$sought))),
  box(360, y3, 270, 50, c("Reports not retrieved", sprintf("(n = %d)", n$no_pdf))),
  arrow(320, y3 + 25, 358, y3 + 25), arrow(180, y3 + 50, 180, y4 - 2),
  box(40, y4, 280, 50, c("Reports assessed for eligibility", sprintf("(n = %d)", n$assessed))),
  box(360, y4, 270, 74, c("Reports excluded:", sprintf("  ineligible design (n = %d)", n$ex_design),
                          sprintf("  insufficient statistics (n = %d)", n$ex_stats),
                          sprintf("  construct outside scope (n = %d)", n$ex_constr))),
  arrow(320, y4 + 25, 358, y4 + 25), arrow(180, y4 + 50, 180, y4 + 88),
  box(40, y4 + 90, 280, 50, c("Studies included in the meta-analysis", sprintf("(n = %d)", n$included)), bold = TRUE),
  '</svg>')
svg <- sub("HEIGHT", y4 + 155, paste(svg, collapse = "\n"))
dir.create("output", showWarnings = FALSE)
writeLines(svg, "output/prisma_flow.svg")
print(unlist(n))
