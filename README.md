# Meta-analysis for marketing scholars: R pipeline

Companion code for the Meta-analysis session of the Marketing Science PhD course (Tinbergen Institute), by Francesca Sotgiu (Vrije Universiteit Amsterdam). Each script matches one step on the course page.

| Step | Script | What it does |
|---|---|---|
| 01 | `01_search_all.R` | Builds the Scopus and Web of Science queries, counts hits, downloads records |
| 02 | `02_deduplicate.R` | Combines all sources, removes duplicates (DOI, then title), writes a RIS file for Zotero |
| 03 | `03_prisma_diagram.R` | PRISMA 2020 flow diagram from the logged counts and the Zotero tags |
| 04 | `04_extract.R` | Study identifiers, candidate statistics with page numbers, coding sheet |
| 04b | `04b_reliability.R` | Kappa, ICC and a list of disagreements between two coders |
| 05 | `05_effect_sizes.R` | Hedges' g and its variance from the completed coding sheet |
| 06 | `06_models.R` | CHE model, heterogeneity, meta-regression, PET-PEESE |
| 07 | `07_sensitivity.R` | rho, influence, leave-one-paper-out, subgroups, imputed correlations |
| 08 | `08_report.R` | `output/results_summary.md` with the text and tables for the paper |
|    | `run_all.R` | Runs the steps in order (`--from 05`, `--only 06`) |

## Quick start (example data, no API keys)

```bash
Rscript install_packages.R
Rscript example/make_example_data.R   # simulated search results, Zotero export and coding sheets
Rscript run_all.R --from 02           # about one minute
```

Then open `output/results_summary.md`. The example effect sizes are simulated with a true g of 0.30 for between-subject designs and 0.60 for within-subject designs, so you can check that the models recover them.

## Your own project

1. Put your API keys in `.Renviron` (`SCOPUS_API_KEY`, `SCOPUS_INST_TOKEN`, `WOS_STARTER_KEY`); never commit this file.
2. Edit PART 1 of `01_search_all.R` (keywords, years, optional journal list) and run `Rscript run_all.R --only 01`.
3. Screen in Zotero with the tags described on the course page, export the collection as CSV to `data/raw/zotero/zotero_export.csv`.
4. Run steps 02 to 04, code the studies in `data/coding/coding_sheet.csv`, save it as `coding_sheet_completed.csv`.
5. Run `Rscript run_all.R --from 04b`.
