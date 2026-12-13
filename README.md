# Meta-analysis for marketing scholars: R pipeline

Companion code for the Meta-analysis session of the Marketing Science PhD course (Tinbergen Institute), by Francesca Sotgiu (Vrije Universiteit Amsterdam). Each script matches one step on the course page.

| Step | Script | What it does |
|---|---|---|
| 01 | `01_search_all.R` | Builds the Scopus and Web of Science queries, counts hits, downloads records |
| 02 | `02_deduplicate.R` | Combines all sources, removes duplicates (DOI, then title), writes a RIS file for Zotero |
| 03 | `03_prisma_diagram.R` | PRISMA 2020 flow diagram from the logged counts and the Zotero tags (counts saved to `logs/prisma_counts.csv`) |
| 04 | `04_extract.R` | Study identifiers, candidate statistics with page numbers, coding sheet |
| 04b | `04b_reliability.R` | Kappa, ICC and a list of disagreements between two coders |
| 05 | `05_effect_sizes.R` | Hedges' g and its variance from the completed coding sheet |
| 05b | `05b_elasticities.R` | Optional: elasticities from econometric response models (conversion from linear, log-log and semi-log models, SEs from t or p, long-term effects, pooled model). Try it with `Rscript 05b_elasticities.R --example` |
| 06 | `06_models.R` | CHE model, heterogeneity, meta-regression, PET-PEESE |
| 07 | `07_sensitivity.R` | rho, influence, leave-one-paper-out, subgroups, imputed correlations |
| 08 | `08_report.R` | `output/results_summary.md`: what each number means, example sentences for every step (search to robustness) and the tables; sentences also in `output/results_sentences.txt` |
|    | `run_all.R` | Runs the steps in order (`--from 05`, `--only 06`) |
|    | `meta_analysis_notebook.ipynb` | The same steps one cell at a time, with Word-style tables (also saved to `output/tables.docx`) |

## Quick start (example data, no API keys)

You need R (https://cloud.r-project.org) and an editor such as Positron or RStudio.

1. **Download the code.** On this GitHub page, click the green **Code** button, then **Download ZIP** at the bottom of the menu. Unzip the file: you get a folder called `meta-analysis-marketing-main`.
2. **Open the folder.** In Positron: **File > Open Folder...** and choose `meta-analysis-marketing-main`.
3. **Open a terminal.** **Terminal > New Terminal**. The terminal opens inside the folder (the prompt ends with `meta-analysis-marketing-main %`).
4. **Run three commands**, one at a time:

   ```bash
   Rscript install_packages.R
   Rscript example/make_example_data.R   # simulated search results, Zotero export and coding sheets
   Rscript run_all.R --from 02           # about one minute
   ```

   The first command installs the packages once; it can take a few minutes.
5. **Read the results.** Open `output/results_summary.md` (in Positron, click it in the file list on the left).

The example effect sizes are simulated with a true g of 0.30 for between-subject designs and 0.60 for within-subject designs, so you can check that the models recover them.

**Prefer to go step by step?** Instead of step 4, open `meta_analysis_notebook.ipynb` (it installs the packages and creates the example data itself), choose R as the kernel (top right), and run the cells one at a time (Shift + Enter). Each step shows its results as formatted tables you can copy into Word; all tables are also saved to `output/tables.docx`.

If you use git, `git clone https://github.com/FrancescaSotgiu/meta-analysis-marketing.git` replaces step 1.

## Your own project

1. Put your API keys in `~/.Renviron`, never in a script. In the R console, with your own key instead of the x's (no quotes around it, no full stop):
   `cat("\nSCOPUS_API_KEY=xxxxxxxx\n", file = "~/.Renviron", append = TRUE)`, and the same with `WOS_STARTER_KEY=` if you have a Web of Science key. Check or fix the file with `file.edit("~/.Renviron")`. Off campus, Scopus needs the VU VPN.
2. Edit PART 1 of `01_search_all.R` (keywords, years, optional journal list) and run `Rscript run_all.R --only 01`.
   Batch download through the APIs may not work: publishers restrict it more and more, and it depends on your institution's access. The hit counts still show quickly how many papers each keyword set finds. If the download fails, export by hand from the websites into `data/raw/search/`: Scopus as CSV named `scopus_export.csv`, Web of Science as Tab delimited Full Record named `wos_savedrecs_1.txt` (`wos_savedrecs_2.txt`, ... for each further 1,000), other databases as RIS named `<source>_export.ris`. Step 02 reads these files automatically. Note the date and hits of each search.
3. Screen in Zotero with the tags described on the course page, export the collection as CSV to `data/raw/zotero/zotero_export.csv`.
4. Run steps 02 to 04, code the studies in `data/coding/coding_sheet.csv`, save it as `coding_sheet_completed.csv`.
5. Run `Rscript run_all.R --from 04b`.

## Built on metafor

All statistics run on the R package metafor (Viechtbauer, 2010, *Journal of Statistical Software, 36*(3), 1–48, https://doi.org/10.18637/jss.v036.i03): `escalc()` in step 05; `vcalc()`, `rma.mv()`, `robust()`, `predict()` and `anova()` in steps 05b, 06 and 07; `forest()`, `funnel()` and `cooks.distance()` for the plots and influence checks. Cluster-robust (CR2) tests come from clubSandwich through `robust(..., clubSandwich = TRUE)` (Pustejovsky & Tipton, 2022, https://doi.org/10.1007/s11121-021-01246-3). Please cite both, with the versions you used.
