# The Effects of Mother Tongue Instruction on Employment: Evidence from Ethiopia

Replication package for Teferi Mergo and Lemi Daba. The analysis uses Ethiopian Young Lives data, including the older and younger cohorts and the 2012–13 School Survey. The main employment table compares Round 5 (2016) with pooled Rounds 5 and 7 (2023–24).

## Setup

- Use R 4.x or later. `code/helpers/_setup.R` checks input paths, creates output directories, and installs missing R packages from CRAN and GitHub. An internet connection and a writable R library are needed for installation.
- Obtain the Young Lives inputs under the applicable data-access terms. Keep the original Stata files under `rawdata/` at the paths in [the raw-data catalog](code/helpers/raw_data_catalog.R). The historical extraction requires `rawdata/legacy_constructed_r1_r5/ethiopia_constructed.dta`. The R1–R7 constructed release changes historical values and definitions, so use the legacy file for that extraction.
- A LaTeX distribution with `latexmk`, pdfLaTeX, and Biber is needed to build the manuscript.

## Reproduce the current exhibits

From the repository root, run the following in order. The scripts write derived datasets to `data/` and results to `output/`. This run keeps exports local.

```sh
(
  set -e
  export MTI_OVERLEAF_DIR=""
  Rscript -e 'source("code/helpers/_setup.R"); source("code/01_extract_clean.R"); source("code/02_cleaning_yc.R")'
  Rscript code/10_build_r7_cross_section.R
  Rscript code/11_prepare_r5_r7_analysis.R
  # The crosstab writer requires a mirror destination, so use a temporary folder.
  MTI_OVERLEAF_DIR="$(mktemp -d)" Rscript code/auxiliary/write_lean_sample_crosstab.R
  Rscript code/13_pooled_summary_statistics.R
  Rscript code/12_compare_r5_r7_regressions.R
  Rscript code/17_test_score_results.R
  Rscript code/16_pooled_supplementary_results.R
  Rscript code/auxiliary/plot_employment_categories.R
)
```

| Exhibit | Generated file under `output/` |
| --- | --- |
| Table 1 · Analysis sample | `tables/table_lean_sample_crosstab.tex` |
| Table 2 · Summary statistics and employment shares | `tables/tableI_pooled.tex` |
| Table 3 · Employment estimates and first stages | `tables/table_r5_r7_comparison.tex` |
| Table 4 · MTI and test scores | `tables/table_test_score_iv.tex` |
| Table 5 · Addis Ababa estimates | `tables/tableIII.tex` |
| Figure 3 · Employment shares by region | `figures/employ_gr.pdf` |

The pooled sample uses the older cohort in Round 5 and both cohorts interviewed in person in Round 7. The employment groups use the first-ranked Round 5 activity and the main annual Round 7 activity. Check Table 2 for **2,138 non-Addis** and **358 Addis** participant-round observations. The four employment shares should sum to one before rounding within each sample. Aggregate checks are written to `temp/pooled_summary_statistics/` and `temp/r5_r7_regression_comparison/`. See [AGENTS.md](AGENTS.md) for the model definitions and inference details.

Tables 3 and 4 report region-clustered CR2 standard errors in parentheses for both stages. Stars use conventional unclustered p-values. The tables also report second-stage regional wild-bootstrap standard errors and the conventional excluded-instrument F statistic.

`MTI_OVERLEAF_DIR="" Rscript code/_master.R` also runs the R1–R5 model suite and selected pooled exports. Build the R7 cross section and pooled inputs first when running the master on a fresh checkout.

## Export and compile

The export helper mirrors generated tables and figures to the active Dropbox-synced [Overleaf project](https://www.overleaf.com/project/6b1788e23c2f63c73bec9450) by default. Use `MTI_OVERLEAF_DIR=/path/to/project` to target a different project, or set it to an empty string for local-only runs. To export just the regenerated employment figure, run `Rscript -e 'source("code/helpers/export_paths.R"); stopifnot(mirror_output("output/figures/employ_gr.pdf", "figures"))'` with the desired destination.

Build the manuscript from its Overleaf project folder with `latexmk -pdf -interaction=nonstopmode -halt-on-error main.tex`. The manuscript uses Chicago author–date style and reads `references.bib`, which Better BibTeX exports from the Zotero group `MTI_and_Employment_ETH_YLS`. Recompile after Dropbox syncs bibliography updates.
