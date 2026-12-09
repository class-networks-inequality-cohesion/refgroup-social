# output

All files here are produced by the scripts in `processing/` (see `run_all.R`). Do not edit by hand.

## Paper (Socio-Economic Review, submission 2)

| Manuscript item | File | Script |
|---|---|---|
| Figure 1 | `images/figure_1.png` | `proc_analysis_01_descriptives.Rmd` |
| Table 1 (FE and RE) | `tables/table_1.html` | `proc_analysis_02_main-models.Rmd` |
| Figure 2 | `images/figure_2.png` | `proc_analysis_02_main-models.Rmd` |
| Table 2 (multilevel) | `tables/table_2.html` | `proc_analysis_02_main-models.Rmd` |
| Figures 3, 4 | `images/figure_3.png`, `images/figure_4.png` | `proc_analysis_02_main-models.Rmd` |
| Tables A1-A3 | `tables/table_a01.html` ... `table_a03.html` | `proc_analysis_01_descriptives.Rmd` |
| Figure S1 | `images/figure_s01.png` | `proc_analysis_01_descriptives.Rmd` |
| Multilevel / FE-RE supplementary tables | `tables/table000S1.html`, `table000S2.html`, `table000S3.html` | `proc_analysis_02_main-models.Rmd` |
| Other supplementary tables (attrition, measures, scale-up, lagged FD, domains, random slopes) | `tables/tableS0000.html`, `tableS00001-5.html`, `table_random_slopes.html` | `proc_analysis_03_supplementary.Rmd` |

TODO: rename the supplementary files to `table_sNN.html` once the final supplement numbering is confirmed
(the mapping of `tableS...` files to Tables S1-S11 is still *inferred*, see `PROPUESTA_reproducibilidad.md`).

## Other folders
- `review1/` : new tables and figures for the review round (from `proc_analysis_04_reviewer-robustness-R1.Rmd`).
- `reports/` : rendered HTML logs written by `run_all.R`.
- `models/`  : cached fitted models (e.g. mediation objects).
- Files not listed above come from the exploratory script `proc_analysis_99_exploratory-not-in-paper.Rmd`
  or from the analyses in `other analysis/`.
