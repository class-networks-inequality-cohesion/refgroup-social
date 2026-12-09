# Network diversity, social mobility and market justice preferences

Replication materials for Paper 2 (currently under review at *Socio-Economic Review*).
The analysis uses the Chilean Longitudinal Social Survey (ELSOC), waves 2016–2023.

The project follows the IPO protocol of the Laboratorio de Investigación Social Abierta (`input` → `processing` → `output`).

## How to reproduce

1. Open `refgroup-social.Rproj` in RStudio (or start R in the project root). Paths are built with
   `here::here()`, so the `.Rproj` file must stay in the root.
2. Check that the original data are in `input/data/original/` (see *Data* below).
3. Run, from the project root:

```r
source("run_all.R")                      # data preparation + paper + supplementary analyses
# or from a terminal:
# Rscript run_all.R           # same
# Rscript run_all.R --all     # also runs the exploratory (not-in-paper) script
```

Each script is rendered in its own fresh R session. Rendered logs and `sessionInfo.txt` are written to
`output/reports/`. A full run takes several minutes.

**Software.** The saved processed data were built with R 4.2.3. The pipeline was tested
from a clean session with R 4.4.2 and reproduces `elsoc_long_clean.RData` and the analytic panels exactly.
Packages are loaded with `pacman::p_load()`; no package versions are pinned yet.

## Data

| File (in `input/data/original/`) | Source | Used by |
|---|---|---|
| `ELSOC_Long_2016_2023_1.00.RData` | ELSOC, long format (COES) | `proc_prep_01`, `util_elsoc-dictionary.R` |
| `ELSOC_CIT_Dataset_2016.tab` | ELSOC, territorial context (CIT), 2016 | `proc_prep_02` |
| `Listado-de-Variables-ELSOC-2.xlsx` | ELSOC variable list | `util_elsoc-dictionary.R` |

ELSOC data are public and available from the Centre for Social Conflict and Cohesion Studies (COES).
Father's occupation (question m57) is coded with the INE web service for ISCO. Because that service can change its
answers over time, the answers used in the paper are cached in `input/data/proc/isco_ine_father_cache.csv`;
the service is only queried if that file is missing.

## Structure

```
refgroup-social/
├─ run_all.R                     # runs the whole pipeline in order
├─ input/
│  └─ data/
│     ├─ original/               # raw data (not modified)
│     └─ proc/                   # processed data created by proc_prep_* scripts
├─ processing/                   # all code (IPO protocol: preparation and analysis together)
│  ├─ proc_prep_01_elsoc-cleaning.Rmd       # ELSOC long -> input/data/proc/elsoc_long_clean.RData
│  ├─ proc_prep_02_elsoc-context.Rmd        # -> elsoc_context.RData
│  ├─ proc_prep_03_analytic-panel.Rmd       # -> analytic_panel_na.RData, analytic_panel_listwise.RData
│  ├─ proc_analysis_01_descriptives.Rmd     # Figure 1, Tables A1–A3, Figure S1
│  ├─ proc_analysis_02_main-models.Rmd      # Tables 1–2, Figures 2–4, multilevel supplementary tables
│  ├─ proc_analysis_03_supplementary.Rmd    # robustness and supplementary analyses
│  ├─ proc_analysis_99_exploratory-not-in-paper.Rmd
│  ├─ util_*.R                              # helpers sourced by the scripts above
│  └─ legacy/                               # earlier scripts, not part of the current pipeline
├─ output/
│  ├─ tables/  images/  models/  reports/   # see output/README-output.md
├─ submission/                   # submitted manuscript versions
├─ presentations/                # conference slides
└─ other analysis/               # analyses outside Paper 2 (see below)
```

Naming convention: `proc_prep_NN_*` produce data (read `input/`, write `input/data/proc`);
`proc_analysis_NN_*` fit models (read `input/data/proc`, write `output/`); `util_*` are helpers.
A review-round script, `proc_analysis_04_reviewer-robustness-R1.Rmd`, and the folder `output/review1/`
are reserved for analyses requested by reviewers.

## Outputs

`output/README-output.md` maps each table and figure of the manuscript to its file and script.
Main items: `table_1.html`, `table_2.html`, `figure_1.png`–`figure_4.png`, `table_a01.html`–`table_a03.html`,
`figure_s01.png`.

## Other material

- `other analysis/` contains analyses that are not part of Paper 2 (subjective social status and networks,
  trust and Oesch classes, causal analyses, item-level robustness, …), with the same
  `input/ processing/ output/` layout, plus `unused/` and `unrelated-to-elsoc/` for files not needed to run the paper.
  Scripts there read the shared processed data in `input/data/proc/` and write to `other analysis/output/`.
- `PROPUESTA_reproducibilidad.md` documents the reorganisation of the project.

## License

See `LICENSE`.
