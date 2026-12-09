# Paper 2 (Socio-Economic Review) — current data flow and proposed reorganisation

Status: **proposal; nothing has been renamed yet.** Date: 2026-12-09.
All paths are relative to the project root (`refgroup-social/`, where the `.Rproj` lives; scripts use `here::here()`).

---

## 1. Current flow: data → processing → analysis

```
input/data/original/
  ELSOC_Long_2016_2023_1.00.RData ─┐
                                   ├─► procesamiento/prod_prep-micro.Rmd ──► input/data/proc/study2.RData  (object: elsoc_long)
  Listado-de-Variables-ELSOC-2.xlsx┘                                              │
  ELSOC_CIT_Dataset_2016.tab ───► procesamiento/prod_prep-macro.Rmd ──► input/data/proc/study2_context.RData   (not loaded by any later script)
                                                                                  │
                                                       procesamiento/00-main_analysis.Rmd
                                                       ├─ lines    1–1157: RE-CODES variables and builds the analytic panel (data production)
                                                       │     └─► input/data/proc/df1_panel_for_mice.RData   (object: df1, with NAs)
                                                       │     └─► input/data/proc/df1_panel_v2.RData         (object: paneldata, listwise)
                                                       └─ lines 1159–4286: models, tables, figures (analysis)
                                                             └─► output/tables/*.html, output/images/*.png (see below)
  ELSOC_Long_2016_2023 + Listado ─► procesamiento/prod_elsoc-dictionary.R ─► output/tables/ELSOC_variable_dictionary_2016_2023.xlsx
```

### Inputs and outputs per script (paper pipeline)

| Script | Reads (input) | Writes (output) |
|---|---|---|
| `procesamiento/prod_prep-micro.Rmd` (1987 lines) | `input/data/original/ELSOC_Long_2016_2023_1.00.RData` | `input/data/proc/study2.RData` |
| `procesamiento/prod_prep-macro.Rmd` | `input/data/proc/study2.RData` (the `.tab` is named in the script) | `input/data/proc/study2_context.RData` |
| `procesamiento/00-main_analysis.Rmd` (4286 lines) | `input/data/proc/study2.RData` | `input/data/proc/df1_panel_for_mice.RData`, `input/data/proc/df1_panel_v2.RData`, `input/data/proc/df1_panelV2.dta`, `output/tables/*`, `output/images/*` |
| `procesamiento/prod_elsoc-dictionary.R` | `ELSOC_Long_2016_2023_1.00.RData`, `Listado-de-Variables-ELSOC-2.xlsx` | `output/tables/ELSOC_variable_dictionary_2016_2023.xlsx` |

Original data **used** by the paper: `ELSOC_Long_2016_2023_1.00.RData`, `Listado-de-Variables-ELSOC-2.xlsx`, `ELSOC_CIT_Dataset_2016.tab` (macro script only).

### Which paper product comes from where (all in `00-main_analysis.Rmd`)

Based on the "about here" markers in the manuscript (`submission/submission2/Main document_SER.docx`) and the Rmd section headings:

| Paper | File in `output/` | Rmd section (approx. line) |
|---|---|---|
| Figure 1 (trends) | `images/figure1.png` | "Market justice and network diversity over time" (~1226–1366) |
| Table 1 (FE and RE) | `tables/table0001.html` (+ `paper2_models_FE_RE.rds`) | "Table: FE and RE" (~1527) |
| Figure 2 (predicted means) | `images/figure2.png` | "Predicted means" (~1848–1887) |
| Table 2 (multilevel, cross-level interaction) | `tables/table0002.html` | "Multilevel Models with cross-level interaction" (~1553) |
| Figures 3 and 4 | `images/figure3.png`, `images/figure4.png` | ~1936, ~1986 |
| Tables A1 / A2 / A3 | `tables/tableA01.html`, `tableA02.html`, `tableA03.html` | "Descriptive tables" (~2038–2200) |
| Figure S1 (index components) | `images/figureS01.png` | "Principal component analysis" (~2213–2265) |
| Table S1 (panel attrition) | `tables/tableS0000.html` | "Robustness attrition analysis" (~2917) — *inferred* |
| Tables S4–S6 (multilevel / FE-RE) | `tables/table000S1.html`, `table000S2.html`, `table000S3.html` | ~1697–1836 — *inferred* |
| Tables S7–S9 (other diversity measures, scale-up) | `tables/tableS00002.html`, `tableS00003.html`, `tableS00004.html` | ~2664–2850 — *inferred* |
| Table S10 (lagged first differences) | `tables/tableS00005.html` | "Robust lagged first differences" (~2488–2625) — *inferred* |
| Market-justice domains (education / health / pensions) | `tables/tableS00001.html` | ~2852 — *inferred* |
| Not yet placed in the supplement | `tables/table_random_slopes.html` | "Robustness with random slopes" (~2969) |

The "inferred" rows must be checked against `Supplementary material.docx`: the S numbering changed between versions and file names do not match it.

---

## 2. Problems that currently limit reproducibility

1. **Data production is split across two places.** `prod_prep-micro.Rmd` creates `study2.RData`, but `00-main_analysis.Rmd` (lines 31–1157) fixes ISCO again and builds EGP, income, ISEI, entropy, mobility profiles and the analytic sample before saving `df1_*`. The "analysis" script therefore also produces data, and the analysis part cannot be run without going through ~1,100 lines of preparation.
2. **A single 4,286-line Rmd** mixes data production, the paper (Figs. 1–4, Tables 1–2), the supplement, robustness checks, "internal use" material (coefplot, X01–X04, P1–P3, mediation) and commented-out backup code.
3. **Fragile paths.** `save(..., file = "../output/tables/paper2_models_FE_RE.rds")` (line 1530), `load(file = "input/data/proc/df1_panel_v2.RData")` without `here()` (line 3881), `ggsave(path = "output/images")` without `here()` (several places), and the mediation block saves `mediation_*.RData` to the working directory (lines 3968–4024). When knitted (working directory = `procesamiento/`) these paths may point somewhere else than when run from RStudio (not tested).
4. **One figure leaves `output/`**: `fig_coefplot.png` is written to `presentations/simposioUSACH2025/images`.
5. **Output file names do not follow manuscript numbering** (`table0001`, `table000S1`, `tableS00003`…). `output/tables/Docs-submission.txt` and `submission/submission2/images/` are manual copies and no longer match.
6. **No master script, no pinned environment**: there is no `run_all.R`, no `renv.lock`, and `rm(list=ls())` plus repeated `load()` / `p_load()` calls appear in every section.
7. `README.md` is the IPO template one; `README-prod.md` and `README-output.md` are nearly empty.
8. `study2_context.RData` (macro) is not loaded by any script; `study2.dta` and `df1_panelV2.dta` are consumed only by exploratory Stata scripts (and no script that generates `study2.dta` could be identified).

---

## 3. Proposed structure

Everything is in English, for a general academic audience (replication package). Following the IPO protocol, **all code lives in one folder**, `processing/` (currently `procesamiento/`), ordered by number:

- `proc_prep_NN_*` = **data production** (reads `input/data/original` or `proc`, writes `input/data/proc`). Never writes to `output/`.
- `proc_analysis_NN_*` = **modelling and analysis** (reads only `input/data/proc`, writes only `output/`). Never modifies data.
- `util_*` = helpers (dictionary, functions, plot theme).
- `run_all.R` = master script at the root.

```
refgroup-social/
├─ README.md                      # replaces the template: what this is, how to reproduce, paper → script → output map
├─ run_all.R                      # runs proc_prep_* then proc_analysis_* in order
├─ renv.lock                      # package versions
├─ input/
│  ├─ data/original/              # ELSOC only (Long 2016-2023, CIT 2016, variable list)
│  └─ data/proc/
│     ├─ elsoc_long_clean.RData         (currently study2.RData)
│     ├─ elsoc_context.RData            (currently study2_context.RData)
│     ├─ analytic_panel_na.RData        (currently df1_panel_for_mice.RData)
│     └─ analytic_panel_listwise.RData  (currently df1_panel_v2.RData)
├─ processing/                          # IPO protocol: data production and analysis in the same folder
│  ├─ proc_prep_01_elsoc-cleaning.Rmd        (currently prod_prep-micro.Rmd)
│  ├─ proc_prep_02_elsoc-context.Rmd         (currently prod_prep-macro.Rmd)
│  ├─ proc_prep_03_analytic-panel.Rmd        (NEW: lines 31–1157 of 00-main_analysis.Rmd)
│  ├─ proc_analysis_01_descriptives.Rmd      (Fig. 1, Tables A1–A3, Fig. S1)
│  ├─ proc_analysis_02_main-models.Rmd       (Tables 1–2, Figs. 2–4)
│  ├─ proc_analysis_03_supplementary.Rmd     (Tables S1–S11, currently scattered)
│  ├─ proc_analysis_04_reviewer-robustness-R1.Rmd  (EMPTY: analyses requested by SER)
│  ├─ proc_analysis_99_exploratory-not-in-paper.Rmd (X01–X04, P1–P3, coefplot, mediation, SEM…)
│  └─ util_elsoc-dictionary.R                (currently prod_elsoc-dictionary.R)
├─ output/
│  ├─ tables/   table_1.html, table_2.html, table_a01.html, table_s01.html …
│  ├─ images/   figure_1.png … figure_4.png, figure_s01.png
│  ├─ review1/  new tables and figures for the review round (rev1_table_r1.html…)
│  └─ README-output.md                  # table: file ↔ manuscript number ↔ script ↔ version
├─ submission/                          # submitted versions (unchanged)
├─ presentations/                       # (unchanged)
└─ other analysis/                      # later analyses (SSS, trust-Oesch, causal…), same convention
```

Rules:
- Every `load/save/ggsave` goes through `here::here()`; no loose relative paths.
- Each `proc_analysis_*` starts with `load(here("input/data/proc/…"))` and does not use `rm(list=ls())`.
- Output names = manuscript number (`table_s07.html`); if numbering changes between revisions, only the map in `output/README-output.md` changes.
- Review round: `proc_analysis_04_*` + `output/review1/`, without touching already submitted products.
- Outputs that are copies of manuscript items are regenerated from `run_all.R` (never by hand).

### Proposed rename map

| Currently | Proposed |
|---|---|
| `procesamiento/` (folder) | `processing/` |
| `procesamiento/prod_prep-micro.Rmd` | `processing/proc_prep_01_elsoc-cleaning.Rmd` |
| `procesamiento/prod_prep-macro.Rmd` | `processing/proc_prep_02_elsoc-context.Rmd` |
| `procesamiento/00-main_analysis.Rmd` (lines 31–1157) | `processing/proc_prep_03_analytic-panel.Rmd` |
| `procesamiento/00-main_analysis.Rmd` (rest) | split into `processing/proc_analysis_01…`, `02…`, `03…`, `99…` |
| `procesamiento/prod_elsoc-dictionary.R` | `processing/util_elsoc-dictionary.R` |
| `input/data/proc/study2.RData` | `input/data/proc/elsoc_long_clean.RData` |
| `input/data/proc/study2_context.RData` | `input/data/proc/elsoc_context.RData` |
| `input/data/proc/df1_panel_for_mice.RData` | `input/data/proc/analytic_panel_na.RData` |
| `input/data/proc/df1_panel_v2.RData` | `input/data/proc/analytic_panel_listwise.RData` |
| `output/tables/table0001.html` / `table0002.html` | `table_1.html` / `table_2.html` |
| `output/tables/tableA01–A03.html` | `table_a01–a03.html` |
| `output/tables/table000S1–3`, `tableS0000`, `tableS00001–5`, `table_random_slopes` | `table_s01 … s11.html` (according to the final supplement numbering) |
| `output/images/figure1–4.png`, `figureS01.png` | `figure_1–4.png`, `figure_s01.png` |

Pending decisions (needed before applying): the final supplement numbering (which `tableS…` file is each of S1–S11), and whether the Stata `.do` scripts and the imputations (`study2_*imputed*`, Blimp) will be used for future robustness analyses.

---

## 4. Suggested order for the reorganisation

1. **Freeze**: commit the current state and tag it `submission-SER-v1`.
2. **Rename data and output files** and update every path with `here()`.
3. **Split `00-main_analysis.Rmd`** into `proc_prep_03` and the `proc_analysis_*` files; check that `df1_*` come out identical (`all.equal`) and that tables/figures match the current ones.
4. Create `run_all.R`, `renv.lock`, the README and `output/README-output.md`.
5. Prepare empty `proc_analysis_04_reviewer-robustness-R1.Rmd` and `output/review1/`.
