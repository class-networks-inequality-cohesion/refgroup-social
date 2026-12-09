# processing

All code of the project (IPO protocol: data production and analysis live in the same folder).
Run everything from the project root with `Rscript run_all.R` (add `--all` for the exploratory script).

| Prefix | Role | Reads | Writes |
|---|---|---|---|
| `proc_prep_NN_*` | data production | `input/data/original`, `input/data/proc` | `input/data/proc` |
| `proc_analysis_NN_*` | modelling and analysis | `input/data/proc` | `output/` |
| `util_*` | helpers sourced by the scripts above | — | — |

Order: `proc_prep_01` -> `02` -> `03` -> `proc_analysis_01` -> `02` -> `03` (-> `04` reviewer round, `99` exploratory).

`legacy/` holds earlier scripts that are not part of the current pipeline (kept for reference only).
