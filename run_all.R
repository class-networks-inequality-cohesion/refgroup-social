# run_all.R ---------------------------------------------------------------------
# Reproduces the data preparation and the analyses of Paper 2 (network diversity,
# social mobility and market justice preferences; ELSOC 2016-2023).
#
# Usage (from the project root, where refgroup-social.Rproj lives):
#   Rscript run_all.R            # prep + paper + supplementary analyses
#   Rscript run_all.R --all      # also the exploratory (not-in-paper) analyses
#
# Order:
#   proc_prep_*     data production  (input/data/original -> input/data/proc)
#   proc_analysis_* modelling        (input/data/proc      -> output/)
#
# Input : input/data/original/ELSOC_Long_2016_2023_1.00.RData
#         input/data/original/ELSOC_CIT_Dataset_2016.tab   (context only)
# Output: output/tables, output/images; rendered logs in output/reports/
# ------------------------------------------------------------------------------

if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
if (!requireNamespace("rmarkdown", quietly = TRUE)) install.packages("rmarkdown")

args <- commandArgs(trailingOnly = TRUE)
include_exploratory <- "--all" %in% args

scripts <- c(
  "proc_prep_01_elsoc-cleaning.Rmd",      # -> input/data/proc/elsoc_long_clean.RData
  "proc_prep_02_elsoc-context.Rmd",       # -> input/data/proc/elsoc_context.RData
  "proc_prep_03_analytic-panel.Rmd",      # -> input/data/proc/analytic_panel_{na,listwise}.RData
  "proc_analysis_01_descriptives.Rmd",    # Figure 1, Tables A1-A3, Figure S1
  "proc_analysis_02_main-models.Rmd",     # Tables 1-2, Figures 2-4, multilevel tables
  "proc_analysis_03_supplementary.Rmd",   # supplementary / robustness tables
  "proc_analysis_04_reviewer-robustness-R1.Rmd"  # review round (skipped while it does not exist)
)
if (include_exploratory) scripts <- c(scripts, "proc_analysis_99_exploratory-not-in-paper.Rmd")

proc_dir <- here::here("processing")
report_dir <- here::here("output", "reports")
dir.create(report_dir, showWarnings = FALSE, recursive = TRUE)

# Each script runs in its own fresh R process: no objects leak between scripts and
# saved models do not drag a whole environment along with them.
render_in_fresh_session <- function(f) {
  expr <- sprintf(
    'rmarkdown::render("%s", output_dir = "%s", intermediates_dir = "%s", knit_root_dir = "%s", envir = globalenv(), quiet = TRUE)',
    f, report_dir, report_dir, proc_dir)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(expr)))
  if (status != 0) stop("Failed: ", basename(f), call. = FALSE)
}

for (s in scripts) {
  f <- file.path(proc_dir, s)
  if (!file.exists(f)) { message("Skipping (not found): ", s); next }
  message("\n==> ", s, "  [", format(Sys.time(), "%H:%M:%S"), "]")
  render_in_fresh_session(f)
}
# Record the software versions used for this run
writeLines(capture.output(sessionInfo()), here::here("output", "reports", "sessionInfo.txt"))
message("\nAll done.")
