#!/usr/bin/env Rscript
# Master replication script for:
#   "Banks, Inequality, and Regional Convergence in India:
#    A Re-examination of Sedai et al. (2025)"
#
# Runs the entire pipeline from raw data (data/raw/) to all processed datasets
# (data/processed/), output tables (output/tables/), and publication figures
# (paper/figures/).
#
# Usage (from repository root):
#   Rscript code/run_all.R

get_repo_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0) {
    script_path <- gsub("~\\+~", " ", sub("^--file=", "", farg[1]))
    return(normalizePath(file.path(dirname(script_path), "..")))
  }
  if (dir.exists("code") && dir.exists("data")) return(normalizePath("."))
  stop("Run from repository root via: Rscript code/run_all.R")
}

repo <- get_repo_root()
scripts <- c(
  "code/01_replicate_all_main_tables.R",
  "code/02_audit_core_tables2_3_4_5.R",
  "code/03_audit_mechanisms_heterogeneity_nightlights.R",
  "code/04_audit_nfhs_raw_households.R",
  "code/05_state_fe_and_supplemental_checks.R",
  "code/06_final_undeflated_and_paper_checks.R",
  "code/07_diagnostic_plots.R"
)

rscript_bin <- file.path(R.home("bin"), "Rscript")
t_all <- proc.time()
for (s in scripts) {
  cat(sprintf("\n==================== RUNNING %s ====================\n", s))
  t0 <- proc.time()
  status <- system2(rscript_bin, args = shQuote(file.path(repo, s)))
  if (status != 0) stop(sprintf("Script failed with exit code %d: %s", status, s))
  cat(sprintf("Completed %s in %.1f s\n", s, (proc.time() - t0)[["elapsed"]]))
}
cat(sprintf("\nALL %d SCRIPTS COMPLETED SUCCESSFULLY in %.1f s.\n",
            length(scripts), (proc.time() - t_all)[["elapsed"]]))
