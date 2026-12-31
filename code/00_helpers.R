# ==============================================================================
# 00_helpers.R
# Shared portable path resolution and econometric helper functions for:
#   "Banks, Inequality, and Regional Convergence in India:
#    A Re-examination of Sedai et al. (2025)"
# ==============================================================================

get_repo_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0) {
    script_path <- gsub("~\\+~", " ", sub("^--file=", "", farg[1]))
    cand <- normalizePath(file.path(dirname(script_path), ".."), mustWork = FALSE)
    if (dir.exists(file.path(cand, "code")) && dir.exists(file.path(cand, "data"))) {
      return(cand)
    }
  }
  if (dir.exists("code") && dir.exists("data")) return(normalizePath("."))
  if (dir.exists("../code") && dir.exists("../data")) return(normalizePath(".."))
  stop("Run scripts from the repository root via: Rscript code/run_all.R")
}

init_r_libs <- function(repo_root) {
  cands <- c(
    Sys.getenv("R_LIBS_LOCAL", unset = ""),
    file.path(repo_root, "r_libs"),
    file.path(repo_root, "..", "r_libs"),
    file.path(repo_root, "..", "..", "r_libs")
  )
  for (p in cands) {
    if (nzchar(p) && dir.exists(p)) {
      .libPaths(c(normalizePath(p), .libPaths()))
    }
  }
}

get_repo_paths <- function() {
  root <- get_repo_root()
  init_r_libs(root)
  paths <- list(
    root      = root,
    rep_dir   = file.path(root, "data", "raw", "jmcb_replication"),
    shrug_dir = file.path(root, "data", "raw", "shrug"),
    ihds_dir  = file.path(root, "data", "raw", "ihds"),
    nfhs4_dir = file.path(root, "data", "raw", "nfhs4"),
    proc_dir  = file.path(root, "data", "processed"),
    out_tab   = file.path(root, "output", "tables"),
    paper_fig = file.path(root, "paper", "figures")
  )
  dir.create(paths$proc_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(paths$out_tab, recursive = TRUE, showWarnings = FALSE)
  paths
}

w_gini <- function(x, w = NULL) {
  if (is.null(w)) w <- rep(1, length(x))
  ok <- !is.na(x) & !is.na(w) & w > 0 & x >= 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2 || sum(x * w) == 0) return(NA_real_)
  o <- order(x)
  x <- x[o]; w <- w[o]
  p <- cumsum(w) / sum(w)
  L <- cumsum(x * w) / sum(x * w)
  p_prev <- c(0, p[-length(p)])
  L_prev <- c(0, L[-length(L)])
  1 - sum((p - p_prev) * (L + L_prev))
}

w_theil <- function(x, w = NULL) {
  if (is.null(w)) w <- rep(1, length(x))
  ok <- !is.na(x) & !is.na(w) & w > 0 & x > 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(NA_real_)
  mu <- sum(w * x) / sum(w)
  sum(w * (x / mu) * log(x / mu)) / sum(w)
}

w_sd <- function(x, w = NULL) {
  if (is.null(w)) w <- rep(1, length(x))
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(NA_real_)
  mu <- sum(x * w) / sum(w)
  sqrt(sum(w * (x - mu)^2) / sum(w))
}

winsor_vec <- function(x, lo, hi, type = 2) {
  qs <- quantile(x, probs = c(lo, hi), na.rm = TRUE, type = type)
  pmin(pmax(x, qs[1]), qs[2])
}

state_fe_matrix <- function(state_vec) {
  f <- droplevels(factor(state_vec))
  if (nlevels(f) < 2) return(NULL)
  model.matrix(~ f)[, -1, drop = FALSE]
}
