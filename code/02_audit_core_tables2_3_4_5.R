# ==============================================================================
# 02_audit_core_tables2_3_4_5.R
# Deep econometric & forensic audit of the core results of Sedai et al. (2025):
#   1. Exact-bandwidth verification of Main Tables 2, 3, 6, 7, 8, 9
#   2. McCrary density test at TRUE cutoff (14,780) vs authors' typo (14,870)
#   3. Table 2 (IHDS Consumption Gini) & Table A17 (Theil):
#        - Winsorization audit (unwinsorized vs 1-99 vs 5-95 vs 10-90)
#        - Mismatched log variable (lngini = ln(unwinsorized) vs ln(gini_reg3))
#        - Covariate sensitivity (none, 1997 as stated in paper, 2005, no ldassets, no lag)
#        - Polynomial order (p=1, p=2), kernel, donut hole (asymmetric vs symmetric)
#        - Deflator check against raw IHDS-I & IHDS-II (double deflation?!)
#   4. Table 3 (NFHS-4 Wealth Inequality):
#        - Running-variable component in covs (c_2006_q1_inv)
#        - Missing clustering (vce(cluster DISTRICT))
#        - Conventional vs Bias-Corrected (invalid!) vs Robust BC p-values
#        - Covariate sensitivity (dropping c_2006_q1_inv, dropping all covs)
#   5. Table 4, 5, A5 (Levels), A6 (2SLS IV) (Beta-Convergence):
#        - Post-treatment wrong-variable control (gini_reg = 2012 predicted-income Gini!)
#        - Missing running variable in "Difference-in-Discontinuity" cols (3)-(4)
#        - Proper Diff-in-Disc (controlling for running var & interactions) & Fuzzy RD / 2SLS
#        - Sigma-convergence test (did cross-district dispersion actually fall?)
#        - Smoking-gun audit of Table A6 2SLS IV:
#            (a) Coding typo: (TC - pincome1_w10)/(CC - 1) subtracting income from consumption!
#            (b) Algebraic identity: leave-one-out region mean + region FE => corr = -1.000!
#            (c) Uninstrumented endogenous interaction (llct / llpm)!
#   6. Appendix Table A3 (NSS Consumption Inequality):
#        - 15-85% winsorization (mislabeled _w10!) vs 5-95% vs unwinsorized mpce30
#        - Conventional vs Robust BC inference, consistent covariates
# ==============================================================================

# Portable repository path resolution (no hardcoded user paths)
.get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0) return(dirname(normalizePath(gsub("~\\+~", " ", sub("^--file=", "", farg[1])))))
  if (dir.exists("code")) return(normalizePath("code"))
  normalizePath(".")
}
source(file.path(.get_script_dir(), "00_helpers.R"))
paths     <- get_repo_paths()
base_dir  <- paths$root
rep_dir   <- paths$rep_dir
shrug_dir <- paths$shrug_dir
ihds_dir  <- paths$ihds_dir
nfhs4_dir <- paths$nfhs4_dir
proc_dir  <- paths$proc_dir
out_tab   <- paths$out_tab
paper_fig <- paths$paper_fig

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(rdrobust)
  library(rddensity)
  library(sandwich)
  library(lmtest)
  library(readr)
})



cat("========================================================================\n")
cat("FORENSIC AUDIT: TABLES 2, 3, 4, 5, A3, A5, A6 (IV), A12-A17, FIG A3\n")
cat("========================================================================\n\n")

# Weighted Gini (matching Stata egen_inequal / standard formula)
w_gini <- function(x, w = NULL) {
  if (is.null(w)) w <- rep(1, length(x))
  ok <- !is.na(x) & !is.na(w) & w > 0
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

winsor_vec <- function(x, lo, hi) {
  qs <- quantile(x, probs = c(lo, hi), na.rm = TRUE, type = 2)
  pmin(pmax(x, qs[1]), qs[2])
}

run_rd_row <- function(spec_group, spec_name, y, x, fuzzy = NULL, covs = NULL,
                       cluster = NULL, p = 1, c = 0, h = NULL, bwselect = "mserd",
                       kernel = "triangular", masspoints = "off") {
  keep <- !is.na(y) & !is.na(x)
  if (!is.null(fuzzy)) keep <- keep & !is.na(fuzzy)
  if (!is.null(cluster)) keep <- keep & !is.na(cluster)
  if (!is.null(covs)) {
    cm <- as.matrix(covs)
    keep <- keep & complete.cases(cm)
  } else {
    cm <- NULL
  }
  fit <- tryCatch(
    rdrobust(
      y = as.numeric(y[keep]), x = as.numeric(x[keep]), c = c,
      fuzzy = if (!is.null(fuzzy)) as.numeric(fuzzy[keep]) else NULL,
      covs = if (!is.null(cm)) cm[keep, , drop = FALSE] else NULL,
      cluster = if (!is.null(cluster)) as.numeric(cluster[keep]) else NULL,
      p = p, h = h, bwselect = bwselect, kernel = kernel, masspoints = masspoints
    ),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  data.frame(
    group = spec_group, spec = spec_name,
    N = sum(keep), N_L = fit$N_h[1], N_R = fit$N_h[2],
    bw_L = round(fit$bws[1, 1], 1), bw_R = round(fit$bws[1, 2], 1),
    tau_conv = fit$coef[1], se_conv = fit$se[1], p_conv = fit$pv[1],
    tau_bc = fit$coef[2], p_bc = fit$pv[2],
    se_rb = fit$se[3], p_rb = fit$pv[3],
    stringsAsFactors = FALSE
  )
}

# Load datasets
mof       <- read_dta(file.path(rep_dir, "MOF Data.dta"),
                      col_select = c("DISTRICT", "b_ratio_dist", "b_ratio_dist_ex", "b_list_0609_legal", "c_dispop"))
ihds_dist <- read_dta(file.path(rep_dir, "ihdsdistrict.dta"))
ihds_bank_path <- file.path(rep_dir, "ihdsbank.dta")
nss_mof_path   <- file.path(rep_dir, "nss_mof.dta")
if (!file.exists(ihds_bank_path) || !file.exists(nss_mof_path)) {
  stop("Missing restricted JMCB microdata (ihdsbank.dta or nss_mof.dta). See data/raw/jmcb_replication/README_JMCB_ARCHIVE.txt.")
}
ihds_bank <- read_dta(ihds_bank_path)
ihds_perm <- read_dta(file.path(rep_dir, "ihdsbank_perm_final.dta"))
nfhs_dis  <- read_dta(file.path(rep_dir, "MOFxNFHS4_dis.dta"))
nss_mof   <- read_dta(nss_mof_path)
icrisat   <- read_dta(file.path(rep_dir, "Mergedfile_ICRISAT.dta"))
c2001     <- read_dta(file.path(rep_dir, "census_2001.dta"))
c2011     <- read_dta(file.path(rep_dir, "census_2011.dta"))

# ==============================================================================
# PART 1: EXACT PUBLISHED-BANDWIDTH REPLICATION CHECK
# ==============================================================================
cat("--- PART 1: EXACT PUBLISHED BANDWIDTH CHECK (Stata vs R rdrobust) ---\n")
d0 <- ihds_dist %>% filter(year == 0)
d1 <- ihds_dist %>% filter(year == 1)
p0 <- ihds_perm %>% filter(year == 0)
p1 <- ihds_perm %>% filter(year == 1)
ic <- icrisat %>% filter(year != "") %>%
  mutate(ln_pop = log(c_dispop), cgdp_w1 = winsor_vec(totalcurrentpricesmillionsinrs, 0.01, 0.99))

exact_bw_rows <- bind_rows(
  run_rd_row("ExactBW", "T2(3) Post Gini (h=6459)", d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT, h = 6459),
  run_rd_row("ExactBW", "T2(4) Post Log Gini (h=6717)", d1$lngini, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT, h = 6717),
  run_rd_row("ExactBW", "T2(5) Diff Gini (h=5831)", d1$din3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], d1$DISTRICT, h = 5831),
  run_rd_row("ExactBW", "T3(1) NFHS Gini (h=4625)", nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], NULL, h = 4625),
  run_rd_row("ExactBW", "T3(2) NFHS Log Gini (h=4933)", nfhs_dis$lng, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], NULL, h = 4933),
  run_rd_row("ExactBW", "T3(3) NFHS v190 (h=5219)", nfhs_dis$v190, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], NULL, h = 5219),
  run_rd_row("ExactBW", "T6(7) ICRISAT GDP 2013 (h=4917)",
             ic$cgdp_w1[ic$year == "2013 (2004)"], ic$b_ratio_dist_ex[ic$year == "2013 (2004)"],
             ic$b_list_0609_legal[ic$year == "2013 (2004)"],
             ic[ic$year == "2013 (2004)", c("ln_pop", "mof6_func_open_bnorrb_total_2005")],
             ic$DISTRICT[ic$year == "2013 (2004)"], h = 4917),
  run_rd_row("ExactBW", "T7(2) Post LASSO Inc (h=5404)", p1$pincome1_w10, p1$b_ratio_dist_ex, p1$b_list_0609_legal,
             p1[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], p1$DISTRICT, h = 5404),
  run_rd_row("ExactBW", "T8(6) Post Mig 2011 (h=4448)", c2011$mig_othdt_mt, c2011$b_ratio_dist_ex, c2011$b_list_0609_legal,
             c2011[, c("c_dispop", "mof6_func_open_bnorrb_total_2001")], c2011$DISTRICT, h = 4448)
)
print(exact_bw_rows %>% select(spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, p_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 180)
write_csv(exact_bw_rows, file.path(out_tab, "02_exact_published_bw_check.csv"))

# ==============================================================================
# PART 2: McCRARY DENSITY TEST (TRUE CUTOFF 14,780 vs TYPO 14,870)
# ==============================================================================
cat("\n--- PART 2: McCRARY DENSITY TEST (rddensity) ---\n")
dens_true_all  <- rddensity(X = mof$b_ratio_dist_ex, c = 0)
dens_typo_all  <- rddensity(X = mof$b_ratio_dist, c = 14870)
dens_true_ihds <- rddensity(X = d1$b_ratio_dist_ex, c = 0)
cat(sprintf("All 581 districts, true cutoff (0 / 14,780): T = %.4f, p = %.4f (N_L=%d, N_R=%d)\n",
            dens_true_all$test$t_jk, dens_true_all$test$p_jk, dens_true_all$N$eff_left, dens_true_all$N$eff_right))
cat(sprintf("All 581 districts, authors typo (14,870):    T = %.4f, p = %.4f (N_L=%d, N_R=%d)\n",
            dens_typo_all$test$t_jk, dens_typo_all$test$p_jk, dens_typo_all$N$eff_left, dens_typo_all$N$eff_right))
cat(sprintf("IHDS 371 districts, true cutoff (0):         T = %.4f, p = %.4f (N_L=%d, N_R=%d)\n",
            dens_true_ihds$test$t_jk, dens_true_ihds$test$p_jk, dens_true_ihds$N$eff_left, dens_true_ihds$N$eff_right))

# ==============================================================================
# PART 3: TABLE 2 (CONSUMPTION GINI) & TABLE A17 (THEIL) AUDIT
# ==============================================================================
cat("\n--- PART 3: TABLE 2 (CONSUMPTION GINI) & TABLE A17 (THEIL) AUDIT ---\n")

# Check COTOTAL in ihdsbank.dta vs raw IHDS-I & IHDS-II (double-deflation check!)
cat("Check COTOTAL in ihdsbank.dta by year:\n")
print(ihds_bank %>% group_by(year) %>% summarise(
  n = n(), mean_cot = mean(COTOTAL, na.rm = TRUE), med_cot = median(COTOTAL, na.rm = TRUE),
  mean_inc = mean(INCOME, na.rm = TRUE), mean_def = mean(DEFLATOR, na.rm = TRUE)
))
cat("Check COTOTAL in ihdsdistrict.dta (already processed by Data construction.do) by year:\n")
print(ihds_dist %>% group_by(year) %>% summarise(
  n = n(), mean_cot = mean(COTOTAL, na.rm = TRUE), mean_cot_w10 = mean(COTOTAL_w10, na.rm = TRUE),
  mean_gini_unw = mean(gini_reg, na.rm = TRUE), mean_gini_w1 = mean(gini_reg1, na.rm = TRUE),
  mean_gini_w5 = mean(gini_reg2, na.rm = TRUE), mean_gini_w10 = mean(gini_reg3, na.rm = TRUE)
))

# Verify if COTOTAL in ihdsbank.dta matches raw IHDS-I & IHDS-II (optional restricted TSVs)
raw_ihds1_path <- file.path(ihds_dir, "ICPSR_22626/DS0002/22626-0002-Data.tsv")
raw_ihds2_path <- file.path(ihds_dir, "ICPSR_36151/DS0002/36151-0002-Data.tsv")
if (file.exists(raw_ihds1_path) && file.exists(raw_ihds2_path)) {
  raw_ihds1 <- read_tsv(raw_ihds1_path, col_select = c("COPC", "NPERSONS", "INCOME"), show_col_types = FALSE) %>%
    mutate(COTOTAL_raw = COPC * NPERSONS * 12) # IHDS-I COPC is monthly per-capita; *12 = annual HH consumption
  raw_ihds2 <- read_tsv(raw_ihds2_path, col_select = c("COTOTAL", "INCOME", "DEFLATOR"), show_col_types = FALSE)
  cat(sprintf("Raw IHDS-I  (2004-05 nominal): mean annual COTOTAL = %.1f, median = %.1f, mean INCOME = %.1f\n",
              mean(raw_ihds1$COTOTAL_raw, na.rm = TRUE), median(raw_ihds1$COTOTAL_raw, na.rm = TRUE),
              mean(raw_ihds1$INCOME, na.rm = TRUE)))
  cat(sprintf("Raw IHDS-II (2011-12 nominal): mean annual COTOTAL = %.1f, median = %.1f, mean INCOME = %.1f, mean DEFLATOR = %.4f\n",
              mean(raw_ihds2$COTOTAL, na.rm = TRUE), median(raw_ihds2$COTOTAL, na.rm = TRUE),
              mean(raw_ihds2$INCOME, na.rm = TRUE), mean(raw_ihds2$DEFLATOR, na.rm = TRUE)))
  cat(sprintf("Raw IHDS-II * DEFLATOR (2005 Rs): mean COTOTAL*DEF = %.1f, mean INCOME*DEF = %.1f\n",
              mean(raw_ihds2$COTOTAL * raw_ihds2$DEFLATOR, na.rm = TRUE),
              mean(raw_ihds2$INCOME * raw_ihds2$DEFLATOR, na.rm = TRUE)))
  cat(sprintf("Raw IHDS-I  / DEFLATOR (2012 Rs, ~1.83x): mean COTOTAL*1.83 = %.1f, mean INCOME*1.83 = %.1f\n",
              mean(raw_ihds1$COTOTAL_raw, na.rm = TRUE) / mean(raw_ihds2$DEFLATOR, na.rm = TRUE),
              mean(raw_ihds1$INCOME, na.rm = TRUE) / mean(raw_ihds2$DEFLATOR, na.rm = TRUE)))
} else {
  cat("Skipping raw IHDS TSV cross-check (restricted ICPSR files not present; see data/raw/ihds/README_IHDS.txt).\n")
}

# Comprehensive Table 2 sensitivity matrix
t2_audit <- bind_rows(
  # 3A: Winsorization comparison (Post Gini Level, authors' covariates)
  run_rd_row("T2_Winsor_Post", "10-90% winsorized (gini_reg3, Authors Table 2 Col 3)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Winsor_Post", "5-95% winsorized (gini_reg2, matched lag lgini2)",
             d1$gini_reg2, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini2", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Winsor_Post", "1-99% winsorized (gini_reg1, matched lag lgini1)",
             d1$gini_reg1, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini1", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Winsor_Post", "UNWINSORIZED (gini_reg, matched lag lgini)",
             d1$gini_reg, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Winsor_Post", "UNWINSORIZED (gini_reg, NO COVARIATES)",
             d1$gini_reg, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),

  # 3B: Log Gini (mismatched lngini vs matched lngini3)
  run_rd_row("T2_Log_Post", "Authors T2(4): lngini=ln(unwinsorized) with lgini3 cov",
             d1$lngini, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Log_Post", "Matched: lngini3=ln(10-90% winsorized) with lgini3 cov",
             d1$lngini3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Log_Post", "Matched: lngini=ln(unwinsorized) with lgini cov",
             d1$lngini, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Log_Post", "Unwinsorized lngini, NO COVARIATES",
             d1$lngini, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),

  # 3C: Diff Gini (din3 vs din2 vs din1 vs din unwinsorized)
  run_rd_row("T2_Diff", "Authors T2(5): din3 (10-90%) with lgini + ldassets",
             d1$din3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Diff", "din3 (10-90%), NO COVARIATES",
             d1$din3, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T2_Diff", "din2 (5-95%), NO COVARIATES",
             d1$din2, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T2_Diff", "din (UNWINSORIZED), authors covs (lgini, ldassets)",
             d1$din, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Diff", "din (UNWINSORIZED), NO COVARIATES",
             d1$din, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),

  # 3D: Covariate sensitivity on gini_reg3 (10-90% winsorized)
  run_rd_row("T2_Covs_gini3", "gini_reg3: NO COVARIATES (canonical RD)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T2_Covs_gini3", "gini_reg3: pop + 1997 branches (as stated in Table 2 note)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_1997", "lgini3", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Covs_gini3", "gini_reg3: pop + 2005 branches ONLY (no lag, no assets)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d1$DISTRICT),
  run_rd_row("T2_Covs_gini3", "gini_reg3: pop + 2005 + lgini3 (drop ldassets)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3")], d1$DISTRICT),
  run_rd_row("T2_Covs_gini3", "gini_reg3: Polynomial p=2 (Table A12)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT, p = 2),
  run_rd_row("T2_Covs_gini3", "gini_reg3: Polynomial p=2, NO COVARIATES",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT, p = 2),
  run_rd_row("T2_Covs_gini3", "gini_reg3: Uniform kernel (authors covs)",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT, kernel = "uniform"),

  # 3E: Theil Index (Table A17): 10-90% winsorized (theil3) vs UNWINSORIZED (theil)
  run_rd_row("T2_Theil", "Authors A17: theil3 (10-90% winsorized, covs incl lgini3)",
             d1$theil3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Theil", "theil3 (10-90% winsorized), NO COVARIATES",
             d1$theil3, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T2_Theil", "UNWINSORIZED theil (matched ltheil, ldassets)",
             d1$theil, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "ltheil", "ldassets")], d1$DISTRICT),
  run_rd_row("T2_Theil", "UNWINSORIZED theil, NO COVARIATES",
             d1$theil, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T2_Theil", "UNWINSORIZED dtheil, NO COVARIATES",
             d1$dtheil, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),

  # 3F: Donut hole audit (Table A13: asymmetric -242/+74 vs symmetric 100/250/500)
  run_rd_row("T2_Donut", "Authors A13 asymmetric donut (-242 < x < 74 dropped), gini_reg3",
             d1$gini_reg3[!(d1$b_ratio_dist_ex > -242 & d1$b_ratio_dist_ex < 74)],
             d1$b_ratio_dist_ex[!(d1$b_ratio_dist_ex > -242 & d1$b_ratio_dist_ex < 74)],
             d1$b_list_0609_legal[!(d1$b_ratio_dist_ex > -242 & d1$b_ratio_dist_ex < 74)],
             d1[!(d1$b_ratio_dist_ex > -242 & d1$b_ratio_dist_ex < 74), c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")],
             d1$DISTRICT[!(d1$b_ratio_dist_ex > -242 & d1$b_ratio_dist_ex < 74)]),
  run_rd_row("T2_Donut", "Symmetric donut (|x| < 250 dropped), gini_reg3",
             d1$gini_reg3[abs(d1$b_ratio_dist_ex) >= 250],
             d1$b_ratio_dist_ex[abs(d1$b_ratio_dist_ex) >= 250],
             d1$b_list_0609_legal[abs(d1$b_ratio_dist_ex) >= 250],
             d1[abs(d1$b_ratio_dist_ex) >= 250, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")],
             d1$DISTRICT[abs(d1$b_ratio_dist_ex) >= 250]),
  run_rd_row("T2_Donut", "Symmetric donut (|x| < 500 dropped), gini_reg3",
             d1$gini_reg3[abs(d1$b_ratio_dist_ex) >= 500],
             d1$b_ratio_dist_ex[abs(d1$b_ratio_dist_ex) >= 500],
             d1$b_list_0609_legal[abs(d1$b_ratio_dist_ex) >= 500],
             d1[abs(d1$b_ratio_dist_ex) >= 500, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")],
             d1$DISTRICT[abs(d1$b_ratio_dist_ex) >= 500])
)
print(t2_audit %>% select(group, spec, N, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(t2_audit, file.path(out_tab, "02_table2_ihds_gini_audit.csv"))

# ==============================================================================
# PART 4: TABLE 3 (NFHS-4 WEALTH INEQUALITY) AUDIT
# ==============================================================================
cat("\n--- PART 4: TABLE 3 (NFHS-4 WEALTH INEQUALITY) AUDIT ---\n")
t3_audit <- bind_rows(
  # Gini
  run_rd_row("T3_Gini", "Authors T3(1): covs(1996, ln_pop, c_2006_q1_inv), UNCLUSTERED",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], NULL),
  run_rd_row("T3_Gini", "Add cluster(DISTRICT) (as claimed in Table 3 note)",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], nfhs_dis$DISTRICT),
  run_rd_row("T3_Gini", "DROP c_2006_q1_inv (keep 1996 + ln_pop), clustered",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop")], nfhs_dis$DISTRICT),
  run_rd_row("T3_Gini", "Standard covs (c_dispop + 2005 branches), clustered",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], nfhs_dis$DISTRICT),
  run_rd_row("T3_Gini", "NO COVARIATES (canonical RD), clustered",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal, NULL, nfhs_dis$DISTRICT),
  run_rd_row("T3_Gini", "NO COVARIATES, Polynomial p=2, clustered",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal, NULL, nfhs_dis$DISTRICT, p = 2),

  # Log Gini
  run_rd_row("T3_LogGini", "Authors T3(2): covs(1996, ln_pop, c_2006_q1_inv), UNCLUSTERED",
             nfhs_dis$lng, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], NULL),
  run_rd_row("T3_LogGini", "DROP c_2006_q1_inv (keep 1996 + ln_pop), clustered",
             nfhs_dis$lng, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop")], nfhs_dis$DISTRICT),
  run_rd_row("T3_LogGini", "NO COVARIATES (canonical RD), clustered",
             nfhs_dis$lng, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal, NULL, nfhs_dis$DISTRICT),

  # Wealth Index (v190)
  run_rd_row("T3_v190", "Authors T3(3): covs(1996, ln_pop, c_2006_q1_inv), UNCLUSTERED",
             nfhs_dis$v190, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")], NULL),
  run_rd_row("T3_v190", "DROP c_2006_q1_inv (keep 1996 + ln_pop), clustered",
             nfhs_dis$v190, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop")], nfhs_dis$DISTRICT),
  run_rd_row("T3_v190", "Standard covs (c_dispop + 2005 branches), clustered",
             nfhs_dis$v190, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             nfhs_dis[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], nfhs_dis$DISTRICT),
  run_rd_row("T3_v190", "NO COVARIATES (canonical RD), clustered",
             nfhs_dis$v190, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal, NULL, nfhs_dis$DISTRICT)
)
print(t3_audit %>% select(group, spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, p_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(t3_audit, file.path(out_tab, "02_table3_nfhs_audit.csv"))

# ==============================================================================
# PART 5: TABLE 4, 5, A5 (LEVELS), & A6 (2SLS IV) CONVERGENCE AUDIT
# ==============================================================================
cat("\n--- PART 5: BETA-CONVERGENCE & 2SLS IV AUDIT (TABLES 4, 5, A5, A6) ---\n")

# Merge true baseline 2005 consumption Gini & unwinsorized consumption/income from ihdsdistrict
d0_base <- d0 %>% select(DISTRICT, base_gini_cons_unw = gini_reg, base_gini_cons_w10 = gini_reg3,
                         base_cototal_unw = COTOTAL, base_income_actual = INCOME)
d1_post <- d1 %>% select(DISTRICT, post_cototal_unw = COTOTAL, post_income_actual = INCOME)

p_full <- ihds_perm %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    L_ln_ahce = lag(ln_ahce),
    L_ln_perm = lag(ln_perm),
    L_gini_reg_perm = lag(gini_reg)
  ) %>%
  ungroup() %>%
  left_join(d0_base, by = "DISTRICT") %>%
  left_join(d1_post, by = "DISTRICT") %>%
  mutate(
    REGION_f = factor(REGION),
    Z_cutoff = as.integer(b_ratio_dist_ex > 0),
    rv = b_ratio_dist_ex,
    g_ln_cot_unw = log(post_cototal_unw) - log(base_cototal_unw),
    L_ln_cot_unw = log(base_cototal_unw),
    g_ln_inc_act = log(post_income_actual) - log(base_income_actual),
    L_ln_inc_act = log(base_income_actual)
  )

p_y1 <- p_full %>% filter(year == 1)
p_y1_bw <- p_y1 %>% filter(rv > -6459 & rv < 6459)

cat("Check what `gini_reg` in ihdsbank_perm_final.dta actually is:\n")
cat(sprintf("  cor(gini_reg [2012], base_gini_cons_unw [2005]) = %.4f\n",
            cor(p_y1$gini_reg, p_y1$base_gini_cons_unw, use = "complete.obs")))
cat(sprintf("  cor(gini_reg [2012], L_gini_reg_perm [2005])    = %.4f\n",
            cor(p_y1$gini_reg, p_y1$L_gini_reg_perm, use = "complete.obs")))
cat(sprintf("  Mean gini_reg in ihdsbank_perm_final (2012): %.4f vs true 2005 cons Gini (gini_reg3): %.4f\n",
            mean(p_y1$gini_reg, na.rm = TRUE), mean(p_y1$base_gini_cons_w10, na.rm = TRUE)))

# Sigma-convergence check: did cross-district SD of log consumption & log income fall 2005->2012?
cat("\nSigma-convergence check (cross-district SD of log consumption & log income, 2005 vs 2012):\n")
sig_df <- ihds_perm %>%
  group_by(year, b_list_0609_legal) %>%
  summarise(
    sd_ln_ahce = sd(ln_ahce, na.rm = TRUE),
    sd_ln_perm = sd(ln_perm, na.rm = TRUE),
    mean_ln_ahce = mean(ln_ahce, na.rm = TRUE),
    mean_ln_perm = mean(ln_perm, na.rm = TRUE),
    .groups = "drop"
  )
sig_all <- ihds_perm %>%
  group_by(year) %>%
  summarise(
    b_list_0609_legal = -1,
    sd_ln_ahce = sd(ln_ahce, na.rm = TRUE),
    sd_ln_perm = sd(ln_perm, na.rm = TRUE),
    mean_ln_ahce = mean(ln_ahce, na.rm = TRUE),
    mean_ln_perm = mean(ln_perm, na.rm = TRUE),
    .groups = "drop"
  )
print(bind_rows(sig_all, sig_df) %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE)

# Helper for Table 4 audit specs
ols_int <- function(label, formula, data, term_int) {
  m <- lm(formula, data = data)
  cl <- data$DISTRICT[as.integer(names(residuals(m)))]
  V <- vcovCL(m, cluster = cl, type = "HC1")
  ct <- coeftest(m, vcov. = V)
  data.frame(
    spec = label, N = nobs(m), R2 = round(summary(m)$r.squared, 4),
    beta_int = ct[term_int, 1], se_int = ct[term_int, 2], p_int = ct[term_int, 4],
    stringsAsFactors = FALSE
  )
}

# 2SLS (Fuzzy RD / Difference-in-Discontinuity) helper with HC1 district-clustered SEs
tsls_cl <- function(label, y_var, endog_vars, instr_vars, exog_vars, data, report_var) {
  vars_all <- unique(c(y_var, endog_vars, instr_vars, exog_vars, "DISTRICT"))
  dd <- data[complete.cases(data[, vars_all]), ]
  Y <- as.matrix(dd[[y_var]])
  X_exog <- model.matrix(as.formula(paste("~", paste(exog_vars, collapse = " + "))), data = dd)
  X_endog <- as.matrix(dd[, endog_vars, drop = FALSE])
  Z_excl <- as.matrix(dd[, instr_vars, drop = FALSE])
  X <- cbind(X_exog, X_endog)
  Z <- cbind(X_exog, Z_excl)
  Pz_X <- Z %*% solve(crossprod(Z), crossprod(Z, X))
  beta <- solve(crossprod(Pz_X, X), crossprod(Pz_X, Y))
  u <- as.numeric(Y - X %*% beta)
  # Clustered meat (HC1 finite-sample adjustment)
  G <- length(unique(dd$DISTRICT))
  n <- nrow(dd); k <- ncol(X)
  cl_ids <- dd$DISTRICT
  meat <- matrix(0, ncol(X), ncol(X))
  for (g in unique(cl_ids)) {
    idx <- which(cl_ids == g)
    sg <- crossprod(Pz_X[idx, , drop = FALSE], u[idx, drop = FALSE])
    meat <- meat + tcrossprod(sg)
  }
  bread <- solve(crossprod(Pz_X, X))
  dof <- (G / (G - 1)) * ((n - 1) / (n - k))
  V <- dof * bread %*% meat %*% bread
  se <- sqrt(diag(V))
  tval <- as.numeric(beta) / se
  pval <- 2 * pt(-abs(tval), df = G - 1)
  idx_r <- which(colnames(X) == report_var)
  data.frame(
    spec = label, N = n, R2 = NA_real_,
    beta_int = as.numeric(beta[idx_r]), se_int = se[idx_r], p_int = pval[idx_r],
    stringsAsFactors = FALSE
  )
}

# Add interaction terms for clean Diff-in-Disc & Fuzzy RD
p_y1 <- p_y1 %>%
  mutate(
    Z_L_ahce = Z_cutoff * L_ln_ahce,
    Z_L_perm = Z_cutoff * L_ln_perm,
    Z_rv = Z_cutoff * rv,
    rv_L_ahce = rv * L_ln_ahce,
    Z_rv_L_ahce = Z_cutoff * rv * L_ln_ahce,
    rv_L_perm = rv * L_ln_perm,
    Z_rv_L_perm = Z_cutoff * rv * L_ln_perm,
    T_L_cot_unw = b_list_0609_legal * L_ln_cot_unw,
    T_L_inc_act = b_list_0609_legal * L_ln_inc_act
  )
p_y1_bw <- p_y1 %>% filter(rv > -6459 & rv < 6459)

t4_audit <- bind_rows(
  # Consumption convergence
  ols_int("Cons (1) Authors Full OLS (post-policy perm-inc gini_reg!)",
          gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + gini_reg + lhe + ldassets, p_y1, "llct"),
  ols_int("Cons (1b) Replace post-policy gini_reg with TRUE 2005 cons Gini",
          gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + base_gini_cons_w10 + lhe + ldassets, p_y1, "llct"),
  ols_int("Cons (1c) Full OLS, NO controls (unconditional beta-conv)",
          gcons ~ L_ln_ahce + b_list_0609_legal + llct, p_y1, "llct"),
  ols_int("Cons (1d) Full OLS, Region FE only",
          gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f, p_y1, "llct"),
  ols_int("Cons (1e) Full OLS on UNWINSORIZED log district COTOTAL (true 2005 Gini)",
          g_ln_cot_unw ~ L_ln_cot_unw + b_list_0609_legal + T_L_cot_unw + REGION_f + lcp + base_gini_cons_unw + lhe + ldassets, p_y1, "T_L_cot_unw"),
  ols_int("Cons (3) Authors BW OLS (|rv|<6459, NO running var!)",
          gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + gini_reg + lhe + ldassets, p_y1_bw, "llct"),
  ols_int("Cons (3b) BW OLS + TRUE 2005 cons Gini + running var (rv, Z*rv)",
          gcons ~ L_ln_ahce + b_list_0609_legal + llct + rv + Z_rv + REGION_f + lcp + base_gini_cons_w10 + lhe + ldassets, p_y1_bw, "llct"),
  ols_int("Cons (3c) Proper Sharp Diff-in-Disc (|rv|<6459, Z, rv, Z*rv, rv*L, Z*rv*L)",
          gcons ~ L_ln_ahce + Z_cutoff + Z_L_ahce + rv + Z_rv + rv_L_ahce + Z_rv_L_ahce + REGION_f + lcp + base_gini_cons_w10 + lhe + ldassets, p_y1_bw, "Z_L_ahce"),
  ols_int("Cons (3d) Proper Sharp Diff-in-Disc (|rv|<6459), NO covariates",
          gcons ~ L_ln_ahce + Z_cutoff + Z_L_ahce + rv + Z_rv + rv_L_ahce + Z_rv_L_ahce, p_y1_bw, "Z_L_ahce"),
  tsls_cl("Cons (3e) Proper FUZZY Diff-in-Disc 2SLS (|rv|<6459, Z & Z*L -> T & T*L)",
          "gcons", c("b_list_0609_legal", "llct"), c("Z_cutoff", "Z_L_ahce"),
          c("L_ln_ahce", "rv", "Z_rv", "rv_L_ahce", "Z_rv_L_ahce", "REGION_f", "lcp", "base_gini_cons_w10", "lhe", "ldassets"),
          p_y1_bw, "llct"),
  tsls_cl("Cons (3f) Proper FUZZY Diff-in-Disc 2SLS (|rv|<6459), NO covariates",
          "gcons", c("b_list_0609_legal", "llct"), c("Z_cutoff", "Z_L_ahce"),
          c("L_ln_ahce", "rv", "Z_rv", "rv_L_ahce", "Z_rv_L_ahce"),
          p_y1_bw, "llct"),

  # Income convergence
  ols_int("Inc  (2) Authors Full OLS (post-policy perm-inc gini_reg!)",
          gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + lcp + gini_reg + lhe + ldassets, p_y1, "llpm"),
  ols_int("Inc  (2b) Replace post-policy gini_reg with TRUE 2005 cons Gini",
          gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + lcp + base_gini_cons_w10 + lhe + ldassets, p_y1, "llpm"),
  ols_int("Inc  (2c) Full OLS, NO controls (unconditional beta-conv)",
          gperm ~ L_ln_perm + b_list_0609_legal + llpm, p_y1, "llpm"),
  ols_int("Inc  (2d) Full OLS on ACTUAL self-reported INCOME (true 2005 Gini)",
          g_ln_inc_act ~ L_ln_inc_act + b_list_0609_legal + T_L_inc_act + REGION_f + lcp + base_gini_cons_unw + lhe + ldassets, p_y1, "T_L_inc_act"),
  ols_int("Inc  (4) Authors BW OLS (|rv|<6459, NO running var!)",
          gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + lcp + gini_reg + lhe + ldassets, p_y1_bw, "llpm"),
  ols_int("Inc  (4b) Proper Sharp Diff-in-Disc (|rv|<6459, Z, rv, Z*rv, rv*L, Z*rv*L)",
          gperm ~ L_ln_perm + Z_cutoff + Z_L_perm + rv + Z_rv + rv_L_perm + Z_rv_L_perm + REGION_f + lcp + base_gini_cons_w10 + lhe + ldassets, p_y1_bw, "Z_L_perm"),
  tsls_cl("Inc  (4c) Proper FUZZY Diff-in-Disc 2SLS (|rv|<6459, Z & Z*L -> T & T*L)",
          "gperm", c("b_list_0609_legal", "llpm"), c("Z_cutoff", "Z_L_perm"),
          c("L_ln_perm", "rv", "Z_rv", "rv_L_perm", "Z_rv_L_perm", "REGION_f", "lcp", "base_gini_cons_w10", "lhe", "ldassets"),
          p_y1_bw, "llpm"),
  tsls_cl("Inc  (4d) Proper FUZZY Diff-in-Disc 2SLS (|rv|<6459), NO covariates",
          "gperm", c("b_list_0609_legal", "llpm"), c("Z_cutoff", "Z_L_perm"),
          c("L_ln_perm", "rv", "Z_rv", "rv_L_perm", "Z_rv_L_perm"),
          p_y1_bw, "llpm")
)
print(t4_audit %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 180)
write_csv(t4_audit, file.path(out_tab, "02_table4_convergence_audit.csv"))

# ==============================================================================
# PART 5B: SMOKING-GUN AUDIT OF TABLE A6/A7 (2SLS LEAVE-ONE-OUT IV)
# ==============================================================================
cat("\n--- PART 5B: TABLE A6/A7 (2SLS LEAVE-ONE-OUT IV) SMOKING-GUN AUDIT ---\n")
p_iv <- ihds_perm %>%
  group_by(year, REGION) %>%
  mutate(
    TC  = sum(COTOTAL, na.rm = TRUE),
    CC  = sum(!is.na(COTOTAL)),
    CON_mean = (TC - ifelse(is.na(COTOTAL), 0, COTOTAL)) / (CC - as.integer(!is.na(COTOTAL))),
    ln_cm = log(CON_mean),
    TC1 = sum(pincome1_w10, na.rm = TRUE),
    CC1 = sum(!is.na(pincome1_w10)),
    # Authors' EXACT buggy line 349: used TC and CC instead of TC1 and CC1!
    INC_mean_buggy = (TC - ifelse(is.na(pincome1_w10), 0, pincome1_w10)) / (CC - as.integer(!is.na(pincome1_w10))),
    ln_im_buggy = log(INC_mean_buggy),
    # Corrected LOO income mean (still collinear with Region FE!)
    INC_mean_fixed = (TC1 - ifelse(is.na(pincome1_w10), 0, pincome1_w10)) / (CC1 - as.integer(!is.na(pincome1_w10))),
    ln_im_fixed = log(INC_mean_fixed)
  ) %>%
  ungroup() %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    L_ln_ahce = lag(ln_ahce),
    L_ln_perm = lag(ln_perm),
    L_ln_cm   = lag(ln_cm),
    L_ln_im_buggy = lag(ln_im_buggy),
    L_ln_im_fixed = lag(ln_im_fixed),
    L_COTOTAL = lag(COTOTAL),
    L_pincome1_w10 = lag(pincome1_w10)
  ) %>%
  ungroup() %>%
  filter(year == 1) %>%
  mutate(REGION_f = factor(REGION))

# Check algebraic collinearity within Region FE!
res_cot <- resid(lm(L_COTOTAL ~ REGION_f, data = p_iv))
res_cm  <- resid(lm(lag(CON_mean) ~ REGION_f, data = ihds_perm %>% group_by(year, REGION) %>%
                      mutate(TC = sum(COTOTAL, na.rm=T), CC = sum(!is.na(COTOTAL)),
                             CON_mean = (TC - COTOTAL)/(CC - 1)) %>%
                      ungroup() %>% arrange(DISTRICT, year) %>% group_by(DISTRICT) %>%
                      mutate(L_cm = lag(CON_mean)) %>% ungroup() %>% filter(year == 1) %>%
                      mutate(REGION_f = factor(REGION))))
# Cleaner within-region correlation check:
res_ln_ahce <- resid(lm(L_ln_ahce ~ REGION_f, data = p_iv))
res_ln_cm   <- resid(lm(L_ln_cm ~ REGION_f, data = p_iv))
res_ln_perm <- resid(lm(L_ln_perm ~ REGION_f, data = p_iv))
res_ln_im_b <- resid(lm(L_ln_im_buggy ~ REGION_f, data = p_iv))
res_ln_im_f <- resid(lm(L_ln_im_fixed ~ REGION_f, data = p_iv))

cat(sprintf("Within-region correlation(L_ln_ahce, L_ln_cm [LOO cons]):             r = %.6f\n",
            cor(res_ln_ahce, res_ln_cm, use = "complete.obs")))
cat(sprintf("Within-region correlation(L_ln_perm, L_ln_im_buggy [TC - inc]):       r = %.6f\n",
            cor(res_ln_perm, res_ln_im_b, use = "complete.obs")))
cat(sprintf("Within-region correlation(L_ln_perm, L_ln_im_fixed [TC1 - inc]):      r = %.6f\n",
            cor(res_ln_perm, res_ln_im_f, use = "complete.obs")))
cat(sprintf("Number of NEGATIVE INC_mean_buggy values (where pincome1_w10 > TC):   %d\n",
            sum(p_iv$INC_mean_buggy <= 0, na.rm = TRUE)))
cat(sprintf("Mean L_COTOTAL = %.1f vs Mean L_pincome1_w10 = %.1f vs Mean INC_mean_buggy = %.1f (vs fixed %.1f)\n",
            mean(p_iv$L_COTOTAL, na.rm=T), mean(p_iv$L_pincome1_w10, na.rm=T),
            mean(p_iv$INC_mean_buggy, na.rm=T), mean(p_iv$INC_mean_fixed, na.rm=T)))

# Replicate Table A6/A7 2SLS verbatim (and show what happens if Region FE is dropped!)
iv_audit <- bind_rows(
  tsls_cl("A6(1) Authors 2SLS Cons Full (LOO + Region FE, llct UNINSTRUMENTED)",
          "gcons", "L_ln_ahce", "L_ln_cm",
          c("b_list_0609_legal", "llct", "REGION_f", "lcp", "gini_reg", "lhe", "ldassets"), p_iv, "llct"),
  tsls_cl("A6(2) Authors 2SLS Inc Full (BUGGY TC-inc + Region FE, llpm UNINSTRUMENTED)",
          "gperm", "L_ln_perm", "L_ln_im_buggy",
          c("b_list_0609_legal", "llpm", "REGION_f", "lcp", "gini_reg", "lhe", "ldassets"), p_iv, "llpm"),
  tsls_cl("A6(2b) Fixed TC1-inc + Region FE (still collinear!), llpm UNINSTRUMENTED",
          "gperm", "L_ln_perm", "L_ln_im_fixed",
          c("b_list_0609_legal", "llpm", "REGION_f", "lcp", "gini_reg", "lhe", "ldassets"), p_iv, "llpm"),
  tsls_cl("A6(1b) Cons 2SLS: DROP Region FE so LOO is genuine (instrument BOTH L & llct)",
          "gcons", c("L_ln_ahce", "llct"), c("L_ln_cm", "L_ln_cm_T"),
          c("b_list_0609_legal", "lcp", "gini_reg", "lhe", "ldassets"),
          p_iv %>% mutate(L_ln_cm_T = L_ln_cm * b_list_0609_legal), "llct"),
  tsls_cl("A6(2c) Inc 2SLS: DROP Region FE + Fixed TC1-inc (instrument BOTH L & llpm)",
          "gperm", c("L_ln_perm", "llpm"), c("L_ln_im_fixed", "L_ln_im_f_T"),
          c("b_list_0609_legal", "lcp", "gini_reg", "lhe", "ldassets"),
          p_iv %>% mutate(L_ln_im_f_T = L_ln_im_fixed * b_list_0609_legal), "llpm")
)
print(iv_audit %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 180)
write_csv(iv_audit, file.path(out_tab, "02_tableA6_iv_audit.csv"))

# ==============================================================================
# PART 6: APPENDIX TABLE A3 (NSS CONSUMPTION INEQUALITY) AUDIT
# ==============================================================================
cat("\n--- PART 6: APPENDIX TABLE A3 (NSS CONSUMPTION INEQUALITY) AUDIT ---\n")
cpi_wb <- c("2004" = 108.9 / 61.3, "2009" = 108.9 / 89.3, "2011" = 1.0) # World Bank/IMF India CPI (2010=100)
nss_clean <- nss_mof %>%
  mutate(
    mpce30_real     = mpce30 * cpi_wb[as.character(year)],
    mpce30_w5       = winsor_vec(mpce30_real, 0.05, 0.95),
    mpce30_w10_true = winsor_vec(mpce30_real, 0.10, 0.90),
    mpce30_w15_real = winsor_vec(mpce30_real, 0.15, 0.85), # CPI-deflated pooled 15-85%
    mpce30_w15_nom  = winsor_vec(mpce30,      0.15, 0.85)  # SYCB archived nominal pooled 15-85%
  )

nss_dist <- nss_clean %>%
  group_by(DISTRICT, STATEID, year) %>%
  summarise(
    gini_w15_auth = w_gini(mpce30_w15_real),
    gini_w15_nom  = w_gini(mpce30_w15_nom),
    gini_w10_true = w_gini(mpce30_w10_true),
    gini_w5       = w_gini(mpce30_w5),
    gini_unw      = w_gini(mpce30),
    theil_w15_nom = w_theil(mpce30_w15_nom),
    b_ratio_dist_ex = mean(b_ratio_dist_ex, na.rm = TRUE),
    b_list_0609_legal = mean(b_list_0609_legal, na.rm = TRUE),
    c_dispop = mean(c_dispop, na.rm = TRUE),
    br_2005 = mean(mof6_func_open_bnorrb_total_2005, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(DISTRICT) %>%
  filter(n() == 3) %>%
  ungroup() %>%
  mutate(
    lng_w15     = log(gini_w15_auth),
    lng_w15_nom = log(gini_w15_nom),
    lng_w10     = log(gini_w10_true),
    lng_w5      = log(gini_w5),
    lng_unw     = log(gini_unw),
    lnthe_nom   = log(theil_w15_nom)
  )

cat("NSS balanced 3-year panel district count:", length(unique(nss_dist$DISTRICT)), "\n")

nss_audit_list <- list()
for (yr in c(2004, 2009, 2011)) {
  sub <- nss_dist %>% filter(year == yr)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "CPI-Deflated (15-85% winsor, p=1, no covs) Gini",
                                                           sub$gini_w15_auth, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "CPI-Deflated (15-85% winsor, p=1, no covs) Log Gini",
                                                           sub$lng_w15, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "CPI-Deflated (15-85% winsor, p=2, no covs) Gini",
                                                           sub$gini_w15_auth, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT, p = 2)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "CPI-Deflated (15-85% winsor, p=2, no covs) Log Gini",
                                                           sub$lng_w15, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT, p = 2)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "Nominal SYCB (15-85% winsor, p=1, no covs) Gini",
                                                           sub$gini_w15_nom, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "Nominal SYCB (15-85% winsor, p=2, no covs) Log Gini",
                                                           sub$lng_w15_nom, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT, p = 2)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "Nominal SYCB Theil (15-85% winsor, p=1, no covs)",
                                                           sub$theil_w15_nom, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "Nominal SYCB Log Theil (15-85% winsor, p=1, no covs)",
                                                           sub$lnthe_nom, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "Nominal SYCB Theil (15-85% winsor, p=2, no covs)",
                                                           sub$theil_w15_nom, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT, p = 2)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "Nominal SYCB Log Theil (15-85% winsor, p=2, no covs)",
                                                           sub$lnthe_nom, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT, p = 2)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "True 10-90% winsor (p=1, no covs) Gini",
                                                           sub$gini_w10_true, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "5-95% winsor (p=1, no covs) Gini",
                                                           sub$gini_w5, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "UNWINSORIZED mpce30 (p=1, no covs) Gini",
                                                           sub$gini_unw, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "UNWINSORIZED mpce30 (p=1, no covs) Log Gini",
                                                           sub$lng_unw, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nss_audit_list[[length(nss_audit_list)+1]] <- run_rd_row(paste0("NSS_", yr), "UNWINSORIZED mpce30 (p=1, pop+br05 covs) Gini",
                                                           sub$gini_unw, sub$b_ratio_dist_ex, sub$b_list_0609_legal,
                                                           sub[, c("c_dispop", "br_2005")], sub$DISTRICT)
}
nss_audit <- bind_rows(nss_audit_list)
print(nss_audit %>% select(group, spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(nss_audit, file.path(out_tab, "02_tableA3_nss_audit.csv"))

cat("Saved all Part 2 audit CSVs.\n")
