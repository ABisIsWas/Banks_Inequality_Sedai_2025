# ==============================================================================
# 01_replicate_all_main_tables.R
# Exact replication of Tables 1-9 (Main Text) of Sedai, Yasar, Crowder, &
# Bhukta (2025, JMCB): "Banks and Inequality: Evidence from a Nationwide
# Branch Expansion Policy" using the official JMCB replication package.
#
# Records Conventional, Bias-Corrected, and Robust Bias-Corrected RD inference
# side-by-side against published numbers.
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
  library(sandwich)
  library(lmtest)
  library(readr)
})

dir.create(out_tab, recursive = TRUE, showWarnings = FALSE)


cat("========================================================================\n")
cat("REPLICATION OF MAIN TEXT TABLES 1-9: SEDAI ET AL. (2025, JMCB)\n")
cat("========================================================================\n\n")

# Helper: run rdrobust and extract full diagnostics
run_rd <- function(label, table_id, col_id, y, x, fuzzy = NULL, covs = NULL,
                   cluster = NULL, p = 1, c = 0, h = NULL, bwselect = "mserd",
                   masspoints = "off", pub_coef = NA, pub_se = NA, pub_bw = NA,
                   pub_n = NA, pub_stars = "") {
  keep <- !is.na(y) & !is.na(x)
  if (!is.null(fuzzy)) keep <- keep & !is.na(fuzzy)
  if (!is.null(cluster)) keep <- keep & !is.na(cluster)
  if (!is.null(covs)) {
    covs_mat <- as.matrix(covs)
    keep <- keep & complete.cases(covs_mat)
  } else {
    covs_mat <- NULL
  }
  y_k <- as.numeric(y[keep])
  x_k <- as.numeric(x[keep])
  f_k <- if (!is.null(fuzzy)) as.numeric(fuzzy[keep]) else NULL
  c_k <- if (!is.null(covs_mat)) covs_mat[keep, , drop = FALSE] else NULL
  cl_k <- if (!is.null(cluster)) as.numeric(cluster[keep]) else NULL

  fit <- tryCatch(
    rdrobust(
      y = y_k, x = x_k, c = c, fuzzy = f_k, covs = c_k,
      cluster = cl_k, p = p, h = h, bwselect = bwselect,
      masspoints = masspoints
    ),
    error = function(e) {
      cat("ERROR in", label, ":", conditionMessage(e), "\n")
      NULL
    }
  )
  if (is.null(fit)) return(NULL)

  data.frame(
    table = table_id,
    col = col_id,
    label = label,
    N_total = sum(keep),
    N_eff_L = fit$N_h[1],
    N_eff_R = fit$N_h[2],
    bw_h_L = round(fit$bws[1, 1], 1),
    bw_h_R = round(fit$bws[1, 2], 1),
    tau_conv = fit$coef[1],
    se_conv = fit$se[1],
    p_conv = fit$pv[1],
    tau_bc = fit$coef[2],
    se_bc = fit$se[2],
    p_bc = fit$pv[2],
    se_rb = fit$se[3],
    p_rb = fit$pv[3],
    pub_coef = pub_coef,
    pub_se = pub_se,
    pub_bw = pub_bw,
    pub_n = pub_n,
    pub_stars = pub_stars,
    stringsAsFactors = FALSE
  )
}

# Helper: OLS with district-clustered SEs
run_ols_cl <- function(formula, data, cluster_var) {
  m <- lm(formula, data = data)
  cl <- data[[cluster_var]][as.integer(names(residuals(m)))]
  V <- vcovCL(m, cluster = cl, type = "HC1")
  ct <- coeftest(m, vcov. = V)
  list(model = m, ct = ct, n = nobs(m), r2 = summary(m)$r.squared)
}

# Load datasets
ihds_dist <- read_dta(file.path(rep_dir, "ihdsdistrict.dta"))
ihds_perm <- read_dta(file.path(rep_dir, "ihdsbank_perm_final.dta"))
nfhs_dis  <- read_dta(file.path(rep_dir, "MOFxNFHS4_dis.dta"))
icrisat   <- read_dta(file.path(rep_dir, "Mergedfile_ICRISAT.dta"))
c2001     <- read_dta(file.path(rep_dir, "census_2001.dta"))
c2011     <- read_dta(file.path(rep_dir, "census_2011.dta"))

# ==============================================================================
# TABLE 1: DESCRIPTIVE STATISTICS (IHDS 2005 & 2012)
# ==============================================================================
cat("--- TABLE 1: DESCRIPTIVE STATISTICS ---\n")
t1_vars <- c("gini_reg3", "theil3", "WKAGLAB", "WKNONAG", "gini_earn", "WKEARN_w5",
             "ASSETS2005", "POOR", "HHEDUC")
t1_rows <- list()
for (yr in c(0, 1)) {
  sub <- ihds_dist %>% filter(year == yr)
  for (v in t1_vars) {
    x0 <- sub[[v]][sub$b_list_0609_legal == 0]
    x1 <- sub[[v]][sub$b_list_0609_legal == 1]
    tt <- t.test(x0, x1, var.equal = TRUE)
    t1_rows[[length(t1_rows) + 1]] <- data.frame(
      year = ifelse(yr == 0, 2005, 2012), variable = v,
      mean_banked = mean(x0, na.rm = TRUE), sd_banked = sd(x0, na.rm = TRUE), n_banked = sum(!is.na(x0)),
      mean_ub = mean(x1, na.rm = TRUE), sd_ub = sd(x1, na.rm = TRUE), n_ub = sum(!is.na(x1)),
      p_diff = tt$p.value
    )
  }
}
for (yr in c(0, 1)) {
  sub <- ihds_perm %>% filter(year == yr)
  pvars <- if (yr == 0) c("pincome1_w10") else c("pincome1_w10", "gcons", "gperm")
  for (v in pvars) {
    x0 <- sub[[v]][sub$b_list_0609_legal == 0]
    x1 <- sub[[v]][sub$b_list_0609_legal == 1]
    tt <- t.test(x0, x1, var.equal = TRUE)
    t1_rows[[length(t1_rows) + 1]] <- data.frame(
      year = ifelse(yr == 0, 2005, 2012), variable = v,
      mean_banked = mean(x0, na.rm = TRUE), sd_banked = sd(x0, na.rm = TRUE), n_banked = sum(!is.na(x0)),
      mean_ub = mean(x1, na.rm = TRUE), sd_ub = sd(x1, na.rm = TRUE), n_ub = sum(!is.na(x1)),
      p_diff = tt$p.value
    )
  }
}
t1_df <- bind_rows(t1_rows)
print(t1_df %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE)
write_csv(t1_df, file.path(out_tab, "01_table1_descriptive_stats.csv"))

# ==============================================================================
# TABLE 2: BANK PRESENCE AND CONSUMPTION INEQUALITY (IHDS)
# ==============================================================================
cat("\n--- TABLE 2: BANK PRESENCE & CONSUMPTION INEQUALITY ---\n")
d0 <- ihds_dist %>% filter(year == 0)
d1 <- ihds_dist %>% filter(year == 1)

rd_results <- list()

rd_results[[length(rd_results)+1]] <- run_rd(
  "T2(1) Pre Gini (gini_reg3)", "Table 2", "(1)",
  y = d0$gini_reg3, x = d0$b_ratio_dist_ex, fuzzy = d0$b_list_0609_legal,
  covs = d0[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")],
  cluster = d0$DISTRICT, pub_coef = 0.004, pub_se = 0.017, pub_bw = 6329, pub_n = 371, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T2(2) Pre Log Gini (lngini = ln(unwinsorized))", "Table 2", "(2)",
  y = d0$lngini, x = d0$b_ratio_dist_ex, fuzzy = d0$b_list_0609_legal,
  covs = d0[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")],
  cluster = d0$DISTRICT, pub_coef = -0.034, pub_se = 0.070, pub_bw = 5746, pub_n = 371, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T2(3) Post Gini (gini_reg3)", "Table 2", "(3)",
  y = d1$gini_reg3, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")],
  cluster = d1$DISTRICT, pub_coef = -0.025, pub_se = 0.011, pub_bw = 6459, pub_n = 371, pub_stars = "**"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T2(4) Post Log Gini (lngini = ln(unwinsorized))", "Table 2", "(4)",
  y = d1$lngini, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")],
  cluster = d1$DISTRICT, pub_coef = -0.102, pub_se = 0.052, pub_bw = 6717, pub_n = 371, pub_stars = "**"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T2(5) Diff Gini (din3)", "Table 2", "(5)",
  y = d1$din3, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")],
  cluster = d1$DISTRICT, pub_coef = -0.037, pub_se = 0.015, pub_bw = 5831, pub_n = 371, pub_stars = "**"
)

# ==============================================================================
# TABLE 3: BANK PRESENCE AND WEALTH INEQUALITY (NFHS-4, 2015)
# ==============================================================================
cat("\n--- TABLE 3: BANK PRESENCE & WEALTH INEQUALITY (NFHS-4) ---\n")
# Note: authors' Tables_replication.do has NO vce(cluster DISTRICT)!
rd_results[[length(rd_results)+1]] <- run_rd(
  "T3(1) NFHS Gini (unclustered, with c_2006_q1_inv)", "Table 3", "(1)",
  y = nfhs_dis$gini_reg, x = nfhs_dis$b_ratio_dist_ex, fuzzy = nfhs_dis$b_list_0609_legal,
  covs = nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")],
  cluster = NULL, pub_coef = -0.030, pub_se = 0.021, pub_bw = 4625, pub_n = 580, pub_stars = "*"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T3(2) NFHS Log Gini (unclustered, with c_2006_q1_inv)", "Table 3", "(2)",
  y = nfhs_dis$lng, x = nfhs_dis$b_ratio_dist_ex, fuzzy = nfhs_dis$b_list_0609_legal,
  covs = nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")],
  cluster = NULL, pub_coef = -0.146, pub_se = 0.107, pub_bw = 4933, pub_n = 580, pub_stars = "**"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T3(3) NFHS Wealth Index v190 (unclustered, with c_2006_q1_inv)", "Table 3", "(3)",
  y = nfhs_dis$v190, x = nfhs_dis$b_ratio_dist_ex, fuzzy = nfhs_dis$b_list_0609_legal,
  covs = nfhs_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")],
  cluster = NULL, pub_coef = 0.311, pub_se = 0.163, pub_bw = 5219, pub_n = 580, pub_stars = "***"
)

# ==============================================================================
# TABLE 4 & TABLE 5: BETA-CONVERGENCE (OLS)
# ==============================================================================
cat("\n--- TABLE 4 & TABLE 5: BETA-CONVERGENCE ---\n")
p_panel <- ihds_perm %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    L_ln_ahce = lag(ln_ahce),
    L_ln_perm = lag(ln_perm)
  ) %>%
  ungroup() %>%
  filter(year == 1) %>%
  mutate(REGION_f = factor(REGION))

m_t4_1 <- run_ols_cl(gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + gini_reg + lhe + ldassets, p_panel, "DISTRICT")
m_t4_2 <- run_ols_cl(gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + lcp + gini_reg + ldassets + lhe, p_panel, "DISTRICT")
p_bw   <- p_panel %>% filter(b_ratio_dist_ex > -6459 & b_ratio_dist_ex < 6459)
m_t4_3 <- run_ols_cl(gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + gini_reg + ldassets + lhe, p_bw, "DISTRICT")
m_t4_4 <- run_ols_cl(gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + ldassets + lhe + lcp + gini_reg, p_bw, "DISTRICT")

p_hi <- p_panel %>% filter(D == 1)
p_lo <- p_panel %>% filter(D == 0)
m_t5_1 <- run_ols_cl(gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + gini_reg + lhe + ldassets, p_hi, "DISTRICT")
m_t5_2 <- run_ols_cl(gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + ldassets + lhe + lcp + gini_reg, p_hi, "DISTRICT")
m_t5_3 <- run_ols_cl(gcons ~ L_ln_ahce + b_list_0609_legal + llct + REGION_f + lcp + gini_reg + lhe + ldassets, p_lo, "DISTRICT")
m_t5_4 <- run_ols_cl(gperm ~ L_ln_perm + b_list_0609_legal + llpm + REGION_f + ldassets + lhe + lcp + gini_reg, p_lo, "DISTRICT")

extract_conv <- function(res, tbl, col_lbl, term_lag, term_int, pub_int, pub_int_se) {
  ct <- res$ct
  data.frame(
    table = tbl, col = col_lbl, n = res$n, r2 = round(res$r2, 4),
    treat = ct["b_list_0609_legal", 1], treat_se = ct["b_list_0609_legal", 2], treat_p = ct["b_list_0609_legal", 4],
    lag_y = ct[term_lag, 1], lag_y_se = ct[term_lag, 2], lag_y_p = ct[term_lag, 4],
    inter = ct[term_int, 1], inter_se = ct[term_int, 2], inter_p = ct[term_int, 4],
    pub_inter = pub_int, pub_inter_se = pub_int_se,
    stringsAsFactors = FALSE
  )
}
t45_df <- bind_rows(
  extract_conv(m_t4_1, "Table 4", "(1) Full Cons", "L_ln_ahce", "llct", -0.173, 0.0759),
  extract_conv(m_t4_2, "Table 4", "(2) Full Inc",  "L_ln_perm", "llpm", -0.100, 0.0467),
  extract_conv(m_t4_3, "Table 4", "(3) BW Cons",   "L_ln_ahce", "llct", -0.237, 0.0873),
  extract_conv(m_t4_4, "Table 4", "(4) BW Inc",    "L_ln_perm", "llpm", -0.107, 0.0543),
  extract_conv(m_t5_1, "Table 5", "(1) Above Cons","L_ln_ahce", "llct", -0.260, 0.122),
  extract_conv(m_t5_2, "Table 5", "(2) Above Inc", "L_ln_perm", "llpm", -0.128, 0.103),
  extract_conv(m_t5_3, "Table 5", "(3) Below Cons","L_ln_ahce", "llct", -0.317, 0.119),
  extract_conv(m_t5_4, "Table 5", "(4) Below Inc", "L_ln_perm", "llpm", -0.129, 0.156)
)
print(t45_df %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE)
write_csv(t45_df, file.path(out_tab, "01_tables4_5_convergence.csv"))

# ==============================================================================
# TABLE 6: DISTRICT GDP (ICRISAT, 2007-2013)
# ==============================================================================
cat("\n--- TABLE 6: DISTRICT GDP (ICRISAT 2007-2013) ---\n")
winsor <- function(x, lo = 0.01, hi = 0.99) {
  qs <- quantile(x, probs = c(lo, hi), na.rm = TRUE, type = 2)
  pmin(pmax(x, qs[1]), qs[2])
}
ic <- icrisat %>%
  filter(year != "") %>%
  mutate(
    ln_pop = log(c_dispop),
    cgdp = totalcurrentpricesmillionsinrs,
    cgdp_w1 = winsor(cgdp, 0.01, 0.99)
  )
ic_yrs <- sort(unique(ic$year))
pub_t6_c  <- c(29448, 34472, 40070, 59595, 73533, 81942, 87735)
pub_t6_se <- c(20890, 24086, 27795, 32945, 34793, 35107, 37582)
pub_t6_bw <- c(4076, 3971, 4576, 4863, 5008, 4807, 4917)
pub_t6_st <- c("", "", "", "*", "**", "**", "**")

for (i in seq_along(ic_yrs)) {
  sub <- ic %>% filter(year == ic_yrs[i])
  rd_results[[length(rd_results)+1]] <- run_rd(
    paste0("T6(", i, ") ICRISAT GDP ", substr(ic_yrs[i], 1, 4)), "Table 6", paste0("(", i, ")"),
    y = sub$cgdp_w1, x = sub$b_ratio_dist_ex, fuzzy = sub$b_list_0609_legal,
    covs = sub[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")],
    cluster = sub$DISTRICT,
    pub_coef = pub_t6_c[i], pub_se = pub_t6_se[i], pub_bw = pub_t6_bw[i], pub_n = 305, pub_stars = pub_t6_st[i]
  )
}

# ==============================================================================
# TABLE 7: LASSO PREDICTED INCOME
# ==============================================================================
cat("\n--- TABLE 7: LASSO PREDICTED INCOME ---\n")
p0 <- ihds_perm %>% filter(year == 0)
p1 <- ihds_perm %>% filter(year == 1)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T7(1) Pre LASSO Income (pincome1_w10)", "Table 7", "(1)",
  y = p0$pincome1_w10, x = p0$b_ratio_dist_ex, fuzzy = p0$b_list_0609_legal,
  covs = p0[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")],
  cluster = p0$DISTRICT, pub_coef = 6024, pub_se = 8263, pub_bw = 5888, pub_n = 371, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T7(2) Post LASSO Income (pincome1_w10)", "Table 7", "(2)",
  y = p1$pincome1_w10, x = p1$b_ratio_dist_ex, fuzzy = p1$b_list_0609_legal,
  covs = p1[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")],
  cluster = p1$DISTRICT, pub_coef = 13397, pub_se = 7175, pub_bw = 5404, pub_n = 371, pub_stars = "**"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T7(3) Diff LASSO Income (dpw10)", "Table 7", "(3)",
  y = p1$dpw10, x = p1$b_ratio_dist_ex, fuzzy = p1$b_list_0609_legal,
  covs = p1[, c("c_dispop", "mof6_func_open_bnorrb_total_1997", "lpw10")],
  cluster = p1$DISTRICT, pub_coef = 8479.1, pub_se = 4721, pub_bw = 5442, pub_n = 371, pub_stars = "*"
)

# ==============================================================================
# TABLE 8: EMPLOYMENT (IHDS) AND MIGRATION (CENSUS 2001/2011)
# ==============================================================================
cat("\n--- TABLE 8: EMPLOYMENT AND MIGRATION ---\n")
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(1) Pre Agri Wage Emp (WKAGLAB)", "Table 8", "(1)",
  y = d0$WKAGLAB, x = d0$b_ratio_dist_ex, fuzzy = d0$b_list_0609_legal,
  covs = d0[, c("c_dispop", "ln_open5")],
  cluster = d0$DISTRICT, pub_coef = -0.059, pub_se = 0.065, pub_bw = 5710, pub_n = 371, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(2) Pre Non-Agri Wage Emp (WKNONAG)", "Table 8", "(2)",
  y = d0$WKNONAG, x = d0$b_ratio_dist_ex, fuzzy = d0$b_list_0609_legal,
  covs = d0[, c("c_dispop", "ln_open5")],
  cluster = d0$DISTRICT, pub_coef = -0.049, pub_se = 0.038, pub_bw = 6967, pub_n = 371, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(3) Pre Migration 2001 (mig_othdt_mt, no covs)", "Table 8", "(3)",
  y = c2001$mig_othdt_mt, x = c2001$b_ratio_dist_ex, fuzzy = c2001$b_list_0609_legal,
  covs = NULL, cluster = c2001$DISTRICT,
  pub_coef = 16867, pub_se = 24104, pub_bw = 4052, pub_n = 581, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(4) Post Agri Wage Emp (WKAGLAB)", "Table 8", "(4)",
  y = d1$WKAGLAB, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "ln_open5", "lwag")],
  cluster = d1$DISTRICT, pub_coef = -0.061, pub_se = 0.029, pub_bw = 5409, pub_n = 371, pub_stars = "**"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(5) Post Non-Agri Wage Emp (WKNONAG)", "Table 8", "(5)",
  y = d1$WKNONAG, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "ln_open5", "lng", "lwa")],
  cluster = d1$DISTRICT, pub_coef = 0.055, pub_se = 0.033, pub_bw = 5374, pub_n = 371, pub_stars = "*"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(6) Post Migration 2011 (mig_othdt_mt, 2001 br cov)", "Table 8", "(6)",
  y = c2011$mig_othdt_mt, x = c2011$b_ratio_dist_ex, fuzzy = c2011$b_list_0609_legal,
  covs = c2011[, c("c_dispop", "mof6_func_open_bnorrb_total_2001")],
  cluster = c2011$DISTRICT,
  pub_coef = 62419, pub_se = 33944, pub_bw = 4448, pub_n = 581, pub_stars = "**"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(7) First Diff Agri (dag)", "Table 8", "(7)",
  y = d1$dag, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "ln_open5")],
  cluster = d1$DISTRICT, pub_coef = -0.046, pub_se = 0.036, pub_bw = 5287, pub_n = 371, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T8(8) First Diff Non-Agri (dng)", "Table 8", "(8)",
  y = d1$dng, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "ln_open5")],
  cluster = d1$DISTRICT, pub_coef = 0.082, pub_se = 0.036, pub_bw = 5795, pub_n = 371, pub_stars = "**"
)

# ==============================================================================
# TABLE 9: EARNINGS INEQUALITY AND EARNINGS (IHDS)
# ==============================================================================
cat("\n--- TABLE 9: EARNINGS INEQUALITY AND EARNINGS ---\n")
rd_results[[length(rd_results)+1]] <- run_rd(
  "T9(1) Gini Earnings (gini_earn)", "Table 9", "(1)",
  y = d1$gini_earn, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lnge", "ldincome")],
  cluster = d1$DISTRICT, pub_coef = -0.032, pub_se = 0.028, pub_bw = 5446, pub_n = 370, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T9(2) Log Gini Earnings (lnge1)", "Table 9", "(2)",
  y = d1$lnge1, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge", "ldincome")],
  cluster = d1$DISTRICT, pub_coef = -0.115, pub_se = 0.074, pub_bw = 4484, pub_n = 370, pub_stars = "*"
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T9(3) Diff Gini Earnings (dge)", "Table 9", "(3)",
  y = d1$dge, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge", "ldincome")],
  cluster = d1$DISTRICT, pub_coef = -0.030, pub_se = 0.027, pub_bw = 5616, pub_n = 370, pub_stars = ""
)
rd_results[[length(rd_results)+1]] <- run_rd(
  "T9(4) Total Earnings (WKEARN_w5)", "Table 9", "(4)",
  y = d1$WKEARN_w5, x = d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
  covs = d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge")],
  cluster = d1$DISTRICT, pub_coef = 6415.9, pub_se = 4211.5, pub_bw = 4672, pub_n = 371, pub_stars = "*"
)

rd_df <- bind_rows(rd_results)
write_csv(rd_df, file.path(out_tab, "01_main_rd_tables_replication.csv"))

cat("\n=== SUMMARY OF ALL MAIN RD TABLES (CONV vs BC vs ROBUST vs PUBLISHED) ===\n")
print(
  rd_df %>%
    select(table, col, label, bw_h_L, pub_bw, tau_conv, se_conv, p_conv, tau_bc, p_bc, se_rb, p_rb, pub_coef, pub_se, pub_stars) %>%
    mutate(across(where(is.numeric), ~round(.x, 4))),
  row.names = FALSE, width = 200
)

cat("Saved 01_main_rd_tables_replication.csv and 01_tables4_5_convergence.csv.\n")
