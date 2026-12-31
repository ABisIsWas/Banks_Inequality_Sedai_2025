# ==============================================================================
# 06_final_undeflated_and_paper_checks.R
# Reproduces:
#   1. output/tables/09_nss_winsor_diagnostics.csv
#   2. output/tables/09_final_undeflated_rejoinder_checks.csv
#        Undeflated checks for Tables 4, A6, 7(2), 9(4), A4, Fig. 4 & Table A10
#   3. output/tables/10_paper_prose_and_footnote_checks.csv
#        All remaining table cells, prose statistics, and footnote checks:
#        - IHDS 2005 vs 2012 pooled floor shares & Table 1 deflation drop
#        - NFHS-4 quintile relabeling (0-4 / 1-5 / 6-10), MAD, PCA mean + State FE
#        - Table 4 State FE rebuilt common-price means & trimmed actual income
#        - Table A6 leave-one-region-out sensitivity
#        - Table 6 ICRISAT GDP + State FE (all 7 years, linear pop, LODO, trend, growth)
#        - Table A8 2010 intercalibrated night-lights holding raw BW constant
#        - Table 8 same-bandwidth 2005/2012 nonagricultural decomposition & ANCOVA
#        - Table 6 Panel B joint Wald equality tests (h=4,000) & 18-cell Holm adjustment
# ==============================================================================

.get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0) return(dirname(normalizePath(gsub("~\\+~", " ", sub("^--file=", "", farg[1])))))
  if (dir.exists("code")) return(normalizePath("code"))
  normalizePath(".")
}
source(file.path(.get_script_dir(), "00_helpers.R"))
paths    <- get_repo_paths()
rep_dir  <- paths$rep_dir
proc_dir <- paths$proc_dir
out_tab  <- paths$out_tab

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(readr)
  library(rdrobust)
  library(sandwich)
  library(lmtest)
})

hh_path  <- file.path(rep_dir, "ihdsbank.dta")
nss_path <- file.path(rep_dir, "nss_mof.dta")
if (!file.exists(hh_path) || !file.exists(nss_path)) {
  stop("Missing restricted JMCB microdata (ihdsbank.dta or nss_mof.dta). See data/raw/jmcb_replication/README_JMCB_ARCHIVE.txt.")
}

hh      <- read_dta(hh_path)
dist    <- read_dta(file.path(rep_dir, "ihdsdistrict.dta"))
perm    <- read_dta(file.path(rep_dir, "ihdsbank_perm_final.dta"))
nss     <- read_dta(nss_path)
icrisat <- read_dta(file.path(rep_dir, "Mergedfile_ICRISAT.dta"))
c2001   <- read_dta(file.path(rep_dir, "census_2001.dta"))

run_rd <- function(group, spec, y, x, fuzzy, covs = NULL, cluster = NULL, h = NULL, b = NULL) {
  cm <- if (!is.null(covs)) as.matrix(covs) else NULL
  keep <- !is.na(y) & !is.na(x) & !is.na(fuzzy) & is.finite(y) & is.finite(x)
  if (!is.null(cluster)) keep <- keep & !is.na(cluster)
  if (!is.null(cm)) keep <- keep & complete.cases(cm) & apply(cm, 1, function(r) all(is.finite(r)))
  res <- rdrobust(
    y = as.numeric(y[keep]), x = as.numeric(x[keep]),
    fuzzy = as.numeric(fuzzy[keep]),
    covs = if (!is.null(cm)) cm[keep, , drop = FALSE] else NULL,
    p = 1, h = h, b = b,
    cluster = if (!is.null(cluster)) as.numeric(cluster[keep]) else NULL,
    masspoints = "off"
  )
  data.frame(
    group = group, spec = spec,
    N = as.integer(res$N[1] + res$N[2]),
    bw = as.numeric(res$bws[1, 1]),
    est = as.numeric(res$coef[1]),
    se = as.numeric(res$se[1]),
    p_conv = as.numeric(res$pv[1]),
    est_bc = as.numeric(res$coef[2]),
    se_rob = as.numeric(res$se[3]),
    p_rob = as.numeric(res$pv[3]),
    stringsAsFactors = FALSE
  )
}

run_ols_cl <- function(group, spec, fml, dat, term) {
  m <- lm(fml, data = dat)
  cl <- dat$DISTRICT[as.integer(names(residuals(m)))]
  V <- vcovCL(m, cluster = cl, type = "HC1")
  ct <- coeftest(m, vcov. = V)
  data.frame(
    group = group, spec = spec, N = as.integer(nobs(m)), bw = NA_real_,
    est = as.numeric(ct[term, 1]), se = as.numeric(ct[term, 2]),
    p_conv = as.numeric(ct[term, 4]), est_bc = as.numeric(ct[term, 1]),
    se_rob = as.numeric(ct[term, 2]), p_rob = as.numeric(ct[term, 4]),
    stringsAsFactors = FALSE
  )
}

run_tsls_cl <- function(group, spec, y_var, endog_vars, instr_vars, exog_vars, data, report_var) {
  vars_all <- unique(c(y_var, endog_vars, instr_vars, exog_vars, "DISTRICT"))
  dd <- data[complete.cases(data[, vars_all]), ]
  Y <- as.matrix(dd[[y_var]])
  X_exog <- model.matrix(as.formula(paste("~", paste(exog_vars, collapse = " + "))), data = dd)
  qr_e <- qr(X_exog)
  X_exog <- X_exog[, qr_e$pivot[seq_len(qr_e$rank)], drop = FALSE]
  X_endog <- as.matrix(dd[, endog_vars, drop = FALSE])
  Z_excl  <- as.matrix(dd[, instr_vars, drop = FALSE])
  X <- cbind(X_exog, X_endog)
  Z <- cbind(X_exog, Z_excl)
  Pz_X <- Z %*% solve(crossprod(Z), crossprod(Z, X))
  beta <- solve(crossprod(Pz_X, X), crossprod(Pz_X, Y))
  resid <- as.numeric(Y - X %*% beta)
  cl <- dd$DISTRICT
  G <- length(unique(cl)); N <- nrow(dd); K <- ncol(X)
  bread <- solve(crossprod(Pz_X, X))
  u_mat <- Pz_X * resid
  meat <- matrix(0, K, K)
  for (g in unique(cl)) {
    idx <- which(cl == g)
    sg <- colSums(u_mat[idx, , drop = FALSE])
    meat <- meat + tcrossprod(sg)
  }
  V <- (G / (G - 1)) * ((N - 1) / (N - K)) * (bread %*% meat %*% t(bread))
  se <- sqrt(diag(V))
  idx_r <- which(colnames(X) == report_var)
  b <- as.numeric(beta[idx_r]); s <- as.numeric(se[idx_r])
  p <- 2 * pt(-abs(b / s), df = G - 1)
  data.frame(
    group = group, spec = spec, N = as.integer(N), bw = NA_real_,
    est = b, se = s, p_conv = p, est_bc = b, se_rob = s, p_rob = p,
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# 1. NSS NOMINAL POOLED 15-85% WINSORIZATION DIAGNOSTICS
# ==============================================================================
p15_nss <- as.numeric(quantile(nss$mpce30, 0.15, na.rm = TRUE, type = 2))
p85_nss <- as.numeric(quantile(nss$mpce30, 0.85, na.rm = TRUE, type = 2))

nss_diag <- bind_rows(
  nss %>% group_by(year) %>% summarise(
    subset = "All", n = n(),
    mean_mpce30 = mean(mpce30, na.rm = TRUE), median_mpce30 = median(mpce30, na.rm = TRUE),
    p15_floor = p15_nss, p85_ceil = p85_nss,
    pct_floor = mean(mpce30 <= p15_nss, na.rm = TRUE) * 100,
    pct_ceil  = mean(mpce30 >= p85_nss, na.rm = TRUE) * 100, .groups = "drop"
  ),
  nss %>% filter(!is.na(b_list_0609_legal)) %>%
    group_by(year, b_list_0609_legal) %>% summarise(
      n = n(),
      mean_mpce30 = mean(mpce30, na.rm = TRUE), median_mpce30 = median(mpce30, na.rm = TRUE),
      p15_floor = p15_nss, p85_ceil = p85_nss,
      pct_floor = mean(mpce30 <= p15_nss, na.rm = TRUE) * 100,
      pct_ceil  = mean(mpce30 >= p85_nss, na.rm = TRUE) * 100, .groups = "drop"
    ) %>%
    mutate(subset = ifelse(b_list_0609_legal == 1, "Underbanked", "Banked")) %>%
    select(-b_list_0609_legal)
) %>% arrange(year, subset)
write_csv(nss_diag, file.path(out_tab, "09_nss_winsor_diagnostics.csv"))

# ==============================================================================
# 2. FINAL UNDEFLATED REJOINDER CHECKS (09_final_undeflated_rejoinder_checks.csv)
# ==============================================================================
defl_d <- hh %>% group_by(DISTRICT, year) %>% summarise(defl = mean(DEFLATOR, na.rm = TRUE), .groups = "drop")
g05    <- dist %>% filter(year == 0) %>% select(DISTRICT, g05_w10 = gini_reg3)

p_all <- perm %>%
  left_join(defl_d, by = c("DISTRICT", "year")) %>%
  left_join(g05, by = "DISTRICT") %>%
  group_by(year, REGION) %>%
  mutate(
    TC  = sum(COTOTAL, na.rm = TRUE),
    CC  = sum(!is.na(COTOTAL)),
    ln_cm = log((TC - ifelse(is.na(COTOTAL), 0, COTOTAL)) / (CC - as.integer(!is.na(COTOTAL)))),
    TC1 = sum(pincome1_w10, na.rm = TRUE),
    CC1 = sum(!is.na(pincome1_w10)),
    ln_im = log((TC1 - ifelse(is.na(pincome1_w10), 0, pincome1_w10)) / (CC1 - as.integer(!is.na(pincome1_w10))))
  ) %>%
  ungroup() %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    L_ln_ahce = lag(ln_ahce), L_ln_perm = lag(ln_perm),
    L_ln_cm   = lag(ln_cm),   L_ln_im   = lag(ln_im),
    gcons_u   = gcons - log(defl),
    gperm_u   = gperm - log(defl)
  ) %>%
  ungroup() %>%
  filter(year == 1) %>%
  mutate(
    rv = b_ratio_dist_ex, Z_cutoff = as.integer(rv > 0),
    Z_L_ahce = Z_cutoff * L_ln_ahce, Z_L_perm = Z_cutoff * L_ln_perm,
    Z_rv = Z_cutoff * rv,
    rv_L_ahce = rv * L_ln_ahce, Z_rv_L_ahce = Z_cutoff * rv * L_ln_ahce,
    rv_L_perm = rv * L_ln_perm, Z_rv_L_perm = Z_cutoff * rv * L_ln_perm,
    Z_cm_T = L_ln_cm * b_list_0609_legal, Z_im_T = L_ln_im * b_list_0609_legal,
    REGION_f = droplevels(factor(REGION)), STATE_f = droplevels(factor(STATEID))
  )

# Common-scale (undeflated 2012 Rs) actual household INCOME & COTOTAL means
q05_inc <- quantile(hh$INCOME, 0.05, na.rm = TRUE, type = 2)
q95_inc <- quantile(hh$INCOME, 0.95, na.rm = TRUE, type = 2)
inc_common <- hh %>%
  mutate(inc_trim = ifelse(INCOME >= q05_inc & INCOME <= q95_inc, INCOME, NA_real_)) %>%
  group_by(DISTRICT, year) %>%
  summarise(
    inc_raw_m  = mean(INCOME, na.rm = TRUE),
    inc_trim_m = mean(inc_trim, na.rm = TRUE),
    cot_raw_m  = mean(COTOTAL, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    ln_inc_raw  = ifelse(inc_raw_m > 0, log(inc_raw_m), NA_real_),
    L_ln_inc_raw = lag(ln_inc_raw),
    g_inc_raw   = ln_inc_raw - L_ln_inc_raw,
    ln_inc_trim = ifelse(inc_trim_m > 0, log(inc_trim_m), NA_real_),
    L_ln_inc_trim = lag(ln_inc_trim),
    g_inc_trim  = ln_inc_trim - L_ln_inc_trim,
    ln_cot_raw  = ifelse(cot_raw_m > 0, log(cot_raw_m), NA_real_),
    L_ln_cot_raw = lag(ln_cot_raw),
    g_cot_raw   = ln_cot_raw - L_ln_cot_raw
  ) %>%
  ungroup() %>%
  filter(year == 1)

p_all <- p_all %>%
  left_join(inc_common %>% select(DISTRICT, L_ln_inc_raw, g_inc_raw, L_ln_inc_trim, g_inc_trim, L_ln_cot_raw, g_cot_raw), by = "DISTRICT") %>%
  mutate(
    T_L_inc_raw  = b_list_0609_legal * L_ln_inc_raw,
    T_L_inc_trim = b_list_0609_legal * L_ln_inc_trim,
    T_L_cot_raw  = b_list_0609_legal * L_ln_cot_raw
  )

pb <- p_all %>%
  filter(rv > -6459 & rv < 6459) %>%
  mutate(
    REGION_f = droplevels(factor(REGION)), STATE_f = droplevels(factor(STATEID)),
    Z_L_inc_raw = Z_cutoff * L_ln_inc_raw, rv_L_inc_raw = rv * L_ln_inc_raw, Z_rv_L_inc_raw = Z_cutoff * rv * L_ln_inc_raw,
    Z_L_inc_trim = Z_cutoff * L_ln_inc_trim, rv_L_inc_trim = rv * L_ln_inc_trim, Z_rv_L_inc_trim = Z_cutoff * rv * L_ln_inc_trim
  )

rows <- list()
rows[[length(rows)+1]] <- run_ols_cl("T4_Cons", "T4(1) Fix 2012 Deflation + 2005 Cons Gini (Region FE)",
                                     gcons_u ~ L_ln_ahce + b_list_0609_legal + llct + lcp + g05_w10 + lhe + ldassets + REGION_f, p_all, "llct")
rows[[length(rows)+1]] <- run_ols_cl("T4_Cons", "T4(1) Fix 2012 Deflation + 2005 Cons Gini (State FE)",
                                     gcons_u ~ L_ln_ahce + b_list_0609_legal + llct + lcp + g05_w10 + lhe + ldassets + STATE_f, p_all, "llct")
rows[[length(rows)+1]] <- run_ols_cl("T4_Cons", "T4(3) Sharp Diff-in-Disc (undefl + 2005 Gini, Region FE)",
                                     gcons_u ~ L_ln_ahce + Z_cutoff + Z_L_ahce + rv + Z_rv + rv_L_ahce + Z_rv_L_ahce + lcp + g05_w10 + lhe + ldassets + REGION_f, pb, "Z_L_ahce")
rows[[length(rows)+1]] <- run_ols_cl("T4_Cons", "T4(3) Sharp Diff-in-Disc (undefl + 2005 Gini, State FE)",
                                     gcons_u ~ L_ln_ahce + Z_cutoff + Z_L_ahce + rv + Z_rv + rv_L_ahce + Z_rv_L_ahce + lcp + g05_w10 + lhe + ldassets + STATE_f, pb, "Z_L_ahce")
rows[[length(rows)+1]] <- run_tsls_cl("T4_Cons", "T4(3) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, Region FE)",
                                      "gcons_u", c("b_list_0609_legal", "llct"), c("Z_cutoff", "Z_L_ahce"),
                                      c("L_ln_ahce", "rv", "Z_rv", "rv_L_ahce", "Z_rv_L_ahce", "REGION_f", "lcp", "g05_w10", "lhe", "ldassets"), pb, "llct")
rows[[length(rows)+1]] <- run_tsls_cl("T4_Cons", "T4(3) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, State FE)",
                                      "gcons_u", c("b_list_0609_legal", "llct"), c("Z_cutoff", "Z_L_ahce"),
                                      c("L_ln_ahce", "rv", "Z_rv", "rv_L_ahce", "Z_rv_L_ahce", "STATE_f", "lcp", "g05_w10", "lhe", "ldassets"), pb, "llct")

rows[[length(rows)+1]] <- run_ols_cl("T4_Inc", "T4(2) Fix 2012 Deflation Only (Region FE)",
                                     gperm_u ~ L_ln_perm + b_list_0609_legal + llpm + lcp + gini_reg + lhe + ldassets + REGION_f, p_all, "llpm")
rows[[length(rows)+1]] <- run_ols_cl("T4_Inc", "T4(2) Fix 2012 Deflation + 2005 Cons Gini (Region FE)",
                                     gperm_u ~ L_ln_perm + b_list_0609_legal + llpm + lcp + g05_w10 + lhe + ldassets + REGION_f, p_all, "llpm")
rows[[length(rows)+1]] <- run_ols_cl("T4_Inc", "T4(2) Actual Income Common-Scale Raw Mean (Full OLS, Region FE)",
                                     g_inc_raw ~ L_ln_inc_raw + b_list_0609_legal + T_L_inc_raw + lcp + g05_w10 + lhe + ldassets + REGION_f, p_all, "T_L_inc_raw")
rows[[length(rows)+1]] <- run_tsls_cl("T4_Inc", "T4(4) Actual Income Common-Scale Raw Mean (Fuzzy DiD, Region FE)",
                                      "g_inc_raw", c("b_list_0609_legal", "T_L_inc_raw"), c("Z_cutoff", "Z_L_inc_raw"),
                                      c("L_ln_inc_raw", "rv", "Z_rv", "rv_L_inc_raw", "Z_rv_L_inc_raw", "REGION_f", "lcp", "g05_w10", "lhe", "ldassets"), pb, "T_L_inc_raw")
rows[[length(rows)+1]] <- run_ols_cl("T4_Inc", "T4(4) Sharp Diff-in-Disc (undefl + 2005 Gini, Region FE)",
                                     gperm_u ~ L_ln_perm + Z_cutoff + Z_L_perm + rv + Z_rv + rv_L_perm + Z_rv_L_perm + lcp + g05_w10 + lhe + ldassets + REGION_f, pb, "Z_L_perm")
rows[[length(rows)+1]] <- run_tsls_cl("T4_Inc", "T4(4) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, Region FE)",
                                      "gperm_u", c("b_list_0609_legal", "llpm"), c("Z_cutoff", "Z_L_perm"),
                                      c("L_ln_perm", "rv", "Z_rv", "rv_L_perm", "Z_rv_L_perm", "REGION_f", "lcp", "g05_w10", "lhe", "ldassets"), pb, "llpm")
rows[[length(rows)+1]] <- run_tsls_cl("T4_Inc", "T4(4) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, State FE)",
                                      "gperm_u", c("b_list_0609_legal", "llpm"), c("Z_cutoff", "Z_L_perm"),
                                      c("L_ln_perm", "rv", "Z_rv", "rv_L_perm", "Z_rv_L_perm", "STATE_f", "lcp", "g05_w10", "lhe", "ldassets"), pb, "llpm")

rows[[length(rows)+1]] <- run_tsls_cl("A6_IV", "A6(1) Cons 2SLS Corrected (No Reg FE, both IV'd, undefl + 2005 Gini)",
                                      "gcons_u", c("L_ln_ahce", "llct"), c("L_ln_cm", "Z_cm_T"),
                                      c("b_list_0609_legal", "lcp", "g05_w10", "lhe", "ldassets"), p_all, "llct")
rows[[length(rows)+1]] <- run_tsls_cl("A6_IV", "A6(2) Inc 2SLS Corrected (No Reg FE, both IV'd, undefl + 2005 Gini)",
                                      "gperm_u", c("L_ln_perm", "llpm"), c("L_ln_im", "Z_im_T"),
                                      c("b_list_0609_legal", "lcp", "g05_w10", "lhe", "ldassets"), p_all, "llpm")

perm_u <- perm %>%
  left_join(defl_d, by = c("DISTRICT", "year")) %>%
  mutate(pinc_u = ifelse(year == 1, pincome1 / defl, pincome1)) %>%
  group_by(year) %>%
  mutate(pinc_u_w10 = winsor_vec(pinc_u, 0.10, 0.90)) %>%
  ungroup()
p1_u <- perm_u %>% filter(year == 1)
st_fe_p <- state_fe_matrix(p1_u$STATEID)

rows[[length(rows)+1]] <- run_rd("T7_T9", "T7(2) Undeflated LASSO Income + State FE",
                                 p1_u$pinc_u_w10, p1_u$b_ratio_dist_ex, p1_u$b_list_0609_legal,
                                 cbind(p1_u[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], st_fe_p), p1_u$DISTRICT)

d1_u <- dist %>% left_join(defl_d, by = c("DISTRICT", "year")) %>% filter(year == 1)
d0_w <- dist %>% filter(year == 0) %>% select(DISTRICT, wkearn0 = WKEARN_w5)
d1_u <- d1_u %>% left_join(d0_w, by = "DISTRICT") %>% mutate(wkearn_u = WKEARN_w5 / defl)
st_fe_d <- state_fe_matrix(d1_u$STATEID)

rows[[length(rows)+1]] <- run_rd("T7_T9", "T9(4) Undeflated Total Earnings + 2005 Lag",
                                 d1_u$wkearn_u, d1_u$b_ratio_dist_ex, d1_u$b_list_0609_legal,
                                 d1_u[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge", "wkearn0")], d1_u$DISTRICT)
rows[[length(rows)+1]] <- run_rd("T7_T9", "T9(4) Undeflated Total Earnings + Lag + State FE",
                                 d1_u$wkearn_u, d1_u$b_ratio_dist_ex, d1_u$b_list_0609_legal,
                                 cbind(d1_u[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge", "wkearn0")], st_fe_d), d1_u$DISTRICT)

hh$cot_w5_u <- winsor_vec(hh$COTOTAL, 0.05, 0.95)
ru_u <- hh %>% group_by(DISTRICT, year) %>% summarise(
  gr_w5_u = w_gini(cot_w5_u[URBAN == 0], WT2012[URBAN == 0]),
  gu_w5_u = w_gini(cot_w5_u[URBAN == 1], WT2012[URBAN == 1]),
  gr_unw  = w_gini(COTOTAL[URBAN == 0], WT2012[URBAN == 0]),
  gu_unw  = w_gini(COTOTAL[URBAN == 1], WT2012[URBAN == 1]),
  .groups = "drop"
)
d_ru <- dist %>% left_join(ru_u, by = c("DISTRICT", "year")) %>%
  arrange(DISTRICT, year) %>% group_by(DISTRICT) %>%
  mutate(l_gr_w5_u = lag(gr_w5_u), l_gu_w5_u = lag(gu_w5_u),
         l_gr_unw = lag(gr_unw), l_gu_unw = lag(gu_unw)) %>%
  ungroup() %>% filter(year == 1)

rows[[length(rows)+1]] <- run_rd("A4_RU", "A4 Rural Gini (5-95% Undeflated, SYCB Controls)",
                                 d_ru$gr_w5_u, d_ru$b_ratio_dist_ex, d_ru$b_list_0609_legal,
                                 d_ru[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "l_gr_w5_u", "ldassets")], d_ru$DISTRICT)
rows[[length(rows)+1]] <- run_rd("A4_RU", "A4 Rural Gini (Unwinsorized, SYCB Controls)",
                                 d_ru$gr_unw, d_ru$b_ratio_dist_ex, d_ru$b_list_0609_legal,
                                 d_ru[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "l_gr_unw", "ldassets")], d_ru$DISTRICT)
rows[[length(rows)+1]] <- run_rd("A4_RU", "A4 Urban Gini (5-95% Undeflated, SYCB Controls)",
                                 d_ru$gu_w5_u, d_ru$b_ratio_dist_ex, d_ru$b_list_0609_legal,
                                 d_ru[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "l_gu_w5_u", "ldassets")], d_ru$DISTRICT)
rows[[length(rows)+1]] <- run_rd("A4_RU", "A4 Urban Gini (Unwinsorized, SYCB Controls)",
                                 d_ru$gu_unw, d_ru$b_ratio_dist_ex, d_ru$b_list_0609_legal,
                                 d_ru[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "l_gu_unw", "ldassets")], d_ru$DISTRICT)

hh_pre <- hh %>% filter(year == 0) %>%
  mutate(t2005 = ntile(INCOME, 3)) %>%
  select(HHBASE2, t2005) %>%
  distinct(HHBASE2, .keep_all = TRUE)

h2 <- hh %>% filter(SURVEY == 2) %>%
  left_join(hh_pre, by = "HHBASE2") %>%
  mutate(ln_cot_u = ifelse(COTOTAL > 0, log(COTOTAL), NA_real_))

for (k in 1:3) {
  lbl <- c("Low", "Middle", "High")[k]
  sub <- h2 %>% filter(t2005 == k)
  rows[[length(rows)+1]] <- run_rd("Terc_Pre2005_Undefl", paste0("Pre-2005 ", lbl, ": Undefl Log Cons (All)"),
                                   sub$ln_cot_u, sub$b_ratio_dist_ex, sub$b_list_0609_legal,
                                   sub[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub$DISTRICT)
  sub_r <- sub %>% filter(URBAN == 0)
  rows[[length(rows)+1]] <- run_rd("Terc_Pre2005_Undefl", paste0("Pre-2005 ", lbl, ": Undefl Log Cons (Rural)"),
                                   sub_r$ln_cot_u, sub_r$b_ratio_dist_ex, sub_r$b_list_0609_legal,
                                   sub_r[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_r$DISTRICT)
  sub_u <- sub %>% filter(URBAN == 1)
  rows[[length(rows)+1]] <- run_rd("Terc_Pre2005_Undefl", paste0("Pre-2005 ", lbl, ": Undefl Log Cons (Urban)"),
                                   sub_u$ln_cot_u, sub_u$b_ratio_dist_ex, sub_u$b_list_0609_legal,
                                   sub_u[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_u$DISTRICT)
}

out_df <- bind_rows(rows)
write_csv(out_df, file.path(out_tab, "09_final_undeflated_rejoinder_checks.csv"))
cat("Saved 09_final_undeflated_rejoinder_checks.csv\n")

# ==============================================================================
# 3. COMPREHENSIVE PROSE, TABLE, & FOOTNOTE VERIFICATION CSV (10_...)
# ==============================================================================
cat("=== 3. PROSE, TABLE, & FOOTNOTE DIAGNOSTIC CHECKS (10_paper_prose_and_footnote_checks.csv) ===\n")
extra <- list()
add_x <- function(grp, spc, N = NA_integer_, bw = NA_real_, est = NA_real_, se = NA_real_,
                  p_conv = NA_real_, est_bc = NA_real_, se_rob = NA_real_, p_rob = NA_real_) {
  extra[[length(extra) + 1]] <<- data.frame(
    group = grp, spec = spc, N = as.integer(N), bw = as.numeric(bw),
    est = as.numeric(est), se = as.numeric(se), p_conv = as.numeric(p_conv),
    est_bc = as.numeric(est_bc), se_rob = as.numeric(se_rob), p_rob = as.numeric(p_rob),
    stringsAsFactors = FALSE
  )
}

# 3A. IHDS double-deflation floor shares & Table 1 drop (Sec 1, Sec 2.1, FN 2)
hh_d <- hh %>% mutate(co_bug = ifelse(year == 1, COTOTAL * DEFLATOR, COTOTAL))
p10_bug <- as.numeric(quantile(hh_d$co_bug, 0.10, na.rm = TRUE))
hh_v <- hh_d %>% filter(!is.na(co_bug))
add_x("IHDS_Floor", "2005 overall % below pooled 10% floor", sum(hh_v$year == 0), est = mean(hh_v$co_bug[hh_v$year == 0] <= p10_bug) * 100)
add_x("IHDS_Floor", "2012 overall % below pooled 10% floor", sum(hh_v$year == 1), est = mean(hh_v$co_bug[hh_v$year == 1] <= p10_bug) * 100)
add_x("IHDS_Floor", "2012 underbanked % below pooled 10% floor", sum(hh_v$year == 1 & hh_v$b_list_0609_legal == 1),
      est = mean(hh_v$co_bug[hh_v$year == 1 & hh_v$b_list_0609_legal == 1] <= p10_bug) * 100)
add_x("IHDS_Floor", "2012 banked % below pooled 10% floor", sum(hh_v$year == 1 & hh_v$b_list_0609_legal == 0),
      est = mean(hh_v$co_bug[hh_v$year == 1 & hh_v$b_list_0609_legal == 0] <= p10_bug) * 100)
add_x("IHDS_Floor", "2005 underbanked % below pooled 10% floor (FN 2)", sum(hh_v$year == 0 & hh_v$b_list_0609_legal == 1),
      est = mean(hh_v$co_bug[hh_v$year == 0 & hh_v$b_list_0609_legal == 1] <= p10_bug) * 100)
add_x("IHDS_Floor", "2005 banked % below pooled 10% floor (FN 2)", sum(hh_v$year == 0 & hh_v$b_list_0609_legal == 0),
      est = mean(hh_v$co_bug[hh_v$year == 0 & hh_v$b_list_0609_legal == 0] <= p10_bug) * 100)
add_x("IHDS_Floor", "2005->2012 buggy mean log cons change", nrow(perm) / 2,
      est = mean(perm$gcons[perm$year == 1], na.rm = TRUE))
add_x("IHDS_Floor", "2005->2012 buggy mean consumption % change", sum(hh_v$year == 1),
      est = (mean(hh_v$co_bug[hh_v$year == 1]) / mean(hh_v$co_bug[hh_v$year == 0]) - 1) * 100)
add_x("IHDS_Floor", "2005->2012 buggy mean WKEARN_w5 % change", sum(dist$year == 1),
      est = (mean(dist$WKEARN_w5[dist$year == 1], na.rm = TRUE) / mean(dist$WKEARN_w5[dist$year == 0], na.rm = TRUE) - 1) * 100)

# 3B. NFHS-4 quintile relabeling (0-4, 1-5, 6-10), MAD, & PCA mean + State FE (Sec 3, FN 8)
nf_proc <- file.path(proc_dir, "nfhs4_district_households.csv")
if (file.exists(nf_proc)) {
  nfd <- read_csv(nf_proc, show_col_types = FALSE)
  cov_nf <- nfd[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")]
  st_nfd <- state_fe_matrix(nfd$STATEID)
  extra[[length(extra)+1]] <- run_rd("NFHS_Relabel", "HH Quintile Gini relabeled 0-4 (SYCB covs, clustered)",
                                     nfd$hh_gini_hv270_04, nfd$b_ratio_dist_ex, nfd$b_list_0609_legal, cov_nf, nfd$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("NFHS_Relabel", "HH Quintile Gini labeled 1-5 (SYCB covs, clustered)",
                                     nfd$hh_gini_hv270, nfd$b_ratio_dist_ex, nfd$b_list_0609_legal, cov_nf, nfd$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("NFHS_Relabel", "HH Quintile Gini relabeled 6-10 (SYCB covs, clustered)",
                                     nfd$hh_gini_hv270_610, nfd$b_ratio_dist_ex, nfd$b_list_0609_legal, cov_nf, nfd$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("NFHS_Relabel", "HH Quintile scale-free MAD (SYCB covs, clustered)",
                                     nfd$hh_mad_hv270, nfd$b_ratio_dist_ex, nfd$b_list_0609_legal, cov_nf, nfd$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("NFHS_Relabel", "HH Continuous PCA Wealth IQR (SYCB covs, clustered)",
                                     nfd$hh_iqr_hv271, nfd$b_ratio_dist_ex, nfd$b_list_0609_legal, cov_nf, nfd$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("NFHS_Relabel", "HH Continuous PCA Wealth Mean + State FE (FN 8)",
                                     nfd$hh_mean_hv271, nfd$b_ratio_dist_ex, nfd$b_list_0609_legal, cbind(cov_nf, st_nfd), nfd$DISTRICT)
}

# 3C. Table 4 State FE on rebuilt common-price means & trimmed actual income + Table A6 leave-one-region-out
extra[[length(extra)+1]] <- run_ols_cl("T4_Extra", "T4(1) Rebuilt common-price cons means (State FE + 2005 Gini)",
                                       g_cot_raw ~ L_ln_cot_raw + b_list_0609_legal + T_L_cot_raw + lcp + g05_w10 + lhe + ldassets + STATE_f, p_all, "T_L_cot_raw")
extra[[length(extra)+1]] <- run_ols_cl("T4_Extra", "T4(2) Actual Income Common-Scale Trimmed 5-95% (Full OLS, Region FE)",
                                       g_inc_trim ~ L_ln_inc_trim + b_list_0609_legal + T_L_inc_trim + lcp + g05_w10 + lhe + ldassets + REGION_f, p_all, "T_L_inc_trim")
extra[[length(extra)+1]] <- run_tsls_cl("T4_Extra", "T4(4) Actual Income Common-Scale Trimmed 5-95% (Fuzzy DiD, Region FE)",
                                        "g_inc_trim", c("b_list_0609_legal", "T_L_inc_trim"), c("Z_cutoff", "Z_L_inc_trim"),
                                        c("L_ln_inc_trim", "rv", "Z_rv", "rv_L_inc_trim", "Z_rv_L_inc_trim", "REGION_f", "lcp", "g05_w10", "lhe", "ldassets"), pb, "T_L_inc_trim")

# Leave-one-region-out for Table A6 income IV
loro_ests <- sapply(sort(unique(p_all$REGION)), function(rg) {
  sub_rg <- p_all %>% filter(REGION != rg)
  run_tsls_cl("A6_LORO", paste0("Drop region ", rg),
              "gperm_u", c("L_ln_perm", "llpm"), c("L_ln_im", "Z_im_T"),
              c("b_list_0609_legal", "lcp", "g05_w10", "lhe", "ldassets"), sub_rg, "llpm")$est
})
worst_rg <- sort(unique(p_all$REGION))[which.max(abs(loro_ests))]
add_x("A6_LORO", paste0("Table A6 Income IV worst leave-one-region-out (drop region ", worst_rg, ")"),
      N = sum(p_all$REGION != worst_rg), est = loro_ests[which.max(abs(loro_ests))])

# 3D. Table 6 ICRISAT GDP + State FE (all 7 years, linear pop, LODO, real GDP trend & 2007-2013 growth)
icr <- icrisat %>%
  filter(year != "", !is.na(STATEID), !is.na(c_dispop), !is.na(b_ratio_dist_ex)) %>%
  mutate(
    yr_num      = as.integer(substr(year, 1, 4)),
    gdp_nom     = totalcurrentpricesmillionsinrs,
    gdp_real    = totalconstantpricesmillionsinrs,
    gdp_pc      = percapitacurrentprices1000inrs,
    gdp_nom_w1  = winsor_vec(gdp_nom, 0.01, 0.99),
    gdp_real_w1 = winsor_vec(gdp_real, 0.01, 0.99),
    gdp_pc_w1   = winsor_vec(gdp_pc, 0.01, 0.99),
    ln_gdp_nom  = ifelse(gdp_nom > 0, log(gdp_nom), NA_real_),
    ln_gdp_real = ifelse(gdp_real > 0, log(gdp_real), NA_real_),
    ln_gdp_pc   = ifelse(gdp_pc_w1 > 0, log(gdp_pc_w1), NA_real_),
    ln_pop      = log(c_dispop)
  )

for (yr in 2007:2013) {
  sy <- icr %>% filter(yr_num == yr)
  st_y <- model.matrix(~ factor(STATEID), data = sy)[, -1, drop = FALSE]
  c_sy <- sy[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")]
  extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", paste0("T6 Nominal Total GDP ", yr, " + State FE"),
                                     sy$gdp_nom_w1, sy$b_ratio_dist_ex, sy$b_list_0609_legal, cbind(c_sy, st_y), sy$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", paste0("T6 Real Total GDP ", yr, " + State FE"),
                                     sy$gdp_real_w1, sy$b_ratio_dist_ex, sy$b_list_0609_legal, cbind(c_sy, st_y), sy$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", paste0("T6 Per-Capita GDP ", yr, " + State FE"),
                                     sy$gdp_pc_w1, sy$b_ratio_dist_ex, sy$b_list_0609_legal, cbind(c_sy, st_y), sy$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", paste0("T6 Log Per-Capita GDP ", yr, " + State FE"),
                                     sy$ln_gdp_pc, sy$b_ratio_dist_ex, sy$b_list_0609_legal, cbind(c_sy, st_y), sy$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", paste0("T6 Log Nominal GDP ", yr, " + State FE"),
                                     sy$ln_gdp_nom, sy$b_ratio_dist_ex, sy$b_list_0609_legal, cbind(c_sy, st_y), sy$DISTRICT)
  extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", paste0("T6 Log Real GDP ", yr, " + State FE"),
                                     sy$ln_gdp_real, sy$b_ratio_dist_ex, sy$b_list_0609_legal, cbind(c_sy, st_y), sy$DISTRICT)
}
# 2013 linear population check + leave-one-district-out check
s13 <- icr %>% filter(yr_num == 2013)
st13 <- model.matrix(~ factor(STATEID), data = s13)[, -1, drop = FALSE]
extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", "T6 Nominal Total GDP 2013 + State FE (linear pop)",
                                   s13$gdp_nom_w1, s13$b_ratio_dist_ex, s13$b_list_0609_legal,
                                   cbind(s13[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st13), s13$DISTRICT)
extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", "T6 Real Total GDP 2013 + State FE (linear pop)",
                                   s13$gdp_real_w1, s13$b_ratio_dist_ex, s13$b_list_0609_legal,
                                   cbind(s13[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st13), s13$DISTRICT)

# Leave-one-district-out (LODO) check on Table 6(7) Nominal Total GDP 2013 + State FE
lodo_res <- lapply(s13$DISTRICT[abs(s13$b_ratio_dist_ex) <= 5000], function(dd_drop) {
  sub <- s13 %>% filter(DISTRICT != dd_drop)
  st_sub <- model.matrix(~ factor(STATEID), data = sub)[, -1, drop = FALSE]
  tryCatch(
    run_rd("T6_LODO", paste0("Drop DISTRICT ", dd_drop),
           sub$gdp_nom_w1, sub$b_ratio_dist_ex, sub$b_list_0609_legal,
           cbind(sub[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")], st_sub), sub$DISTRICT),
    error = function(e) NULL
  )
})
lodo_df <- bind_rows(lodo_res)
if (nrow(lodo_df) > 0) {
  max_i <- which.max(lodo_df$p_rob)
  add_x("T6_GDP_SFE", paste0("T6 Nominal Total GDP 2013 + State FE worst LODO (", lodo_df$spec[max_i], ")"),
        N = lodo_df$N[max_i], bw = lodo_df$bw[max_i], est = lodo_df$est[max_i], se = lodo_df$se[max_i],
        p_conv = lodo_df$p_conv[max_i], est_bc = lodo_df$est_bc[max_i], se_rob = lodo_df$se_rob[max_i],
        p_rob = lodo_df$p_rob[max_i])
  add_x("T6_GDP_SFE", "T6 Nominal Total GDP 2013 + State FE LODO count with p_rob >= 0.05",
        N = nrow(lodo_df), est = sum(lodo_df$p_rob >= 0.05, na.rm = TRUE))
}

# Annual log real GDP trend (2007-2012) & 2007-2013 log real GDP growth + State FE
gdp_tr <- icr %>%
  filter(yr_num >= 2007 & yr_num <= 2012, !is.na(ln_gdp_real)) %>%
  group_by(DISTRICT) %>%
  summarise(
    trend_07_12 = if (n() >= 3) coef(lm(ln_gdp_real ~ yr_num))[2] else NA_real_,
    .groups = "drop"
  )
gdp_gr <- icr %>%
  filter(yr_num %in% c(2007, 2013)) %>%
  select(DISTRICT, yr_num, ln_gdp_real) %>%
  group_by(DISTRICT) %>%
  summarise(
    g07_13 = if (all(c(2007, 2013) %in% yr_num)) ln_gdp_real[yr_num == 2013][1] - ln_gdp_real[yr_num == 2007][1] else NA_real_,
    .groups = "drop"
  )
s13_g <- s13 %>% left_join(gdp_tr, by = "DISTRICT") %>% left_join(gdp_gr, by = "DISTRICT")
extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", "T6 Log Real GDP Annual Trend (2007-2012) + State FE",
                                   s13_g$trend_07_12, s13_g$b_ratio_dist_ex, s13_g$b_list_0609_legal,
                                   cbind(s13_g[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")], st13), s13_g$DISTRICT)
extra[[length(extra)+1]] <- run_rd("T6_GDP_SFE", "T6 Log Real GDP Growth (2007-2013) + State FE",
                                   s13_g$g07_13, s13_g$b_ratio_dist_ex, s13_g$b_list_0609_legal,
                                   cbind(s13_g[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")], st13), s13_g$DISTRICT)

# 3E. Table A8: 2010 intercalibrated lights holding 2010 raw-luminosity BW (h=2001.7) & covariates constant
dmsp_proc <- file.path(proc_dir, "shrug_dmsp_pc01dist.csv")
if (file.exists(dmsp_proc)) {
  dmsp_pc01 <- read_csv(dmsp_proc, show_col_types = FALSE)
  c01_ids <- c2001 %>% select(DISTRICT, STATEID, st_code, dist_code, a_region, b_list_0609_legal, b_ratio_dist_ex,
                              c_dispop, br96 = mof6_func_open_bnorrb_total_1996) %>%
    mutate(pc01_st = as.integer(st_code), pc01_dt = as.integer(dist_code))
  dm <- inner_join(c01_ids, dmsp_pc01, by = c("pc01_st", "pc01_dt"))
  b05 <- dm %>% filter(year == 2005) %>% select(DISTRICT, b05_raw = shrid_mean_raw, b05_cal = shrid_mean_cal)
  dm10 <- dm %>% filter(year == 2010) %>% left_join(b05, by = "DISTRICT") %>%
    mutate(d_mean_raw = shrid_mean_raw - b05_raw, d_mean_cal = shrid_mean_cal - b05_cal)
  reg_lvls <- sort(unique(dm10$a_region))
  for (ri in seq_len(min(6, length(reg_lvls)))) dm10[[paste0("r", ri)]] <- as.integer(dm10$a_region == reg_lvls[ri])
  cov10 <- dm10[, c("br96", "c_dispop", "r1", "r2", "r3", "r4", "r5", "r6")]
  r_raw10 <- rdrobust(dm10$d_mean_raw, dm10$b_ratio_dist_ex, fuzzy = dm10$b_list_0609_legal,
                      covs = as.matrix(cov10), p = 1, cluster = dm10$DISTRICT, masspoints = "off")
  extra[[length(extra)+1]] <- run_rd("A8_FixedBW", "2010 Intercalibrated lights at exact 2010 raw-lights (h,b)",
                                     dm10$d_mean_cal, dm10$b_ratio_dist_ex, dm10$b_list_0609_legal,
                                     cov10, dm10$DISTRICT, h = r_raw10$bws[1, 1], b = r_raw10$bws[2, 1])
}

# 3F. Table 8: Same-BW (h, b from dng + State FE) decomposition of nonagricultural wage share & ANCOVA
d_nonag <- dist %>% arrange(DISTRICT, year) %>% group_by(DISTRICT) %>%
  mutate(l_nonag = lag(WKNONAG), dng = WKNONAG - lag(WKNONAG)) %>% ungroup()
d0_na <- d_nonag %>% filter(year == 0)
d1_na <- d_nonag %>% filter(year == 1)
st_na0 <- model.matrix(~ factor(STATEID), data = d0_na)[, -1, drop = FALSE]
st_na1 <- model.matrix(~ factor(STATEID), data = d1_na)[, -1, drop = FALSE]
r_dng0 <- rdrobust(d1_na$dng, d1_na$b_ratio_dist_ex, fuzzy = d1_na$b_list_0609_legal,
                   covs = as.matrix(cbind(d1_na[, c("c_dispop", "ln_open5")], st_na1)),
                   p = 1, cluster = d1_na$DISTRICT, masspoints = "off")
h_dng0 <- as.numeric(r_dng0$bws[1, 1])
b_dng0 <- as.numeric(r_dng0$bws[2, 1])
extra[[length(extra)+1]] <- run_rd("T8_Decomp", "T8 2005 WKNONAG + State FE at same dng (h,b)",
                                   d0_na$WKNONAG, d0_na$b_ratio_dist_ex, d0_na$b_list_0609_legal,
                                   cbind(d0_na[, c("c_dispop", "ln_open5")], st_na0), d0_na$DISTRICT, h = h_dng0, b = b_dng0)
extra[[length(extra)+1]] <- run_rd("T8_Decomp", "T8 2012 WKNONAG + State FE at same dng (h,b)",
                                   d1_na$WKNONAG, d1_na$b_ratio_dist_ex, d1_na$b_list_0609_legal,
                                   cbind(d1_na[, c("c_dispop", "ln_open5")], st_na1), d1_na$DISTRICT, h = h_dng0, b = b_dng0)
extra[[length(extra)+1]] <- run_rd("T8_Decomp", "T8 2012 WKNONAG ANCOVA (+2005 share + State FE, same dng h,b)",
                                   d1_na$WKNONAG, d1_na$b_ratio_dist_ex, d1_na$b_list_0609_legal,
                                   cbind(d1_na[, c("c_dispop", "ln_open5", "l_nonag")], st_na1), d1_na$DISTRICT, h = h_dng0, b = b_dng0)

# 3G. Table 6 Panel B: Joint Wald equality tests across low/middle/high pre-2005 terciles (h=4000) & 18-cell Holm adjustment
wald_terc <- function(y_var, lbl) {
  dd <- h2 %>% filter(!is.na(t2005), !is.na(.data[[y_var]]), abs(b_ratio_dist_ex) <= 4000) %>%
    mutate(
      w_tri = pmax(0, 1 - abs(b_ratio_dist_ex) / 4000),
      Z = as.integer(b_ratio_dist_ex > 0),
      T_tr = b_list_0609_legal,
      rv = b_ratio_dist_ex / 1000,
      pop_m = c_dispop / 1e6,
      t_f = factor(t2005),
      t2 = as.integer(t2005 == 2), t3 = as.integer(t2005 == 3),
      T1 = T_tr * (t2005 == 1), T2 = T_tr * (t2005 == 2), T3 = T_tr * (t2005 == 3),
      Z1 = Z * (t2005 == 1), Z2 = Z * (t2005 == 2), Z3 = Z * (t2005 == 3)
    )
  X_ex <- model.matrix(~ t2 + t3 + rv * t_f + I(rv * Z) * t_f + (pop_m + mof6_func_open_bnorrb_total_2005) * t_f, data = dd)
  qr_e <- qr(X_ex); X_ex <- X_ex[, qr_e$pivot[seq_len(qr_e$rank)], drop = FALSE]
  X_en <- as.matrix(dd[, c("T1", "T2", "T3")])
  Z_ex <- as.matrix(dd[, c("Z1", "Z2", "Z3")])
  sw <- sqrt(dd$w_tri)
  X <- cbind(X_ex, X_en) * sw; Zmat <- cbind(X_ex, Z_ex) * sw; Y <- dd[[y_var]] * sw
  Pz_X <- Zmat %*% solve(crossprod(Zmat), crossprod(Zmat, X))
  beta <- solve(crossprod(Pz_X, X), crossprod(Pz_X, Y))
  res  <- as.numeric(Y - X %*% beta)
  bread <- solve(crossprod(Pz_X, X))
  u_mat <- Pz_X * res
  cl <- dd$DISTRICT; G <- length(unique(cl)); N <- nrow(dd); K <- ncol(X)
  meat <- matrix(0, K, K)
  for (g in unique(cl)) { s <- colSums(u_mat[cl == g, , drop = FALSE]); meat <- meat + tcrossprod(s) }
  V <- (G / (G - 1)) * ((N - 1) / (N - K)) * (bread %*% meat %*% t(bread))
  idx <- (ncol(X_ex) + 1):ncol(X)
  b3 <- beta[idx]; V3 <- V[idx, idx]
  R <- rbind(c(1, -1, 0), c(1, 0, -1))
  W <- as.numeric(t(R %*% b3) %*% solve(R %*% V3 %*% t(R), R %*% b3))
  pval_f <- pf(W / 2, df1 = 2, df2 = G - 1, lower.tail = FALSE)
  add_x("Terc_Wald_Holm", paste0("Joint Wald equality across 3 terciles (h=4000, 2SLS F-test): ", lbl),
        N = nrow(dd), bw = 4000, est = W, p_rob = pval_f)
}
wald_terc("ln_cot_u", "Log Consumption")
wald_terc("DB9E", "Bank Savings")
wald_terc("DB1A", "Bank Credit")
wald_terc("WSDAYS", "Regular Work Days")

# Holm adjustment across all 18 baseline tercile-outcome cells (6 outcomes x 3 terciles)
p18 <- c()
for (k in 1:3) {
  sub <- h2 %>% filter(t2005 == k)
  sub_r <- sub %>% filter(URBAN == 0)
  sub_u <- sub %>% filter(URBAN == 1)
  cov_cols <- c("c_dispop", "mof6_func_open_bnorrb_total_2005")
  p18 <- c(p18,
    run_rd("H18", paste0("T", k, "_ConsAll"),   sub$ln_cot_u, sub$b_ratio_dist_ex, sub$b_list_0609_legal, sub[, cov_cols], sub$DISTRICT)$p_rob,
    run_rd("H18", paste0("T", k, "_ConsRural"), sub_r$ln_cot_u, sub_r$b_ratio_dist_ex, sub_r$b_list_0609_legal, sub_r[, cov_cols], sub_r$DISTRICT)$p_rob,
    run_rd("H18", paste0("T", k, "_ConsUrban"), sub_u$ln_cot_u, sub_u$b_ratio_dist_ex, sub_u$b_list_0609_legal, sub_u[, cov_cols], sub_u$DISTRICT)$p_rob,
    run_rd("H18", paste0("T", k, "_Savings"),   sub$DB9E, sub$b_ratio_dist_ex, sub$b_list_0609_legal, sub[, cov_cols], sub$DISTRICT)$p_rob,
    run_rd("H18", paste0("T", k, "_Credit"),    sub$DB1A, sub$b_ratio_dist_ex, sub$b_list_0609_legal, sub[, cov_cols], sub$DISTRICT)$p_rob,
    run_rd("H18", paste0("T", k, "_WorkDays"),  sub$WSDAYS, sub$b_ratio_dist_ex, sub$b_list_0609_legal, sub[, cov_cols], sub$DISTRICT)$p_rob
  )
}
p18_holm <- p.adjust(p18, method = "holm")
add_x("Terc_Wald_Holm", "Holm-adjusted min p-value across all 18 baseline tercile-outcome cells",
      N = 18L, est = min(p18, na.rm = TRUE), p_rob = min(p18_holm, na.rm = TRUE))

extra_df <- bind_rows(extra)
write_csv(extra_df, file.path(out_tab, "10_paper_prose_and_footnote_checks.csv"))
cat("Saved 10_paper_prose_and_footnote_checks.csv\n")
print(extra_df %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 180)
