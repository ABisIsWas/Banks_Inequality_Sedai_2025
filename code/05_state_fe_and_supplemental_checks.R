# ==============================================================================
# 05_state_fe_and_supplemental_checks.R
# Reproduces:
#   1. output/tables/06_state_fe_checks.csv
#        State-fixed-effects RD checks across Tables 2, 3, 6, 7, 8, 9, and A7
#   2. output/tables/07_supplemental_convergence_checks.csv
#        NSS 2004-2011 nationwide convergence (N=575) & IHDS Table 4 + State FE
#   3. output/tables/08_winsorization_decapitation_checks.csv
#        Table 2 & Table A17 winsorization x double-deflation decomposition
# ==============================================================================

.get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0) return(dirname(normalizePath(gsub("~\\+~", " ", sub("^--file=", "", farg[1])))))
  if (dir.exists("code")) return(normalizePath("code"))
  normalizePath(".")
}
source(file.path(.get_script_dir(), "00_helpers.R"))
paths   <- get_repo_paths()
rep_dir <- paths$rep_dir
out_tab <- paths$out_tab

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(readr)
  library(rdrobust)
  library(sandwich)
  library(lmtest)
  library(data.table)
})

# Helper: rdrobust row with State FE support
rd_sfe_row <- function(lbl, y, x, fuzzy, covs, cluster, h = NULL, b = NULL) {
  cm <- if (!is.null(covs)) as.matrix(covs) else NULL
  keep <- !is.na(y) & !is.na(x) & !is.na(fuzzy) & is.finite(y) & is.finite(x)
  if (!is.null(cluster)) keep <- keep & !is.na(cluster)
  if (!is.null(cm)) keep <- keep & complete.cases(cm) & apply(cm, 1, function(r) all(is.finite(r)))
  res <- rdrobust(
    y = as.numeric(y[keep]),
    x = as.numeric(x[keep]),
    fuzzy = as.numeric(fuzzy[keep]),
    covs = if (!is.null(cm)) cm[keep, , drop = FALSE] else NULL,
    p = 1, h = h, b = b,
    cluster = if (!is.null(cluster)) as.numeric(cluster[keep]) else NULL,
    masspoints = "off"
  )
  data.frame(
    spec     = lbl,
    N        = sum(keep),
    bw       = round(res$bws[1, 1], 1),
    tau_conv = as.numeric(res$coef[1]),
    se_conv  = as.numeric(res$se[1]),
    p_conv   = as.numeric(res$pv[1]),
    tau_bc   = as.numeric(res$coef[2]),
    se_rb    = as.numeric(res$se[3]),
    p_rb     = as.numeric(res$pv[3]),
    stringsAsFactors = FALSE
  )
}

# Helper: 2SLS with HC1 district-clustered SEs
tsls_cl <- function(label, y_var, endog_vars, instr_vars, exog_vars, data, report_var) {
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
  G <- length(unique(cl))
  N <- nrow(dd)
  K <- ncol(X)
  bread <- solve(crossprod(Pz_X, X))
  u_mat <- Pz_X * resid
  meat <- matrix(0, K, K)
  for (g in unique(cl)) {
    idx <- which(cl == g)
    sg <- colSums(u_mat[idx, , drop = FALSE])
    meat <- meat + tcrossprod(sg)
  }
  scale_hc1 <- (G / (G - 1)) * ((N - 1) / (N - K))
  V <- scale_hc1 * (bread %*% meat %*% t(bread))
  se <- sqrt(diag(V))
  idx_r <- which(colnames(X) == report_var)
  b <- as.numeric(beta[idx_r])
  s <- as.numeric(se[idx_r])
  p <- 2 * pt(-abs(b / s), df = G - 1)
  data.frame(spec = label, N = N, beta_int = b, se_int = s, p_int = p, stringsAsFactors = FALSE)
}

ols_row <- function(lbl, f, dd, trm) {
  m <- lm(f, data = dd)
  ct <- coeftest(m, vcov = vcovCL(m, cluster = dd$DISTRICT, type = "HC1"))
  data.frame(spec = lbl, N = nobs(m), beta_int = ct[trm, 1], se_int = ct[trm, 2], p_int = ct[trm, 4], stringsAsFactors = FALSE)
}

# ==============================================================================
# 1. STATE FIXED EFFECTS AUDIT ACROSS TABLES 2, 3, 6, 7, 8, 9, A7
# ==============================================================================
cat("=== 1. STATE FIXED EFFECTS CHECKS (06_state_fe_checks.csv) ===\n")
ihds_dist <- read_dta(file.path(rep_dir, "ihdsdistrict.dta")) %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    din   = gini_reg - lag(gini_reg),
    din3  = gini_reg3 - lag(gini_reg3),
    dng   = WKNONAG - lag(WKNONAG),
    lwke  = lag(WKEARN_w5),
    l_nonag = lag(WKNONAG)
  ) %>%
  ungroup()
d0 <- ihds_dist %>% filter(year == 0)
d1 <- ihds_dist %>% filter(year == 1)
st_d1 <- model.matrix(~ factor(STATEID), data = d1)[, -1, drop = FALSE]
st_d0 <- model.matrix(~ factor(STATEID), data = d0)[, -1, drop = FALSE]

nfhs_dis <- read_dta(file.path(rep_dir, "MOFxNFHS4_dis.dta"))
st_nf    <- model.matrix(~ factor(STATEID), data = nfhs_dis)[, -1, drop = FALSE]

ihds_perm <- read_dta(file.path(rep_dir, "ihdsbank_perm_final.dta"))
p1_sfe    <- ihds_perm %>% filter(year == 1)
st_p1     <- model.matrix(~ factor(STATEID), data = p1_sfe)[, -1, drop = FALSE]

c2001 <- read_dta(file.path(rep_dir, "census_2001.dta"))
c2011 <- read_dta(file.path(rep_dir, "census_2011.dta"))
mig <- c2011 %>%
  select(DISTRICT, STATEID, b_ratio_dist_ex, b_list_0609_legal, c_dispop,
         br01 = mof6_func_open_bnorrb_total_2001,
         m11_othdt_mt = mig_othdt_mt, m11_othdt_pt = mig_othdt_pt, m11_othst_pt = mig_othst_pt) %>%
  left_join(c2001 %>% select(DISTRICT, m01_othdt_mt = mig_othdt_mt, m01_othdt_pt = mig_othdt_pt, m01_othst_pt = mig_othst_pt), by = "DISTRICT") %>%
  mutate(
    ln_pop     = log(c_dispop),
    rate11_all = (m11_othdt_pt + m11_othst_pt) / c_dispop,
    rate01_all = (m01_othdt_pt + m01_othst_pt) / c_dispop
  )
st_mig <- model.matrix(~ factor(STATEID), data = mig)[, -1, drop = FALSE]

# Compute T8(8) dng + State FE bandwidth (h and b) once for exact same-bandwidth 2005/2012 decomposition
r_dng_sfe <- rdrobust(d1$dng, d1$b_ratio_dist_ex, fuzzy = d1$b_list_0609_legal,
                      covs = as.matrix(cbind(d1[, c("c_dispop", "ln_open5")], st_d1)),
                      p = 1, cluster = d1$DISTRICT, masspoints = "off")
h_dng_sfe <- as.numeric(r_dng_sfe$bws[1, 1])
b_dng_sfe <- as.numeric(r_dng_sfe$bws[2, 1])

sfe_rows <- bind_rows(
  rd_sfe_row("T2(3) gini_reg3 (10-90%) + State FE",
             d1$gini_reg3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini3", "ldassets")], st_d1), d1$DISTRICT),
  rd_sfe_row("T2 unwinsorized gini_reg + State FE",
             d1$gini_reg, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], st_d1), d1$DISTRICT),
  rd_sfe_row("T2(5) din3 (10-90%) + State FE",
             d1$din3, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], st_d1), d1$DISTRICT),
  rd_sfe_row("T2 din (unwinsorized) + State FE",
             d1$din, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lgini", "ldassets")], st_d1), d1$DISTRICT),
  rd_sfe_row("T3(1) NFHS gini_reg + State FE",
             nfhs_dis$gini_reg, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             cbind(nfhs_dis[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st_nf), nfhs_dis$DISTRICT),
  rd_sfe_row("T3(3) NFHS v190 + State FE",
             nfhs_dis$v190, nfhs_dis$b_ratio_dist_ex, nfhs_dis$b_list_0609_legal,
             cbind(nfhs_dis[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st_nf), nfhs_dis$DISTRICT),
  rd_sfe_row("T7(2) pincome1_w10 + State FE",
             p1_sfe$pincome1_w10, p1_sfe$b_ratio_dist_ex, p1_sfe$b_list_0609_legal,
             cbind(p1_sfe[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], st_p1), p1_sfe$DISTRICT),
  rd_sfe_row("T8(4) WKAGLAB + State FE",
             d1$WKAGLAB, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "ln_open5", "lwag")], st_d1), d1$DISTRICT),
  rd_sfe_row("T8(5) WKNONAG + State FE",
             d1$WKNONAG, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "ln_open5", "lng", "lwa")], st_d1), d1$DISTRICT),
  rd_sfe_row("T8(8) dng + State FE",
             d1$dng, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "ln_open5")], st_d1), d1$DISTRICT),
  rd_sfe_row("T8(6) mig_othdt_mt + State FE (with 2001 lag)",
             mig$m11_othdt_mt, mig$b_ratio_dist_ex, mig$b_list_0609_legal,
             cbind(mig[, c("ln_pop", "br01", "m01_othdt_mt")], st_mig), mig$DISTRICT),
  rd_sfe_row("T8(6) mig_othdt_mt + State FE (SYCB covs)",
             mig$m11_othdt_mt, mig$b_ratio_dist_ex, mig$b_list_0609_legal,
             cbind(mig[, c("c_dispop", "br01")], st_mig), mig$DISTRICT),
  rd_sfe_row("T8 all in-mig rate + State FE",
             mig$rate11_all, mig$b_ratio_dist_ex, mig$b_list_0609_legal,
             cbind(mig[, c("rate01_all")], st_mig), mig$DISTRICT),
  rd_sfe_row("T9(4) WKEARN_w5 + lag + State FE",
             d1$WKEARN_w5, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lwke")], st_d1), d1$DISTRICT),
  rd_sfe_row("A7 State Govt Confidence + State FE",
             d1$confidence_state, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st_d1), d1$DISTRICT),
  rd_sfe_row("A7 Local Leaders Confidence + State FE",
             d1$confidence_local, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st_d1), d1$DISTRICT),
  rd_sfe_row("A7 Politicians Confidence + State FE",
             d1$confidence_politicians, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], st_d1), d1$DISTRICT),
  rd_sfe_row("T8 Baseline 2005 WKNONAG + State FE (same BW h=4304.5)",
             d0$WKNONAG, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             cbind(d0[, c("c_dispop", "ln_open5")], st_d0), d0$DISTRICT, h = h_dng_sfe, b = b_dng_sfe),
  rd_sfe_row("T9(1) Earnings Gini Level + State FE",
             d1$gini_earn, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lnge", "ldincome")], st_d1), d1$DISTRICT),
  rd_sfe_row("T9(2) Log Earnings Gini + State FE",
             d1$lnge1, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge", "ldincome")], st_d1), d1$DISTRICT),
  rd_sfe_row("T9(3) First-Diff Earnings Gini + State FE",
             d1$dge, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             cbind(d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge", "ldincome")], st_d1), d1$DISTRICT)
)
print(sfe_rows %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 180)
write_csv(sfe_rows, file.path(out_tab, "06_state_fe_checks.csv"))
cat("Saved 06_state_fe_checks.csv\n\n")

# ==============================================================================
# 2. NSS 2004-2011 CONVERGENCE (N=575) & IHDS TABLE 4 WITH STATE FE
# ==============================================================================
cat("=== 2. NSS 2004-2011 & IHDS TABLE 4 CONVERGENCE CHECKS ===\n")
nss_path <- file.path(rep_dir, "nss_mof.dta")
nss_conv <- NULL
if (file.exists(nss_path)) {
  nss <- read_dta(nss_path)
  nd <- nss %>%
    filter(year %in% c(2004, 2011), !is.na(mpce30), mpce30 > 0) %>%
    group_by(DISTRICT, year) %>%
    summarise(
      ln_mpce = log(mean(mpce30, na.rm = TRUE)),
      rv      = first(b_ratio_dist_ex),
      T_treat = first(b_list_0609_legal),
      st      = first(STATEID),
      reg     = first(a_region),
      .groups = "drop"
    )
  nd0 <- nd %>% filter(year == 2004) %>% select(DISTRICT, ln_m0 = ln_mpce)
  nd1 <- nd %>%
    filter(year == 2011) %>%
    inner_join(nd0, by = "DISTRICT") %>%
    mutate(
      gm = ln_mpce - ln_m0,
      Z = as.integer(rv > 0),
      ST = factor(st),
      REG = factor(reg),
      int_T = ln_m0 * T_treat,
      Z_L = Z * ln_m0, Z_rv = Z * rv, rv_L = rv * ln_m0, Z_rv_L = Z * rv * ln_m0
    )
  nd1_bw <- nd1 %>% filter(rv > -6459 & rv < 6459)

  nss_conv <- bind_rows(
    ols_row("NSS OLS Unconditional (N=575)", gm ~ ln_m0 + T_treat + int_T, nd1, "int_T"),
    ols_row("NSS OLS Region FE (N=575)", gm ~ ln_m0 + T_treat + int_T + REG, nd1, "int_T"),
    ols_row("NSS OLS State FE (N=575)", gm ~ ln_m0 + T_treat + int_T + ST, nd1, "int_T"),
    ols_row("NSS BW OLS No RV (|rv|<6459, Reg FE)", gm ~ ln_m0 + T_treat + int_T + REG, nd1_bw, "int_T"),
    ols_row("NSS Sharp Diff-in-Disc (No FE)", gm ~ ln_m0 + Z + Z_L + rv + Z_rv + rv_L + Z_rv_L, nd1_bw, "Z_L"),
    ols_row("NSS Sharp Diff-in-Disc (Reg FE)", gm ~ ln_m0 + Z + Z_L + rv + Z_rv + rv_L + Z_rv_L + REG, nd1_bw, "Z_L"),
    ols_row("NSS Sharp Diff-in-Disc (State FE)", gm ~ ln_m0 + Z + Z_L + rv + Z_rv + rv_L + Z_rv_L + ST, nd1_bw, "Z_L"),
    tsls_cl("NSS Fuzzy Diff-in-Disc 2SLS (No FE)", "gm", c("T_treat", "int_T"), c("Z", "Z_L"), c("ln_m0", "rv", "Z_rv", "rv_L", "Z_rv_L"), nd1_bw, "int_T"),
    tsls_cl("NSS Fuzzy Diff-in-Disc 2SLS (Reg FE)", "gm", c("T_treat", "int_T"), c("Z", "Z_L"), c("ln_m0", "rv", "Z_rv", "rv_L", "Z_rv_L", "REG"), nd1_bw, "int_T"),
    tsls_cl("NSS Fuzzy Diff-in-Disc 2SLS (State FE)", "gm", c("T_treat", "int_T"), c("Z", "Z_L"), c("ln_m0", "rv", "Z_rv", "rv_L", "Z_rv_L", "ST"), nd1_bw, "int_T")
  )
} else {
  cat("WARNING: nss_mof.dta not found; skipping NSS convergence checks.\n")
}

df4 <- ihds_perm %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(L_ln_ahce = lag(ln_ahce), L_ln_perm = lag(ln_perm)) %>%
  ungroup()
dis0 <- ihds_dist %>% filter(year == 0) %>% select(DISTRICT, gini2005 = gini_reg, inc0 = INCOME)
dis1 <- ihds_dist %>% filter(year == 1) %>% select(DISTRICT, inc1 = INCOME)
d4 <- df4 %>%
  filter(year == 1) %>%
  left_join(dis0, by = "DISTRICT") %>%
  left_join(dis1, by = "DISTRICT") %>%
  mutate(
    ST = factor(STATEID), REG = factor(REGION),
    rv = b_ratio_dist_ex, Z = as.integer(rv > 0), T_treat = b_list_0609_legal,
    llct = L_ln_ahce * T_treat, llpm = L_ln_perm * T_treat,
    Z_Lc = Z * L_ln_ahce, Z_rv = Z * rv, rv_Lc = rv * L_ln_ahce, Z_rv_Lc = Z * rv * L_ln_ahce,
    Z_Lp = Z * L_ln_perm, rv_Lp = rv * L_ln_perm, Z_rv_Lp = Z * rv * L_ln_perm,
    g_inc = log(inc1) - log(inc0), L_inc = log(inc0), int_inc = L_inc * T_treat,
    Z_Li = Z * L_inc, rv_Li = rv * L_inc, Z_rv_Li = Z * rv * L_inc
  )
d4_bw <- d4 %>% filter(rv > -6459 & rv < 6459)

ihds_sfe_rows <- bind_rows(
  ols_row("IHDS Cons Sharp Diff-in-Disc + 2005 Gini + State FE", gcons ~ L_ln_ahce + Z + Z_Lc + rv + Z_rv + rv_Lc + Z_rv_Lc + gini2005 + lcp + lhe + ldassets + ST, d4_bw, "Z_Lc"),
  tsls_cl("IHDS Cons Fuzzy Diff-in-Disc 2SLS + 2005 Gini + State FE", "gcons", c("T_treat", "llct"), c("Z", "Z_Lc"), c("L_ln_ahce", "rv", "Z_rv", "rv_Lc", "Z_rv_Lc", "gini2005", "lcp", "lhe", "ldassets", "ST"), d4_bw, "llct"),
  tsls_cl("IHDS Cons Fuzzy Diff-in-Disc 2SLS + State FE (No Covs)", "gcons", c("T_treat", "llct"), c("Z", "Z_Lc"), c("L_ln_ahce", "rv", "Z_rv", "rv_Lc", "Z_rv_Lc", "ST"), d4_bw, "llct"),
  ols_row("IHDS LASSO Inc Full OLS + 2005 Gini + State FE", gperm ~ L_ln_perm + T_treat + llpm + gini2005 + lcp + lhe + ldassets + ST, d4, "llpm"),
  ols_row("IHDS LASSO Inc Sharp Diff-in-Disc + 2005 Gini + State FE", gperm ~ L_ln_perm + Z + Z_Lp + rv + Z_rv + rv_Lp + Z_rv_Lp + gini2005 + lcp + lhe + ldassets + ST, d4_bw, "Z_Lp"),
  tsls_cl("IHDS LASSO Inc Fuzzy Diff-in-Disc 2SLS + 2005 Gini + State FE", "gperm", c("T_treat", "llpm"), c("Z", "Z_Lp"), c("L_ln_perm", "rv", "Z_rv", "rv_Lp", "Z_rv_Lp", "gini2005", "lcp", "lhe", "ldassets", "ST"), d4_bw, "llpm"),
  ols_row("IHDS Actual INCOME Full OLS + 2005 Gini + State FE", g_inc ~ L_inc + T_treat + int_inc + gini2005 + lcp + lhe + ldassets + ST, d4, "int_inc"),
  tsls_cl("IHDS Actual INCOME Fuzzy Diff-in-Disc 2SLS + 2005 Gini + Reg FE", "g_inc", c("T_treat", "int_inc"), c("Z", "Z_Li"), c("L_inc", "rv", "Z_rv", "rv_Li", "Z_rv_Li", "gini2005", "lcp", "lhe", "ldassets", "REG"), d4_bw, "int_inc")
)

write_csv(bind_rows(nss_conv, ihds_sfe_rows), file.path(out_tab, "07_supplemental_convergence_checks.csv"))
cat("Saved 07_supplemental_convergence_checks.csv\n\n")

# ==============================================================================
# 3. TABLE 2 & TABLE A17 WINSORIZATION x DOUBLE-DEFLATION CHECKS
# ==============================================================================
cat("=== 3. TABLE 2 & A17 WINSORIZATION x DOUBLE-DEFLATION CHECKS ===\n")
hh_path <- file.path(rep_dir, "ihdsbank.dta")
if (!file.exists(hh_path)) {
  cat("WARNING: ihdsbank.dta not found; skipping 08_winsorization_decapitation_checks.csv.\n")
  quit(save = "no", status = 0)
}
hh <- read_dta(hh_path) %>%
  select(DISTRICT, year, COTOTAL, DEFLATOR, WT2012, b_list_0609_legal)

wins_q <- function(x, lo = 0.10, hi = 0.90) {
  qs <- quantile(x, c(lo, hi), na.rm = TRUE)
  pmin(pmax(x, qs[1]), qs[2])
}

hh <- hh %>%
  mutate(
    cot_sycb = ifelse(year == 1, COTOTAL * DEFLATOR, COTOTAL),
    cot_real = COTOTAL,
    cot_2005 = COTOTAL * DEFLATOR,  # both waves in 2005 prices
    w10_sycb_pool = wins_q(cot_sycb, 0.10, 0.90),
    w10_real_pool = wins_q(cot_real, 0.10, 0.90),
    w10_2005_pool = wins_q(cot_2005, 0.10, 0.90),
    w5_real_pool  = wins_q(cot_real, 0.05, 0.95),
    w1_real_pool  = wins_q(cot_real, 0.01, 0.99)
  ) %>%
  group_by(year) %>%
  mutate(
    w10_sycb_yr = wins_q(cot_sycb, 0.10, 0.90),
    w10_real_yr = wins_q(cot_real, 0.10, 0.90)
  ) %>%
  ungroup() %>%
  group_by(DISTRICT, year) %>%
  mutate(
    w10_sycb_dist = wins_q(cot_sycb, 0.10, 0.90),
    w10_real_dist = wins_q(cot_real, 0.10, 0.90)
  ) %>%
  ungroup()

g_win <- hh %>%
  group_by(DISTRICT, year) %>%
  summarise(
    g_sycb_pool = w_gini(w10_sycb_pool, WT2012),
    g_real_pool = w_gini(w10_real_pool, WT2012),
    g_2005_pool = w_gini(w10_2005_pool, WT2012),
    g_w5_real   = w_gini(w5_real_pool,  WT2012),
    g_w1_real   = w_gini(w1_real_pool,  WT2012),
    g_raw_real  = w_gini(cot_real,      WT2012),
    g_sycb_yr   = w_gini(w10_sycb_yr,   WT2012),
    g_real_yr   = w_gini(w10_real_yr,   WT2012),
    g_sycb_dist = w_gini(w10_sycb_dist, WT2012),
    g_real_dist = w_gini(w10_real_dist, WT2012),
    t_sycb_pool = w_theil(w10_sycb_pool, WT2012),
    t_real_pool = w_theil(w10_real_pool, WT2012),
    t_raw_real  = w_theil(cot_real,      WT2012),
    t_sycb_yr   = w_theil(w10_sycb_yr,   WT2012),
    t_real_yr   = w_theil(w10_real_yr,   WT2012),
    t_real_dist = w_theil(w10_real_dist, WT2012),
    .groups = "drop"
  )

d12 <- ihds_dist %>%
  filter(year == 1) %>%
  left_join(g_win %>% filter(year == 1), by = "DISTRICT") %>%
  left_join(
    g_win %>% filter(year == 0) %>%
      rename_with(~paste0("l_", .), -c(DISTRICT, year)) %>%
      select(-year),
    by = "DISTRICT"
  ) %>%
  mutate(
    din_real_pool = g_real_pool - l_g_real_pool,
    din_raw_real  = g_raw_real  - l_g_raw_real,
    log_raw_real  = log(g_raw_real)
  )
st_d12 <- state_fe_matrix(d12$STATEID)

rd_t2 <- function(lbl, y, ly = NULL, add_sfe = FALSE, no_covs = FALSE) {
  covs <- if (no_covs) {
    NULL
  } else if (add_sfe) {
    cbind(d12$c_dispop, d12$mof6_func_open_bnorrb_total_2005, ly, d12$ldassets, st_d12)
  } else {
    cbind(d12$c_dispop, d12$mof6_func_open_bnorrb_total_2005, ly, d12$ldassets)
  }
  res <- rdrobust(y, d12$b_ratio_dist_ex, fuzzy = d12$b_list_0609_legal,
                  covs = covs, p = 1, cluster = d12$DISTRICT, masspoints = "off")
  data.frame(
    spec     = lbl,
    N        = sum(complete.cases(y, d12$b_ratio_dist_ex, d12$b_list_0609_legal)),
    bw       = res$bws[1, 1],
    tau_conv = res$coef[1],
    se_conv  = res$se[1],
    p_conv   = res$pv[1],
    tau_bc   = res$coef[2],
    se_rb    = res$se[3],
    p_rb     = res$pv[3],
    stringsAsFactors = FALSE
  )
}

win_checks <- bind_rows(
  rd_t2("Gini 10-90%: SYCB archived (double-def + pooled)",          d12$gini_reg3,    d12$lgini3),
  rd_t2("Gini 10-90%: Fix double-deflation only (still pooled)",     d12$g_real_pool,  d12$l_g_real_pool),
  rd_t2("Log Gini Col(4): Fix double-deflation (SYCB lag spec)",     d12$log_raw_real, d12$l_g_real_pool),
  rd_t2("First-Diff Gini Col(5): Fix double-deflation (SYCB lag)",   d12$din_real_pool, d12$lgini),
  rd_t2("Gini 10-90%: Both waves in 2005 prices (pooled)",           d12$g_2005_pool,  d12$l_g_2005_pool),
  rd_t2("Gini 10-90%: Winsorize by year (double-def)",               d12$g_sycb_yr,    d12$l_g_sycb_yr),
  rd_t2("Gini 10-90%: Winsorize by year (undeflated)",               d12$g_real_yr,    d12$l_g_real_yr),
  rd_t2("Gini 10-90%: Winsorize by district-year (double-def)",      d12$g_sycb_dist,  d12$l_g_sycb_dist),
  rd_t2("Gini 10-90%: Winsorize by district-year (undeflated)",      d12$g_real_dist,  d12$l_g_real_dist),
  rd_t2("Gini 5-95%: Compatible 2012 prices + matched lag",          d12$g_w5_real,    d12$l_g_w5_real),
  rd_t2("Gini 1-99%: Compatible 2012 prices + matched lag",          d12$g_w1_real,    d12$l_g_w1_real),
  rd_t2("Gini Unwinsorized (2012 prices) + matched lag",             d12$g_raw_real,   d12$l_g_raw_real),
  rd_t2("Gini Unwinsorized (2012 prices), no covariates",            d12$g_raw_real,   no_covs = TRUE),
  rd_t2("Gini Unwinsorized (2012 prices) + State FE",                d12$g_raw_real,   d12$l_g_raw_real, add_sfe = TRUE),
  rd_t2("First-Diff Unwinsorized (2012 prices) + matched lag",       d12$din_raw_real, d12$l_g_raw_real),
  rd_t2("Log Gini Unwinsorized (2012 prices) + matched lag",         d12$log_raw_real, d12$l_g_raw_real),
  rd_t2("Theil 10-90%: SYCB double-def + pooled",                    d12$t_sycb_pool,  d12$l_t_sycb_pool),
  rd_t2("Theil 10-90%: Fix double-deflation only (Theil lag)",       d12$t_real_pool,  d12$l_t_real_pool),
  rd_t2("Theil 10-90%: Fix double-deflation only (SYCB Gini lag)",   d12$t_real_pool,  d12$l_g_real_pool),
  rd_t2("Theil Unwinsorized (2012 prices) + matched lag",            d12$t_raw_real,   d12$l_t_raw_real),
  rd_t2("Theil 10-90%: Winsorize by year (undeflated)",              d12$t_real_yr,    d12$l_t_real_yr),
  rd_t2("Theil 10-90%: Winsorize by district-year (undeflated)",     d12$t_real_dist,  d12$l_t_real_dist)
)
print(win_checks %>% mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 180)
write_csv(win_checks, file.path(out_tab, "08_winsorization_decapitation_checks.csv"))
cat("Saved 08_winsorization_decapitation_checks.csv\n")
