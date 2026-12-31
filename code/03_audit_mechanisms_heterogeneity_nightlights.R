# ==============================================================================
# 03_audit_mechanisms_heterogeneity_nightlights.R
# Forensic audit of:
#   - Table 6: ICRISAT District GDP (2007-2013)
#   - Table 7: LASSO Predicted Income vs Undeflated LASSO vs Actual Income
#   - Table 8: Agricultural/Non-Agricultural Employment & Census Migration
#   - Table 9: Earnings Inequality & Earnings (incl. omitted pre-policy test)
#   - Tables A4/A5, A7, A9, A10 & Fig 4: Rural/Urban, Confidence, Income Terciles
#   - Table A8 & Fig A8: SHRUG DMSP-OLS Night-lights (2000-2012) reconstructed
#   - Table A15: c(2704) typo check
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
  library(data.table)
  library(rdrobust)
  library(readr)
})



cat("========================================================================\n")
cat("FORENSIC AUDIT: TABLES 6, 7, 8, 9, A4/A5, A7, A8, A9, A10, A15 & FIG 4\n")
cat("========================================================================\n\n")

winsor_vec <- function(x, lo, hi) {
  qs <- quantile(x, probs = c(lo, hi), na.rm = TRUE, type = 2)
  pmin(pmax(x, qs[1]), qs[2])
}

run_rd_row <- function(spec_group, spec_name, y, x, fuzzy = NULL, covs = NULL,
                       cluster = NULL, p = 1, c = 0, h = NULL, bwselect = "mserd",
                       masspoints = "off") {
  keep <- !is.na(y) & !is.na(x) & is.finite(y) & is.finite(x)
  if (!is.null(fuzzy)) keep <- keep & !is.na(fuzzy)
  if (!is.null(cluster)) keep <- keep & !is.na(cluster)
  if (!is.null(covs)) {
    cm <- as.matrix(covs)
    keep <- keep & complete.cases(cm) & apply(cm, 1, function(r) all(is.finite(r)))
  } else {
    cm <- NULL
  }
  fit <- tryCatch(
    rdrobust(
      y = as.numeric(y[keep]), x = as.numeric(x[keep]), c = c,
      fuzzy = if (!is.null(fuzzy)) as.numeric(fuzzy[keep]) else NULL,
      covs = if (!is.null(cm)) cm[keep, , drop = FALSE] else NULL,
      cluster = if (!is.null(cluster)) as.numeric(cluster[keep]) else NULL,
      p = p, h = h, bwselect = bwselect, masspoints = masspoints
    ),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  data.frame(
    group = spec_group, spec = spec_name,
    N = sum(keep), N_L = fit$N_h[1], N_R = fit$N_h[2],
    bw_L = round(fit$bws[1, 1], 1),
    tau_conv = fit$coef[1], se_conv = fit$se[1], p_conv = fit$pv[1],
    tau_bc = fit$coef[2], p_bc = fit$pv[2],
    se_rb = fit$se[3], p_rb = fit$pv[3],
    stringsAsFactors = FALSE
  )
}

ihds_dist <- read_dta(file.path(rep_dir, "ihdsdistrict.dta"))
if (!file.exists(file.path(rep_dir, "ihdsbank.dta"))) stop("Missing restricted JMCB file ihdsbank.dta; see data/raw/jmcb_replication/README_JMCB_ARCHIVE.txt.")
ihds_bank <- read_dta(file.path(rep_dir, "ihdsbank.dta"))
ihds_perm <- read_dta(file.path(rep_dir, "ihdsbank_perm_final.dta"))
icrisat   <- read_dta(file.path(rep_dir, "Mergedfile_ICRISAT.dta"))
c2001     <- read_dta(file.path(rep_dir, "census_2001.dta"))
c2011     <- read_dta(file.path(rep_dir, "census_2011.dta"))
mof11     <- read_dta(file.path(rep_dir, "MOF_with_pc11codes.dta"),
                      col_select = c("DISTRICT", "STATEID", "DIST11", "pc01_d_id", "a_state", "a_dist", "a_region",
                                     "b_list_0609_legal", "b_ratio_dist_ex", "c_dispop",
                                     "mof6_func_open_bnorrb_total_1996", "mof6_func_open_bnorrb_total_2001",
                                     "mof6_func_open_bnorrb_total_2005"))

d0 <- ihds_dist %>% filter(year == 0)
d1 <- ihds_dist %>% filter(year == 1)
p0 <- ihds_perm %>% filter(year == 0)
p1 <- ihds_perm %>% filter(year == 1)

# ==============================================================================
# PART 1: TABLE 6 (ICRISAT DISTRICT GDP, 2007-2013) AUDIT
# ==============================================================================
cat("--- PART 1: TABLE 6 (ICRISAT DISTRICT GDP) AUDIT ---\n")
ic <- icrisat %>%
  filter(year != "") %>%
  mutate(
    yr_num = as.integer(substr(year, 1, 4)),
    ln_pop = log(c_dispop),
    cgdp   = totalcurrentpricesmillionsinrs,
    cgdp_w1 = winsor_vec(cgdp, 0.01, 0.99),
    ln_cgdp = ifelse(cgdp > 0, log(cgdp), NA_real_),
    rgdp   = totalconstantpricesmillionsinrs,
    rgdp_w1 = winsor_vec(rgdp, 0.01, 0.99),
    ln_rgdp = ifelse(rgdp > 0, log(rgdp), NA_real_),
    pgdp   = percapitacurrentprices1000inrs,
    pgdp_w1 = winsor_vec(pgdp, 0.01, 0.99),
    ln_pgdp = ifelse(pgdp_w1 > 0, log(pgdp_w1), NA_real_),
    sec_gdp = secondarysectorcurrentpricesmill,
    ter_gdp = tertiarysectorcurrentpricesmilli
  )

t6_rows <- list()
for (yr in 2007:2013) {
  sub <- ic %>% filter(yr_num == yr)
  covs_ic <- sub[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")]
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_NomTot_Covs", paste0(yr, " Nominal Total GDP (w1, authors covs)"),
                                             sub$cgdp_w1, sub$b_ratio_dist_ex, sub$b_list_0609_legal, covs_ic, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_NomTot_NoCov", paste0(yr, " Nominal Total GDP (w1, NO covs)"),
                                             sub$cgdp_w1, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_LogNomTot", paste0(yr, " Log Nominal Total GDP (authors covs)"),
                                             sub$ln_cgdp, sub$b_ratio_dist_ex, sub$b_list_0609_legal, covs_ic, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_PerCap_Covs", paste0(yr, " Per-Capita Current GDP (w1, authors covs)"),
                                             sub$pgdp_w1, sub$b_ratio_dist_ex, sub$b_list_0609_legal, covs_ic, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_LogPerCap_Covs", paste0(yr, " Log Per-Capita GDP (authors covs)"),
                                             sub$ln_pgdp, sub$b_ratio_dist_ex, sub$b_list_0609_legal, covs_ic, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_LogPerCap_NoCov", paste0(yr, " Log Per-Capita GDP (NO covs)"),
                                             sub$ln_pgdp, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_RealConst_Covs", paste0(yr, " Real Constant-Price GDP (w1, authors covs)"),
                                             sub$rgdp_w1, sub$b_ratio_dist_ex, sub$b_list_0609_legal, covs_ic, sub$DISTRICT)
  t6_rows[[length(t6_rows)+1]] <- run_rd_row("T6_LogReal_Covs", paste0(yr, " Log Real Constant-Price GDP (authors covs)"),
                                             sub$ln_rgdp, sub$b_ratio_dist_ex, sub$b_list_0609_legal, covs_ic, sub$DISTRICT)
}
t6_audit <- bind_rows(t6_rows)
print(t6_audit %>% filter(group %in% c("T6_NomTot_Covs", "T6_LogNomTot", "T6_PerCap_Covs", "T6_LogPerCap_Covs", "T6_LogReal_Covs")) %>%
        select(group, spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(t6_audit, file.path(out_tab, "03_table6_icrisat_gdp_audit.csv"))

# ==============================================================================
# PART 2: TABLE 7 (LASSO PREDICTED INCOME vs UNDEFLATED vs ACTUAL INCOME)
# ==============================================================================
cat("\n--- PART 2: TABLE 7 (LASSO INCOME & DOUBLE-DEFLATION BUG) AUDIT ---\n")
# Check actual INCOME in ihdsbank.dta (already in 2012 Rs for both waves!) vs ihds_perm
inc_dist_raw <- ihds_bank %>%
  group_by(DISTRICT, year) %>%
  summarise(
    inc_raw_mean = mean(INCOME, na.rm = TRUE),
    cot_raw_mean = mean(COTOTAL, na.rm = TRUE),
    def_mean     = mean(DEFLATOR, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    d_inc_raw = inc_raw_mean - lag(inc_raw_mean),
    L_inc_raw = lag(inc_raw_mean),
    d_cot_raw = cot_raw_mean - lag(cot_raw_mean),
    L_cot_raw = lag(cot_raw_mean)
  ) %>%
  ungroup()

p_check <- ihds_perm %>%
  left_join(inc_dist_raw, by = c("DISTRICT", "year")) %>%
  mutate(
    # Undo the erroneous DEFLATOR multiplication in year==1 on pincome1!
    pincome1_undefl = ifelse(year == 1, pincome1 / def_mean, pincome1)
  ) %>%
  group_by(year) %>%
  mutate(
    pincome1_undefl_w10 = winsor_vec(pincome1_undefl, 0.10, 0.90),
    inc_raw_w10 = winsor_vec(inc_raw_mean, 0.10, 0.90)
  ) %>%
  ungroup() %>%
  arrange(DISTRICT, year) %>%
  group_by(DISTRICT) %>%
  mutate(
    d_pincome_undefl = pincome1_undefl_w10 - lag(pincome1_undefl_w10),
    L_pincome_undefl = lag(pincome1_undefl_w10),
    d_inc_raw_w10 = inc_raw_w10 - lag(inc_raw_w10),
    L_inc_raw_w10 = lag(inc_raw_w10)
  ) %>%
  ungroup()

p0c <- p_check %>% filter(year == 0)
p1c <- p_check %>% filter(year == 1)

cat(sprintf("Mean pincome1_w10 (authors, year=0 vs year=1): %.1f -> %.1f (erroneously deflated by ~0.545 in y=1!)\n",
            mean(p0c$pincome1_w10, na.rm=T), mean(p1c$pincome1_w10, na.rm=T)))
cat(sprintf("Mean pincome1_undefl_w10 (corrected, y=0 vs y=1): %.1f -> %.1f\n",
            mean(p0c$pincome1_undefl_w10, na.rm=T), mean(p1c$pincome1_undefl_w10, na.rm=T)))
cat(sprintf("Mean actual INCOME in ihdsbank (2012 Rs, y=0 vs y=1): %.1f -> %.1f\n",
            mean(p0c$inc_raw_mean, na.rm=T), mean(p1c$inc_raw_mean, na.rm=T)))

t7_audit <- bind_rows(
  run_rd_row("T7_Authors", "Authors T7(2): Post pincome1_w10 (buggy deflator, covs pop+br97)",
             p1c$pincome1_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], p1c$DISTRICT),
  run_rd_row("T7_Authors", "Authors T7(2): Post pincome1_w10, NO COVARIATES",
             p1c$pincome1_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal, NULL, p1c$DISTRICT),
  run_rd_row("T7_Authors", "Authors T7(2): Post pincome1_w10, WITH LAG (lpw10)",
             p1c$pincome1_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997", "lpw10")], p1c$DISTRICT),
  run_rd_row("T7_Authors", "Authors T7(3): Diff dpw10, NO COVARIATES",
             p1c$dpw10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal, NULL, p1c$DISTRICT),
  run_rd_row("T7_Undefl", "FIXED Undeflated Post pincome1_undefl_w10 (covs pop+br97)",
             p1c$pincome1_undefl_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], p1c$DISTRICT),
  run_rd_row("T7_Undefl", "FIXED Undeflated Post pincome1_undefl_w10 (NO COVARIATES)",
             p1c$pincome1_undefl_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal, NULL, p1c$DISTRICT),
  run_rd_row("T7_Undefl", "FIXED Undeflated Diff d_pincome_undefl (covs pop+br97+lag)",
             p1c$d_pincome_undefl, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997", "L_pincome_undefl")], p1c$DISTRICT),
  run_rd_row("T7_ActualInc", "ACTUAL Self-Reported INCOME Post (unwinsorized, covs pop+br97)",
             p1c$inc_raw_mean, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], p1c$DISTRICT),
  run_rd_row("T7_ActualInc", "ACTUAL Self-Reported INCOME Post (10-90% w10, covs pop+br97)",
             p1c$inc_raw_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997")], p1c$DISTRICT),
  run_rd_row("T7_ActualInc", "ACTUAL Self-Reported INCOME Post (10-90% w10, NO COVARIATES)",
             p1c$inc_raw_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal, NULL, p1c$DISTRICT),
  run_rd_row("T7_ActualInc", "ACTUAL Self-Reported INCOME Diff (10-90% w10, covs pop+br97+lag)",
             p1c$d_inc_raw_w10, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal,
             p1c[, c("c_dispop", "mof6_func_open_bnorrb_total_1997", "L_inc_raw_w10")], p1c$DISTRICT),
  run_rd_row("T7_ActualInc", "ACTUAL Self-Reported INCOME Diff (unwinsorized, NO COVS)",
             p1c$d_inc_raw, p1c$b_ratio_dist_ex, p1c$b_list_0609_legal, NULL, p1c$DISTRICT)
)
print(t7_audit %>% select(group, spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(t7_audit, file.path(out_tab, "03_table7_income_audit.csv"))

# ==============================================================================
# PART 3: TABLE 8 (EMPLOYMENT & CENSUS MIGRATION) & TABLE 9 (EARNINGS) AUDIT
# ==============================================================================
cat("\n--- PART 3: TABLE 8 (EMPLOYMENT & MIGRATION) & TABLE 9 (EARNINGS) AUDIT ---\n")

# Merge 2001 & 2011 census migration on DISTRICT
cmig <- c2011 %>%
  select(DISTRICT, b_ratio_dist_ex, b_list_0609_legal, c_dispop,
         br01 = mof6_func_open_bnorrb_total_2001, br05 = mof6_func_open_bnorrb_total_2005,
         m11_othdt_mt = mig_othdt_mt, m11_othdt_pt = mig_othdt_pt, m11_othdt_ft = mig_othdt_ft,
         m11_othst_mt = mig_othst_mt, m11_othst_pt = mig_othst_pt) %>%
  left_join(
    c2001 %>% select(DISTRICT,
                     m01_othdt_mt = mig_othdt_mt, m01_othdt_pt = mig_othdt_pt, m01_othdt_ft = mig_othdt_ft,
                     m01_othst_mt = mig_othst_mt, m01_othst_pt = mig_othst_pt),
    by = "DISTRICT"
  ) %>%
  mutate(
    m11_all_pt = m11_othdt_pt + m11_othst_pt,
    m01_all_pt = m01_othdt_pt + m01_othst_pt,
    d_othdt_mt = m11_othdt_mt - m01_othdt_mt,
    d_othdt_pt = m11_othdt_pt - m01_othdt_pt,
    d_all_pt   = m11_all_pt - m01_all_pt,
    rate11_othdt_mt = m11_othdt_mt / c_dispop,
    rate01_othdt_mt = m01_othdt_mt / c_dispop,
    rate11_othdt_pt = m11_othdt_pt / c_dispop,
    rate01_othdt_pt = m01_othdt_pt / c_dispop,
    rate11_all_pt   = m11_all_pt / c_dispop,
    rate01_all_pt   = m01_all_pt / c_dispop,
    ln_m11_othdt_mt = ifelse(m11_othdt_mt > 0, log(m11_othdt_mt), NA_real_),
    ln_m01_othdt_mt = ifelse(m01_othdt_mt > 0, log(m01_othdt_mt), NA_real_),
    ln_m11_othdt_pt = ifelse(m11_othdt_pt > 0, log(m11_othdt_pt), NA_real_),
    ln_m01_othdt_pt = ifelse(m01_othdt_pt > 0, log(m01_othdt_pt), NA_real_)
  )

t89_audit <- bind_rows(
  # Employment (Table 8)
  run_rd_row("T8_Emp", "WKAGLAB Post (authors: pop + ln_open5 + lwag)",
             d1$WKAGLAB, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "ln_open5", "lwag")], d1$DISTRICT),
  run_rd_row("T8_Emp", "WKAGLAB Post (NO COVARIATES)",
             d1$WKAGLAB, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T8_Emp", "WKNONAG Post (authors: pop + ln_open5 + lng + lwa)",
             d1$WKNONAG, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "ln_open5", "lng", "lwa")], d1$DISTRICT),
  run_rd_row("T8_Emp", "WKNONAG Post (drop extra lwa: pop + ln_open5 + lng)",
             d1$WKNONAG, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "ln_open5", "lng")], d1$DISTRICT),
  run_rd_row("T8_Emp", "WKNONAG Post (NO COVARIATES)",
             d1$WKNONAG, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T8_Emp", "dng First Diff Non-Agri (NO COVARIATES)",
             d1$dng, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T8_Emp", "dag First Diff Agri (NO COVARIATES)",
             d1$dag, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),

  # Table A15 typo check: c(2704) vs h(2704)
  run_rd_row("A15_Typo", "WKAGLAB authors A15 line 1007 TYPO: c(2704)!",
             d1$WKAGLAB, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "ln_open5", "lwag")], d1$DISTRICT, c = 2704),
  run_rd_row("A15_Typo", "WKAGLAB fixed A15 0.5x BW: h(2704)",
             d1$WKAGLAB, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "ln_open5", "lwag")], d1$DISTRICT, h = 2704),

  # Migration (Table 8)
  run_rd_row("T8_Mig", "Authors T8(6): 2011 intra-state MALE (othdt_mt, pop+br01, NO lag)",
             cmig$m11_othdt_mt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("c_dispop", "br01")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 intra-state MALE (othdt_mt, NO COVS — matching T8(3)!)",
             cmig$m11_othdt_mt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal, NULL, cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 intra-state MALE (othdt_mt, control for 2001 lag + pop+br01)",
             cmig$m11_othdt_mt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("c_dispop", "br01", "m01_othdt_mt")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "Diff (2011-2001) intra-state MALE (d_othdt_mt, NO COVS)",
             cmig$d_othdt_mt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal, NULL, cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 intra-state TOTAL PERSONS (othdt_pt, pop+br01)",
             cmig$m11_othdt_pt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("c_dispop", "br01")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 intra-state TOTAL PERSONS (othdt_pt, +2001 lag)",
             cmig$m11_othdt_pt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("c_dispop", "br01", "m01_othdt_pt")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 intra-state FEMALE (othdt_ft, +2001 lag)",
             cmig$m11_othdt_ft, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("c_dispop", "br01", "m01_othdt_ft")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 ALL IN-MIGRANTS (othdt+othst persons, +2001 lag)",
             cmig$m11_all_pt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("c_dispop", "br01", "m01_all_pt")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 In-Migration RATE (othdt_mt / pop2001, +2001 rate)",
             cmig$rate11_othdt_mt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("rate01_othdt_mt")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 In-Migration RATE (ALL persons / pop2001, +2001 rate)",
             cmig$rate11_all_pt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("rate01_all_pt")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 Log intra-state MALE (ln_m11_othdt_mt, +2001 log)",
             cmig$ln_m11_othdt_mt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("ln_m01_othdt_mt")], cmig$DISTRICT),
  run_rd_row("T8_Mig", "2011 Log intra-state PERSONS (ln_m11_othdt_pt, +2001 log)",
             cmig$ln_m11_othdt_pt, cmig$b_ratio_dist_ex, cmig$b_list_0609_legal,
             cmig[, c("ln_m01_othdt_pt")], cmig$DISTRICT),

  # Earnings (Table 9) — including OMITTED pre-policy tests!
  run_rd_row("T9_Earn", "OMITTED PRE-POLICY (2005) Gini Earnings (gini_earn, pop+br05)",
             d0$gini_earn, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             d0[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d0$DISTRICT),
  run_rd_row("T9_Earn", "OMITTED PRE-POLICY (2005) Log Gini Earnings (lnge1, ln_pop+br05)",
             d0$lnge1, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             d0[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")], d0$DISTRICT),
  run_rd_row("T9_Earn", "OMITTED PRE-POLICY (2005) Total Earnings (WKEARN_w5, ln_pop+br05)",
             d0$WKEARN_w5, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             d0[, c("ln_pop", "mof6_func_open_bnorrb_total_2005")], d0$DISTRICT),
  run_rd_row("T9_Earn", "Post Gini Earnings (gini_earn, NO COVS)",
             d1$gini_earn, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T9_Earn", "Post Log Gini Earnings (lnge1, drop ldincome)",
             d1$lnge1, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lnge")], d1$DISTRICT),
  run_rd_row("T9_Earn", "Post Log Gini Earnings (lnge1, NO COVS)",
             d1$lnge1, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T9_Earn", "Post Total Earnings (WKEARN_w5, add lag lwke)",
             d1$WKEARN_w5, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("ln_pop", "mof6_func_open_bnorrb_total_2005", "lwke")], d1$DISTRICT),
  run_rd_row("T9_Earn", "Post Total Earnings (WKEARN_w5, NO COVS)",
             d1$WKEARN_w5, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("T9_Earn", "Post WSEARN (variable used for gini_earn!, NO COVS)",
             d1$WSEARN, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT)
)
print(t89_audit %>% select(group, spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(t89_audit, file.path(out_tab, "03_tables8_9_emp_mig_earn_audit.csv"))

# ==============================================================================
# PART 4: HETEROGENEITY (TABLES A4/A5 RURAL-URBAN, A7 CONFIDENCE, A9-A10, FIG 4)
# ==============================================================================
cat("\n--- PART 4: HETEROGENEITY, CONFIDENCE, & INCOME TERCILES AUDIT ---\n")

# 4A: Table A7 Institutional Confidence
conf_audit <- bind_rows(
  run_rd_row("A7_Conf", "Pre 2005 State Govt Confidence (authors covs)",
             d0$confidence_state, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             d0[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d0$DISTRICT),
  run_rd_row("A7_Conf", "Pre 2005 Local Leaders Confidence (authors covs)",
             d0$confidence_local, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             d0[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d0$DISTRICT),
  run_rd_row("A7_Conf", "Pre 2005 Politicians Confidence (authors covs)",
             d0$confidence_politicians, d0$b_ratio_dist_ex, d0$b_list_0609_legal,
             d0[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d0$DISTRICT),
  run_rd_row("A7_Conf", "Post 2012 State Govt Confidence (authors covs)",
             d1$confidence_state, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d1$DISTRICT),
  run_rd_row("A7_Conf", "Post 2012 State Govt Confidence (NO COVS)",
             d1$confidence_state, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("A7_Conf", "Post 2012 Local Leaders Confidence (authors covs)",
             d1$confidence_local, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d1$DISTRICT),
  run_rd_row("A7_Conf", "Post 2012 Local Leaders Confidence (NO COVS)",
             d1$confidence_local, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("A7_Conf", "Post 2012 Politicians Confidence (authors covs)",
             d1$confidence_politicians, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d1$DISTRICT),
  run_rd_row("A7_Conf", "Post 2012 Politicians Confidence (NO COVS)",
             d1$confidence_politicians, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT)
)

# 4B: Table A4/A5 Rural & Urban Gini — Authors' BUGGY HH-level unclustered Sharp RD on pooled years
#     vs PROPER district-level Fuzzy RD on true rural/urban Gini (gini_regr & gini_regu)!
ru_audit <- bind_rows(
  # True district-level Rural & Urban Gini (already computed in ihdsdistrict.dta!)
  run_rd_row("A4_RuralUrban", "PROPER District Fuzzy RD: Post Rural Gini (gini_regr, authors covs)",
             d1$gini_regr, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lginir", "ldassets")], d1$DISTRICT),
  run_rd_row("A4_RuralUrban", "PROPER District Fuzzy RD: Post Rural Gini (gini_regr, pop+br05)",
             d1$gini_regr, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d1$DISTRICT),
  run_rd_row("A4_RuralUrban", "PROPER District Fuzzy RD: Post Rural Gini (gini_regr, NO COVS)",
             d1$gini_regr, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT),
  run_rd_row("A4_RuralUrban", "PROPER District Fuzzy RD: Post Urban Gini (gini_regu, authors covs)",
             d1$gini_regu, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005", "lginiu", "ldassets")], d1$DISTRICT),
  run_rd_row("A4_RuralUrban", "PROPER District Fuzzy RD: Post Urban Gini (gini_regu, pop+br05)",
             d1$gini_regu, d1$b_ratio_dist_ex, d1$b_list_0609_legal,
             d1[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], d1$DISTRICT),
  run_rd_row("A4_RuralUrban", "PROPER District Fuzzy RD: Post Urban Gini (gini_regu, NO COVS)",
             d1$gini_regu, d1$b_ratio_dist_ex, d1$b_list_0609_legal, NULL, d1$DISTRICT)
)

# 4C: Income Terciles (Fig 4, Table A9, Table A10) — POST-TREATMENT vs PRE-POLICY (2005) TERCILES!
# Prepare household panel from ihdsbank.dta
ih_hh <- ihds_bank %>%
  mutate(
    COTOTAL_def = ifelse(year == 1, COTOTAL * DEFLATOR, COTOTAL),
    ln_ahce_calc = ifelse(COTOTAL_def > 0, log(COTOTAL_def), NA_real_),
    COTOTAL_w10 = winsor_vec(COTOTAL_def, 0.10, 0.90),
    ln_cons = ifelse(COTOTAL_w10 > 0, log(COTOTAL_w10), NA_real_),
    ln1997 = log(mof6_func_open_bnorrb_total_1997),
    # Authors' terciles: xtile INCOME3 = INCOME, n(3) on POOLED 2005+2012 INCOME!
    INCOME3_auth = ntile(INCOME, 3)
  )

# Compute PRE-POLICY (2005) income tercile per HHBASE2 and carry forward to 2012!
hh_pre_terc <- ih_hh %>%
  filter(year == 0) %>%
  mutate(INCOME3_pre2005 = ntile(INCOME, 3)) %>%
  select(HHBASE2, INCOME3_pre2005) %>%
  distinct(HHBASE2, .keep_all = TRUE)

ih_hh2 <- ih_hh %>%
  filter(SURVEY == 2) %>%
  left_join(hh_pre_terc, by = "HHBASE2")

cat("Check columns available in ihdsbank.dta for Fig 4 / Table A10:\n")
cat("  Has DB9E:", "DB9E" %in% names(ih_hh2), "| Has DB1A:", "DB1A" %in% names(ih_hh2),
    "| Has WSDAYS:", "WSDAYS" %in% names(ih_hh2), "| Has URBAN:", "URBAN" %in% names(ih_hh2),
    "| Has ln_ahce:", "ln_ahce" %in% names(ih_hh2), "\n")

terc_rows <- list()
for (k in 1:3) {
  lbl <- c("Low", "Middle", "High")[k]
  # Authors' POST-treatment terciles (Table A9 Cons + Fig 4 outcomes)
  sub_a <- ih_hh2 %>% filter(INCOME3_auth == k)
  terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_PostAuth", paste0("Post-Tercile ", lbl, ": ln_cons (Table A9, fuzzy+cl)"),
                                                 sub_a$ln_cons, sub_a$b_ratio_dist_ex, sub_a$b_list_0609_legal,
                                                 sub_a[, c("c_dispop")], sub_a$DISTRICT)
  terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_PostAuth", paste0("Post-Tercile ", lbl, ": ln_ahce (Fig 4A, fuzzy+cl)"),
                                                 sub_a$ln_ahce_calc, sub_a$b_ratio_dist_ex, sub_a$b_list_0609_legal,
                                                 sub_a[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_a$DISTRICT)
  if ("DB9E" %in% names(sub_a)) {
    terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_PostAuth", paste0("Post-Tercile ", lbl, ": DB9E Bank Savings (Fig 4B)"),
                                                   sub_a$DB9E, sub_a$b_ratio_dist_ex, sub_a$b_list_0609_legal,
                                                   sub_a[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_a$DISTRICT)
  }
  if ("DB1A" %in% names(sub_a)) {
    terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_PostAuth", paste0("Post-Tercile ", lbl, ": DB1A Bank Credit (Fig 4C)"),
                                                   sub_a$DB1A, sub_a$b_ratio_dist_ex, sub_a$b_list_0609_legal,
                                                   sub_a[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_a$DISTRICT)
  }
  if ("WSDAYS" %in% names(sub_a)) {
    terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_PostAuth", paste0("Post-Tercile ", lbl, ": WSDAYS Work Days (Fig 4D)"),
                                                   sub_a$WSDAYS, sub_a$b_ratio_dist_ex, sub_a$b_list_0609_legal,
                                                   sub_a[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_a$DISTRICT)
  }

  # FIXED PRE-POLICY (2005) terciles!
  sub_p <- ih_hh2 %>% filter(INCOME3_pre2005 == k)
  terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_Pre2005", paste0("PRE-2005 Tercile ", lbl, ": ln_cons (fuzzy+cl)"),
                                                 sub_p$ln_cons, sub_p$b_ratio_dist_ex, sub_p$b_list_0609_legal,
                                                 sub_p[, c("c_dispop")], sub_p$DISTRICT)
  terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_Pre2005", paste0("PRE-2005 Tercile ", lbl, ": ln_ahce (fuzzy+cl)"),
                                                 sub_p$ln_ahce_calc, sub_p$b_ratio_dist_ex, sub_p$b_list_0609_legal,
                                                 sub_p[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_p$DISTRICT)
  if ("DB9E" %in% names(sub_p)) {
    terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_Pre2005", paste0("PRE-2005 Tercile ", lbl, ": DB9E Bank Savings"),
                                                   sub_p$DB9E, sub_p$b_ratio_dist_ex, sub_p$b_list_0609_legal,
                                                   sub_p[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_p$DISTRICT)
  }
  if ("DB1A" %in% names(sub_p)) {
    terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_Pre2005", paste0("PRE-2005 Tercile ", lbl, ": DB1A Bank Credit"),
                                                   sub_p$DB1A, sub_p$b_ratio_dist_ex, sub_p$b_list_0609_legal,
                                                   sub_p[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_p$DISTRICT)
  }
  if ("WSDAYS" %in% names(sub_p)) {
    terc_rows[[length(terc_rows)+1]] <- run_rd_row("Terc_Pre2005", paste0("PRE-2005 Tercile ", lbl, ": WSDAYS Work Days"),
                                                   sub_p$WSDAYS, sub_p$b_ratio_dist_ex, sub_p$b_list_0609_legal,
                                                   sub_p[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_p$DISTRICT)
  }

  # Table A10 Rural & Urban by Tercile: Authors' BUGGY (Sharp, UNCLUSTERED!) vs PROPER (Fuzzy + District-Clustered + Pre-2005!)
  if ("URBAN" %in% names(ih_hh2)) {
    for (u in c(0, 1)) {
      ulbl <- ifelse(u == 0, "Rural", "Urban")
      sub_au <- ih_hh2 %>% filter(INCOME3_auth == k, URBAN == u)
      terc_rows[[length(terc_rows)+1]] <- run_rd_row("A10_Buggy", paste0("A10 BUGGY (Sharp, UNCLUSTERED, Post-Terc) ", ulbl, " ", lbl),
                                                     sub_au$ln_ahce_calc, sub_au$b_ratio_dist_ex, NULL,
                                                     sub_au[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], NULL, masspoints = "adjust")
      terc_rows[[length(terc_rows)+1]] <- run_rd_row("A10_Fixed_Post", paste0("A10 Fixed (Fuzzy+Cluster, Post-Terc) ", ulbl, " ", lbl),
                                                     sub_au$ln_ahce_calc, sub_au$b_ratio_dist_ex, sub_au$b_list_0609_legal,
                                                     sub_au[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_au$DISTRICT)
      sub_pu <- ih_hh2 %>% filter(INCOME3_pre2005 == k, URBAN == u)
      terc_rows[[length(terc_rows)+1]] <- run_rd_row("A10_Fixed_Pre", paste0("A10 Fixed (Fuzzy+Cluster, PRE-2005 Terc) ", ulbl, " ", lbl),
                                                     sub_pu$ln_ahce_calc, sub_pu$b_ratio_dist_ex, sub_pu$b_list_0609_legal,
                                                     sub_pu[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")], sub_pu$DISTRICT)
    }
  }
}

het_audit <- bind_rows(conf_audit, ru_audit, bind_rows(terc_rows))
print(het_audit %>% select(group, spec, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(het_audit, file.path(out_tab, "03_heterogeneity_confidence_terciles_audit.csv"))

# ==============================================================================
# PART 5: APPENDIX TABLE A8 & FIGURE A8 (SHRUG DMSP-OLS NIGHTLIGHTS 2000-2012)
# ==============================================================================
cat("\n--- PART 5: SHRUG DMSP-OLS NIGHTLIGHTS (TABLE A8 / FIG A8) RECONSTRUCTION & AUDIT ---\n")
# Aggregate SHRUG v2.2 dmsp_pc11dist.csv AND check shrid->pc01dist!
# First check dmsp_pc11dist.csv mapped to MOF_with_pc11codes.dta (using integer pc11_district_id)
dmsp11 <- read_csv(file.path(shrug_dir, "dmsp_pc11dist.csv"), show_col_types = FALSE) %>%
  mutate(DIST11 = as.integer(pc11_district_id)) %>%
  filter(year >= 2000 & year <= 2013) %>%
  group_by(DIST11, year) %>%
  summarise(
    tot_raw = mean(dmsp_total_light, na.rm = TRUE),
    tot_cal = mean(dmsp_total_light_cal, na.rm = TRUE),
    mean_raw = mean(dmsp_mean_light, na.rm = TRUE),
    mean_cal = mean(dmsp_mean_light_cal, na.rm = TRUE),
    .groups = "drop"
  )

shrid_csv <- file.path(shrug_dir, "dmsp_shrid.csv")
pc01_key_path <- file.path(shrug_dir, "shrid_pc01dist_key.dta")
if (!file.exists(shrid_csv)) {
  cat("WARNING: data/raw/shrug/dmsp_shrid.csv not found (>100 MB public file; see data/raw/shrug/README_SHRUG.txt).\n")
  cat("Skipping 581-district SHRUG DMSP night-lights reconstruction.\n")
  quit(save = "no", status = 0)
}
pc01_key  <- read_dta(pc01_key_path) %>%
  mutate(pc01_st = as.integer(pc01_state_id), pc01_dt = as.integer(pc01_district_id)) %>%
  select(shrid2, pc01_st, pc01_dt)

dmsp_sh <- fread(shrid_csv, select = c("shrid2", "dmsp_total_light", "dmsp_total_light_cal", "year"))
dmsp_sh <- dmsp_sh[year >= 2000 & year <= 2013]
dmsp_sh <- dmsp_sh[, .(tl_raw = mean(dmsp_total_light, na.rm = TRUE),
                       tl_cal = mean(dmsp_total_light_cal, na.rm = TRUE)),
                   by = .(shrid2, year)]
setDT(pc01_key)
dmsp_sh <- merge(dmsp_sh, pc01_key, by = "shrid2")
dmsp_pc01 <- dmsp_sh[, .(
  shrid_mean_raw = mean(tl_raw, na.rm = TRUE),
  shrid_sum_raw  = sum(tl_raw, na.rm = TRUE),
  shrid_mean_cal = mean(tl_cal, na.rm = TRUE),
  shrid_sum_cal  = sum(tl_cal, na.rm = TRUE)
), by = .(pc01_st, pc01_dt, year)]
write_csv(as_tibble(dmsp_pc01), file.path(proc_dir, "shrug_dmsp_pc01dist.csv"))

# Map pc01_st & pc01_dt to MOF DISTRICT (in MOF Data.dta, STATEID = pc01_st, DISTRICT = pc01_st*100 + pc01_dt? Verify!)
c01_ids <- c2001 %>% select(DISTRICT, STATEID, st_code, dist_code, a_region, b_list_0609_legal, b_ratio_dist_ex,
                            c_dispop, br96 = mof6_func_open_bnorrb_total_1996,
                            br01 = mof6_func_open_bnorrb_total_2001) %>%
  mutate(pc01_st = as.integer(st_code), pc01_dt = as.integer(dist_code))

cat("Checking pc01_st + pc01_dt match between census_2001.dta and SHRUG pc01_key:\n")
dmsp_mof_long <- inner_join(c01_ids, as_tibble(dmsp_pc01), by = c("pc01_st", "pc01_dt"))
cat("  Matched unique MOF districts with SHRUG DMSP (2001 boundaries):",
    length(unique(dmsp_mof_long$DISTRICT)), "of 581\n")

# Compute difference relative to 2005 (base year)
base2005 <- dmsp_mof_long %>%
  filter(year == 2005) %>%
  select(DISTRICT, b05_mean_raw = shrid_mean_raw, b05_sum_raw = shrid_sum_raw,
         b05_mean_cal = shrid_mean_cal, b05_sum_cal = shrid_sum_cal)

dmsp_mof <- dmsp_mof_long %>%
  left_join(base2005, by = "DISTRICT") %>%
  mutate(
    d_mean_raw = shrid_mean_raw - b05_mean_raw,
    d_sum_raw  = shrid_sum_raw  - b05_sum_raw,
    d_mean_cal = shrid_mean_cal - b05_mean_cal,
    d_sum_cal  = shrid_sum_cal  - b05_sum_cal,
    d_log_sum_cal = log(shrid_sum_cal + 1) - log(b05_sum_cal + 1)
  )

# Check untreated mean of d_mean_raw in 2012, 2010, 2008, 2006 vs published Table A8 (37.77, 43.49, 15.22, 3.70)!
cat("Untreated mean comparison (shrid_mean_raw vs Table A8 published: 2012=37.77, 2010=43.49, 2008=15.22, 2006=3.70):\n")
print(dmsp_mof %>% filter(b_list_0609_legal == 0, year %in% c(2000, 2002, 2004, 2006, 2008, 2010, 2012)) %>%
        group_by(year) %>% summarise(
          untr_d_mean_raw = round(mean(d_mean_raw, na.rm=T), 2),
          untr_d_mean_cal = round(mean(d_mean_cal, na.rm=T), 2),
          untr_d_sum_cal  = round(mean(d_sum_cal, na.rm=T), 1)
        ), row.names = FALSE)

# Build region dummies r1..r6 (matching appendix.do line 386: tab a_region, gen(r))
reg_levels <- sort(unique(dmsp_mof$a_region))
for (ri in seq_len(min(6, length(reg_levels)))) {
  dmsp_mof[[paste0("r", ri)]] <- as.integer(dmsp_mof$a_region == reg_levels[ri])
}

nl_rows <- list()
for (yr in c(2000, 2002, 2004, 2006, 2007, 2008, 2009, 2010, 2011, 2012)) {
  sub <- dmsp_mof %>% filter(year == yr)
  br_auth <- if (yr >= 2011) "br01" else "br96"
  cov_auth <- sub[, c(br_auth, "c_dispop", "r1", "r2", "r3", "r4", "r5", "r6")]
  cov_cons <- sub[, c("br96", "c_dispop", "r1", "r2", "r3", "r4", "r5", "r6")]

  nl_rows[[length(nl_rows)+1]] <- run_rd_row("NL_MeanRaw_Auth", paste0(yr, " d_mean_raw (authors covs)"),
                                             sub$d_mean_raw, sub$b_ratio_dist_ex, sub$b_list_0609_legal, cov_auth, sub$DISTRICT)
  nl_rows[[length(nl_rows)+1]] <- run_rd_row("NL_MeanRaw_NoCov", paste0(yr, " d_mean_raw (NO covs)"),
                                             sub$d_mean_raw, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
  nl_rows[[length(nl_rows)+1]] <- run_rd_row("NL_MeanCal_Cons", paste0(yr, " d_mean_cal (consistent covs)"),
                                             sub$d_mean_cal, sub$b_ratio_dist_ex, sub$b_list_0609_legal, cov_cons, sub$DISTRICT)
  nl_rows[[length(nl_rows)+1]] <- run_rd_row("NL_SumCal_Cons", paste0(yr, " d_sum_cal (consistent covs)"),
                                             sub$d_sum_cal, sub$b_ratio_dist_ex, sub$b_list_0609_legal, cov_cons, sub$DISTRICT)
  nl_rows[[length(nl_rows)+1]] <- run_rd_row("NL_LogSumCal_NoCov", paste0(yr, " d_log_sum_cal (NO covs)"),
                                             sub$d_log_sum_cal, sub$b_ratio_dist_ex, sub$b_list_0609_legal, NULL, sub$DISTRICT)
}
nl_audit <- bind_rows(nl_rows)
print(nl_audit %>% select(group, spec, N, bw_L, tau_conv, se_conv, p_conv, tau_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(nl_audit, file.path(out_tab, "03_tableA8_nightlights_audit.csv"))

cat("Saved all Part 3 audit CSVs.\n")
