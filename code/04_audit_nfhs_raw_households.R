# ==============================================================================
# 04_audit_nfhs_raw_households.R
# Independent upstream verification of Table 3 (NFHS-4 Wealth Inequality):
#   - Compares authors' MOFxNFHS4.dta (641,138 women from IAIR74FL, discrete v190)
#     against actual NFHS-4 Household Member Recode collapsed to the 601,509
#     unique households (IAPR74FL.DTA: hv270 quintile 1-5 & hv271 continuous
#     PCA wealth factor score, weighted by hv005).
#   - Maps NFHS-4 district codes (`shdistri`) to MOF `DISTRICT` using the exact
#     district crosswalk embedded in MOFxNFHS4.dta (`district` -> `DISTRICT`).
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
  library(readr)
})



cat("========================================================================\n")
cat("UPSTREAM NFHS-4 HOUSEHOLD VERIFICATION (IAPR74FL, 601,509 HOUSEHOLDS)\n")
cat("========================================================================\n\n")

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

w_sd <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  mu <- sum(x * w) / sum(w)
  sqrt(sum(w * (x - mu)^2) / sum(w))
}

run_rd_row <- function(spec_group, spec_name, y, x, fuzzy, covs = NULL, cluster = NULL) {
  keep <- !is.na(y) & !is.na(x) & !is.na(fuzzy) & is.finite(y)
  if (!is.null(cluster)) keep <- keep & !is.na(cluster)
  if (!is.null(covs)) {
    cm <- as.matrix(covs)
    keep <- keep & complete.cases(cm)
  } else {
    cm <- NULL
  }
  fit <- tryCatch(
    rdrobust(
      y = as.numeric(y[keep]), x = as.numeric(x[keep]), c = 0,
      fuzzy = as.numeric(fuzzy[keep]),
      covs = if (!is.null(cm)) cm[keep, , drop = FALSE] else NULL,
      cluster = if (!is.null(cluster)) as.numeric(cluster[keep]) else NULL,
      p = 1, masspoints = "off"
    ),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  data.frame(
    group = spec_group, spec = spec_name, N = sum(keep), bw_L = round(fit$bws[1, 1], 1),
    tau_conv = fit$coef[1], se_conv = fit$se[1], p_conv = fit$pv[1],
    tau_bc = fit$coef[2], p_bc = fit$pv[2], se_rb = fit$se[3], p_rb = fit$pv[3],
    stringsAsFactors = FALSE
  )
}

# 1. Build complete 640-district NFHS-4 (`shdistri` = Census 2011 district code) -> 2001 MOF DISTRICT crosswalk
#    using SHRUG shrid_pc11dist_key + shrid_pc01dist_key (mapping every 2011 split child to its majority 2001 parent)
k01 <- read_dta(file.path(shrug_dir, "shrid_pc01dist_key.dta")) %>%
  mutate(pc01_st = as.integer(pc01_state_id), pc01_dt = as.integer(pc01_district_id)) %>%
  select(shrid2, pc01_st, pc01_dt)
k11 <- read_dta(file.path(shrug_dir, "shrid_pc11dist_key.dta")) %>%
  mutate(shdistri = as.integer(pc11_district_id)) %>%
  select(shrid2, shdistri)
pc11_to_pc01 <- inner_join(k11, k01, by = "shrid2") %>%
  count(shdistri, pc01_st, pc01_dt, sort = TRUE) %>%
  group_by(shdistri) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup()

c01_map <- read_dta(file.path(rep_dir, "census_2001.dta"),
                    col_select = c("DISTRICT", "st_code", "dist_code")) %>%
  mutate(pc01_st = as.integer(st_code), pc01_dt = as.integer(dist_code))

xwalk_shrug <- inner_join(pc11_to_pc01, c01_map, by = c("pc01_st", "pc01_dt")) %>%
  select(shdistri, DISTRICT)
xwalk_mof <- read_dta(file.path(rep_dir, "MOF_with_pc11codes.dta"),
                      col_select = c("DISTRICT", "DIST11")) %>%
  mutate(shdistri = as.integer(DIST11)) %>%
  filter(!is.na(shdistri)) %>%
  select(shdistri, DISTRICT)

xwalk <- bind_rows(
  xwalk_mof,
  xwalk_shrug %>% filter(!(shdistri %in% xwalk_mof$shdistri))
) %>% distinct(shdistri, .keep_all = TRUE)

cat("Complete PC11->MOF crosswalk: unique shdistri =", n_distinct(xwalk$shdistri),
    "-> unique MOF DISTRICT =", n_distinct(xwalk$DISTRICT), "\n")

# 2. Read raw NFHS-4 Household Member Recode (IAPR74FL.DTA) and collapse to unique households
pr_path <- file.path(nfhs4_dir, "IAPR74FL.DTA")
if (!file.exists(pr_path)) {
  cat("WARNING: data/raw/nfhs4/IAPR74FL.DTA not found (restricted DHS microdata; see data/raw/nfhs4/README_NFHS4.txt).\n")
  cat("Skipping raw 601,509-household NFHS-4 reconstruction.\n")
  quit(save = "no", status = 0)
}
pr <- read_dta(pr_path, col_select = c("hhid", "hv005", "shdistri", "hv270", "hv271"))
hh <- pr %>%
  distinct(hhid, .keep_all = TRUE) %>%
  mutate(
    shdistri = as.integer(shdistri),
    hv005 = as.numeric(hv005),
    hv270 = as.numeric(hv270),
    hv271 = as.numeric(hv271) / 100000  # DHS stores factor score * 100,000
  )
cat("Raw IAPR74FL unique households:", nrow(hh), "(paper footnote 3 states 601,509!)\n")
cat("  hv270 range:", paste(range(hh$hv270, na.rm = TRUE), collapse = " to "), "\n")
cat("  hv271 range:", paste(round(range(hh$hv271, na.rm = TRUE), 3), collapse = " to "), "\n")

# Shift hv271 to strictly positive for Gini calculation (min-shifted so min = 0.01)
hv271_min <- min(hh$hv271, na.rm = TRUE)
hh <- hh %>%
  mutate(hv271_pos = hv271 - hv271_min + 0.01) %>%
  inner_join(xwalk, by = "shdistri")

cat("Households matched to MOF 580 districts:", nrow(hh), "across", n_distinct(hh$DISTRICT), "districts\n")

# Aggregate at MOF DISTRICT level
w_iqr <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(NA_real_)
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  x[which(cw >= 0.75)[1]] - x[which(cw >= 0.25)[1]]
}
hh_dis <- hh %>%
  group_by(DISTRICT) %>%
  summarise(
    n_hh = n(),
    hh_gini_hv270     = w_gini(hv270, hv005),
    hh_gini_hv270_04  = w_gini(hv270 - 1, hv005),
    hh_gini_hv270_610 = w_gini(hv270 + 5, hv005),
    hh_mean_hv270     = weighted.mean(hv270, hv005, na.rm = TRUE),
    hh_mad_hv270      = 2 * weighted.mean(hv270, hv005, na.rm = TRUE) * w_gini(hv270, hv005),
    hh_sd_hv271       = w_sd(hv271, hv005),
    hh_iqr_hv271      = w_iqr(hv271, hv005),
    hh_mean_hv271     = weighted.mean(hv271, hv005, na.rm = TRUE),
    hh_gini_hv271_pos = w_gini(hv271_pos, hv005),
    .groups = "drop"
  ) %>%
  mutate(
    hh_lng_hv270 = log(hh_gini_hv270),
    hh_lnsd_hv271 = log(hh_sd_hv271),
    hh_lng_hv271_pos = log(hh_gini_hv271_pos)
  )

# Merge with authors' MOFxNFHS4_dis.dta
nf_dis <- read_dta(file.path(rep_dir, "MOFxNFHS4_dis.dta"),
                   col_select = c("STATEID", "DISTRICT", "b_ratio_dist_ex", "b_list_0609_legal", "c_dispop",
                                  "ln_pop", "c_2006_q1_inv",
                                  "mof6_func_open_bnorrb_total_1996", "mof6_func_open_bnorrb_total_2005",
                                  "gini_reg", "lng", "v190")) %>%
  left_join(hh_dis, by = "DISTRICT")

cat(sprintf("\nCorrelation: Authors IR Gini (v190) vs True HH Gini (hv270):     r = %.4f\n",
            cor(nf_dis$gini_reg, nf_dis$hh_gini_hv270, use = "complete.obs")))
cat(sprintf("Correlation: Authors IR Gini (v190) vs Continuous HH SD (hv271): r = %.4f\n",
            cor(nf_dis$gini_reg, nf_dis$hh_sd_hv271, use = "complete.obs")))
cat(sprintf("Mean Untreated Gini: Authors IR v190 = %.4f | True HH hv270 = %.4f | Continuous HH hv271_pos = %.4f\n",
            mean(nf_dis$gini_reg[nf_dis$b_list_0609_legal == 0], na.rm = TRUE),
            mean(nf_dis$hh_gini_hv270[nf_dis$b_list_0609_legal == 0], na.rm = TRUE),
            mean(nf_dis$hh_gini_hv271_pos[nf_dis$b_list_0609_legal == 0], na.rm = TRUE)))

cov_auth <- nf_dis[, c("mof6_func_open_bnorrb_total_1996", "ln_pop", "c_2006_q1_inv")]
cov_std  <- nf_dis[, c("c_dispop", "mof6_func_open_bnorrb_total_2005")]

res <- bind_rows(
  # True 601,509 HHs: discrete hv270 Gini
  run_rd_row("HH_hv270_Gini", "True HH (601k) hv270 Gini — Authors covs (incl c_2006_q1_inv), clustered",
             nf_dis$hh_gini_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_auth, nf_dis$DISTRICT),
  run_rd_row("HH_hv270_Gini", "True HH (601k) hv270 Gini — Standard covs (pop+br05), clustered",
             nf_dis$hh_gini_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_std, nf_dis$DISTRICT),
  run_rd_row("HH_hv270_Gini", "True HH (601k) hv270 Gini — NO COVARIATES, clustered",
             nf_dis$hh_gini_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, NULL, nf_dis$DISTRICT),
  run_rd_row("HH_hv270_LogGini", "True HH (601k) Log hv270 Gini — Authors covs, clustered",
             nf_dis$hh_lng_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_auth, nf_dis$DISTRICT),
  run_rd_row("HH_hv270_LogGini", "True HH (601k) Log hv270 Gini — NO COVARIATES, clustered",
             nf_dis$hh_lng_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, NULL, nf_dis$DISTRICT),
  run_rd_row("HH_hv270_Mean", "True HH (601k) Mean hv270 (1-5) — Authors covs, clustered",
             nf_dis$hh_mean_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_auth, nf_dis$DISTRICT),
  run_rd_row("HH_hv270_Mean", "True HH (601k) Mean hv270 (1-5) — NO COVARIATES, clustered",
             nf_dis$hh_mean_hv270, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, NULL, nf_dis$DISTRICT),

  # True 601,509 HHs: Continuous PCA Wealth Score (hv271) dispersion & level!
  run_rd_row("HH_hv271_SD", "True HH (601k) Continuous hv271 SD — Authors covs, clustered",
             nf_dis$hh_sd_hv271, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_auth, nf_dis$DISTRICT),
  run_rd_row("HH_hv271_SD", "True HH (601k) Continuous hv271 SD — Standard covs (pop+br05), clustered",
             nf_dis$hh_sd_hv271, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_std, nf_dis$DISTRICT),
  run_rd_row("HH_hv271_SD", "True HH (601k) Continuous hv271 SD — NO COVARIATES, clustered",
             nf_dis$hh_sd_hv271, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, NULL, nf_dis$DISTRICT),
  run_rd_row("HH_hv271_Gini", "True HH (601k) Continuous hv271 (shifted) Gini — NO COVS, clustered",
             nf_dis$hh_gini_hv271_pos, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, NULL, nf_dis$DISTRICT),
  run_rd_row("HH_hv271_Mean", "True HH (601k) Continuous hv271 Mean — Authors covs, clustered",
             nf_dis$hh_mean_hv271, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, cov_auth, nf_dis$DISTRICT),
  run_rd_row("HH_hv271_Mean", "True HH (601k) Continuous hv271 Mean — NO COVARIATES, clustered",
             nf_dis$hh_mean_hv271, nf_dis$b_ratio_dist_ex, nf_dis$b_list_0609_legal, NULL, nf_dis$DISTRICT)
)

print(res %>% select(group, spec, N, bw_L, tau_conv, se_conv, p_conv, tau_bc, p_bc, se_rb, p_rb) %>%
        mutate(across(where(is.numeric), ~round(.x, 4))), row.names = FALSE, width = 200)
write_csv(nf_dis, file.path(proc_dir, "nfhs4_district_households.csv"))
write_csv(res, file.path(out_tab, "04_nfhs_raw_households_audit.csv"))

cat("Saved 04_nfhs_raw_households_audit.csv.\n")
