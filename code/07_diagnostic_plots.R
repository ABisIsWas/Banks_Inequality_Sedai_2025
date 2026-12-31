# ==============================================================================
# 07_diagnostic_plots.R
# Generates 5 publication-grade diagnostic figures strictly inside
# `paper/figures/` (created automatically).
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

# Ensure paper/figures/ exists even when paper/ is gitignored
out_fig <- paper_fig
dir.create(out_fig, recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(readr)
  library(haven)
})


theme_pub <- theme_minimal(base_size = 10.5) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray92", linewidth = 0.4),
    panel.grid.major.x = element_line(color = "gray90", linewidth = 0.4),
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 11.5, color = "#1a1a1a"),
    plot.subtitle = element_text(size = 9.2, color = "gray35", margin = margin(b = 8)),
    axis.title = element_text(face = "bold", size = 9.8, color = "#222222"),
    axis.text = element_text(color = "#222222"),
    legend.position = "bottom",
    legend.text = element_text(size = 9.2),
    strip.text = element_text(face = "bold", size = 10, color = "#1a1a1a")
  )

# ==============================================================================
# FIG 1: TABLE 2 (IHDS CONSUMPTION GINI) SENSITIVITY
# ==============================================================================
t2  <- read_csv(file.path(out_tab, "02_table2_ihds_gini_audit.csv"), show_col_types = FALSE)
sfe <- read_csv(file.path(out_tab, "06_state_fe_checks.csv"), show_col_types = FALSE)
win <- read_csv(file.path(out_tab, "08_winsorization_decapitation_checks.csv"), show_col_types = FALSE)

t2_keep <- bind_rows(
  t2 %>% filter(spec %in% c(
    "10-90% winsorized (gini_reg3, Authors Table 2 Col 3)",
    "5-95% winsorized (gini_reg2, matched lag lgini2)",
    "1-99% winsorized (gini_reg1, matched lag lgini1)",
    "UNWINSORIZED (gini_reg, matched lag lgini)",
    "UNWINSORIZED (gini_reg, NO COVARIATES)",
    "gini_reg3: NO COVARIATES (canonical RD)",
    "gini_reg3: pop + 2005 + lgini3 (drop ldassets)",
    "Symmetric donut (|x| < 500 dropped), gini_reg3",
    "Authors T2(5): din3 (10-90%) with lgini + ldassets",
    "din3 (10-90%), NO COVARIATES",
    "din (UNWINSORIZED), NO COVARIATES"
  )) %>% select(spec, tau_bc, se_rb, p_rb),
  win %>% filter(spec %in% c(
    "Gini 10-90%: Fix double-deflation only (still pooled)",
    "Gini 10-90%: Winsorize by year (undeflated)",
    "Gini 10-90%: Winsorize by district-year (undeflated)"
  )) %>% select(spec, tau_bc, se_rb, p_rb),
  sfe %>% filter(spec %in% c(
    "T2(3) gini_reg3 (10-90%) + State FE",
    "T2 unwinsorized gini_reg + State FE"
  )) %>% select(spec, tau_bc, se_rb, p_rb)
) %>%
  mutate(
    short_label = case_when(
      grepl("Authors Table 2 Col 3", spec) ~ "SYCB Table 2(3): Double-Deflated Pooled 10-90% + 4 Controls",
      spec == "Gini 10-90%: Fix double-deflation only (still pooled)" ~ "10-90% Pooled, Fix Double-Deflation Only",
      spec == "Gini 10-90%: Winsorize by year (undeflated)" ~ "10-90% Winsorized by Year (Undeflated)",
      spec == "Gini 10-90%: Winsorize by district-year (undeflated)" ~ "10-90% Winsorized by District-Year (Undeflated)",
      grepl("5-95%", spec) ~ "5-95% Winsorized + Matched Controls",
      grepl("1-99%", spec) ~ "1-99% Winsorized + Matched Controls",
      spec == "UNWINSORIZED (gini_reg, matched lag lgini)" ~ "Unwinsorized Gini + Matched Controls",
      spec == "UNWINSORIZED (gini_reg, NO COVARIATES)" ~ "Unwinsorized Gini, No Covariates",
      spec == "T2 unwinsorized gini_reg + State FE" ~ "Unwinsorized Gini + State Fixed Effects",
      grepl("NO COVARIATES \\(canonical", spec) ~ "SYCB 10-90% Gini, No Covariates",
      grepl("drop ldassets", spec) ~ "SYCB 10-90% Gini, Drop Lagged Assets",
      spec == "T2(3) gini_reg3 (10-90%) + State FE" ~ "SYCB 10-90% Gini + State Fixed Effects",
      grepl("\\|x\\| < 500", spec) ~ "SYCB 10-90% Gini, Symmetric Donut (|x| >= 500)",
      grepl("Authors T2\\(5\\)", spec) ~ "SYCB Table 2(5): First-Diff Gini (10-90%) + Controls",
      grepl("din3 \\(10-90%\\), NO", spec) ~ "First-Diff Gini (10-90%), No Covariates",
      grepl("din \\(UNWINSORIZED\\), NO", spec) ~ "First-Diff Gini (Unwinsorized), No Covariates",
      TRUE ~ spec
    ),
    order_id = case_when(
      grepl("^SYCB Table 2\\(3\\)", short_label) ~ 1,
      short_label == "10-90% Pooled, Fix Double-Deflation Only" ~ 2,
      short_label == "10-90% Winsorized by Year (Undeflated)" ~ 3,
      short_label == "10-90% Winsorized by District-Year (Undeflated)" ~ 4,
      grepl("^5-95%", short_label) ~ 5,
      grepl("^1-99%", short_label) ~ 6,
      short_label == "Unwinsorized Gini + Matched Controls" ~ 7,
      short_label == "Unwinsorized Gini, No Covariates" ~ 8,
      short_label == "Unwinsorized Gini + State Fixed Effects" ~ 9,
      short_label == "SYCB 10-90% Gini, Drop Lagged Assets" ~ 10,
      short_label == "SYCB 10-90% Gini, No Covariates" ~ 11,
      short_label == "SYCB 10-90% Gini + State Fixed Effects" ~ 12,
      short_label == "SYCB 10-90% Gini, Symmetric Donut (|x| >= 500)" ~ 13,
      grepl("^SYCB Table 2\\(5\\)", short_label) ~ 14,
      short_label == "First-Diff Gini (10-90%), No Covariates" ~ 15,
      short_label == "First-Diff Gini (Unwinsorized), No Covariates" ~ 16,
      TRUE ~ 99
    ),
    sig_rb = ifelse(p_rb < 0.05, "Robust p < 0.05", "Robust p >= 0.05 (Null)"),
    ci_lo = tau_bc - 1.96 * se_rb,
    ci_hi = tau_bc + 1.96 * se_rb
  ) %>%
  arrange(order_id)

t2_keep$short_label <- factor(t2_keep$short_label, levels = rev(t2_keep$short_label))

p1 <- ggplot(t2_keep, aes(x = tau_bc, y = short_label, color = sig_rb)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.65) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.25, linewidth = 0.75, orientation = "y") +
  geom_point(size = 2.6) +
  scale_color_manual(values = c("Robust p < 0.05" = "#1b7837", "Robust p >= 0.05 (Null)" = "#a50f15")) +
  labs(
    title = "IHDS Consumption Inequality: Fuzzy RD Estimates Across Specifications",
    subtitle = "Bias-corrected estimates with 95% CCT robust CIs (district-clustered). Fixing double-deflation or pooled winsorization eliminates the result even at 10-90%.",
    x = "Fuzzy RD Estimate (2012 District Consumption Gini)",
    y = NULL, color = NULL
  ) +
  theme_pub

ggsave(file.path(out_fig, "fig1_table2_gini_sensitivity.png"), p1, width = 9.4, height = 6.4, dpi = 300)

# ==============================================================================
# FIG 2: TABLE 3 (NFHS-4 WEALTH INEQUALITY)
# ==============================================================================
nf_dis <- read_dta(file.path(rep_dir, "MOFxNFHS4_dis.dta"),
                   col_select = c("DISTRICT", "v190", "gini_reg", "b_list_0609_legal"))
r_v190_gini <- cor(nf_dis$v190, nf_dis$gini_reg, use = "complete.obs")

t3_main <- read_csv(file.path(out_tab, "02_table3_nfhs_audit.csv"), show_col_types = FALSE)
t3_hh   <- read_csv(file.path(out_tab, "04_nfhs_raw_households_audit.csv"), show_col_types = FALSE)

t3_comb <- bind_rows(
  t3_main %>% filter(spec %in% c(
    "Authors T3(1): covs(1996, ln_pop, c_2006_q1_inv), UNCLUSTERED",
    "Standard covs (c_dispop + 2005 branches), clustered",
    "NO COVARIATES (canonical RD), clustered"
  ) & group == "T3_Gini") %>%
    mutate(lbl = case_when(
      spec == "Authors T3(1): covs(1996, ln_pop, c_2006_q1_inv), UNCLUSTERED" ~ "SYCB Women's IR: Discrete Quintile Gini (SYCB Controls)",
      spec == "Standard covs (c_dispop + 2005 branches), clustered" ~ "SYCB Women's IR: Discrete Quintile Gini (Standard Controls)",
      spec == "NO COVARIATES (canonical RD), clustered" ~ "SYCB Women's IR: Discrete Quintile Gini (No Covariates)"
    )) %>%
    select(lbl, tau_bc, se_rb, p_rb),
  sfe %>% filter(spec == "T3(1) NFHS gini_reg + State FE") %>%
    mutate(lbl = "SYCB Women's IR: Discrete Quintile Gini (+ State FE)") %>%
    select(lbl, tau_bc, se_rb, p_rb),
  t3_hh %>% filter(spec %in% c(
    "True HH (601k) hv270 Gini — Standard covs (pop+br05), clustered",
    "True HH (601k) hv270 Gini — NO COVARIATES, clustered",
    "True HH (601k) Continuous hv271 SD — Authors covs, clustered",
    "True HH (601k) Continuous hv271 SD — NO COVARIATES, clustered",
    "True HH (601k) Continuous hv271 (shifted) Gini — NO COVS, clustered"
  )) %>%
    mutate(lbl = case_when(
      spec == "True HH (601k) hv270 Gini — Standard covs (pop+br05), clustered" ~ "593,110 Matched HHs: Ordinal Quintile Gini (Standard Controls)",
      spec == "True HH (601k) hv270 Gini — NO COVARIATES, clustered" ~ "593,110 Matched HHs: Ordinal Quintile Gini (No Covariates)",
      spec == "True HH (601k) Continuous hv271 SD — Authors covs, clustered" ~ "592,194 Matched HHs: Continuous PCA Wealth SD (SYCB Controls)",
      spec == "True HH (601k) Continuous hv271 SD — NO COVARIATES, clustered" ~ "593,110 Matched HHs: Continuous PCA Wealth SD (No Covariates)",
      spec == "True HH (601k) Continuous hv271 (shifted) Gini — NO COVS, clustered" ~ "593,110 Matched HHs: Shifted Continuous Wealth Gini (No Covariates)"
    )) %>%
    select(lbl, tau_bc, se_rb, p_rb)
) %>%
  mutate(
    ci_lo = tau_bc - 1.96 * se_rb,
    ci_hi = tau_bc + 1.96 * se_rb,
    sig = ifelse(p_rb < 0.05, "Robust p < 0.05", "Robust p >= 0.05 (Null)")
  )
t3_comb$lbl <- factor(t3_comb$lbl, levels = rev(t3_comb$lbl))

p2 <- ggplot(t3_comb, aes(x = tau_bc, y = lbl, color = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.65) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.25, linewidth = 0.75, orientation = "y") +
  geom_point(size = 2.6) +
  scale_color_manual(values = c("Robust p < 0.05" = "#1b7837", "Robust p >= 0.05 (Null)" = "#a50f15")) +
  labs(
    title = "NFHS-4 Wealth Inequality: Women's Quintile Gini vs. Household Continuous Wealth Dispersion",
    subtitle = sprintf("95%% CCT robust CIs. No statistically detectable reduction in continuous wealth dispersion (p = 0.92); quintile Gini r = %.2f with mean wealth.", r_v190_gini),
    x = "Fuzzy RD Estimate (District Wealth Inequality)",
    y = NULL, color = NULL
  ) +
  theme_pub

ggsave(file.path(out_fig, "fig2_table3_nfhs_wealth_audit.png"), p2, width = 9.2, height = 5.3, dpi = 300)

# ==============================================================================
# FIG 3: TABLE 4 INTERDISTRICT BETA-CONVERGENCE (IHDS & NATIONWIDE NSS)
# ==============================================================================
t4  <- read_csv(file.path(out_tab, "02_table4_convergence_audit.csv"), show_col_types = FALSE)
sup <- read_csv(file.path(out_tab, "07_supplemental_convergence_checks.csv"), show_col_types = FALSE)
fin <- read_csv(file.path(out_tab, "09_final_undeflated_rejoinder_checks.csv"), show_col_types = FALSE)

t4_sel <- bind_rows(
  t4 %>% filter(spec %in% c(
    "Cons (1) Authors Full OLS (post-policy perm-inc gini_reg!)",
    "Cons (3) Authors BW OLS (|rv|<6459, NO running var!)"
  )) %>% mutate(
    outcome = "Consumption Convergence",
    short = case_when(
      spec == "Cons (1) Authors Full OLS (post-policy perm-inc gini_reg!)" ~ "IHDS: SYCB Full OLS (Double-Deflated + 2012 Gini)",
      spec == "Cons (3) Authors BW OLS (|rv|<6459, NO running var!)" ~ "IHDS: SYCB Bandwidth OLS (No Running Variable)"
    ),
    ord = case_when(
      spec == "Cons (1) Authors Full OLS (post-policy perm-inc gini_reg!)" ~ 1,
      spec == "Cons (3) Authors BW OLS (|rv|<6459, NO running var!)" ~ 4
    )
  ) %>% select(outcome, ord, short, beta_int, se_int, p_int),
  fin %>% filter(group == "T4_Cons") %>% transmute(
    outcome = "Consumption Convergence",
    short = case_when(
      spec == "T4(1) Fix 2012 Deflation + 2005 Cons Gini (Region FE)" ~ "IHDS: Full OLS (Undeflated + 2005 Cons. Gini, Reg. FE)",
      spec == "T4(1) Fix 2012 Deflation + 2005 Cons Gini (State FE)" ~ "IHDS: Full OLS (Undeflated + 2005 Cons. Gini, State FE)",
      spec == "T4(3) Sharp Diff-in-Disc (undefl + 2005 Gini, Region FE)" ~ "IHDS: Sharp Diff-in-Disc (Undeflated + 2005 Gini, Reg. FE)",
      spec == "T4(3) Sharp Diff-in-Disc (undefl + 2005 Gini, State FE)" ~ "IHDS: Sharp Diff-in-Disc (Undeflated + 2005 Gini, State FE)",
      spec == "T4(3) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, Region FE)" ~ "IHDS: Fuzzy Diff-in-Disc 2SLS (Undeflated + 2005 Gini, Reg. FE)",
      spec == "T4(3) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, State FE)" ~ "IHDS: Fuzzy Diff-in-Disc 2SLS (Undeflated + 2005 Gini, State FE)"
    ),
    ord = case_when(
      spec == "T4(1) Fix 2012 Deflation + 2005 Cons Gini (Region FE)" ~ 2,
      spec == "T4(1) Fix 2012 Deflation + 2005 Cons Gini (State FE)" ~ 3,
      spec == "T4(3) Sharp Diff-in-Disc (undefl + 2005 Gini, Region FE)" ~ 5,
      spec == "T4(3) Sharp Diff-in-Disc (undefl + 2005 Gini, State FE)" ~ 6,
      spec == "T4(3) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, Region FE)" ~ 7,
      spec == "T4(3) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, State FE)" ~ 8
    ),
    beta_int = est, se_int = se, p_int = p_conv
  ),
  sup %>% filter(spec %in% c(
    "NSS Fuzzy Diff-in-Disc 2SLS (Reg FE)",
    "NSS Fuzzy Diff-in-Disc 2SLS (State FE)"
  )) %>% mutate(
    outcome = "Consumption Convergence",
    short = case_when(
      spec == "NSS Fuzzy Diff-in-Disc 2SLS (Reg FE)" ~ "NSS (N = 379 in BW): Fuzzy Diff-in-Disc 2SLS (Region FE)",
      spec == "NSS Fuzzy Diff-in-Disc 2SLS (State FE)" ~ "NSS (N = 379 in BW): Fuzzy Diff-in-Disc 2SLS (State FE)"
    ),
    ord = case_when(
      spec == "NSS Fuzzy Diff-in-Disc 2SLS (Reg FE)" ~ 9,
      spec == "NSS Fuzzy Diff-in-Disc 2SLS (State FE)" ~ 10
    )
  ) %>% select(outcome, ord, short, beta_int, se_int, p_int),
  t4 %>% filter(spec %in% c(
    "Inc  (2) Authors Full OLS (post-policy perm-inc gini_reg!)",
    "Inc  (4) Authors BW OLS (|rv|<6459, NO running var!)"
  )) %>% mutate(
    outcome = "Income Convergence",
    short = case_when(
      spec == "Inc  (2) Authors Full OLS (post-policy perm-inc gini_reg!)" ~ "IHDS: SYCB Full OLS (Double-Deflated LASSO + 2012 Gini)",
      spec == "Inc  (4) Authors BW OLS (|rv|<6459, NO running var!)" ~ "IHDS: SYCB Bandwidth OLS (No Running Variable)"
    ),
    ord = case_when(
      spec == "Inc  (2) Authors Full OLS (post-policy perm-inc gini_reg!)" ~ 11,
      spec == "Inc  (4) Authors BW OLS (|rv|<6459, NO running var!)" ~ 14
    )
  ) %>% select(outcome, ord, short, beta_int, se_int, p_int),
  fin %>% filter(group == "T4_Inc") %>% transmute(
    outcome = "Income Convergence",
    short = case_when(
      spec == "T4(2) Fix 2012 Deflation Only (Region FE)" ~ "IHDS: LASSO Full OLS (Fix 2012 Deflation Only)",
      spec == "T4(2) Fix 2012 Deflation + 2005 Cons Gini (Region FE)" ~ "IHDS: LASSO Full OLS (Undeflated + 2005 Cons. Gini)",
      spec == "T4(4) Sharp Diff-in-Disc (undefl + 2005 Gini, Region FE)" ~ "IHDS: Sharp Diff-in-Disc (Undeflated + 2005 Gini, Reg. FE)",
      spec == "T4(4) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, Region FE)" ~ "IHDS: Fuzzy Diff-in-Disc 2SLS (Undeflated + 2005 Gini, Reg. FE)",
      spec == "T4(4) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, State FE)" ~ "IHDS: Fuzzy Diff-in-Disc 2SLS (Undeflated + 2005 Gini, State FE)",
      spec == "T4(2) Actual Income Common-Scale Raw Mean (Full OLS, Region FE)" ~ "IHDS: Actual Self-Reported Income (Common-Scale Full OLS)",
      spec == "T4(4) Actual Income Common-Scale Raw Mean (Fuzzy DiD, Region FE)" ~ "IHDS: Actual Self-Reported Income (Common-Scale Fuzzy DiD)"
    ),
    ord = case_when(
      spec == "T4(2) Fix 2012 Deflation Only (Region FE)" ~ 12,
      spec == "T4(2) Fix 2012 Deflation + 2005 Cons Gini (Region FE)" ~ 13,
      spec == "T4(4) Sharp Diff-in-Disc (undefl + 2005 Gini, Region FE)" ~ 15,
      spec == "T4(4) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, Region FE)" ~ 16,
      spec == "T4(4) Fuzzy Diff-in-Disc 2SLS (undefl + 2005 Gini, State FE)" ~ 17,
      spec == "T4(2) Actual Income Common-Scale Raw Mean (Full OLS, Region FE)" ~ 18,
      spec == "T4(4) Actual Income Common-Scale Raw Mean (Fuzzy DiD, Region FE)" ~ 19
    ),
    beta_int = est, se_int = se, p_int = p_conv
  )
) %>%
  arrange(ord) %>%
  mutate(
    row_id = factor(as.character(ord), levels = rev(as.character(ord))),
    ci_lo = beta_int - 1.96 * se_int,
    ci_hi = beta_int + 1.96 * se_int,
    sig = case_when(
      p_int < 0.05 & beta_int < 0 ~ "Faster Catch-Up (p < 0.05)",
      p_int < 0.05 & beta_int > 0 ~ "Slower Catch-Up (p < 0.05)",
      TRUE ~ "Null (p >= 0.05)"
    )
  )

stopifnot(nrow(t4_sel) == 19, !any(is.na(t4_sel$short)), !any(is.na(t4_sel$ord)))
print(as.data.frame(t4_sel %>% select(ord, outcome, short, beta_int, p_int, sig)))

lbl_map <- setNames(t4_sel$short, as.character(t4_sel$ord))

p3 <- ggplot(t4_sel, aes(x = beta_int, y = row_id, color = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.65) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.25, linewidth = 0.75, orientation = "y") +
  geom_point(size = 2.5) +
  scale_y_discrete(labels = lbl_map) +
  facet_wrap(~outcome, scales = "free_y", ncol = 1) +
  scale_color_manual(values = c(
    "Faster Catch-Up (p < 0.05)" = "#1b7837",
    "Slower Catch-Up (p < 0.05)" = "#542788",
    "Null (p >= 0.05)" = "#a50f15"
  )) +
  labs(
    title = "Interdistrict Beta-Convergence: Baseline Controls, Difference-in-Discontinuity, and NSS",
    subtitle = "Interaction coefficient on lagged log level x treatment (95% district-clustered CIs). Negative = faster convergence in treated districts.",
    x = "Interaction Coefficient (Lagged Log Level x Underbanked)",
    y = NULL, color = NULL
  ) +
  theme_pub

ggsave(file.path(out_fig, "fig3_table4_convergence_audit.png"), p3, width = 9.4, height = 7.4, dpi = 300)

# ==============================================================================
# FIG 4A & 4B: ICRISAT GDP (2007-2013) & SHRUG NIGHT-LIGHTS (2000-2012)
# ==============================================================================
t6 <- read_csv(file.path(out_tab, "03_table6_icrisat_gdp_audit.csv"), show_col_types = FALSE) %>%
  filter(group %in% c("T6_LogNomTot", "T6_LogPerCap_Covs", "T6_LogReal_Covs")) %>%
  mutate(
    year = as.integer(substr(spec, 1, 4)),
    series = recode(group,
                    T6_LogNomTot = "Log Nominal Total GDP",
                    T6_LogPerCap_Covs = "Log Per-Capita GDP",
                    T6_LogReal_Covs = "Log Real Constant-Price GDP"),
    ci_lo = tau_bc - 1.96 * se_rb,
    ci_hi = tau_bc + 1.96 * se_rb
  )

p4a <- ggplot(t6, aes(x = year, y = tau_bc, color = series, fill = series)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi), alpha = 0.14, color = NA) +
  geom_line(linewidth = 0.85) +
  geom_point(size = 2.3) +
  scale_color_manual(values = c("#a50f15", "#2b8cbe", "#2ca25f")) +
  scale_fill_manual(values = c("#a50f15", "#2b8cbe", "#2ca25f")) +
  facet_wrap(~series, ncol = 3) +
  scale_x_continuous(breaks = 2007:2013) +
  labs(
    title = "(a) ICRISAT District GDP (2007-2013): Bias-Corrected Fuzzy RD with 95% CCT Robust CIs",
    subtitle = "Zero statistically significant effects in any year across log total, log per-capita, or log real GDP (all robust p >= 0.17).",
    x = "Year", y = "Fuzzy RD Effect (Log Points)"
  ) +
  theme_pub + theme(legend.position = "none")

ggsave(file.path(out_fig, "fig4a_table6_gdp_audit.png"), p4a, width = 9.8, height = 3.9, dpi = 300)

nl <- read_csv(file.path(out_tab, "03_tableA8_nightlights_audit.csv"), show_col_types = FALSE) %>%
  filter(group %in% c("NL_MeanRaw_Auth", "NL_MeanRaw_NoCov", "NL_MeanCal_Cons", "NL_LogSumCal_NoCov")) %>%
  mutate(
    year = as.integer(substr(spec, 1, 4)),
    series = factor(recode(group,
                    NL_MeanRaw_Auth = "Uncalibrated Mean (SYCB Controls)",
                    NL_MeanRaw_NoCov = "Uncalibrated Mean (No Covariates)",
                    NL_MeanCal_Cons = "Intercalibrated Mean (Consistent Controls)",
                    NL_LogSumCal_NoCov = "Log Intercalibrated District Total (No Covariates)"),
                    levels = c("Uncalibrated Mean (SYCB Controls)",
                               "Uncalibrated Mean (No Covariates)",
                               "Intercalibrated Mean (Consistent Controls)",
                               "Log Intercalibrated District Total (No Covariates)")),
    ci_lo = tau_bc - 1.96 * se_rb,
    ci_hi = tau_bc + 1.96 * se_rb
  )

p4b <- ggplot(nl, aes(x = year, y = tau_bc)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_vline(xintercept = 2005, linetype = "dotted", color = "#2b8cbe", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.3, color = "#2b5c8f", linewidth = 0.7) +
  geom_point(size = 2.2, color = "#2b5c8f") +
  facet_wrap(~series, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = seq(2000, 2012, 2)) +
  labs(
    title = "(b) Reconstructed SHRUG v2.2 DMSP-OLS Night-Lights (2000-2012, Change Relative to 2005)",
    subtitle = "95% CCT robust CIs across 581 districts. Post-2005 drift appears only in uncalibrated raw lights with controls; intercalibrated lights are flat or negative.",
    x = "Year (Vertical Dotted Line = 2005 Policy Base)", y = "Fuzzy RD Effect (Change vs. 2005)"
  ) +
  theme_pub

ggsave(file.path(out_fig, "fig4b_tableA8_nightlights_audit.png"), p4b, width = 9.8, height = 5.6, dpi = 300)

# ==============================================================================
# FIG 5: INCOME TERCILES (POST-TREATMENT 2012 vs. PRE-POLICY 2005)
# ==============================================================================
het_base <- read_csv(file.path(out_tab, "03_heterogeneity_confidence_terciles_audit.csv"), show_col_types = FALSE) %>%
  filter(group %in% c("Terc_PostAuth", "Terc_Pre2005")) %>%
  filter(!grepl("ln_cons", spec)) %>%
  # Replace Pre-2005 double-deflated ln_ahce with properly undeflated log consumption from fin
  filter(!(group == "Terc_Pre2005" & grepl("ln_ahce", spec))) %>%
  transmute(
    definition = ifelse(group == "Terc_PostAuth",
                        "SYCB (Post-Treatment 2012 Income Terciles)",
                        "Corrected (Pre-Policy 2005 Terciles, Undeflated Cons.)"),
    tercile = case_when(
      grepl("Low:", spec) ~ "Low Income",
      grepl("Middle:", spec) ~ "Middle Income",
      grepl("High:", spec) ~ "High Income"
    ),
    outcome = case_when(
      grepl("ln_ahce", spec) ~ "Log Household Consumption",
      grepl("DB9E", spec) ~ "Bank Savings (0/1)",
      grepl("DB1A", spec) ~ "Bank Credit (0/1)",
      grepl("WSDAYS", spec) ~ "Regular Work Days"
    ),
    tau_bc = tau_bc, se_rb = se_rb
  )

het_undefl_cons <- fin %>%
  filter(group == "Terc_Pre2005_Undefl", grepl("\\(All\\)", spec)) %>%
  transmute(
    definition = "Corrected (Pre-Policy 2005 Terciles, Undeflated Cons.)",
    tercile = case_when(
      grepl("Low:", spec) ~ "Low Income",
      grepl("Middle:", spec) ~ "Middle Income",
      grepl("High:", spec) ~ "High Income"
    ),
    outcome = "Log Household Consumption",
    tau_bc = est_bc, se_rb = se_rob
  )

het <- bind_rows(het_base, het_undefl_cons) %>%
  mutate(
    ci_lo = tau_bc - 1.96 * se_rb,
    ci_hi = tau_bc + 1.96 * se_rb,
    tercile = factor(tercile, levels = c("Low Income", "Middle Income", "High Income")),
    outcome = factor(outcome, levels = c("Log Household Consumption", "Bank Savings (0/1)", "Bank Credit (0/1)", "Regular Work Days"))
  )

p5 <- ggplot(het, aes(x = tau_bc, y = tercile, color = definition)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.65) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi),
                position = position_dodge(width = 0.42), width = 0.2, linewidth = 0.75, orientation = "y") +
  geom_point(position = position_dodge(width = 0.42), size = 2.4) +
  facet_wrap(~outcome, scales = "free_x", ncol = 2) +
  scale_color_manual(values = c(
    "SYCB (Post-Treatment 2012 Income Terciles)" = "#d95f02",
    "Corrected (Pre-Policy 2005 Terciles, Undeflated Cons.)" = "#2b5c8f"
  )) +
  labs(
    title = "Household Mechanisms by Income Tercile: Post-Treatment vs. Pre-Policy Stratification",
    subtitle = "District-clustered fuzzy RD with 95% CCT robust CIs. Stratifying on baseline 2005 income eliminates middle-income gains in savings, credit, and work days.",
    x = "Bias-Corrected Fuzzy RD Estimate",
    y = NULL, color = NULL
  ) +
  theme_pub

ggsave(file.path(out_fig, "fig5_terciles_pre_vs_post_audit.png"), p5, width = 9.4, height = 5.6, dpi = 300)

cat("All 5 publication figures saved cleanly.\n")
