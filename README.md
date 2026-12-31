# Banks, Inequality, and Regional Convergence in India: A Re-examination of Sedai et al. (2025)

Replication package and data archive for the re-examination of Sedai, Yasar, Crowder, and Bhukta (2025), *"Banks and Inequality: Evidence from a Nationwide Branch Expansion Policy"*, *Journal of Money, Credit and Banking*, DOI `10.1111/jmcb.70017` (official replication archive: `MS#24-203-Replication.zip`).

---

## Repository Contents

```text
Banks_Inequality_Sedai_2025/
├── README.md                                  # This file
├── .gitignore                                 # Excludes restricted microdata, >100 MB raw files, data/processed/, paper/, & build artifacts
├── original_paper/
│   ├── Sedai_Yasar_Crowder_Bhukta_2025_JMCB.pdf           # Original published article (JMCB, 2025)
│   └── Sedai_Yasar_Crowder_Bhukta_2025_JMCB_Appendix.pdf  # Official Online Appendix
├── paper/                                     # Local manuscript (.tex/.pdf), build_pdf.sh, & generated figures/ (entire folder gitignored; figures rebuilt into paper/figures/ by code/07)
├── code/
│   ├── run_all.R                              # Master runner: executes scripts 01 through 07 end-to-end
│   ├── 00_helpers.R                           # Portable repo-root resolution, weighted Gini/Theil/SD, winsorization, & State FE helpers
│   ├── 01_replicate_all_main_tables.R         # Exact replication of SYCB main Tables 1–9 (conventional, bias-corrected, & valid CCT robust inference)
│   ├── 02_audit_core_tables2_3_4_5.R          # Exact-bandwidth check (Table 1) & audits of IHDS Table 2, NSS Table A3, NFHS-4 Table 3, Convergence Tables 4–5, & LOO 2SLS Table A6
│   ├── 03_audit_mechanisms_heterogeneity_nightlights.R  # ICRISAT GDP (Table 6), SHRUG v2.2 DMSP night-lights (Table A8), Income/Labor/Migration/Earnings (Tables 7–9), Confidence (A7), & Terciles (A4/A9–A10/Fig. 4)
│   ├── 04_audit_nfhs_raw_households.R         # Raw NFHS-4 Household Member Recode (IAPR74FL.DTA -> 601,509 unique households, 593,110 matched to 581 MOF districts)
│   ├── 05_state_fe_and_supplemental_checks.R  # State FE checks across Tables 2, 3, 7, 8, 9, A7; NSS 2004–2011 convergence; & Table 2/A17 winsorization × double-deflation decomposition
│   ├── 06_final_undeflated_and_paper_checks.R # NSS winsorization diagnostics; undeflated checks for Tables 4, A6, 7(2), 9(4), A4, Fig. 4/A10; & all prose/footnote verification checks
│   └── 07_diagnostic_plots.R                  # Rebuilds Figures 1–5 (6 PNG panels) into paper/figures/
├── data/
│   ├── raw/
│   │   ├── jmcb_replication/                  # PUBLIC (included): complete official JMCB MS 24-203 archive
│   │   │   ├── README_JMCB_ARCHIVE.txt        # Provenance note for the official JMCB archive
│   │   │   ├── Data construction.do           # Authors' Stata data-construction script
│   │   │   ├── Tables_replication.do          # Authors' Stata main tables script
│   │   │   ├── appendix.do                    # Authors' Stata appendix tables script
│   │   │   ├── Figures_replication.do         # Authors' Stata figures script
│   │   │   ├── Readme file.docx               # Authors' original archive readme
│   │   │   ├── ihdsdistrict.dta               # District-level IHDS panel (N = 371 districts x 2 waves)
│   │   │   ├── ihdsbank.dta                   # Household-level IHDS panel (released in JMCB archive)
│   │   │   ├── ihdsbank_perm_final.dta        # District-level LASSO-predicted permanent income panel
│   │   │   ├── nss_mof.dta                    # Household-level NSS panel (released in JMCB archive)
│   │   │   ├── MOFxNFHS4_dis.dta              # District-level NFHS-4 summary (N = 580 districts)
│   │   │   ├── MOFxNFHS4.dta                  # NFHS-4 women's extract (released in JMCB archive)
│   │   │   ├── Mergedfile_ICRISAT.dta         # ICRISAT district GDP panel (N = 305 districts, 2007–2013)
│   │   │   ├── census_2001.dta                # Census 2001 district file (N = 581 districts)
│   │   │   ├── census_2011.dta                # Census 2011 district migration file (N = 581 districts)
│   │   │   ├── MOF Data.dta                   # RBI Branch Authorization Policy running variable & treatment status
│   │   │   ├── MOF_with_pc11codes.dta         # MOF-to-Census 2011 district crosswalk
│   │   │   ├── IHDS_DIST11codes_updated.dta   # IHDS district code crosswalk
│   │   │   ├── NFHS_DISTcodes_updated.dta     # NFHS-4 district code crosswalk
│   │   │   └── coordinates.dta, district2001.dta, district2001_1.dta, dndma3.dta
│   │   ├── shrug/                             # PUBLIC crosswalks & pc11 DMSP included; 1.31 GB dmsp_shrid.csv gitignored
│   │   │   ├── README_SHRUG.txt               # Download instructions for SHRUG v2.2 dmsp_shrid.csv
│   │   │   ├── shrid_pc01dist_key.dta         # Included: SHRID to Census 2001 district crosswalk
│   │   │   ├── shrid_pc11dist_key.dta         # Included: SHRID to Census 2011 district crosswalk
│   │   │   ├── dmsp_pc11dist.csv              # Included: Census 2011 district DMSP-OLS summary
│   │   │   └── dmsp_shrid.csv                 # Gitignored (>100 MB public SHRUG v2.2 town/village DMSP-OLS file)
│   │   ├── ihds/                              # RESTRICTED (gitignored; see data/raw/ihds/README_IHDS.txt)
│   │   │   ├── README_IHDS.txt                # Exact ICPSR download & placement instructions
│   │   │   ├── ICPSR_22626/DS0002/22626-0002-Data.tsv  # IHDS-I (2004–05) Household file (gitignored)
│   │   │   └── ICPSR_36151/DS0002/36151-0002-Data.tsv  # IHDS-II (2011–12) Household file (gitignored)
│   │   └── nfhs4/                             # RESTRICTED (gitignored; see data/raw/nfhs4/README_NFHS4.txt)
│   │       ├── README_NFHS4.txt               # Exact DHS Program download & placement instructions
│   │       └── IAPR74FL.DTA                   # NFHS-4 (2015–16) Household Member Recode (gitignored)
│   └── processed/                             # Automatically rebuilt from data/raw/ by code/03 & code/04 (gitignored; .gitkeep tracked)
└── output/
    └── tables/                                # Replicated CSV tables backing every number in Tables 1–6, Figures 1–5, and all footnotes
```

---

## Data Availability & Licensing

| Dataset | Status in Repo | Source & Placement Instructions |
|---|---|---|
| **Official JMCB Replication Archive** (all `.dta` & `.do` files) | **Included** (`data/raw/jmcb_replication/`) | Publicly released with Sedai et al. (2025), *JMCB* (`MS#24-203-Replication.zip`, DOI `10.1111/jmcb.70017`). |
| **SHRUG v2.2 District Crosswalks & `dmsp_pc11dist.csv`** | **Included** (`data/raw/shrug/`) | Development Data Lab SHRUG v2.2 (CC-BY; Asher et al., 2021). |
| **SHRUG v2.2 `dmsp_shrid.csv`** (1.2 GiB) | **Gitignored** (`data/raw/shrug/`) | Public CC-BY download excluded due to GitHub's 100 MB limit. See `data/raw/shrug/README_SHRUG.txt`. |
| **Raw IHDS-I (2004–05) & IHDS-II (2011–12) Household TSVs** | **Gitignored** (`data/raw/ihds/`) | Free registration required at ICPSR ([Study 22626](https://www.icpsr.umich.edu/web/DSDR/studies/22626), [Study 36151](https://www.icpsr.umich.edu/web/DSDR/studies/36151)). See `data/raw/ihds/README_IHDS.txt`. |
| **Raw NFHS-4 (2015–16) Household Member Recode (`IAPR74FL.DTA`)** | **Gitignored** (`data/raw/nfhs4/`) | Free registration required at [The DHS Program](https://dhsprogram.com/) (India 2015–16 PR file, 1.6 GiB). See `data/raw/nfhs4/README_NFHS4.txt`. |

All scripts guard optional/restricted raw inputs with `file.exists()` and print clear instructions if a gitignored file is absent.

---

## Replication Instructions

### 1. Software Requirements
- **R** (>= 4.2) with CRAN packages:
  ```r
  install.packages(c(
    "haven", "dplyr", "tidyr", "readr", "data.table",
    "rdrobust", "sandwich", "lmtest", "ggplot2", "scales"
  ))
  ```
- Optional (for compiling the local manuscript): `tectonic` or `pdflatex` + `bibtex`.

### 2. Place External / Large Raw Files (Optional for Core JMCB Audits)
All official *JMCB* replication files (`data/raw/jmcb_replication/`) are included directly in this repository, so scripts `01`, `02`, `05`, and `06` (and the non-night-lights parts of `03`) run out of the box. To also rebuild the SHRUG night-lights reconstruction (`03`), the raw NFHS-4 601,509-household audit (`04`), and the raw IHDS-I/II price-scale cross-check (`02`):
1. Place `dmsp_shrid.csv` in `data/raw/shrug/` (see `README_SHRUG.txt`).
2. Place `22626-0002-Data.tsv` and `36151-0002-Data.tsv` under `data/raw/ihds/` (see `README_IHDS.txt`).
3. Place `IAPR74FL.DTA` in `data/raw/nfhs4/` (see `README_NFHS4.txt`).

### 3. Run the Full Pipeline
From the repository root:
```bash
Rscript code/run_all.R
```
This executes scripts `01` through `07` sequentially (~1–2 minutes total), rebuilding `data/processed/shrug_dmsp_pc01dist.csv` and `data/processed/nfhs4_district_households.csv`, regenerating all 21 CSV output tables under `output/tables/`, and saving all 6 figure panels under `paper/figures/` (automatically created with `recursive = TRUE`).

---

## Mapping of Paper Tables, Figures, & Footnotes to Code and Output Files

| Manuscript Exhibit | Generating Script(s) | Output CSV / Figure File(s) |
|---|---|---|
| **Table 1** (Exact-bandwidth replication & `rdrobust` inference across published main tables) | `01`, `02` | `output/tables/02_exact_published_bw_check.csv`, `01_main_rd_tables_replication.csv` |
| **Table 2, Panel A** (IHDS consumption Gini & Theil: deflation fix, winsorization windows, unwinsorized, State FE, donut) | `02`, `05` | `output/tables/08_winsorization_decapitation_checks.csv`, `02_table2_ihds_gini_audit.csv`, `06_state_fe_checks.csv` |
| **Table 2, Panel B** (Nationwide NSS consumption inequality, 2004/2009/2011, original Table A3) | `02`, `06` | `output/tables/02_tableA3_nss_audit.csv`, `09_nss_winsor_diagnostics.csv` |
| **Table 3, Panel A** (NFHS-4 archived women's file `IAIR74FL` & State FE) | `02`, `05` | `output/tables/02_table3_nfhs_audit.csv`, `06_state_fe_checks.csv` |
| **Table 3, Panel B** (Reconstructed 593,110 unique NFHS-4 households from `IAPR74FL`, continuous PCA wealth SD & means) | `04` | `output/tables/04_nfhs_raw_households_audit.csv` |
| **Table 4, Panels A–B** (IHDS consumption & income $\beta$-convergence: baseline Gini fix, actual self-reported income, sharp & fuzzy DiD) | `01`, `02`, `05`, `06` | `output/tables/01_tables4_5_convergence.csv`, `02_table4_convergence_audit.csv`, `07_supplemental_convergence_checks.csv`, `09_final_undeflated_rejoinder_checks.csv`, `10_paper_prose_and_footnote_checks.csv` |
| **Table 4, Panel C** (Nationwide NSS 2004–2011 consumption convergence, balanced $N = 575$) | `05` | `output/tables/07_supplemental_convergence_checks.csv` |
| **Table 4, Panel D** (Appendix Table A6 leave-one-out regional-mean 2SLS diagnostics & leave-one-region-out sensitivity) | `02`, `06` | `output/tables/02_tableA6_iv_audit.csv`, `09_final_undeflated_rejoinder_checks.csv`, `10_paper_prose_and_footnote_checks.csv` |
| **Table 5, Panel A** (ICRISAT district GDP 2007–2013 & SHRUG v2.2 DMSP-OLS uncalibrated vs. intercalibrated night-lights) | `03`, `06` | `output/tables/03_table6_icrisat_gdp_audit.csv`, `03_tableA8_nightlights_audit.csv`, `10_paper_prose_and_footnote_checks.csv` |
| **Table 5, Panel B** (Income Table 7, Labor & Migration Table 8, Earnings Table 9, Institutional Confidence Table A7) | `03`, `05`, `06` | `output/tables/03_table7_income_audit.csv`, `03_tables8_9_emp_mig_earn_audit.csv`, `03_heterogeneity_confidence_terciles_audit.csv`, `06_state_fe_checks.csv`, `09_final_undeflated_rejoinder_checks.csv`, `10_paper_prose_and_footnote_checks.csv` |
| **Table 6, Panels A–B** (Rural/urban consumption Gini Table A4; pre-policy 2005 income terciles Fig. 4 & Tables A9–A10; joint Wald & Holm tests) | `03`, `06` | `output/tables/09_final_undeflated_rejoinder_checks.csv`, `03_heterogeneity_confidence_terciles_audit.csv`, `10_paper_prose_and_footnote_checks.csv` |
| **Figures 1–5** (6 PNG panels: `fig1_table2_gini_sensitivity.png`, `fig2_table3_nfhs_wealth_audit.png`, `fig3_table4_convergence_audit.png`, `fig4a_table6_gdp_audit.png`, `fig4b_tableA8_nightlights_audit.png`, `fig5_terciles_pre_vs_post_audit.png`) | `07_diagnostic_plots.R` | `paper/figures/*.png` |
| **Key Prose & Footnote Diagnostics** (IHDS Table 1 deflation drop & 2005/2012 floor shares; NFHS quintile relabeling 0–4/1–5/6–10 & MAD; PCA mean + State FE; Table 6 LODO & linear-population checks; Table 8 same-BW 2005/2012 decomposition & ANCOVA; Table 6B Wald & 18-cell Holm adjustment) | `01`, `02`, `04`, `05`, `06` | `output/tables/01_table1_descriptive_stats.csv`, `06_state_fe_checks.csv`, `08_winsorization_decapitation_checks.csv`, `10_paper_prose_and_footnote_checks.csv` |
