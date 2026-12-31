SHRUG v2.2 DMSP-OLS Night-Lights Placement Instructions
=======================================================

All SHRUG v2.2 files are public domain / CC-BY 4.0 data released by the
Development Data Lab (Asher et al., 2021):
  https://www.devdatalab.org/shrug_download/
  https://doi.org/10.7910/DVN/DPESAK (Harvard Dataverse)

The compact district files and geographic keys are included directly in Git:
  - data/raw/shrug/dmsp_pc11dist.csv       (1.3 MB)
  - data/raw/shrug/shrid_pc01dist_key.dta  (15.4 MB)
  - data/raw/shrug/shrid_pc11dist_key.dta  (16.1 MB)

The village/town-level DMSP-OLS file (`dmsp_shrid.csv`, 1.31 GB unzipped)
exceeds GitHub's 100 MB single-file limit and is excluded via .gitignore.

To reproduce the 581-district (2001 boundary) night-lights reconstruction
from scratch (Table 5 Panel A, Figure 4b, and `code/03`):
  1. Download `shrug-dmsp-csv.zip` from SHRUG v2.2 (DMSP-OLS Nightlights, CSV).
  2. Extract `dmsp_shrid.csv` into:
     data/raw/shrug/dmsp_shrid.csv

`code/03_audit_mechanisms_heterogeneity_nightlights.R` reads `dmsp_shrid.csv`,
aggregates to all 581 2001 Census districts into `data/processed/shrug_dmsp_pc01dist.csv`,
and estimates all raw and intercalibrated night-lights RD models.
