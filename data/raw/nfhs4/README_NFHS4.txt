NFHS-4 Raw Household Member Recode Placement Instructions
=========================================================

The National Family Health Survey (NFHS-4, 2015-16 / India DHS 2015-16) is
distributed free of charge to registered researchers via The DHS Program,
subject to DHS redistribution restrictions. This file (1.67 GB) is excluded
from Git via .gitignore.

1. Register and request access to India Standard DHS 2015-16 (NFHS-4) at:
   https://dhsprogram.com/data/dataset/India_Standard-DHS_2015.cfm

2. Download the Stata Household Member Recode (PR file): `IAPR74DT.ZIP`
   and extract `IAPR74FL.DTA` into:
   data/raw/nfhs4/IAPR74FL.DTA

Note: Used by `code/04_audit_nfhs_raw_households.R` to rebuild district
wealth dispersion across all 601,509 unique NFHS-4 households (Table 3,
Panel B, and Figure 2). If absent, `code/04` skips cleanly with a notice.
