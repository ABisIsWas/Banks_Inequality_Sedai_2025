IHDS Raw Household Microdata Placement Instructions
===================================================

The India Human Development Survey (IHDS-I, 2004-05; IHDS-II, 2011-12) is
distributed free of charge to registered academic users via ICPSR, subject
to ICPSR's redistribution terms. These files are excluded from Git via
.gitignore.

1. Download the tab-delimited (TSV) household datasets from ICPSR:
   - IHDS-I  (2004-05): ICPSR Study 22626 (DS0002 Household)
     https://www.icpsr.umich.edu/web/DSDR/studies/22626
   - IHDS-II (2011-12): ICPSR Study 36151 (DS0002 Household)
     https://www.icpsr.umich.edu/web/DSDR/studies/36151

2. Place the two TSV files in the exact paths below:
   data/raw/ihds/ICPSR_22626/DS0002/22626-0002-Data.tsv   (IHDS-I Household)
   data/raw/ihds/ICPSR_36151/DS0002/36151-0002-Data.tsv   (IHDS-II Household)

Note: These raw TSVs are used in `code/02_audit_core_tables2_3_4_5.R` only
to independently cross-check that 2005 values in `ihdsbank.dta` were already
expressed in 2012 prices. If absent, the script skips that diagnostic print
cleanly and runs all regressions using `data/raw/jmcb_replication/`.
