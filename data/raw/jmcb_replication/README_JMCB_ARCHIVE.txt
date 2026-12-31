JMCB MS 24-203 Replication Archive — Microdata Placement Instructions
=====================================================================

All public district-level datasets and Stata scripts from Sedai, Yasar,
Crowder, and Bhukta (2025, Journal of Money, Credit and Banking, DOI:
10.1111/jmcb.70017; official archive MS#24-203-Replication.zip) are
included directly in this directory.

Three files from the authors' archive contain household- or individual-level
microdata derived from registration-required Indian surveys (IHDS, NSSO, and
NFHS-4) and are therefore excluded from Git via .gitignore:

  1. ihdsbank.dta    (IHDS-I & IHDS-II household panel merged with MOF codes)
  2. nss_mof.dta     (NSS 61st, 66th, and 68th round household MPCE panel)
  3. MOFxNFHS4.dta   (NFHS-4 Women's Individual Recode; optional, not read by
                      our R scripts)

Download the official JMCB replication archive from the journal website:
  https://economics.osu.edu/sites/default/files/2026-05/MS%2324-203-Replication.zip
  (or via https://onlinelibrary.wiley.com/doi/10.1111/jmcb.70017)

Extract `ihdsbank.dta` and `nss_mof.dta` (and optionally `MOFxNFHS4.dta`)
from `Replication MS 2024-203/` directly into:
  data/raw/jmcb_replication/
