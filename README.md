# OpenPrescribingADHD
# ADHD Prescribing in England During the 2023 Medicines Shortage

> **This project's methodology and code structure are closely adapted from Richards et al. (2025)**, who
> used the same OpenPrescribing → LSOA → IMD deprivation pipeline to study neighbourhood-level inhaler
> prescribing for asthma and COPD. Their approach — chemical-level BNF code retrieval, GP-practice-to-LSOA
> population weighting, IMD-decile stratification, and deprivation-linked prescribing measures — is the
> direct template this project builds on, adapted for ADHD stimulant medications and the 2023 shortage.
> Their code is publicly available:
>
> - **Citation**: Richards, T.C., Heppenstall, A., Oldroyd, R.A., Barr, V. & Beecham, R. Using
>   OpenPrescribing.net to evaluate neighbourhood-level prescribing of inhalers for asthma and COPD.
>   *Scientific Reports* **15**, 18089 (2025). https://doi.org/10.1038/s41598-025-02969-x
> - **Their code repository**: https://github.com/TCR1990/neighbourhood-prescribing-inhalers

Analysis of ADHD stimulant prescribing in England using [OpenPrescribing](https://openprescribing.net) data,
investigating the impact of the September 2023 DHSC National Patient Safety Alert on prescribing volumes,
neighbourhood deprivation inequalities, and generic-versus-branded substitution.

This project was completed as part of an HDR UK internship, hosted by Health Data Research UK and funded by
PEPI, adapting the approach described above.

## Research questions

1. **Aim 1** — Quantify the dip in branded stimulant ADHD prescriptions flagged in the 2023 DHSC shortage alert.
2. **Aim 2** — Assess whether the scale of that dip varied by neighbourhood deprivation level.
3. **Aim 3** — Characterise the extent to which generic stimulant prescribing changed following the alert,
   relative to branded prescribing.

## Background

On 27 September 2023, the DHSC issued a National Patient Safety Alert covering a shortage of specific ADHD
stimulant products — certain strengths of methylphenidate prolonged-release (MR) products, lisdexamfetamine
capsules, and guanfacine MR tablets. Critically, the alert only named **specific strengths** of affected
brands — other strengths of the same brand, and other brands entirely, were unaffected. This distinction
between shortage-affected and shortage-unaffected products/strengths is used throughout the analysis as a
natural comparator.

## Repository structure

```
.
├── data/                        # Not committed — see Data sources below
├── plots/                       # Generated figures (output of 03.0)
├── 00.1_get_bnf_codes.R         # Search OpenPrescribing for every relevant BNF code
├── 00.3_get_bnf_metadata.R      # Confirm names, generic/branded status per code
├── 00.4_get_prescribing.R       # Pull raw monthly prescribing counts per GP practice
├── 01.1_get_geography.R         # Download CCG/SICBL regional boundaries
├── 01.2_get_regional_patients.R # Download CCG/SICBL-level patient counts
├── 01.4_link_lsoa.R             # Link GP practices to neighbourhoods (LSOAs)
├── 01.5_get_imd.R               # Download IMD2025 deprivation scores per LSOA
├── 02.0_build_measures.R        # Classify drugs, weight by neighbourhood, calculate measures
├── 03.0_generate_plots.R        # Build all figures
└── README.md
```

| Script | What it does | Main output |
|---|---|---|
| `00.1` | Searches OpenPrescribing for every BNF code under methylphenidate, lisdexamfetamine, dexamfetamine — matched by **chemical-level code**, not brand name | 150 drug codes |
| `00.3` | Looks up full details for each code: confirms name, generic vs. branded status | 150 codes with metadata |
| `00.4` | Pulls raw monthly prescription counts (items, cost, quantity) per GP practice, per code, ~2021–2026 | Raw prescribing data (129 codes had real volume) |
| `01.1` | Downloads CCG/SICBL regional boundary shapes (for mapping) | Regional geography |
| `01.2` | Downloads CCG/SICBL-level patient counts | Regional patient totals |
| `01.4` | Links GP practices to neighbourhoods (LSOAs) — how many of each practice's patients live in each LSOA | Population denominator (2011 LSOA-coded) |
| `01.5` | Downloads Index of Multiple Deprivation (IMD2025) scores per neighbourhood | Deprivation deciles (2021 LSOA-coded) |
| `02.0` | Combines everything: classifies drugs (MR/IR, methylphenidate/amphetamine), weights practice data across neighbourhoods, calculates 8 measures, crosswalks 2011→2021 LSOA codes to join deprivation data | 4 main measures each linked to deprivation data |
| `03.0` | Builds all figures — national trends, shortage-product detail, deprivation-decile comparisons, generic vs. branded breakdowns | 12 figures |

Run the scripts in numeric order — each depends on the outputs of the ones before it.

## Data sources

- **Prescribing data**: [OpenPrescribing](https://openprescribing.net) (Bennett Institute for Applied Data
  Science, University of Oxford), via its public API.
- **Geography**: NHS SICBL/CCG boundaries and GP practice-to-LSOA lookups.
- **Deprivation**: Index of Multiple Deprivation 2025 (IMD2025), linked at LSOA level.

Raw data files are not committed to this repository (see `.gitignore`) — re-running `00.1`–`01.5` will
regenerate them. `./data/` is expected by all scripts as the working data directory.

> **Note on file naming**: at one point in this project's development, `OP_prescriptions_EB.csv` (an
> alternate export of the main prescribing file) was found to have severely truncated precision compared to
> the original `OP_prescriptions.csv` — only ~1,000 of England's ~35,000 LSOAs and 15 of the expected ~125
> distinct `bnf_code` values were present. `03.0` reads from `OP_prescriptions.csv` (the original) for this
> reason; if you have your own re-exported file, verify its `bnf_code` and `lsoa_id` coverage against the
> original before switching to it.

## Key methodological choices

- **Chemical-level BNF matching, not brand name.** Codes were identified by searching each drug's
  chemical-level BNF code, giving 150 codes in total — this ensures generic and lesser-known branded products
  are captured, not just the well-known brands.
- **Day-adjustment.** Raw monthly totals are a function of both true prescribing rate and the number of days
  in that calendar month — a 31-day month otherwise shows a bigger raw total than a 30-day month even at a
  constant daily rate, producing a misleading sawtooth pattern. All monthly totals are standardised to a
  30-day month (`items / days_in_month * 30`) before plotting.
- **Deprivation deciles, not the full range.** Analysis focuses on the most- and least-deprived IMD2025
  deciles (deciles 1 and 10) as the comparison groups, rather than the full 10-decile spread.
- **Population denominator.** `stimulant_rate` uses total registered patients per practice as the denominator,
  not an ADHD-specific register, since no equivalent to a QOF-style register exists for ADHD in England.
- **Colour-blind-safe, consistent palette.** Every figure draws from one shared palette where each category
  (drug, brand status, deprivation group, shortage status) has a single fixed colour used identically across
  every figure it appears in.
- **LSOA crosswalk pagination.** The ONS LSOA11→LSOA21 crosswalk is fetched from an ArcGIS FeatureServer that
  caps each request at 1,000 records; the fetch paginates through all ~35,000 records rather than taking only
  the first page, and caches the result locally (`lsoa_11_to_21_cache.rds`) to avoid re-fetching on every run.

## The six measures

| Measure | Definition | Rationale |
|---|---|---|
| `methylphenidate_share` | Methylphenidate items ÷ all stimulant items × 100 | Tracks whether prescribing shifted away from methylphenidate during the shortage |
| `lisdexamfetamine_share` | Lisdexamfetamine items ÷ all stimulant items × 100 | Lisdexamfetamine was the officially recommended alternative during the shortage |
| `dexamfetamine_share` | Dexamfetamine items ÷ all stimulant items × 100 | Not named in the alert; used as a comparator for spillover substitution |
| `methylphenidate_MR_share` | MR methylphenidate items ÷ all methylphenidate items × 100 | The shortage specifically targeted branded MR (long-acting) products |
| `shortage_affected_share` | Named shortage-affected items ÷ all stimulant items × 100 | Isolates only the specific products named in the DHSC alert |
| `stimulant_rate` | Stimulant items ÷ registered patients | Overall prescribing volume relative to population size |

## Figures produced by `03.0`

**Aim 1 — identifying the shortage**
- 1.1 All ADHD stimulant prescribing (England)
- 1.2 Prescribing of the specific shortage-affected products (overall + per-product)
- 1.3a / 1.3b Shortage-affected vs. shortage-unaffected strength, same brand (methylphenidate / lisdexamfetamine)

**Aim 2 — deprivation**
- 2.1 The 3 drugs, by deprivation decile
- 2.2a / 2.2b Shortage-affected products by individual product and by deprivation decile (methylphenidate / lisdexamfetamine)

**Aim 3 — substitution**
- 3.1 Monthly prescribing trends, by drug
- 3.2 Generic vs. branded stimulant prescribing
- 3.3 Generic vs. branded prescribing, within each drug
- 3.4 Generic vs. branded by release type, within each drug
- 3.5 Methylphenidate substitution, by category

## Requirements

R (≥4.2 recommended) with the following packages:

```r
install.packages(c(
  "tidyverse", "ggpubr", "gridExtra", "lubridate", "sf",
  "data.table", "dtplyr"
))
```

`data.table` and `dtplyr` are used for fast CSV loading (with local `.rds` caching) and for the large
practice-to-LSOA weighting join in `03.0`, which is a genuine many-to-many join at national scale and runs
noticeably faster through `data.table`'s engine than through plain `dplyr`.

## Running the pipeline

```r
setwd("path/to/project")
source("00.1_get_bnf_codes.R")
source("00.3_get_bnf_metadata.R")
source("00.4_get_prescribing.R")
source("01.1_get_geography.R")
source("01.2_get_regional_patients.R")
source("01.4_link_lsoa.R")
source("01.5_get_imd.R")
source("02.0_build_measures.R")
source("03.0_generate_plots.R")
```

Outputs are written to `./plots/` as `.jpg` files at 300dpi.

## Limitations

This analysis is descriptive rather than inferential — no formal statistical tests (e.g. interrupted time
series regression, or tests of effect modification by deprivation decile) are applied. Findings should be
treated as hypothesis-generating. See the accompanying report for a fuller discussion of limitations,
including the potential for rapidly rising ADHD diagnosis rates over the same period to mask or dilute the
visibility of the shortage in aggregate national prescribing volume.

## Acknowledgements

**This project's team:**
- **Project Supervisor**: Eleanor "Baz" Barry
- **Project Team**: Christopher Rentsch and Jamie Fanjul
- **HDR UK Coordinator**: Patrick Bidulka
- **Hosted by**: Health Data Research UK
- **Funded by**: PEPI

**Methodological foundation:** this project would not have been possible without the prior work of Thomas C.
Richards, Alison Heppenstall, Rachel A. Oldroyd, Victoria Barr, and Roger Beecham, whose OpenPrescribing work is the direct template this analysis was built from.

## Citation

If you use this code or its outputs, please cite:

> Idehen, E. (2026). *ADHD Prescribing in England During the 2023 Medicines Shortage: A Descriptive Analysis
> Using OpenPrescribing Data.* HDR UK Internship Project, London School of Hygiene & Tropical Medicine.

## References

- Richards, T.C., Heppenstall, A., Oldroyd, R.A., Barr, V. & Beecham, R. Using OpenPrescribing.net to evaluate
  neighbourhood-level prescribing of inhalers for asthma and COPD. *Scientific Reports* **15**, 18089 (2025).
  https://doi.org/10.1038/s41598-025-02969-x — code: https://github.com/TCR1990/neighbourhood-prescribing-inhalers
- John A, Stewart G, Mandy W, et al. Attention-Deficit/Hyperactivity Disorder in Children and Adults in
  England, 2000–2025: Recorded Prevalence and Diagnostic Trends in a Population-Based Observational Study
  Using Routinely Collected Primary Care Data. *The Lancet Regional Health – Europe*. 2026;67.
- Department of Health and Social Care. National Patient Safety Alert: Shortage of methylphenidate
  prolonged-release capsules and tablets, lisdexamfetamine capsules, and guanfacine prolonged-release tablets.
  NatPSA/2023/011/DHSC. 27 September 2023.
- OpenPrescribing, Bennett Institute for Applied Data Science, University of Oxford.
  https://openprescribing.net

_Add your chosen license here (e.g. MIT, GPL-3.0) — check with your project supervisor/institution on any
data-sharing or licensing requirements before making this repository public._
