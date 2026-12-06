# Deworming KAP Analysis — Kampala Slums

Analysis code for a cross-sectional study of **knowledge, attitudes and practices (KAP)
regarding deworming of school-aged children among caregivers in urban informal
settlements (slums) of Kampala, Uganda** (N = 271).

This repository accompanies a manuscript under review and contains the full
analysis pipeline in R: data cleaning, KAP scoring (Bloom's taxonomy),
descriptive statistics with 95% confidence intervals, chi-square tests, and a
multivariable logistic regression of deworming uptake, plus publication figures.

## Data availability

**Participant data are not included in this repository.** The study involves
human subjects recruited from named communities, and the ethics approval and
informed consent were granted on the basis of confidentiality. A de-identified
dataset is available under controlled access via the study's data repository
(Figshare DOI to be added on publication).

`analysis.R` reads the approved dataset from a local `data/` folder that is
**git-ignored** and never committed. The script *produces* a de-identified,
derived-variables-only cleaned file (`output/deworming_kap_cleaned.csv`) — this
contains no names, contacts, or geographic locators.

## Methods summary

- **Design:** cross-sectional household survey, five Kampala slum communities
- **Scoring:** Knowledge (8 items), Attitudes (8 items), Practices (6 items),
  each scored as % of maximum and classified by Bloom's cut-offs
  (Good/Favourable ≥80%, Moderate 50–79%, Poor/Unfavourable <50%)
- **Primary outcome:** 12-month deworming uptake, benchmarked against the WHO
  75% coverage target
- **Analysis:** descriptive statistics (frequencies, means ± SD, 95% CIs),
  Pearson chi-square with Cramér's V, multivariable binary logistic regression
  (adjusted odds ratios, 95% CIs, McFadden pseudo-R²)

## How to run

```r
# 1. Place the approved dataset at data/FinalRSTMHData.xlsx  (git-ignored)
# 2. From the repo root:
source("analysis.R")
# Outputs are written to output/ and output/figures/
```

## Repository structure

```
.
├── README.md
├── analysis.R                     # full pipeline
├── .gitignore                     # blocks all raw data from being committed
├── data/                          # YOUR local copy of the dataset (not tracked)
└── output/
    ├── deworming_kap_cleaned.csv  # de-identified derived dataset (generated)
    └── figures/                   # generated PNGs
```

## Tools

R (≥ 4.1) with `readxl`, `dplyr`, `tidyr`, `ggplot2`, `broom`, `scales`.

## Citation

If you use this code, please cite the associated manuscript and this repository.
Kamuhanda S, Nalwoga R, Kakande R, Jjuuko GW, Keshara S, et al. (2026) Knowledge, attitudes, and practices regarding deworming of school-aged children among caregivers in urban slums of Kampala, Uganda: A community-based cross-sectional study. PLOS Neglected Tropical Diseases 20(11): e0014913. https://doi.org/10.1371/journal.pntd.0014913

## Author

Success Kamuhanda — Makerere University, Kampala, Uganda.
