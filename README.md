# Social contact patterns across levels of deprivation in England, and implications for infectious disease transmission

Creating social contact matrices stratified by age group and Index of Multiple Deprivation (IMD) quintiles in England, using data from the [Reconnect Social Contact Survey]([https://www.lshtm.ac.uk/research/centres/centre-mathematical-modelling-infectious-diseases/connect](https://zenodo.org/records/17339866)). These matrices can be used in epidemic models estimate differential disease burden across socioeconomic groups, and investigate the impact of interventions on these inequalities. Summary matrix outputs are available from `matrices/`, and the 1,000 bootstrapped matrices are available on Zenodo at [10.5281/zenodo.24142171](https://doi.org/10.5281/zenodo.24142171); these can be used to incorporate the uncertainty captured by these matrices.

---

## Overview

The workflow covers:

1. **IMD assignment:** assigning Reconnect participants IMD quintiles based on geographic and demographic information provided, by linking to data from the 2021 Census
2. **Contact matrix fitting:** constructing age- and IMD-stratified contact matrices from individual-level contact data. This is set up to run on an HPC due to computational intensity.
3. **Balancing:** balancing the "total" contact matrices to ensure reciprocity of contacts.
4. **Epidemic simulation:** running an SEIR model using the fitted matrices, and underlying demography, to estimate infection attack rates by age group and IMD quintile.

---

## Data Sources

| Dataset | Description |
|---|---|
| **Reconnect Survey** (`data/reconnect/`) | Individual-level contact survey data (participants and contacts) |
| **Census data** (`data/census/`) | LSOA-level demographic data used for IMD assignment |
| **ONS data** (`data/ons/`) | Age/ethnicity/sex population structure for survey weighting, LSOA to IMD lookups, etc. |

> **Note:** Raw data files are not included in this repository. 

---

## Repository Structure

```
imd_matrices/
├── scripts/
|   ├── setup/               # Setting key inputs, i.e. colour schemes, variable names
│   ├── assign_imd/          # IMD assignment, evaluation of models
│   ├── run_cont_matrs/      # Sampling participant and contact IMD, contact matrix fitting, balancing, and plotting
│   └── epidem/              # Epidemic simulation and plotting
├── renv/                    # R package environment (managed by renv)
├── Makefile                 # Reproducible pipeline (except for fitting contact matrices on HPC)
├── install.R                # renv setup script
└── renv.lock                # Locked package versions
```

Output is written to `output/`, with subdirectories for figures (`output/figures/`) and data (`output/data/`).

---

## Analyses

The following sensitivity/alternative analyses are implemented throughout the pipeline:

| Label | Description |
|---|---|
| `base` | Baseline analysis |
| `regional` | Regional contact matrices |
| `old_imd` | 2019 IMD, instead of 2025 |
| `nhs_ages` | Secondary age bands |
| `regional` | Regional with secondary age bands |
| `large_n_age` | Sample large group contacts' age from Reconnect |
| `no_cap_100` | No cap on large group contact numbers |
| `balance_sett_spec` | Setting-specific matrix balancing |
| `hom_mixing` | Random mixing by IMD quintiles |

---

## Version history

Github 
- [Manuscript submission](https://github.com/lucy-gf/imd_matrices/commit/d59b53592a5d4b2c1170036f0e81330d60fdcfb2)
- [Peer review edits](https://github.com/lucy-gf/imd_matrices/commit/7b784a6e0748303d2fd48a9abf7971da4280849e)

Zenodo
- [Peer review edits](10.5281/zenodo.24142171)
