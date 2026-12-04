# Dollar-aware food-environment index, Mississippi, 1997–2024

Analysis code for *A dollar-aware food-environment index and a 27-year trajectory typology: a measurement foundation for diet and childhood-obesity research in Mississippi, 1997–2024*.

The code classifies food retailers in annual establishment records, computes the standard and dollar-aware modified Retail Food Environment Index (mRFEI) for every Mississippi census tract and year, fits latent class trajectory models, and produces the numbers reported in the paper and its Additional file 1.

## Data

The establishment records are licensed from Data Axle and cannot be shared. Equivalent annual files for Mississippi, 1997–2024, are available from Data Axle (https://www.data-axle.com) under licence. Place them in `data/raw/`, one CSV per year with the year in the file name.

Public inputs go in `data/public/`:

| File | Source |
|---|---|
| `tl_2022_28_tract/` | US Census Bureau, TIGER/Line 2022, census tracts, Mississippi |
| `tl_2022_us_uac20/` | US Census Bureau, TIGER/Line 2022, 2020 urban areas |
| `CenPop2020_Mean_TR28.txt` | US Census Bureau, 2020 centers of population, census tracts, Mississippi |
| `tab20_tract20_tract10_st28.txt` | US Census Bureau, 2020–2010 census tract relationship file, Mississippi |
| `svi_2022_tract.csv` | CDC/ATSDR Social Vulnerability Index 2022, Mississippi, census tracts |
| `svi_2010_tract.csv` | CDC/ATSDR Social Vulnerability Index 2010, Mississippi, census tracts |
| `acs_2022_tract.csv` | American Community Survey 2018–2022; created by `R/get_acs.R` |

## Running

From the repository root:

```
Rscript R/get_acs.R     # once; needs CENSUS_API_KEY
Rscript run_all.R
```

| Script | Content |
|---|---|
| `R/01_build_data.R` | retail classification, tract assignment, tract-year index panel |
| `R/02_describe.R` | statewide counts, data checks, classification review, index comparison (Tables S1–S6) |
| `R/03_fit_models.R` | latent class models, one to eight classes, both specifications (Table S7) |
| `R/04_classes.R` | trajectory classes, class characteristics, multinomial models, spatial statistics (Tables 1, 3, S8, S10–S12) |
| `R/05_stability.R` | sensitivity analyses of the classification (Tables 2 and S9) |
| `R/06_figures.R` | Figures 1–4 and S1–S5 |

Results are written to `output/`: tables to `output/tables/`, figures to `output/figures/`, other reported numbers to `output/numbers.csv`. Model fitting takes several hours; the other scripts take minutes. An interrupted run can be resumed from a given script, e.g. `Rscript run_all.R 3`; models already fitted are kept.

## Reproducibility

Each latent class model is fitted from random starts of 30 iterations (spline link: 12 seeds × 2 starts; linear: 15 seeds × 2), and the best start is iterated to convergence. All seeds are fixed, so the models, the bootstrap intervals and the reported numbers are reproduced exactly. One exception: the spline-link refit to the misclassification-corrected index stops at its iteration limit (as reported in the note to Table 2), so its result can differ by a single tract (96.1% vs 96.2% of tracts retaining their class; the adjusted Rand index is unchanged).

Tested with R 4.6.2 and data.table 1.18.6.1, arrow 26.0.1, sf 1.1.3, lcmm 2.2.2, nnet 7.3.21, spdep 1.4.2 and tidycensus.

## Licence

MIT
