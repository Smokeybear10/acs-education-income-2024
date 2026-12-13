# Education and household income in the U.S., 2024

A design-based analysis of the 2024 ACS 1-year PUMS: how household income varies with the householder's education, nationally, by region and by state, and how much of the gap survives controls for age, race/ethnicity, sex, region, household size and occupation. Final project for STAT 4750 (Sample Survey Design) at Penn, Fall 2026.

**Read the report:** [`report.pdf`](report.pdf)

![Median household income by education and region](figures/income_by_region.png)

## Findings

- Households headed by a bachelor's-degree holder have a median income of $114,926, 2.02x the high school/GED median ($56,854); graduate degrees, 2.50x.
- After adjusting for age, race/ethnicity, sex, region and household size, a bachelor's degree is associated with 96% higher household income than a high school diploma.
- Education explains more variation in log income than any other factor (drop in weighted R² of 0.114 when removed), followed by household size (0.081). With occupation in the model, household size leads, since education and occupation overlap.
- Ignoring the design overstates mean income by $3,185 and understates its standard error by 22%. Overall design effect: 1.77.

## Methods

- 1,312,229 occupied households with a householder 25+ (127.5M weighted).
- `survey::svrepdesign()` with the 80 successive-difference replicate weights (`WGTP1`–`WGTP80`); strata and PSUs aren't released in the PUMS.
- Weighted means, medians and shares by education, region and state; Rao–Scott χ²; design-based Wald and t tests.
- Survey-weighted regressions of log income (`svyglm`), relative importance by drop in weighted R², an education × region interaction, residual diagnostics, and a sensitivity check excluding imputed incomes.

## Reproduce

Needs R ≥ 4.3 with `data.table`, `survey`, `ggplot2`, `knitr`, `kableExtra`, `maps`, `scales`, `gridExtra`, and a LaTeX install.

1. Download `csv_hus.zip` and `csv_pus.zip` from the [2024 1-year PUMS](https://www2.census.gov/programs-surveys/acs/data/pums/2024/1-Year/) into `data/`.
2. Build the householder extract once (reads ~3.4 GB of raw CSVs):
   ```r
   rmarkdown::render("report.Rmd", params = list(build_extract = TRUE))
   ```
   or run `Rscript R/build_extract.R`.
3. Later knits reuse `data/acs2024_householders.csv.gz`:
   ```r
   rmarkdown::render("report.Rmd")
   ```

The full analysis takes about 20 minutes and 8 GB of RAM. `analysis.R` runs the same analysis as a plain script and saves the results to `results.rds`.

## Authors

Josiah Borges, Jakiah Choudhury, Thomas Ou, Allen Wang
