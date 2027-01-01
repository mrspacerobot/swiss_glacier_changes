# Swiss Glacier Changes

Can a simple statistical model link the retreat of Swiss glaciers to temperature and to Switzerland's greenhouse-gas emissions? This group project for the ESC 403 course (spring semester 2022) combines [GLAMOS](https://www.glamos.ch) length-change measurements for 118 Swiss glaciers with MeteoSwiss daily temperatures and the Federal Office for the Environment's greenhouse-gas inventory for 1990–2019. Each measurement period is split into yearly values and averaged across glaciers. A linear regression with three predictors (yearly mean temperature, a linear time trend and total national emissions) is fitted on 1990–2015 and tested on 2016–2019. The average measured glacier got shorter in every one of the 30 years, by 20.0 m per year on average, and the yearly loss grew from 12.9 m/year in the 1990s to 27.9 m/year in the 2010s. The model explains 74 % of the variance in the training years (R² = 0.74, n = 26), but only the time trend is statistically significant (p < 0.001). Once the time trend is included, neither yearly mean temperature (p = 0.36) nor national emissions (p = 0.69) is significant. The model also overestimates retreat for 2016–2019 (32–36 m predicted vs. 22–26 m observed).

## Results

### Every glacier's cumulative length change since 1990

![Cumulative length change of each glacier since 1990](figures/png/cumulative_length_change.png)

Each line is one glacier: its cumulative length change since 1990 (or since its first observation after 1990), from GLAMOS observations split into yearly values (`figures/cumulative_length_change.pdf`). Almost all trajectories trend downwards, and the slope steepens after about 2010. The yearly mean across the 87–111 glaciers measured each year was negative in all 30 years. It ranged from −9.9 m (1995) to −35.0 m (2011).

### Model fit (1990–2015) and hold-out prediction (2016–2019)

![Model fit and prediction of mean yearly length change](figures/png/fit_proposed_model_length_change.png)

Black: observed mean yearly length change in metres. Red: fitted values with a 95 % confidence band. Blue: predictions for the hold-out years with a 95 % prediction band (`figures/fit_proposed_model_length_change.pdf`).

Proposed model, `lm(length_change ~ temp_year + year + emission_Total)`, trained on 1990–2015. Estimates are rounded from [`regression_table.tex`](regression_table.tex); the p-values come from re-running the model:

| Term | Estimate | Std. error | p-value |
|---|---:|---:|---:|
| Intercept | 1547.09 | 268.49 | < 0.001 |
| Yearly mean temperature [°C] | −1.95 | 2.09 | 0.36 |
| Year (linear time trend) | −0.78 | 0.13 | < 0.001 |
| Total GHG emissions [t CO₂-eq] | 2.6 × 10⁻⁷ | 6.4 × 10⁻⁷ | 0.69 |
| R² / adjusted R² | 0.74 / 0.70 | | |

Hold-out years (mean yearly length change in metres):

| Year | Observed | Predicted | 95 % prediction interval |
|---|---:|---:|---|
| 2016 | −23.0 | −31.8 | −42.1 to −21.4 |
| 2017 | −26.0 | −32.9 | −43.7 to −22.1 |
| 2018 | −24.0 | −35.6 | −46.8 to −24.4 |
| 2019 | −22.0 | −35.7 | −47.3 to −24.1 |

The predictions overestimate retreat in all four years, and 2018 and 2019 fall outside the prediction interval. In the code comments and the presentation, the team gives three likely reasons:

- The model is deliberately simple.
- Swiss emissions are probably much less relevant than global emissions.
- The model does not account for dependence between years.

The cumulative length change was not used as the response because it makes the residuals strongly dependent (see `figures/model_diagnostics.pdf` and `figures/cum_length_change_vs_*.pdf`).

## Data sources

| Data | Provider | Used for | In this repo |
|---|---|---|---|
| Swiss Glacier Length Change, release 2021 | GLAMOS – Glacier Monitoring Switzerland | response variable | `data/lengthchange.csv` |
| Swiss Glacier Mass Balance, release 2021 | GLAMOS | loaded during exploration only | `data/massbalance_observation.csv` |
| Swiss Glacier Volume Change, release 2021 | GLAMOS | loaded during exploration only | `data/Volumechange.csv` |
| Greenhouse gas emissions of Switzerland 1990–2019 (greenhouse gas inventory) | Federal Office for the Environment FOEN / BAFU | emissions predictor | `data/Evolution_GHG_since_1990.xlsx` |
| Daily mean air temperature, Swiss National Basic Climatological Network (NBCN) | Federal Office of Meteorology and Climatology MeteoSwiss | temperature predictor | downloaded at run time; aggregated values in `data/data_cleaned.csv` |

Citations requested by GLAMOS (from the file headers):

- GLAMOS (2021). *Swiss Glacier Length Change*, release 2021, Glacier Monitoring Switzerland, [doi:10.18750/lengthchange.2021.r2021](https://doi.org/10.18750/lengthchange.2021.r2021).
- GLAMOS (2021). *Swiss Glacier Mass Balance*, release 2021, Glacier Monitoring Switzerland, [doi:10.18750/massbalance.2021.r2021](https://doi.org/10.18750/massbalance.2021.r2021).
- GLAMOS (2021). *Swiss Glacier Volume Change*, release 2021, Glacier Monitoring Switzerland, [doi:10.18750/volumechange.2021.r2021](https://doi.org/10.18750/volumechange.2021.r2021).

The GLAMOS file headers state that the data "are freely available (https://www.glamos.ch) and may be used with indication of the source for scientific and non-commercial use."

Download locations, as recorded in [`sources.txt`](sources.txt):

- GLAMOS: <https://www.glamos.ch/downloads#tab-zeitreihen>
- FOEN greenhouse gas inventory: <https://www.bafu.admin.ch/bafu/en/home/topics/climate/state/data/greenhouse-gas-inventory.html>
- MeteoSwiss NBCN station list with links to the daily series: <https://data.geo.admin.ch/ch.meteoschweiz.klima/nbcn-tageswerte/liste-download-nbcn-d.csv>

For seven glaciers without a recorded tongue elevation, the elevation was filled in by hand from GLAMOS glacier reports and swisstopo maps (sources are noted in `analysis.R`). That covariate is prepared but not used in the final model.

## Method

1. **Glacier data:** parse the three GLAMOS CSV files, keep length-change observations that end after 1990, and look for outliers and the distribution of observation periods. All periods start and end between July and November.
2. **Yearly values:** assign each observation to the year after it starts. If a period spans several years, split the length change evenly across those years. Then compute the cumulative change per glacier.
3. **Covariates:**
   - Temperature: average the daily mean temperature (`tre200d0`) over all NBCN stations, first to monthly and then to yearly means for Switzerland.
   - Emissions: total national emissions in CO₂-equivalents.
4. **Model table:** average across glaciers per year and join with temperature and emissions. The result (1990–2019) is written to `data/data_cleaned.csv`.
5. **Models:** fit linear regressions for every combination of these predictors:
   - monthly or yearly temperature,
   - time trend,
   - emissions.

   Train on 1990–2015 and predict 2016–2019. The model proposed in the project plan (yearly temperature + time trend + emissions) is reported and plotted above.

## How to run

### R analysis (main analysis)

Requirements:

- a recent R (checked with 4.3.3)
- an internet connection, because the script installs missing CRAN packages and downloads the MeteoSwiss temperature series
- `pdflatex` and ImageMagick's `convert` for the final regression table

From the repository root (or open `swiss_glacier_changes.Rproj` in RStudio and source `analysis.R`):

```bash
Rscript analysis.R
```

The script installs any missing packages from CRAN: readr, readxl, dplyr, ggplot2, scales, purrr, tidyr, kableExtra and texreg. It writes the following files:

- `figures/*.pdf`
- `data/data_cleaned.csv`
- `regression_table.tex` and `regression_table.pdf`

### Python notebook (initial data exploration)

`glacier_data_analysis.ipynb` loads the three GLAMOS files with pandas. It was the team's first look at the data.

```bash
python3 -m venv .venv
source .venv/bin/activate
pip install -r requirements.txt
jupyter notebook glacier_data_analysis.ipynb
# or run it headlessly:
jupyter nbconvert --to notebook --execute glacier_data_analysis.ipynb --output-dir executed
```

### Reproducibility notes (checked December 2026)

- The notebook runs with the pinned `requirements.txt` on Python 3.13.
- `analysis.R` was re-run with R 4.3.3 and readr 2.1.5, readxl 1.4.3, dplyr 1.1.4, ggplot2 3.4.4, scales 1.3.0, purrr 1.0.2, tidyr 1.3.1 and kableExtra 1.4.0. The MeteoSwiss download and the texreg/LaTeX table step were skipped because the check environment could not reach MeteoSwiss or CRAN. In that check:
  - The yearly glacier and emission values matched `data/data_cleaned.csv` exactly.
  - Fitting the model to the committed `data/data_cleaned.csv` reproduced every number in `regression_table.tex`.
  - The regenerated fit and prediction figure was identical to the committed one.
- The temperature step was not re-run. The MeteoSwiss download URL dates from 2022 and may have changed since then.

## Project structure

```
.
├── analysis.R                  # main analysis: import, EDA, preprocessing, plots, models
├── functions.R                 # helper functions (package install, plot labels, period checks)
├── glacier_data_analysis.ipynb # initial pandas exploration of the GLAMOS files
├── data/
│   ├── lengthchange.csv            # GLAMOS length change (release 2021)
│   ├── massbalance_observation.csv # GLAMOS mass balance (release 2021)
│   ├── Volumechange.csv            # GLAMOS volume change (release 2021)
│   ├── Evolution_GHG_since_1990.xlsx # FOEN greenhouse gas inventory 1990–2019
│   └── data_cleaned.csv            # model input produced by analysis.R
├── figures/                    # PDF figures produced by analysis.R (png/ = copies for this README)
├── regression_table.tex / .pdf # coefficient table of the proposed model
├── glacier_change.pptx         # final presentation
├── sources.txt                 # data sources and citation
├── requirements.txt            # Python dependencies for the notebook
└── swiss_glacier_changes.Rproj # RStudio project
```

## Tech stack

- **R:** readr, readxl, dplyr, tidyr, purrr, ggplot2, scales, base `lm()`, texreg for the LaTeX coefficient table
- **Python:** pandas and Jupyter for the initial data exploration
- **Tooling:** LaTeX (`pdflatex`) and ImageMagick for the table PDF, RStudio project, Git and GitHub

## Context and team

Group project for the ESC 403 course, spring semester 2022. Team, as named on the presentation's title slide: Dylan Baumgartner, Julian Chalabi, Felix Hofmann and Fernando Moreno.

The commit history shows how the code work was split:

- Dylan Baumgartner ([@mrspacerobot](https://github.com/mrspacerobot)) set up the repository, added the GLAMOS and FOEN data files and wrote the pandas exploration notebook.
- Felix Hofmann ([@felix-hof](https://github.com/felix-hof)) wrote most of the R analysis (`analysis.R`, `functions.R`) and the figures.
- Julian Chalabi ([@JulianChalabi](https://github.com/JulianChalabi)) contributed early temperature data and the RStudio project file.

The code and results date from May 2022. This README, `requirements.txt`, the PNG copies of two figures and a few small fixes (notebook file paths, R package list) were added in December 2026. The analysis and results are unchanged.
