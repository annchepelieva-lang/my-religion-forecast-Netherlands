# Religion in the Netherlands, 2036

Individual homework: what will religion in the Netherlands look like in 2036: who will believe, who will belong, and who will practise?

The analysis uses survey data from 1981 to 2017, a cohort-by-wave model, a forecast with ranges, and a back-cast self-test.

## Repository contents

| File | What it is |
|---|---|
| `MY_FORECAST.md` | My own forecast, written and committed **before** opening the data or any AI tool. Never edited afterwards. |
| `analysis.R` | Main script: reads the data, builds the cohort-by-wave table, runs the 2036 forecast and the back-cast. |
| `make_graphs.R` | Draws the two figures from the CSV files produced by `analysis.R`. |
| `tab_cohort_wave.csv` | Believing, belonging and practice by birth cohort and survey wave, with the number of respondents in each cell. |
| `shares_by_wave.csv` | Overall shares per wave (all cohorts together). |
| `forecast_2036.csv` | 2036 forecast for each dimension and scenario (5th percentile, median, 95th percentile). |
| `backcast_2017.csv` | Self-test: model trained on 1981-2008 "predicts" 2017; includes the observed value and the miss in percentage points. |
| `fig1_cohorts.png` | Figure 1: religion by birth cohort, 1981-2017. |
| `fig2_forecast.png` | Figure 2: observed trend and 2036 forecast range. |
| One-pager (Word file) | Scenario for a general reader, with a comparison to my own forecast. |

## Data

**European Values Study Trend File 1981-2017 (ZA7503, version 3.0.0)**, GESIS, Cologne. https://doi.org/10.4232/1.14021

- Free for academic research and teaching after registering at GESIS.
- **The data file is not included in this repository**, because the licence does not allow republishing it. Download `ZA7503_v3-0-0.dta` from GESIS and place it in the working folder.
- Country: **the Netherlands** (code 528), five waves: 1981, 1990, 1999, 2008, 2017 (7,199 respondents in total).

## How to run

1. Download the data from GESIS and unzip it.
2. Install the packages once: `install.packages(c("haven", "dplyr", "tidyr", "ggplot2"))`.
3. Set the R working directory to the folder that holds the data.
4. Check the file path in the `read_dta(...)` line near the top of `analysis.R` and change it if your file is stored elsewhere.
5. Run `analysis.R` (it takes a few minutes because of the bootstrap). It writes the four CSV files.
6. Run `make_graphs.R`. It writes the two PNG files.

Random seeds are set in the scripts, so results should be reproducible apart from tiny differences between R versions.

## Variables and definitions

| Dimension | Variable | Coding |
|---|---|---|
| **Believing** | `F050`, "Believe in: God" | 1 = yes, 0 = no |
| **Belonging** | `F025`, religious denomination | 1 = belongs to any denomination, 0 = none |
| **Practice** | `F028`, attendance at religious services | 1 = once a month or more often, 0 = less often |

Also used: `X002` (year of birth), `X003` (age), `S020` (survey year), `S003` (country).

Negative codes (don't know, no answer, not asked) are treated as missing and left out of the denominator.

Birth cohorts: up to 1937, 1938-47, 1948-57, 1958-67, 1968-77, 1978-87, 1988 and later.

Variables I considered and did not use: `A006` (importance of religion in life) and `X002_02` (born in the country) were not asked in 1981 or in the earlier waves, so they cannot give a trend. `F063` (importance of God, 1-10) is available in all waves and could be used as a robustness check.

## Method

1. **Cohort table.** For each wave and birth cohort, the share who believe, belong and practise.
2. **Model.** For each dimension, a logistic regression: outcome ~ birth year + survey year. This separates a generational effect from a period effect. Age is not included, because age, period and cohort cannot be separated, so the "cohort" effect partly includes age.
3. **2036 population.** The age structure of the 2017 sample is shifted forward 19 years (a person aged *a* in 2017 is aged *a* in 2036 and born in 2036 − *a*). This ignores population ageing and migration.
4. **Range.** Two sources: a bootstrap of the survey (500 repetitions, 5th-95th percentile) and three scenarios:
   - *Fast decline*: the period trend continues to 2036.
   - *Central*: the period trend is half as strong.
   - *Plateau*: the period trend stops in 2017 and cohorts born after 1999 are assumed to be like the 1999 cohort.
5. **Back-cast.** The same system is trained only on 1981-2008 and used to "predict" 2017 with the three analogous scenarios (300 bootstrap repetitions). It uses the real 2017 birth-year composition, so it tests the behavioural part of the model, not the demographic part.

## Results

| | 2017 (observed) | 2036 (range across scenarios) | 2036 central |
|---|---|---|---|
| Believing | 45.0% | 28.4-39.6% | 33.9% |
| Belonging | 38.8% | 24.8-32.0% | 28.4% |
| Practice | 17.2% | 8.4-13.7% | 10.9% |

**Back-cast (predicting 2017 from 1981-2008):**

| Dimension | Observed 2017 | Miss (central scenario) | Observed inside range? |
|---|---|---|---|
| Believing | 45.0% | +8.1 pp | No (all three scenarios) |
| Belonging | 38.8% | +3.5 pp | No (all three scenarios) |
| Practice | 17.2% | +2.2 pp | Only in the "fast decline" scenario |

The model was too optimistic about religion for all three dimensions. This means the 2036 ranges are probably too narrow, and the real values are more likely to be below them than above them. For believing, the 2036 forecast is the least reliable.

## Limitations

- **No survey weights** are used.
- **"Don't know" answers are excluded.** In 1981 about 9% of respondents answered "don't know" about belief in God.
- **Unexplained bump in 2008.** All three measures rise in 2008 and then fall sharply in 2017. This may be a change in method or sample, or a real change; I have not checked the EVS methodological documentation for the Netherlands. The bump weakens the back-cast.
- **Oldest cohort in 2017.** In the 2017 wave all people born in 1937 or earlier are grouped into one category, so that cohort is treated as "up to 1937" in every wave.
- **Small cells.** Some cohort-by-wave cells have fewer than 30 respondents (for example, the 1978-87 cohort in 1999). They are left out of Figure 1 and should not be interpreted.
- **No data on people born after 1999.** They will be about a quarter of adults in 2036, so their religiosity is extrapolated.
- **Only five survey waves**, 9-10 years apart. Ranges reflect sampling error and three scenarios, not the full model uncertainty.
- **Age, period and cohort effects cannot be fully separated** (see Method).
- **Not modelled:** migration, changes in the formal church membership rules, a possible religious revival, and the EVS wording or coding changes between waves.

## Use of AI

I wrote `MY_FORECAST.md` myself before opening the data or any AI tool and committed it first. I then used Claude (Anthropic) for help with the analysis design, R code, debugging and drafting the text. I ran all the code and checked the outputs myself.

## Citation

Gedeshi, I., Zulehner, P. M., & Rotman, D. (2022). *EVS Trend File 1981-2017* (ZA7503; Version 3.0.0) [Data set]. GESIS, Cologne. https://doi.org/10.4232/1.14021
