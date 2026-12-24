# Corporate default prediction

Predicts whether a non-financial firm has a credit event (debt default or bankruptcy filing) in the year after its financial statements, using a random forest in R.

Group project for *Machine Learning in Finance*, University of St. Gallen, autumn 2026.

## Approach

- **Sample:** 3,032 firms (758 with a credit event, 2,274 without), 19 predictors covering leverage, profitability, liquidity, size, share price, industry and country.
- **Evaluation:** out of time. Trained on statements from 2004 to 2018, tested on 2019 to 2024.
- **Tuning:** number of trees and `mtry`, with 10-fold and leave-one-out cross-validation.

## Results on the test set

| Model | AUC | Recall | Precision | Balanced accuracy |
|---|---|---|---|---|
| Naive (always no default) | n/a | 0.000 | n/a | 0.500 |
| Default random forest | 0.922 | 0.759 | 0.729 | 0.832 |
| Tuned, class-weighted random forest | 0.918 | 0.656 | 0.740 | 0.790 |

Tuning did not improve on the default forest out of time. The most important predictors were total liabilities to market capitalisation, share price, total liabilities to total assets and interest coverage.

Defaults are oversampled (three non-defaulting firms per default), so precision would be lower in the full population of firms.

## Files

| File | Content |
|---|---|
| `ML_Project_code.R` | Data preparation, exploratory analysis and random forest |
| `ML_Project_output.txt` | Console output of a full run |
| `ML_Project_plots.pdf` | Out-of-bag error, tuning, ROC curves, permutation importance |
| `tuning_results.rds` | Saved tuning results |
| `figures/` | Exploratory plots and summary tables |

## Data

The data are not included because they are licensed: Compustat North America Fundamentals Annual and S&P Capital IQ Key Developments, accessed through Wharton Research Data Services (WRDS). With your own access, place these in `data/`:

- `RAW-Stock Data.csv` (Compustat)
- `RAW-Backrupcy Data.csv` (Capital IQ)

## Run

1. Set the working directory to this folder and set `CHECK_AGAINST_EXCEL <- FALSE`.
2. Set `RUN_TUNING <- FALSE` to reuse the saved tuning results (about one minute). A full tuning run takes 2 to 3 hours.
3. Run `ML_Project_code.R`. Missing packages install automatically.

Tested with R 4.5.2 on Windows 11, seed 2026.
