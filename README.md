# Predicting Car Prices in Qatar with Multiple Regression

Exploratory analysis and regression model selection for new-car prices in Qatar (105 models), completed for STS 2320 at Elon University (Spring 2026).

**Final model:** log(price) ~ horsepower + region of origin + mass + 0–100 km/h time. **Adjusted R² = 0.88** (n = 101).

## Results

Each effect below holds the other variables constant (log-price model, all p < .01):

| Predictor | Effect on price |
|---|---|
| Horsepower | +37% per 100 hp |
| European origin (vs. Asian) | +43% |
| Mass | +3.8% per 100 kg |
| 0–100 km/h time | −5.3% per additional second |

U.S.-origin cars did not differ significantly from Asian-origin cars (p = 0.25).

## Approach

1. **Exploration (`01_exploratory_analysis.R`):** summaries and ggplot2 visualizations of price against each candidate predictor. Four cars priced above 5 million were removed as extreme outliers, and countries were grouped into regions (Asia, Europe, USA).
2. **Model selection (`02_model_selection.R`):**
   - Checked collinearity with VIFs and a correlation matrix.
   - Compared nested models by adjusted R², then checked them with backward and forward stepwise selection (`olsrr`).
   - Residual diagnostics (`gglm`) showed fanning and heavy tails, so price was log-transformed. Adjusted R² rose from about 0.74 to 0.89.
   - Re-ran stepwise selection on the log scale to choose the final model.
   - Checked leverage and influence. No high-influence points were found, so the remaining outliers were kept.
3. **Prediction:** 95% confidence and prediction intervals for a new car (European, 400 hp, 1,700 kg, 4.3 s).

## Running it

Open the project folder in R and run the scripts in order. The data (`qatarcars.csv`) is included.

Packages: `dplyr`, `ggplot2`, `Hmisc`, `car`, `olsrr`, `gglm`, `broom`

## Author

Meredith Marks, Elon University
