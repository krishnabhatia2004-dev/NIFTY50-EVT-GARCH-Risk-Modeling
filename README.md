# NIFTY50-EVT-GARCH-Risk-Modeling
Extreme Value Theory and GARCH-based downside risk modelling of NIFTY 50 returns using Python and R.
# Extreme Value Theory and Conditional-Volatility Modelling of Downside Risk in the NIFTY 50

## 1. Project Overview

This project investigates the extreme downside risk of the NIFTY 50 index using Extreme Value Theory (EVT), time-series econometrics and conditional-volatility modelling.

The analysis combines Block Maxima and Peaks Over Threshold (POT) approaches with ARMA–GARCH-family models and a multivariate Vector Autoregression (VAR). It further examines the tail behaviour of standardised residuals after conditional-volatility filtering and evaluates Value at Risk (VaR) and Expected Shortfall (ES) using an out-of-sample test period.

The objective is to understand the frequency and severity of extreme market losses while accounting for heavy tails, volatility clustering and information from other financial markets.

## 2. Data

**Historical NIFTY 50 dataset**
- Period: 3 July 1990 – 3 July 2026
- Price observations: 8,751
- Non-missing daily log returns: 8,750

**Multivariate dataset**
- Period: 20 July 2010 – 2 July 2026
- Observations: 3,582
- Variables:
  - NIFTY 50 returns
  - NIFTY Bank returns
  - S&P 500 returns
  - VIX changes
  - USD/INR log changes
  - Oil returns

All six variables were transformed into stationary series before the multivariate time-series analysis.

## 3. Methodology

### A. Exploratory Data Analysis
- Construction of daily logarithmic returns.
- Descriptive statistical analysis.
- Distributional analysis and normal Q–Q plots.
- Rolling volatility analysis.

### B. Block Maxima – Generalised Extreme Value (GEV)
- Construction of July-based annual blocks.
- Extraction of minimum daily returns and conversion into positive maximum losses.
- Estimation of the GEV distribution.
- Calculation of return levels.
- Goodness-of-fit and leave-one-block-out sensitivity analysis.

### C. Raw-Return POT – Generalised Pareto Distribution (GPD)
- Construction of the positive daily-loss series.
- Mean residual life and exceedance-count analysis.
- Shape and scale parameter stability assessment.
- GPD estimation and distributional diagnostics.
- Estimation of tail probabilities, VaR and ES.

### D. Univariate ARMA–GARCH Modelling
- Modelling of conditional mean and conditional variance.
- Estimation of the final selected ARMA(2,3)–EGARCH(2,1) specification.
- Skewed Student-t innovation distribution.
- Model selection using AIC and BIC.

### E. Multivariate VAR Modelling
- Stationarity assessment of the six financial variables.
- Cross-correlation analysis.
- Lag-order selection using AIC, HQ, SC and FPE.
- Estimation of a VAR(10) model.
- Chronological training and test division.
- Fixed-parameter rolling one-step-ahead forecasting.

### F. Conditional-Volatility Filtering
- Estimation of separate volatility specifications for the training and full samples.
- Standardisation of residuals using estimated conditional volatility.
- Residual diagnostic assessment, including serial dependence, ARCH effects, sign bias and parameter stability.

### G. Residual-Based POT–GPD
- Construction of standardised downside residual losses.
- Separate training-sample and full-sample GPD estimation.
- Threshold sensitivity analysis.
- Mean residual life, exceedance-count, density, quantile, probability and return-level diagnostics.

### H. VaR, Expected Shortfall and Backtesting
- Estimation of training-sample VaR and ES at 95%, 99% and 99.5% confidence levels.
- Evaluation using 717 held-out observations.
- Comparison of observed and nominal VaR exception frequencies.

## 4. Key Empirical Findings

- Daily NIFTY 50 returns exhibit heavy-tailed behaviour, with excess kurtosis of approximately 9.12 and skewness of −0.2019.
- The 37-group GEV fit produces a positive shape estimate of approximately 0.6992. Bootstrap goodness-of-fit tests reject the fitted distribution, so long-horizon return levels require substantial caution.
- The raw-return POT model produces a positive GPD shape estimate of 0.212074 and a scale estimate of 0.012119.
- The recorded raw-return 99% VaR is 4.306294%, while the corresponding ES is 6.115275%.
- The final selected univariate specification is ARMA(2,3)–EGARCH(2,1) with skewed Student-t innovations.
- The multivariate forecasting framework uses a six-variable VAR(10), estimated on 2,855 training observations and evaluated on 717 test observations.
- The training residual GPD shape estimate is −0.01127, while the full-sample estimate is approximately 0.1684. These are separate specifications and are not a controlled comparison.
- Training-derived VaR thresholds produce fewer exceptions than nominal at all three reported confidence levels in the test sample.

## 5. Software and Implementation

The project uses Python and R for data processing, statistical modelling, estimation, diagnostics and visualisation.

The implementation includes:
- Data preparation and exploratory analysis.
- EVT and GPD estimation.
- ARMA–GARCH-family modelling.
- Multivariate VAR estimation and forecasting.
- Conditional-volatility filtering.
- VaR, ES and backtesting.

## 6. Repository Structure

The repository is organised into separate directories for the research report, notebooks, scripts, datasets and figures.

- Data– Complete data used.
- python_initial_evt` – Jupyter notebooks used for analysis.
- R_VAR_GARCH– R Script
- R_EVT_risk – Project datasets, where redistribution is permitted.
- out _of_sample - out of sample analysis
- results – Relevant plots and diagnostic figures.
## OUT IF RESULTS AND RESULTS  FILES DIRECTLY UPLOADED IN MAIN
## 7. Research Report

The complete research report contains the detailed methodology, mathematical specifications, estimation results, diagnostic plots, tables, economic interpretation, limitations and references.

[Download the Full Research Report (PDF)](01_Data/NIFTY_50_EVT_REPORT(1).pdf)

## 8. Limitations

The findings are conditional on the selected model specifications, sample periods and threshold choices. The GEV goodness-of-fit tests reject the fitted distribution, while some volatility-model diagnostics indicate remaining sign effects and parameter-stability concerns. The residual-GPD diagnostics also show departures in the most extreme quantiles.

The out-of-sample backtest is based on exception frequencies and should not be interpreted as formal proof of VaR calibration or conditional coverage.

## 9. Conclusion

The project demonstrates how Extreme Value Theory, conditional-volatility models and multivariate time-series methods can be combined to investigate financial downside risk. The results highlight the importance of accounting for heavy tails, volatility clustering and the severity of losses beyond conventional quantile thresholds.

The empirical findings also emphasise the importance of diagnostic testing, threshold sensitivity and cautious interpretation of extreme-tail extrapolations.
