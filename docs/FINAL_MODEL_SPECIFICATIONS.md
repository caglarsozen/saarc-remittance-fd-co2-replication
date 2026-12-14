# Final revision model and verification specification

The recovered analytical input has 155 country-year records (Bangladesh, India, Maldives, Nepal and Pakistan, 1993–2023). Its exact SHA-256 is:

`f6d91bafca3f1add6d87f9656e816d0beb48f012651ba1eca9d2a213053b1db2`

Use the original `saarc_panel_centered_ready.csv` or an authorized byte-identical copy, not the public covariate subset. The pipeline reconstructs grand-mean-centered FD and REM and their product. The main outcome is log total fossil CO2 (million tonnes). The two controls are log GDP per capita and log primary energy consumption per capita. No frozen main values are replaced by live-source checks.

- CCE-MG: `plm::pcce` mean-group; pooled CCE comparison. FE-DK: two-way fixed effects, primary bandwidth 2, sensitivity 1 and 3.
- CIPS: lags 0–2; BIC on a common sample; level intercept/trend and first-difference intercept.
- Westerlund: R package Westerlund 0.1.3 (documented functional approximation of the original tests); log total CO2, centered FD, centered REM, their product, log energy; constant/no trend; BIC lags 0–2; zero leads; 1,999 bootstrap replications. Initial pipeline seed 20260917.
- CS-ARDL: lagged outcome, five contemporaneous regressors, cross-sectional averages of outcome and all five regressors. Primary CSA lag 1; required sensitivity 2; optional feasibility check 3. Primary effective n=150. AMG: n=155.
- Alternative outcome: log tonnes of fossil CO2 per person from selected 2025 EDGAR release and WDI population. Its vintage also differs slightly from the baseline. Preserve the alternative analytical panel separately for exact replication.

The authors' 14 December 2026 rerun passed the pipeline computational gates. The independent review-access requirement remains outstanding until the complete inputs are provided under applicable terms.

R 4.5.0 (Windows x64), plm 2.6-6, dcce 0.4.2, Westerlund 0.1.3, WDI 2.7.9. Use the recorded environment where possible. The public verification CSVs are comparison targets, not independent input data.

Run from a fresh working directory containing the authorized original input and code, with `options(timeout = 600)` before sourcing the pipeline. The full pipeline also queries live public sources, so provenance/alternative-outcome checks may vary with release revisions. A successful historical rerun does not establish the original Maldives FD source or all original country-selection decisions.
