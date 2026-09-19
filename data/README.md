# Data requirements and provenance

The R pipeline expects a frozen analytical panel covering Bangladesh, India, Maldives, Nepal, and Pakistan for 1993–2023. The required core variables are:

- `Country`
- `year`
- `lnCO2`
- `FD_pct`
- `REM_pct`
- `lnGDP`
- `lnEN`

The script can reconstruct centered interaction terms internally and checks the submitted-manuscript numerical fingerprint before proceeding.

## Expected input filenames

The pipeline searches for either:

- `data_centered_verified.csv`
- `saarc_panel_centered_ready.csv`

in the working directory and common Downloads locations. If neither is found, an interactive file chooser is opened.

## Source families

- Financial development: World Bank WDI `FS.AST.PRVT.GD.ZS`.
- Personal remittances: World Bank WDI `BX.TRF.PWKR.DT.GD.ZS`.
- GDP per capita: World Bank WDI `NY.GDP.PCAP.KD`.
- Population for the per-capita robustness construction: World Bank WDI `SP.POP.TOTL`.
- Primary energy consumption per capita: Our World in Data Energy dataset (`energy_per_capita`).
- Fossil CO2: study-vintage IEA–EDGAR CO2 v4 lineage, reconciled by the pipeline against current official EDGAR releases and other public candidates.

## Why the frozen panel is not redistributed here

Public macroeconomic and emissions databases can revise historical observations. The manuscript therefore retains the exact study-vintage panel as the numerical replication target rather than silently replacing it with a later live-source vintage. The frozen analytical dataset is available from the corresponding author upon reasonable request.

The repository intentionally contains code and reproducibility documentation without redistributing that frozen panel.
