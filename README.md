# SAARC Remittance–Financial Development–CO2 Replication Code

This repository contains the analysis code and reproducibility materials for the manuscript:

> **The Moderating Role of Financial Development in the Remittance–Environment Nexus: Panel Evidence from Selected SAARC Economies**

**Authors:** Onur Şeyranlıoğlu and Çağlar Sözen  
**Study period:** 1993–2023  
**Countries:** Bangladesh, India, Maldives, Nepal, and Pakistan

## Repository contents

- `code/SAARC_replication_pipeline.R` — single-file R analysis and reproducibility pipeline.
- `data/archived_wdi_covariates.csv` — 155 archived observations of the WDI-attributed covariates (partial dataset; not sufficient alone for estimation).
- `data/README.md` — data rights, variable definitions and unresolved historical provenance.
- `results/` — verified GDP coefficients, interaction and Westerlund results from the final revision rerun.
- `code/export_GDP_full_precision.R` — extraction from the two model objects after running the pipeline.
- `figures/` — figures used in the manuscript.
- `manuscript/` — LaTeX source and compiled manuscript snapshot prepared for the reproducibility release.
- `docs/` — manuscript QA/audit records and Appendix-reference map.
- `REPRODUCIBILITY.md` — step-by-step execution and verification instructions.
- `CITATION.cff` — software citation metadata.

## Research design reproduced by the pipeline

The pipeline evaluates whether financial development moderates the association between personal remittances and fossil CO2 emissions in a balanced annual panel of five selected SAARC economies. The main estimator is CCE-MG, with pooled CCE and two-way fixed effects with Driscoll–Kraay covariance as comparison specifications. The pipeline also implements CIPS lag sensitivity, bootstrap Westerlund cointegration tests, CS-ARDL and AMG robustness, within-country centering, leave-one-country-out checks, country-specific coefficients, small-N inference sensitivity, marginal-effect uncertainty, and a CO2-per-capita outcome robustness check.

The release configuration fixes CIPS lags at 0–2, the primary FE-DK lag at 2, 1,999 Westerlund bootstrap replications, and CS-ARDL cross-sectional-average lag q=1 as the primary dynamic specification, with q=2 required for sensitivity and q=3 attempted as an optional diagnostic.

## Requirements

R is required. The pipeline installs missing packages when possible. Core packages include:

- `plm`
- `lmtest`
- `ggplot2`
- `dcce`
- `readxl`
- `Westerlund`
- `WDI`

Network access is needed for live World Bank, Our World in Data, and official EDGAR reconciliation steps. Because public historical releases can be revised retrospectively, the study-vintage frozen analytical panel remains the replication target for the reported numerical results.

## Run

1. Obtain the frozen analytical input file from the corresponding author.
2. Place it in the working directory under one of the names expected by the pipeline:
   - `data_centered_verified.csv`, or
   - `saarc_panel_centered_ready.csv`.
3. Run:

```bash
Rscript code/SAARC_replication_pipeline.R
```

The script writes CSV tables, LaTeX tables, figures, summaries, audits, and replication metadata to a dedicated output directory. Mandatory computational and documentation checks stop the run when required outputs are missing or inconsistent.

## Data provenance and redistribution

The reported panel combines publicly available source series from the World Bank World Development Indicators, Our World in Data, and IEA–EDGAR. The WDI-attributed covariate subset is included. The complete analytical panels, which include transformed IEA–EDGAR emissions and OWID energy data, remain subject to applicable third-party terms. The partial dataset alone does not permit exact replication; contact the corresponding author to arrange permitted access. See `data/README.md` for source details. Earlier manuscript snapshots and release notes are historical, not the current revision.

## Reproducibility status

The manuscript and analysis code were cross-checked against the frozen release configuration. The repository snapshot includes manuscript-side QA records available at release time. The pipeline additionally generates computational publication checks, source-reconciliation diagnostics, session information, checksums, and an output manifest when run with the frozen input panel.

## Citation

Please use the repository citation metadata in `CITATION.cff`. If the article is published later, the preferred citation can be updated to the final journal version and DOI.

Repository: https://github.com/caglarsozen/saarc-remittance-fd-co2-replication

## License

No explicit software license is assigned in this release. Copyright remains with the authors unless a license is added later.
