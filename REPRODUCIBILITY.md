# Reproducibility instructions

## 1. Software

Use a current R installation with internet access. The pipeline attempts to install missing packages and records `sessionInfo()` after a successful run.

## 2. Input data

Place the frozen analytical file in the project root or working directory as `data_centered_verified.csv` or `saarc_panel_centered_ready.csv`.

The frozen panel is expected to be balanced for five countries (Bangladesh, India, Maldives, Nepal, Pakistan) over 1993–2023, with 155 country-year observations.

## 3. Execute

From the repository root:

```bash
Rscript code/SAARC_replication_pipeline.R
```

## 4. Expected outputs

The pipeline creates a dedicated output directory containing:

```text
csv/
tex/
figs/
summaries/
audits/
replication/
```

Among the final checks are the balanced-panel lock, numerical fingerprint, interaction reconstruction, CO2 source reconciliation, sample-eligibility diagnostics, CIPS verification, Westerlund bootstrap execution, CCE-MG inference extraction, CS-ARDL/AMG execution, CS-ARDL lag sensitivity, leave-one-country-out analysis, country-specific coefficients, FE-DK lag sensitivity, marginal-effect uncertainty, LaTeX table exports, and required-output existence.

## 5. Final audit

Inspect at minimum the generated publication-status and audit files, source-reconciliation diagnostics, `sessionInfo()`, the output manifest, and the frozen-data checksum. A successful run reports that all mandatory computational and documentation checks have passed. Scientific interpretation flags are retained as manuscript-level diagnostics and do not necessarily constitute computational failures.

## 6. Frozen configuration

The reproducibility release is locked to:

- research question: FD × REM moderation of log fossil CO2;
- sample: Bangladesh, India, Maldives, Nepal, Pakistan;
- period: 1993–2023;
- primary model: CCE-MG;
- primary FE-DK lag: 2;
- CIPS lag grid: 0, 1, 2;
- Westerlund bootstrap replications: 1,999;
- primary CS-ARDL CSA lag: q=1;
- required CS-ARDL sensitivity: q=2;
- optional diagnostic: q=3;
- model specification frozen for this public reproducibility release.

## 7. Important vintage note

A live rerun can retrieve source releases that differ slightly from the historical release used to construct the study-vintage panel. Those live-source differences are part of the provenance audit and must not be interpreted as permission to overwrite the frozen outcome used for the reported manuscript results.
