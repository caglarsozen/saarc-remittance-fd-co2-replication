# ============================================================
# SAARC REMITTANCE–FINANCIAL DEVELOPMENT–CO2 REPLICATION PIPELINE
# ============================================================
# Manuscript:
#   The Moderating Role of Financial Development in the
#   Remittance-Environment Nexus: Panel Evidence from
#   Selected SAARC Economies
#
# Reproducibility target:
#   Public replication of the manuscript results and robustness analyses
#
# Core research question:
#   Does financial development (FD) moderate the association
#   between remittances (REM) and CO2 emissions?
#
# Canonical sample in submitted manuscript:
#   Bangladesh, India, Maldives, Nepal, Pakistan
#   1993-2023, annual, N = 5, T = 31
#
# IMPORTANT REVISION PRINCIPLES
# ------------------------------------------------------------
# 1. Preserve the original research question and centered
#    interaction, but do NOT equate statistical insignificance
#    with absence of a moderating effect.
# 2. Use one canonical CCE-MG implementation for the main model.
#    Do not duplicate the same static CCE regression in the
#    dynamic robustness table with a different variance estimator.
# 3. Treat mean-group inference cautiously because N = 5.
# 4. Add country-specific and leave-one-country-out sensitivity.
# 5. Add CIPS lag sensitivity and data-driven lag diagnostics.
# 6. Add Westerlund (2007) bootstrap cointegration evidence
#    before interpreting CS-ARDL long-run coefficients.
# 7. Add FE-DK lag/bandwidth sensitivity.
# 8. Add model-by-model effective sample size and fit diagnostics.
# 9. Add a CO2-per-capita robustness specification.
# 10. Audit the exclusion of Afghanistan, Bhutan, and Sri Lanka
#     using the same source-variable eligibility criterion.
# 11. Reconcile the submitted data against the stated World Bank
#     and Our World in Data source series.
# 12. Produce a publication/reviewer audit that fails loudly when
#     a mandatory revision output is missing.
# 13. Verify CIPS classifications with plm::cipstest() and compare
#     lag candidates on a common effective sample.
# 14. Use a strong/partial/no-support Westerlund evidence gate rather
#     than allowing one isolated statistic to unlock long-run claims.
# 15. Require successful CS-ARDL and AMG execution in the final audit.
# 16. Report exact missing years for excluded SAARC countries.
# 17. Add delta-method marginal-effect uncertainty, including a
#     small-N t(df=N-1) sensitivity interval.
# 18. Export the principal revision tables as both CSV and LaTeX.
# 19. Identify the frozen CO2 source empirically by reconciling the
#     submitted series against both World Bank WDI and OWID/GCP data.
# 20. Keep lag-0 CIPS in the manual Pesaran/CADF branch because
#     plm::cipstest() does not support lags = 0; use plm only for
#     positive-lag verification.
# 21. Add CS-ARDL cross-sectional-average lag sensitivity for
#     q = 1,2,3 while retaining q = 1 as the primary specification.
# 22. FINAL LOCK: no further model expansion is permitted after this
#     version; only execution fixes are allowed before results are frozen.
#
# Outputs:
#   out_saarc_major_revision_v6_1_FINAL_CHECKED/
#     csv/
#     tex/
#     figs/
#     summaries/
#     audits/
#     replication/
#
# This script is intentionally single-file and reproducible.
# ============================================================

rm(list = ls())
options(stringsAsFactors = FALSE, scipen = 999, warn = 1)
set.seed(20260917)

# ============================================================
# 0. USER CONFIGURATION
# ============================================================

START_YEAR <- 1993L
END_YEAR   <- 2023L
MAIN_COUNTRIES <- c("Bangladesh", "India", "Maldives", "Nepal", "Pakistan")
ALL_SAARC <- c("Afghanistan", "Bangladesh", "Bhutan", "India",
               "Maldives", "Nepal", "Pakistan", "Sri Lanka")

# Locked analysis settings
CIPS_LAGS <- 0:2
FE_DK_LAGS <- 1:3
PRIMARY_DK_LAG <- 2L
WESTERLUND_BOOT <- 1999L
WESTERLUND_LAG_RANGE <- c(0L, 2L)
WESTERLUND_LEADS <- 0L
WESTERLUND_USE_AIC <- FALSE  # FALSE => BIC selection over lag range
PRIMARY_CSARDL_CSA_LAG <- 1L
CSARDL_CSA_LAGS <- 1:3
CSARDL_REQUIRED_LAGS <- c(1L, 2L)
CSARDL_OPTIONAL_LAGS <- 3L

# Strict revision audit switches.
# Set to FALSE only while debugging package/network issues.
REQUIRE_WESTERLUND <- TRUE
REQUIRE_ALT_CO2 <- TRUE
REQUIRE_SOURCE_RECONCILIATION <- TRUE
REQUIRE_ELIGIBILITY_AUDIT <- TRUE
REQUIRE_CIPS_MANUAL_VERIFY <- TRUE
REQUIRE_CIPS_PLM_VERIFY <- FALSE  # diagnostic only for this N=5 panel
RUN_CIPS_PLM_DIAGNOSTIC <- FALSE  # disabled: manual/BIC branch is the locked CIPS analysis
REQUIRE_DYNAMIC_MODELS <- TRUE
REQUIRE_MARGINAL_CI <- TRUE
REQUIRE_CO2_SOURCE_IDENTIFICATION <- TRUE
REQUIRE_CSARDL_LAG_SENSITIVITY <- TRUE

# Tolerances for reconciliation against the frozen submitted data.
# SOURCE_ABS_TOL remains the strict exact-current-release criterion.
SOURCE_ABS_TOL <- 1e-4

# Separate conservative gate for an official IEA-EDGAR release when
# the source family is clear but the current release contains tiny
# retrospective revisions relative to the frozen study extract.
# This gate NEVER changes the frozen dependent variable used in the
# submitted regressions.
SOURCE_VINTAGE_MEAN_TOL <- 2e-5
SOURCE_VINTAGE_MAX_TOL <- 5e-4
SOURCE_VINTAGE_MIN_STRICT_SHARE <- 0.95
SOURCE_VINTAGE_MIN_ADVANTAGE_RATIO <- 100

LEGACY_SUMMARY_TOL <- 2e-3

# ============================================================
# 1. LOCATE FROZEN ANALYTIC DATA
# ============================================================

candidate_files <- unique(c(
  "data_centered_verified.csv",
  "saarc_panel_centered_ready.csv",
  file.path(getwd(), "data_centered_verified.csv"),
  file.path(getwd(), "saarc_panel_centered_ready.csv"),
  file.path(Sys.getenv("USERPROFILE"), "Downloads", "data_centered_verified.csv"),
  file.path(Sys.getenv("USERPROFILE"), "Downloads", "saarc_panel_centered_ready.csv"),
  file.path(Sys.getenv("HOME"), "Downloads", "data_centered_verified.csv"),
  file.path(Sys.getenv("HOME"), "Downloads", "saarc_panel_centered_ready.csv")
))

DATA_FILE <- candidate_files[file.exists(candidate_files)][1]

if (is.na(DATA_FILE) || length(DATA_FILE) == 0L) {
  message("Select the frozen analytic file used for the submitted manuscript.")
  DATA_FILE <- file.choose()
}

OUT_DIR <- file.path(dirname(DATA_FILE), "out_saarc_major_revision_v6_1_FINAL_CHECKED")
CSV_DIR <- file.path(OUT_DIR, "csv")
TEX_DIR <- file.path(OUT_DIR, "tex")
FIG_DIR <- file.path(OUT_DIR, "figs")
SUM_DIR <- file.path(OUT_DIR, "summaries")
AUDIT_DIR <- file.path(OUT_DIR, "audits")
REP_DIR <- file.path(OUT_DIR, "replication")

for (dd in c(OUT_DIR, CSV_DIR, TEX_DIR, FIG_DIR, SUM_DIR, AUDIT_DIR, REP_DIR)) {
  if (!dir.exists(dd)) dir.create(dd, recursive = TRUE)
}

cat("Frozen data:", normalizePath(DATA_FILE, winslash = "/", mustWork = FALSE), "\n")
cat("Revision outputs:", normalizePath(OUT_DIR, winslash = "/", mustWork = FALSE), "\n\n")

# ============================================================
# 2. PACKAGES
# ============================================================

install_if_missing <- function(pkgs) {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss) > 0L) {
    install.packages(miss, dependencies = TRUE)
  }
  invisible(TRUE)
}

required_pkgs <- c("plm", "lmtest", "ggplot2", "dcce", "readxl")
revision_pkgs <- c("Westerlund", "WDI")

install_if_missing(required_pkgs)
install_if_missing(revision_pkgs)

suppressPackageStartupMessages({
  library(plm)
  library(lmtest)
  library(ggplot2)
})

HAS_DCCE <- requireNamespace("dcce", quietly = TRUE)
HAS_WESTERLUND <- requireNamespace("Westerlund", quietly = TRUE)
HAS_WDI <- requireNamespace("WDI", quietly = TRUE)

# ============================================================
# 3. GENERAL HELPERS
# ============================================================

sig_star <- function(p) {
  ifelse(is.na(p), "",
         ifelse(p < 0.01, "***",
                ifelse(p < 0.05, "**",
                       ifelse(p < 0.10, "*", ""))))
}

safe_num <- function(x) suppressWarnings(as.numeric(x))

fmt_num <- function(x, digits = 4) {
  ifelse(is.na(x), "",
         ifelse(abs(x) < 1e-4 & x != 0,
                formatC(x, format = "e", digits = 2),
                formatC(x, format = "f", digits = digits)))
}

latex_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("&", "\\\\&", x)
  x <- gsub("%", "\\\\%", x)
  x <- gsub("_", "\\\\_", x)
  x <- gsub("#", "\\\\#", x)
  x <- gsub("\\$", "\\\\$", x)
  x
}

format_df_for_latex <- function(df, digits = 4) {
  out <- df
  for (j in seq_along(out)) {
    if (is.numeric(out[[j]])) out[[j]] <- fmt_num(out[[j]], digits)
    else out[[j]] <- latex_escape(out[[j]])
  }
  out
}

write_latex_table <- function(df, file, caption, label,
                              digits = 4, note = NULL,
                              font_size = "\\small") {
  df2 <- format_df_for_latex(df, digits)
  align <- paste0("l", paste(rep("c", max(0, ncol(df2) - 1)), collapse = ""))
  lines <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    font_size,
    paste0("\\caption{", latex_escape(caption), "}"),
    paste0("\\label{", label, "}"),
    paste0("\\begin{tabular}{", align, "}"),
    "\\toprule",
    paste(latex_escape(names(df2)), collapse = " & "),
    "\\\\",
    "\\midrule"
  )
  if (nrow(df2) > 0) {
    body <- apply(df2, 1, function(z) paste(z, collapse = " & "))
    lines <- c(lines, paste0(body, " \\\\"))
  }
  lines <- c(lines, "\\bottomrule", "\\end{tabular}")
  if (!is.null(note)) {
    lines <- c(lines,
               paste0("\\\\[-0.25em] \\begin{minipage}{0.95\\textwidth}",
                      "\\footnotesize \\textit{Notes:} ",
                      latex_escape(note),
                      "\\end{minipage}"))
  }
  lines <- c(lines, "\\end{table}")
  writeLines(lines, file)
}

safe_nobs <- function(model) {
  if (inherits(model, "error") || is.null(model)) return(NA_integer_)
  out <- tryCatch(stats::nobs(model), error = function(e) NA_integer_)
  if (is.na(out)) {
    rr <- tryCatch(residuals(model), error = function(e) NULL)
    if (!is.null(rr)) out <- sum(is.finite(as.numeric(rr)))
  }
  as.integer(out)
}

safe_r2 <- function(model) {
  if (inherits(model, "error") || is.null(model)) return(NA_real_)
  if (!is.null(model$r.squared)) return(as.numeric(model$r.squared)[1])
  sm <- tryCatch(summary(model), error = function(e) NULL)
  if (!is.null(sm) && !is.null(sm$r.squared)) return(as.numeric(sm$r.squared)[1])
  NA_real_
}

hash_file <- function(path) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(digest::digest(file = path, algo = "sha256"))
  }
  unname(tools::md5sum(path))
}

safe_capture <- function(expr, file) {
  tryCatch(capture.output(expr, file = file), error = function(e) {
    writeLines(paste("ERROR:", conditionMessage(e)), file)
  })
}

# ============================================================
# 4. LOAD, HARMONISE, AND LOCK THE FROZEN DATA
# ============================================================

d <- read.csv(DATA_FILE, check.names = FALSE)
names(d) <- trimws(names(d))
names(d) <- gsub("\\s+", "_", names(d))

if ("CO2" %in% names(d) && !("lnCO2" %in% names(d))) d$lnCO2 <- d$CO2
if ("GDP" %in% names(d) && !("lnGDP" %in% names(d))) d$lnGDP <- d$GDP
if ("EN"  %in% names(d) && !("lnEN"  %in% names(d))) d$lnEN  <- d$EN
if ("FD"  %in% names(d) && !("FD_pct"  %in% names(d))) d$FD_pct  <- d$FD
if ("REM" %in% names(d) && !("REM_pct" %in% names(d))) d$REM_pct <- d$REM
if ("INT" %in% names(d) && !("INT_raw" %in% names(d))) d$INT_raw <- d$INT

needed <- c("Country", "year", "lnCO2", "FD_pct", "REM_pct", "lnGDP", "lnEN")
miss <- setdiff(needed, names(d))
if (length(miss) > 0L) stop("Missing required variables: ", paste(miss, collapse = ", "))

for (v in setdiff(needed, "Country")) d[[v]] <- safe_num(d[[v]])
d$Country <- as.character(d$Country)
d <- d[d$Country %in% MAIN_COUNTRIES & d$year >= START_YEAR & d$year <= END_YEAR, ]
d <- d[order(d$Country, d$year), ]

if (!("INT_raw" %in% names(d))) d$INT_raw <- d$FD_pct * d$REM_pct
d$INT_raw <- safe_num(d$INT_raw)

# Grand-mean centering
d$FD_c <- d$FD_pct - mean(d$FD_pct, na.rm = TRUE)
d$REM_c <- d$REM_pct - mean(d$REM_pct, na.rm = TRUE)
d$INT_centered <- d$FD_c * d$REM_c

# Within-country centering
d$FD_wc <- d$FD_pct - ave(d$FD_pct, d$Country, FUN = function(x) mean(x, na.rm = TRUE))
d$REM_wc <- d$REM_pct - ave(d$REM_pct, d$Country, FUN = function(x) mean(x, na.rm = TRUE))
d$INT_within <- d$FD_wc * d$REM_wc

d$INT_check_diff <- d$FD_pct * d$REM_pct - d$INT_raw

write.csv(d, file.path(REP_DIR, "data_frozen_reconstructed_centering.csv"), row.names = FALSE)
writeLines(hash_file(DATA_FILE), file.path(REP_DIR, "frozen_data_checksum.txt"))

# Balanced-panel lock
panel_lock <- do.call(rbind, lapply(split(d, d$Country), function(z) {
  data.frame(
    Country = z$Country[1],
    n = nrow(z),
    first_year = min(z$year),
    last_year = max(z$year),
    complete_core = all(complete.cases(z[, needed]))
  )
}))
rownames(panel_lock) <- NULL
write.csv(panel_lock, file.path(AUDIT_DIR, "panel_lock.csv"), row.names = FALSE)

if (!all(panel_lock$n == (END_YEAR - START_YEAR + 1L)) ||
    !all(panel_lock$complete_core)) {
  stop("Frozen main panel is not the expected balanced complete panel.")
}

# Submitted-manuscript numerical fingerprint.
legacy_targets <- data.frame(
  Variable = c("lnCO2","FD_pct","REM_pct","lnGDP","lnEN"),
  Mean = c(3.5210,32.9858,5.8087,7.2978,7.9242),
  Min  = c(-2.0644,11.2812,0.0773,6.1051,5.4765),
  Max  = c(8.0112,103.5262,27.6261,9.3448,9.9656)
)

legacy_actual <- do.call(rbind, lapply(legacy_targets$Variable, function(v) {
  x <- d[[v]]
  data.frame(Variable=v, Mean=mean(x), Min=min(x), Max=max(x))
}))
legacy_check <- merge(legacy_targets, legacy_actual, by="Variable",
                      suffixes=c("_target","_actual"))
legacy_check$max_abs_diff <- apply(abs(cbind(
  legacy_check$Mean_target - legacy_check$Mean_actual,
  legacy_check$Min_target  - legacy_check$Min_actual,
  legacy_check$Max_target  - legacy_check$Max_actual
)), 1, max)
legacy_check$pass <- legacy_check$max_abs_diff <= LEGACY_SUMMARY_TOL
write.csv(legacy_check, file.path(AUDIT_DIR, "legacy_numerical_fingerprint.csv"), row.names = FALSE)
if (!all(legacy_check$pass)) stop("Frozen data do not reproduce the submitted-manuscript fingerprint.")

# ============================================================
# 5. VARIABLE DICTIONARY — CO2 LINEAGE FILLED AFTER AUDIT
# ============================================================

# EXECUTION FIX 7:
# The frozen submitted lnCO2 series is not assigned a source by assumption.
# The pipeline now tests four public candidates:
#   (i) IEA-EDGAR CO2 v3, EDGAR_2024_GHG (1970-2023),
#   (ii) IEA-EDGAR CO2 v4, EDGAR_2025_GHG (1970-2024),
#   (iii) World Bank WDI legacy CO2 indicators when available,
#   (iv) current OWID CO2/GHG data.
#
# Only a candidate reproducing all 155 frozen observations within
# SOURCE_ABS_TOL is accepted. This is provenance verification, not a
# change to the submitted regression data.

variable_dictionary <- data.frame(
  Variable = c("lnCO2","FD_pct","REM_pct","lnGDP","lnEN","lnCO2_pc"),
  Construct = c(
    "Natural logarithm of total fossil CO2 emissions",
    "Domestic credit to private sector",
    "Personal remittances received",
    "Natural logarithm of GDP per capita",
    "Natural logarithm of primary energy consumption per capita",
    "Natural logarithm of fossil CO2 emissions per capita (robustness)"
  ),
  Unit_before_transform = c(
    "million tonnes CO2",
    "% of GDP",
    "% of GDP",
    "constant 2015 US$ per person",
    "kWh per person",
    "metric tonnes CO2 per person"
  ),
  Transformation = c(
    "AUTO-IDENTIFIED IN SOURCE AUDIT",
    "none",
    "none",
    "log(NY.GDP.PCAP.KD)",
    "log(OWID energy_per_capita)",
    "AUTO-IDENTIFIED IN SOURCE AUDIT"
  ),
  Source = c(
    "AUTO-IDENTIFIED IN SOURCE AUDIT",
    "World Bank WDI",
    "World Bank WDI",
    "World Bank WDI",
    "Our World in Data Energy Data",
    "AUTO-IDENTIFIED IN SOURCE AUDIT"
  ),
  Indicator_code = c(
    "AUTO",
    "FS.AST.PRVT.GD.ZS",
    "BX.TRF.PWKR.DT.GD.ZS",
    "NY.GDP.PCAP.KD",
    "energy_per_capita",
    "AUTO"
  ),
  Source_URL = c(
    "AUTO",
    "https://data.worldbank.org/indicator/FS.AST.PRVT.GD.ZS",
    "https://data.worldbank.org/indicator/BX.TRF.PWKR.DT.GD.ZS",
    "https://data.worldbank.org/indicator/NY.GDP.PCAP.KD",
    "https://owid-public.owid.io/data/energy/owid-energy-data.csv",
    "AUTO"
  ),
  stringsAsFactors = FALSE
)

# ============================================================
# 6. SOURCE RECONCILIATION, OFFICIAL EDGAR CO2 LINEAGE,
#    SAMPLE ELIGIBILITY, AND ALTERNATIVE CO2 OUTCOME
# ============================================================

country_codes <- c(
  Afghanistan="AFG", Bangladesh="BGD", Bhutan="BTN", India="IND",
  Maldives="MDV", Nepal="NPL", Pakistan="PAK", `Sri Lanka`="LKA"
)

wb_raw <- NULL
wb_co2_raw <- NULL
owid_energy_raw <- NULL
owid_co2_raw <- NULL
source_reconciliation <- data.frame()
eligibility <- data.frame()
co2_source_audit <- data.frame()
co2_source_choice <- data.frame()
co2_source_verified <- FALSE
co2_source_ambiguous <- FALSE
co2_source_selected <- NA_character_
alt_co2_ready <- FALSE

# -----------------------------
# 6.1 World Bank core variables + optional legacy CO2 candidate
# -----------------------------

wb_core_ind <- c(
  FD_pct_src="FS.AST.PRVT.GD.ZS",
  REM_pct_src="BX.TRF.PWKR.DT.GD.ZS",
  gdp_pc="NY.GDP.PCAP.KD",
  pop_src="SP.POP.TOTL"
)

wb_co2_ind <- c(
  co2_kt="EN.ATM.CO2E.KT",
  co2_pc="EN.ATM.CO2E.PC"
)

if (HAS_WDI) {

  wb_raw <- tryCatch(
    WDI::WDI(
      country=unname(country_codes),
      indicator=wb_core_ind,
      start=START_YEAR,
      end=END_YEAR,
      extra=TRUE,
      cache=NULL
    ),
    error=function(e)e
  )

  if (!inherits(wb_raw,"error")) {
    if ("iso3c" %in% names(wb_raw)) {
      wb_raw$Country <- names(country_codes)[
        match(wb_raw$iso3c,unname(country_codes))
      ]
    } else {
      wb_raw$Country <- NA_character_
    }
    wb_raw$year <- as.integer(wb_raw$year)
    wb_raw <- wb_raw[!is.na(wb_raw$Country),]

    write.csv(
      wb_raw,
      file.path(REP_DIR,"raw_world_bank_core_revision_pull.csv"),
      row.names=FALSE
    )
  }

  wb_co2_raw <- tryCatch(
    suppressWarnings(
      WDI::WDI(
        country=unname(country_codes),
        indicator=wb_co2_ind,
        start=START_YEAR,
        end=END_YEAR,
        extra=TRUE,
        cache=NULL
      )
    ),
    error=function(e)e
  )

  if (!inherits(wb_co2_raw,"error")) {
    if ("iso3c" %in% names(wb_co2_raw)) {
      wb_co2_raw$Country <- names(country_codes)[
        match(wb_co2_raw$iso3c,unname(country_codes))
      ]
    } else {
      wb_co2_raw$Country <- NA_character_
    }
    wb_co2_raw$year <- as.integer(wb_co2_raw$year)
    wb_co2_raw <- wb_co2_raw[!is.na(wb_co2_raw$Country),]

    write.csv(
      wb_co2_raw,
      file.path(REP_DIR,"raw_world_bank_co2_candidate_pull.csv"),
      row.names=FALSE
    )
  }

} else {
  wb_co2_raw <- NULL
}

wb_co2_candidate_available <- (
  !is.null(wb_co2_raw) &&
  !inherits(wb_co2_raw,"error") &&
  all(c("Country","year","co2_kt","co2_pc") %in% names(wb_co2_raw))
)

write.csv(
  data.frame(
    Candidate="World Bank WDI legacy CO2",
    API_object_returned=!is.null(wb_co2_raw) && !inherits(wb_co2_raw,"error"),
    Required_columns_returned=wb_co2_candidate_available,
    Required_columns=paste(c("co2_kt","co2_pc"),collapse="; "),
    Returned_columns=if (
      !is.null(wb_co2_raw) && !inherits(wb_co2_raw,"error")
    ) paste(names(wb_co2_raw),collapse="; ") else "",
    stringsAsFactors=FALSE
  ),
  file.path(AUDIT_DIR,"wdi_co2_api_availability_audit.csv"),
  row.names=FALSE
)

# -----------------------------
# 6.2 OWID Energy
# -----------------------------

owid_energy_url <- "https://owid-public.owid.io/data/energy/owid-energy-data.csv"

owid_energy_raw <- tryCatch(
  read.csv(owid_energy_url,check.names=FALSE),
  error=function(e)e
)

if (!inherits(owid_energy_raw,"error")) {
  keep <- intersect(
    c("iso_code","country","year","energy_per_capita"),
    names(owid_energy_raw)
  )
  owid_energy_raw <- owid_energy_raw[,keep,drop=FALSE]
  owid_energy_raw <- owid_energy_raw[
    owid_energy_raw$year >= START_YEAR &
    owid_energy_raw$year <= END_YEAR,
  ]
  owid_energy_raw$Country <- names(country_codes)[
    match(owid_energy_raw$iso_code,unname(country_codes))
  ]
  owid_energy_raw <- owid_energy_raw[
    !is.na(owid_energy_raw$Country),
  ]

  write.csv(
    owid_energy_raw,
    file.path(REP_DIR,"raw_owid_energy_revision_pull.csv"),
    row.names=FALSE
  )
}

# -----------------------------
# 6.3 Current OWID CO2/GHG candidate
# -----------------------------

owid_co2_url <- paste0(
  "https://raw.githubusercontent.com/owid/co2-data/",
  "master/owid-co2-data.csv"
)

owid_co2_raw <- tryCatch(
  read.csv(owid_co2_url,check.names=FALSE),
  error=function(e)e
)

if (!inherits(owid_co2_raw,"error")) {
  needed_owid_co2 <- c(
    "iso_code","country","year","co2","co2_per_capita"
  )
  missing_owid_cols <- setdiff(
    needed_owid_co2,names(owid_co2_raw)
  )

  if (length(missing_owid_cols)>0L) {
    owid_co2_raw <- structure(
      list(
        message=paste(
          "OWID CO2 dataset missing columns:",
          paste(missing_owid_cols,collapse=", ")
        )
      ),
      class=c("simpleError","error","condition")
    )
  } else {
    owid_co2_raw <- owid_co2_raw[
      owid_co2_raw$year >= START_YEAR &
      owid_co2_raw$year <= END_YEAR,
      needed_owid_co2,
      drop=FALSE
    ]
    owid_co2_raw$Country <- names(country_codes)[
      match(owid_co2_raw$iso_code,unname(country_codes))
    ]
    owid_co2_raw <- owid_co2_raw[
      !is.na(owid_co2_raw$Country),
    ]

    write.csv(
      owid_co2_raw,
      file.path(REP_DIR,"raw_owid_co2_revision_pull.csv"),
      row.names=FALSE
    )
  }
}

# -----------------------------
# 6.4 Official JRC/IEA-EDGAR CO2 releases
# -----------------------------
# Official sources:
# EDGAR_2024_GHG:
# https://edgar.jrc.ec.europa.eu/dataset_ghg2024
# EDGAR_2025_GHG:
# https://edgar.jrc.ec.europa.eu/dataset_ghg2025
#
# The annual overview workbook reports country/sector emissions in
# kton CO2/year. The workbook contains a "TOTALS BY COUNTRY" sheet.
# We detect the header row programmatically rather than hard-code it.

edgar_release_specs <- data.frame(
  release=c("EDGAR_2024_GHG","EDGAR_2025_GHG"),
  candidate_name=c(
    "IEA-EDGAR CO2 v3 (EDGAR_2024_GHG)",
    "IEA-EDGAR CO2 v4 (EDGAR_2025_GHG)"
  ),
  url=c(
    paste0(
      "https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/EDGAR/",
      "datasets/EDGAR_2024_GHG/IEA_EDGAR_CO2_1970_2023.zip"
    ),
    paste0(
      "https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/EDGAR/",
      "datasets/EDGAR_2025_GHG/IEA_EDGAR_CO2_1970_2024.zip"
    )
  ),
  dataset_url=c(
    "https://edgar.jrc.ec.europa.eu/dataset_ghg2024",
    "https://edgar.jrc.ec.europa.eu/dataset_ghg2025"
  ),
  stringsAsFactors=FALSE
)

clean_edgar_names <- function(x) {
  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9]+","_",x)
  x <- gsub("_+$","",x)
  x
}

detect_edgar_header_skip <- function(path,sheet) {
  preview <- tryCatch(
    suppressMessages(
      readxl::read_excel(
        path,
        sheet=sheet,
        col_names=FALSE,
        n_max=20
      )
    ),
    error=function(e)e
  )

  if (inherits(preview,"error")) return(NA_integer_)

  for (i in seq_len(nrow(preview))) {
    vals <- clean_edgar_names(unlist(preview[i,,drop=TRUE]))
    vals <- vals[nchar(vals)>0L]

    has_country_code <- any(
      tolower(vals)=="country_code_a3"
    )
    has_name <- any(tolower(vals)=="name")
    has_year <- any(grepl("^y_?19[0-9]{2}$|^y_?20[0-9]{2}$",
                          tolower(vals)))

    if (has_country_code && has_name && has_year) {
      return(i-1L)
    }
  }

  NA_integer_
}

read_edgar_country_totals <- function(zip_url,release_label) {

  zip_path <- file.path(
    REP_DIR,
    paste0("official_",release_label,"_IEA_EDGAR_CO2.zip")
  )
  unzip_dir <- file.path(
    REP_DIR,
    paste0("official_",release_label,"_IEA_EDGAR_CO2")
  )

  if (!dir.exists(unzip_dir)) dir.create(unzip_dir,recursive=TRUE)

  dl <- tryCatch({
    if (!file.exists(zip_path) || file.info(zip_path)$size < 10000) {
      utils::download.file(
        zip_url,
        destfile=zip_path,
        mode="wb",
        quiet=FALSE
      )
    }
    TRUE
  },error=function(e)e)

  if (inherits(dl,"error") || !file.exists(zip_path)) {
    return(list(
      ok=FALSE,
      error=if (inherits(dl,"error")) conditionMessage(dl)
            else "ZIP file was not created.",
      data=NULL,
      workbook=NA_character_,
      sheet=NA_character_,
      skip=NA_integer_
    ))
  }

  ul <- tryCatch(
    utils::unzip(zip_path,list=TRUE),
    error=function(e)e
  )

  if (inherits(ul,"error")) {
    return(list(
      ok=FALSE,error=conditionMessage(ul),data=NULL,
      workbook=NA_character_,sheet=NA_character_,skip=NA_integer_
    ))
  }

  xlsx_names <- ul$Name[
    grepl("\\.xlsx$",ul$Name,ignore.case=TRUE)
  ]

  if (length(xlsx_names)==0L) {
    return(list(
      ok=FALSE,error="No XLSX workbook found inside EDGAR ZIP.",
      data=NULL,workbook=NA_character_,sheet=NA_character_,
      skip=NA_integer_
    ))
  }

  utils::unzip(
    zip_path,
    files=xlsx_names,
    exdir=unzip_dir,
    overwrite=TRUE
  )

  workbook <- file.path(unzip_dir,xlsx_names[1])

  sheets <- tryCatch(
    readxl::excel_sheets(workbook),
    error=function(e)e
  )

  if (inherits(sheets,"error")) {
    return(list(
      ok=FALSE,error=conditionMessage(sheets),data=NULL,
      workbook=workbook,sheet=NA_character_,skip=NA_integer_
    ))
  }

  # Prefer TOTALS BY COUNTRY. Fall back to any sheet containing "TOTAL".
  hit <- sheets[toupper(trimws(sheets))=="TOTALS BY COUNTRY"]
  if (length(hit)==0L) {
    hit <- sheets[grepl("TOTAL",toupper(sheets))]
  }

  # Last fallback: IPCC 2006 can be aggregated across sectors.
  using_sector_fallback <- FALSE
  if (length(hit)==0L) {
    hit <- sheets[grepl("IPCC.?2006",toupper(sheets))]
    using_sector_fallback <- TRUE
  }

  if (length(hit)==0L) {
    return(list(
      ok=FALSE,
      error=paste(
        "No TOTALS BY COUNTRY or IPCC 2006 sheet found.",
        "Sheets:",paste(sheets,collapse="; ")
      ),
      data=NULL,workbook=workbook,sheet=NA_character_,
      skip=NA_integer_
    ))
  }

  sheet <- hit[1]
  skip <- detect_edgar_header_skip(workbook,sheet)

  # EDGAR annual workbooks normally start the header near row 10.
  if (!is.finite(skip)) skip <- 9L

  wide <- tryCatch(
    suppressMessages(
      readxl::read_excel(
        workbook,
        sheet=sheet,
        skip=skip
      )
    ),
    error=function(e)e
  )

  if (inherits(wide,"error")) {
    return(list(
      ok=FALSE,error=conditionMessage(wide),data=NULL,
      workbook=workbook,sheet=sheet,skip=skip
    ))
  }

  names(wide) <- clean_edgar_names(names(wide))
  nm_low <- tolower(names(wide))

  # Return character(0), never NA_character_, when a column is absent.
  # This avoids wide[[NA_character_]] failures.
  find_exact_col <- function(candidates) {
    for (cc in candidates) {
      hit <- which(nm_low==tolower(cc))
      if (length(hit)>0L) return(names(wide)[hit[1]])
    }
    character(0)
  }

  code_col <- find_exact_col(c(
    "country_code_a3","iso3","iso_code","country_code"
  ))
  name_col <- find_exact_col(c(
    "name","country","country_name"
  ))
  fossil_col <- find_exact_col(c(
    "fossil_bio","fossil_bio_type","fossil_bio_flag"
  ))

  # Accept common EDGAR year-name variants after name cleaning:
  # Y_1970, Y1970, or plain 1970.
  year_cols <- names(wide)[
    grepl("^(Y_?)?(19|20)[0-9]{2}$",
          names(wide),ignore.case=TRUE)
  ]

  # Save the actual workbook schema before returning/continuing.
  schema_row <- data.frame(
    release=release_label,
    sheet=sheet,
    header_skip=skip,
    country_code_column=
      if (length(code_col)==1L) code_col else "",
    country_name_column=
      if (length(name_col)==1L) name_col else "",
    fossil_bio_column=
      if (length(fossil_col)==1L) fossil_col else "",
    n_year_columns=length(year_cols),
    first_year_column=
      if (length(year_cols)>0L) year_cols[1] else "",
    last_year_column=
      if (length(year_cols)>0L) tail(year_cols,1) else "",
    all_columns=paste(names(wide),collapse="; "),
    stringsAsFactors=FALSE
  )

  schema_file <- file.path(
    AUDIT_DIR,
    paste0(
      "edgar_workbook_schema_",
      release_label,
      ".csv"
    )
  )
  write.csv(schema_row,schema_file,row.names=FALSE)

  if (length(code_col)!=1L || length(year_cols)==0L) {
    return(list(
      ok=FALSE,
      error=paste(
        "Required EDGAR columns not detected.",
        "country code column:",
        if (length(code_col)==1L) code_col else "<missing>",
        "; number of year columns:",length(year_cols),
        "; columns:",paste(names(wide),collapse="; ")
      ),
      data=NULL,workbook=workbook,sheet=sheet,skip=skip
    ))
  }

  # TOTALS BY COUNTRY may not contain FOSSIL_BIO because the workbook
  # is already the IEA-EDGAR fossil-CO2 component. Apply filtering only
  # when a real discriminator column is actually present.
  if (length(fossil_col)==1L && !is.na(fossil_col) &&
      nzchar(fossil_col) && fossil_col %in% names(wide)) {

    fb <- tolower(trimws(as.character(wide[[fossil_col]])))

    if (any(fb=="fossil",na.rm=TRUE)) {
      keep_fossil <- (fb=="fossil") | is.na(fb) | !nzchar(fb)
      wide <- wide[keep_fossil,,drop=FALSE]
    }
  }

  parse_year_col <- function(yc) {
    z <- gsub("[^0-9]","",yc)
    if (nchar(z)<4L) return(NA_integer_)
    suppressWarnings(as.integer(substr(z,nchar(z)-3L,nchar(z))))
  }

  long_parts <- lapply(year_cols,function(yc) {
    yy <- parse_year_col(yc)
    data.frame(
      iso3=as.character(wide[[code_col]]),
      country_edgar=if (
        length(name_col)==1L &&
        !is.na(name_col) &&
        nzchar(name_col) &&
        name_col %in% names(wide)
      ) {
        as.character(wide[[name_col]])
      } else {
        rep(NA_character_,nrow(wide))
      },
      year=rep(yy,nrow(wide)),
      co2_kt=suppressWarnings(as.numeric(wide[[yc]])),
      stringsAsFactors=FALSE
    )
  })

  long <- do.call(rbind,long_parts)
  long <- long[
    long$iso3 %in% unname(country_codes) &
    long$year>=START_YEAR &
    long$year<=END_YEAR,
    ,
    drop=FALSE
  ]

  # TOTALS BY COUNTRY should already be one row/country/year.
  # If the IPCC 2006 fallback was used, aggregate sector rows.
  if (using_sector_fallback ||
      any(duplicated(long[,c("iso3","year")]))) {

    key <- interaction(long$iso3,long$year,drop=TRUE)
    pieces <- split(long,key)

    long <- do.call(rbind,lapply(pieces,function(z) {
      vals <- z$co2_kt
      data.frame(
        iso3=z$iso3[1],
        country_edgar=z$country_edgar[1],
        year=z$year[1],
        co2_kt=if (all(!is.finite(vals))) NA_real_
               else sum(vals,na.rm=TRUE),
        stringsAsFactors=FALSE
      )
    }))
    rownames(long) <- NULL
  }

  long$Country <- names(country_codes)[
    match(long$iso3,unname(country_codes))
  ]

  long <- long[!is.na(long$Country),]

  list(
    ok=TRUE,
    error="",
    data=long,
    workbook=workbook,
    sheet=sheet,
    skip=skip
  )
}

edgar_release_results <- list()
edgar_release_audit <- data.frame()

for (i in seq_len(nrow(edgar_release_specs))) {

  sp <- edgar_release_specs[i,]
  rr <- read_edgar_country_totals(sp$url,sp$release)
  edgar_release_results[[sp$candidate_name]] <- rr

  edgar_release_audit <- rbind(
    edgar_release_audit,
    data.frame(
      Release=sp$release,
      Candidate=sp$candidate_name,
      URL=sp$url,
      Download_parse_OK=isTRUE(rr$ok),
      Workbook=ifelse(is.null(rr$workbook),NA_character_,rr$workbook),
      Sheet=ifelse(is.null(rr$sheet),NA_character_,rr$sheet),
      Header_skip=ifelse(is.null(rr$skip),NA_integer_,rr$skip),
      Error=ifelse(is.null(rr$error),"",rr$error),
      stringsAsFactors=FALSE
    )
  )
}

write.csv(
  edgar_release_audit,
  file.path(AUDIT_DIR,"edgar_release_download_parse_audit.csv"),
  row.names=FALSE
)

writeLines(
  c(
    "EDGAR parser execution note:",
    "FOSSIL_BIO is optional because TOTALS BY COUNTRY in the dedicated IEA-EDGAR CO2 workbook may already represent fossil CO2 totals.",
    "Absent optional columns are represented by character(0), never NA_character_, before data-frame indexing.",
    "Country-code and year columns remain mandatory.",
    "Per-release detected workbook schemas are saved as edgar_workbook_schema_<release>.csv."
  ),
  file.path(AUDIT_DIR,"edgar_parser_note.txt")
)

# -----------------------------
# 6.5 Build all CO2 candidates
# -----------------------------

co2_candidates <- list()

# Optional WDI candidate.
if (isTRUE(wb_co2_candidate_available)) {

  z <- wb_co2_raw[,c(
    "Country","year","co2_kt","co2_pc"
  ),drop=FALSE]

  z$lnCO2_candidate <- ifelse(
    is.finite(z$co2_kt) & z$co2_kt>0,
    log(z$co2_kt/1000),
    NA_real_
  )

  z$lnCO2_pc_candidate <- ifelse(
    is.finite(z$co2_pc) & z$co2_pc>0,
    log(z$co2_pc),
    NA_real_
  )

  co2_candidates[["World Bank WDI legacy CO2"]] <- z[,c(
    "Country","year","lnCO2_candidate","lnCO2_pc_candidate"
  )]

} else {

  writeLines(
    c(
      "World Bank WDI CO2 candidate skipped.",
      "The API did not return both EN.ATM.CO2E.KT and EN.ATM.CO2E.PC.",
      "This does not stop provenance identification because official",
      "IEA-EDGAR releases are tested independently."
    ),
    file.path(AUDIT_DIR,"wdi_co2_candidate_skipped.txt")
  )
}

# Current OWID candidate.
if (!inherits(owid_co2_raw,"error") && !is.null(owid_co2_raw)) {

  z <- owid_co2_raw[,c(
    "Country","year","co2","co2_per_capita"
  ),drop=FALSE]

  z$lnCO2_candidate <- ifelse(
    is.finite(z$co2) & z$co2>0,
    log(z$co2),
    NA_real_
  )

  z$lnCO2_pc_candidate <- ifelse(
    is.finite(z$co2_per_capita) & z$co2_per_capita>0,
    log(z$co2_per_capita),
    NA_real_
  )

  co2_candidates[["Our World in Data CO2/GHG dataset"]] <- z[,c(
    "Country","year","lnCO2_candidate","lnCO2_pc_candidate"
  )]
}

# Official EDGAR release candidates.
for (nm in names(edgar_release_results)) {

  rr <- edgar_release_results[[nm]]

  if (!isTRUE(rr$ok) || is.null(rr$data)) next

  z <- rr$data

  # Merge population so the alternative per-capita robustness uses the
  # same EDGAR numerator and an explicit World Bank population denominator.
  if (!inherits(wb_raw,"error") &&
      !is.null(wb_raw) &&
      "pop_src" %in% names(wb_raw)) {

    pop <- wb_raw[,c("Country","year","pop_src"),drop=FALSE]
    z <- merge(z,pop,by=c("Country","year"),all.x=TRUE,sort=FALSE)

  } else {
    z$pop_src <- NA_real_
  }

  z$lnCO2_candidate <- ifelse(
    is.finite(z$co2_kt) & z$co2_kt>0,
    log(z$co2_kt/1000),
    NA_real_
  )

  # kton * 1000 = metric tonnes.
  z$lnCO2_pc_candidate <- ifelse(
    is.finite(z$co2_kt) & z$co2_kt>0 &
    is.finite(z$pop_src) & z$pop_src>0,
    log((z$co2_kt*1000)/z$pop_src),
    NA_real_
  )

  co2_candidates[[nm]] <- z[,c(
    "Country","year","lnCO2_candidate","lnCO2_pc_candidate"
  )]
}

audit_co2_candidate <- function(candidate_name,candidate_df) {

  zz <- merge(
    d[,c("Country","year","lnCO2")],
    candidate_df,
    by=c("Country","year"),
    all.x=TRUE,
    sort=FALSE
  )

  ok <- is.finite(zz$lnCO2) & is.finite(zz$lnCO2_candidate)
  dif <- abs(zz$lnCO2[ok]-zz$lnCO2_candidate[ok])

  strict_n <- if (length(dif)>0L) {
    sum(dif<=SOURCE_ABS_TOL)
  } else 0L

  strict_share <- if (length(dif)>0L) {
    strict_n/length(dif)
  } else NA_real_

  data.frame(
    Candidate=candidate_name,
    matched_n=sum(ok),
    expected_n=nrow(d),
    full_coverage=sum(ok)==nrow(d),
    mean_abs_diff=if (length(dif)>0L) mean(dif) else NA_real_,
    median_abs_diff=if (length(dif)>0L)
      stats::median(dif) else NA_real_,
    p95_abs_diff=if (length(dif)>0L)
      as.numeric(stats::quantile(
        dif,0.95,names=FALSE,na.rm=TRUE,type=7
      )) else NA_real_,
    p99_abs_diff=if (length(dif)>0L)
      as.numeric(stats::quantile(
        dif,0.99,names=FALSE,na.rm=TRUE,type=7
      )) else NA_real_,
    max_abs_diff=if (length(dif)>0L) max(dif) else NA_real_,
    n_within_strict_tol=strict_n,
    share_within_strict_tol=strict_share,
    passes_strict_exact_tolerance=
      sum(ok)==nrow(d) &&
      length(dif)>0L &&
      max(dif)<=SOURCE_ABS_TOL,
    stringsAsFactors=FALSE
  )
}

if (length(co2_candidates)>0L) {

  co2_source_audit <- do.call(
    rbind,
    lapply(names(co2_candidates),function(nm)
      audit_co2_candidate(nm,co2_candidates[[nm]])
    )
  )

  rownames(co2_source_audit) <- NULL
}

write.csv(
  co2_source_audit,
  file.path(AUDIT_DIR,"co2_source_identification_audit.csv"),
  row.names=FALSE
)

# Detailed 155-row EDGAR reconciliation for reviewer/audit record.
edgar_detail <- list()

for (nm in names(co2_candidates)[
  grepl("^IEA-EDGAR",names(co2_candidates))
]) {

  zz <- merge(
    d[,c("Country","year","lnCO2")],
    co2_candidates[[nm]][,c(
      "Country","year","lnCO2_candidate"
    )],
    by=c("Country","year"),
    all.x=TRUE,
    sort=FALSE
  )

  zz$Candidate <- nm
  zz$abs_log_diff <- abs(
    zz$lnCO2-zz$lnCO2_candidate
  )

  edgar_detail[[length(edgar_detail)+1L]] <- zz
}

if (length(edgar_detail)>0L) {
  edgar_detail <- do.call(rbind,edgar_detail)
  write.csv(
    edgar_detail,
    file.path(AUDIT_DIR,"edgar_frozen_155_match_detail.csv"),
    row.names=FALSE
  )
}

# -----------------------------------------------------------------
# 6.5A Source-selection logic
# -----------------------------------------------------------------
# Keep exact-current-release identity distinct from source-family
# provenance under minor official release-vintage revisions.

strict_passing_sources <- if (nrow(co2_source_audit)>0L) {
  co2_source_audit$Candidate[
    co2_source_audit$passes_strict_exact_tolerance
  ]
} else character(0)

co2_source_exact_current_release <- FALSE
co2_source_vintage_consistent <- FALSE
co2_source_verification_level <- "Unverified"
co2_source_advantage_ratio <- NA_real_

finite_audit <- co2_source_audit[
  is.finite(co2_source_audit$mean_abs_diff),
  ,
  drop=FALSE
]

if (nrow(finite_audit)>0L) {
  finite_audit <- finite_audit[
    order(finite_audit$mean_abs_diff),
    ,
    drop=FALSE
  ]

  best_mean <- finite_audit$mean_abs_diff[1]

  if (nrow(finite_audit)>=2L &&
      is.finite(finite_audit$mean_abs_diff[2]) &&
      is.finite(best_mean) && best_mean>0) {
    co2_source_advantage_ratio <-
      finite_audit$mean_abs_diff[2]/best_mean
  } else if (nrow(finite_audit)==1L) {
    co2_source_advantage_ratio <- Inf
  }
}

if (length(strict_passing_sources)>0L) {

  candidates_pass <- co2_source_audit[
    co2_source_audit$Candidate %in% strict_passing_sources,
    ,
    drop=FALSE
  ]

  edgar_pass <- candidates_pass[
    grepl("^IEA-EDGAR",candidates_pass$Candidate),
    ,
    drop=FALSE
  ]

  if (nrow(edgar_pass)>0L) {
    best_diff <- min(edgar_pass$max_abs_diff,na.rm=TRUE)
    tied <- edgar_pass[
      abs(edgar_pass$max_abs_diff-best_diff)<1e-12,
      ,
      drop=FALSE
    ]

    if (nrow(tied)>1L &&
        any(grepl("EDGAR_2025_GHG",tied$Candidate))) {
      co2_source_selected <- tied$Candidate[
        grep("EDGAR_2025_GHG",tied$Candidate)[1]
      ]
    } else {
      co2_source_selected <- tied$Candidate[1]
    }

  } else {
    pick <- which.min(candidates_pass$max_abs_diff)
    co2_source_selected <- candidates_pass$Candidate[pick]
  }

  co2_source_verified <- TRUE
  co2_source_exact_current_release <- TRUE
  co2_source_vintage_consistent <- TRUE
  co2_source_verification_level <-
    "Exact current-release reproduction"
  co2_source_ambiguous <- length(strict_passing_sources)>1L

} else if (nrow(finite_audit)>0L) {

  best_row <- finite_audit[1,,drop=FALSE]
  co2_source_selected <- best_row$Candidate

  vintage_conditions <- c(
    grepl("^IEA-EDGAR",best_row$Candidate),
    isTRUE(best_row$full_coverage),
    best_row$matched_n==best_row$expected_n,
    is.finite(best_row$mean_abs_diff) &&
      best_row$mean_abs_diff<=SOURCE_VINTAGE_MEAN_TOL,
    is.finite(best_row$max_abs_diff) &&
      best_row$max_abs_diff<=SOURCE_VINTAGE_MAX_TOL,
    is.finite(best_row$share_within_strict_tol) &&
      best_row$share_within_strict_tol>=
        SOURCE_VINTAGE_MIN_STRICT_SHARE,
    is.finite(co2_source_advantage_ratio) &&
      co2_source_advantage_ratio>=
        SOURCE_VINTAGE_MIN_ADVANTAGE_RATIO
  )

  if (all(vintage_conditions)) {
    co2_source_verified <- TRUE
    co2_source_exact_current_release <- FALSE
    co2_source_vintage_consistent <- TRUE
    co2_source_verification_level <-
      paste(
        "Source family verified;",
        "minor official release-vintage differences"
      )
    co2_source_ambiguous <- FALSE
  } else {
    co2_source_verified <- FALSE
    co2_source_exact_current_release <- FALSE
    co2_source_vintage_consistent <- FALSE
    co2_source_verification_level <- "Unverified"
    co2_source_ambiguous <- FALSE
  }
}

passing_sources <- strict_passing_sources

selected_audit_row <- if (
  nrow(co2_source_audit)>0L &&
  is.character(co2_source_selected) &&
  length(co2_source_selected)==1L &&
  !is.na(co2_source_selected)
) {
  co2_source_audit[
    co2_source_audit$Candidate==co2_source_selected,
    ,
    drop=FALSE
  ]
} else {
  data.frame()
}

co2_source_choice <- data.frame(
  selected_source=co2_source_selected,
  verified=co2_source_verified,
  verification_level=co2_source_verification_level,
  exact_current_release_match=co2_source_exact_current_release,
  vintage_consistent_match=co2_source_vintage_consistent,
  ambiguous_multiple_exact_matches=co2_source_ambiguous,
  strict_tolerance=SOURCE_ABS_TOL,
  vintage_mean_tolerance=SOURCE_VINTAGE_MEAN_TOL,
  vintage_max_tolerance=SOURCE_VINTAGE_MAX_TOL,
  vintage_min_strict_share=SOURCE_VINTAGE_MIN_STRICT_SHARE,
  vintage_min_advantage_ratio=SOURCE_VINTAGE_MIN_ADVANTAGE_RATIO,
  observed_advantage_ratio=co2_source_advantage_ratio,
  observed_mean_abs_diff=if (nrow(selected_audit_row)==1L)
    selected_audit_row$mean_abs_diff else NA_real_,
  observed_max_abs_diff=if (nrow(selected_audit_row)==1L)
    selected_audit_row$max_abs_diff else NA_real_,
  observed_share_within_strict_tol=if (nrow(selected_audit_row)==1L)
    selected_audit_row$share_within_strict_tol else NA_real_,
  exact_passing_sources=if (length(strict_passing_sources)>0L)
    paste(strict_passing_sources,collapse="; ") else "",
  decision_rule=paste(
    "Strict exact-current-release verification uses max abs log diff <=",
    "SOURCE_ABS_TOL. If no exact candidate passes, an official",
    "IEA-EDGAR candidate may establish source-family provenance only",
    "with 155/155 coverage, mean <= SOURCE_VINTAGE_MEAN_TOL,",
    "max <= SOURCE_VINTAGE_MAX_TOL, at least",
    "SOURCE_VINTAGE_MIN_STRICT_SHARE of rows inside the original",
    "strict tolerance, and at least",
    "SOURCE_VINTAGE_MIN_ADVANTAGE_RATIO mean-distance advantage over",
    "the runner-up. Frozen main-regression data are never replaced."
  ),
  stringsAsFactors=FALSE
)

write.csv(
  co2_source_choice,
  file.path(AUDIT_DIR,"co2_source_identification_choice.csv"),
  row.names=FALSE
)

co2_vintage_reconciliation_audit <- data.frame(
  Selected_source=co2_source_selected,
  Verification_level=co2_source_verification_level,
  Verified=co2_source_verified,
  Exact_current_release_match=co2_source_exact_current_release,
  Vintage_consistent_match=co2_source_vintage_consistent,
  Mean_abs_log_diff=if (nrow(selected_audit_row)==1L)
    selected_audit_row$mean_abs_diff else NA_real_,
  Max_abs_log_diff=if (nrow(selected_audit_row)==1L)
    selected_audit_row$max_abs_diff else NA_real_,
  Share_within_strict_tolerance=if (nrow(selected_audit_row)==1L)
    selected_audit_row$share_within_strict_tol else NA_real_,
  Runner_up_mean_distance_ratio=co2_source_advantage_ratio,
  Frozen_main_outcome_replaced=FALSE,
  Interpretation=if (co2_source_exact_current_release) {
    "The current public release reproduces the frozen study series under the strict threshold."
  } else if (co2_source_vintage_consistent) {
    paste(
      "The official source family is verified, but the current public",
      "release contains minor retrospective revisions relative to the",
      "frozen study extract. Main regressions continue to use the frozen",
      "submitted outcome; the current official release is used only for",
      "source documentation, eligibility, and per-capita robustness."
    )
  } else {
    "Source lineage remains unresolved."
  },
  stringsAsFactors=FALSE
)

write.csv(
  co2_vintage_reconciliation_audit,
  file.path(AUDIT_DIR,"co2_vintage_reconciliation_audit.csv"),
  row.names=FALSE
)

co2_selected <- if (
  isTRUE(co2_source_verified) &&
  co2_source_selected %in% names(co2_candidates)
) {
  co2_candidates[[co2_source_selected]]
} else {
  data.frame(
    Country=character(0),
    year=integer(0),
    lnCO2_candidate=numeric(0),
    lnCO2_pc_candidate=numeric(0)
  )
}

# -----------------------------
# 6.6 Final data dictionary from verified lineage
# -----------------------------

if (isTRUE(co2_source_verified) &&
    grepl("^IEA-EDGAR",co2_source_selected)) {

  edgar_release <- if (
    grepl("EDGAR_2024_GHG",co2_source_selected)
  ) "EDGAR_2024_GHG" else "EDGAR_2025_GHG"
  edgar_iea_version <- if (edgar_release=="EDGAR_2024_GHG") "v3" else "v4"

  variable_dictionary[
    variable_dictionary$Variable=="lnCO2",
    c("Transformation","Source","Indicator_code","Source_URL")
  ] <- list(
    "log(IEA-EDGAR fossil CO2 kton / 1000)",
    paste0(
      "IEA-EDGAR CO2 ", edgar_iea_version, ", EDGAR Community GHG Database; ",
      if (co2_source_exact_current_release) {
        paste0(edgar_release," current release")
      } else {
        paste0(
          "frozen study extract with source family reconciled to ",
          edgar_release
        )
      },
      " (European Commission JRC / IEA)"
    ),
    paste0("IEA-EDGAR CO2 ", edgar_iea_version),
    if (edgar_release=="EDGAR_2024_GHG")
      "https://edgar.jrc.ec.europa.eu/dataset_ghg2024"
    else
      "https://edgar.jrc.ec.europa.eu/dataset_ghg2025"
  )

  variable_dictionary[
    variable_dictionary$Variable=="lnCO2_pc",
    c("Transformation","Source","Indicator_code","Source_URL")
  ] <- list(
    "log((IEA-EDGAR fossil CO2 kton x 1000) / WDI population)",
    paste0(
      "Derived robustness outcome: IEA-EDGAR CO2 ", edgar_iea_version, " (",
      edgar_release,
      ") / World Bank WDI population"
    ),
    paste0("IEA-EDGAR CO2 ", edgar_iea_version, " + SP.POP.TOTL"),
    if (edgar_release=="EDGAR_2024_GHG")
      "https://edgar.jrc.ec.europa.eu/dataset_ghg2024"
    else
      "https://edgar.jrc.ec.europa.eu/dataset_ghg2025"
  )

} else if (isTRUE(co2_source_verified) &&
           identical(
             co2_source_selected,
             "World Bank WDI legacy CO2"
           )) {

  variable_dictionary[
    variable_dictionary$Variable=="lnCO2",
    c("Transformation","Source","Indicator_code","Source_URL")
  ] <- list(
    "log(EN.ATM.CO2E.KT / 1000)",
    "World Bank WDI",
    "EN.ATM.CO2E.KT",
    "https://data.worldbank.org/indicator/EN.ATM.CO2E.KT"
  )

  variable_dictionary[
    variable_dictionary$Variable=="lnCO2_pc",
    c("Transformation","Source","Indicator_code","Source_URL")
  ] <- list(
    "log(EN.ATM.CO2E.PC)",
    "World Bank WDI",
    "EN.ATM.CO2E.PC",
    "https://data.worldbank.org/indicator/EN.ATM.CO2E.PC"
  )

} else if (isTRUE(co2_source_verified) &&
           identical(
             co2_source_selected,
             "Our World in Data CO2/GHG dataset"
           )) {

  variable_dictionary[
    variable_dictionary$Variable=="lnCO2",
    c("Transformation","Source","Indicator_code","Source_URL")
  ] <- list(
    "log(OWID co2; million tonnes)",
    "Our World in Data CO2/GHG dataset",
    "co2",
    "https://github.com/owid/co2-data"
  )

  variable_dictionary[
    variable_dictionary$Variable=="lnCO2_pc",
    c("Transformation","Source","Indicator_code","Source_URL")
  ] <- list(
    "log(OWID co2_per_capita; tonnes per person)",
    "Our World in Data CO2/GHG dataset",
    "co2_per_capita",
    "https://github.com/owid/co2-data"
  )
}

write.csv(
  variable_dictionary,
  file.path(CSV_DIR,"table_data_description.csv"),
  row.names=FALSE
)

write_latex_table(
  variable_dictionary[,c(
    "Variable","Construct","Unit_before_transform",
    "Transformation","Source","Indicator_code"
  )],
  file.path(TEX_DIR,"table_data_description.tex"),
  "Data description and measurement",
  "tab:data_description",
  digits=4,
  note=paste(
    "The CO2 lineage is verified against the frozen submitted series.",
    "Official IEA-EDGAR releases, legacy World Bank CO2 when available,",
    "and the current OWID CO2 series are compared using the complete",
    "1993-2023 five-country panel."
  )
)

# -----------------------------
# 6.7 Reconcile all frozen variables and build final source panel
# -----------------------------

if (
  !inherits(wb_raw,"error") && !is.null(wb_raw) &&
  !inherits(owid_energy_raw,"error") &&
  !is.null(owid_energy_raw) &&
  isTRUE(co2_source_verified)
) {

  wb_core <- wb_raw[,c(
    "Country","year","FD_pct_src","REM_pct_src",
    "gdp_pc","pop_src"
  ),drop=FALSE]

  en_core <- owid_energy_raw[,c(
    "Country","year","energy_per_capita"
  ),drop=FALSE]

  raw <- merge(
    wb_core,en_core,
    by=c("Country","year"),
    all=TRUE
  )

  raw <- merge(
    raw,
    co2_selected,
    by=c("Country","year"),
    all=TRUE
  )

  raw$lnCO2_src <- raw$lnCO2_candidate
  raw$lnCO2_pc <- raw$lnCO2_pc_candidate

  raw$lnGDP_src <- ifelse(
    is.finite(raw$gdp_pc) & raw$gdp_pc>0,
    log(raw$gdp_pc),
    NA_real_
  )

  raw$lnEN_src <- ifelse(
    is.finite(raw$energy_per_capita) &
    raw$energy_per_capita>0,
    log(raw$energy_per_capita),
    NA_real_
  )

  chk <- merge(
    d[,c(
      "Country","year","lnCO2","FD_pct","REM_pct","lnGDP","lnEN"
    )],
    raw[
      raw$Country %in% MAIN_COUNTRIES,
      c(
        "Country","year","lnCO2_src","FD_pct_src",
        "REM_pct_src","lnGDP_src","lnEN_src","lnCO2_pc"
      )
    ],
    by=c("Country","year"),
    all.x=TRUE
  )

  pair_map <- list(
    lnCO2=c("lnCO2","lnCO2_src"),
    FD_pct=c("FD_pct","FD_pct_src"),
    REM_pct=c("REM_pct","REM_pct_src"),
    lnGDP=c("lnGDP","lnGDP_src"),
    lnEN=c("lnEN","lnEN_src")
  )

  variable_source_name <- c(
    lnCO2=co2_source_selected,
    FD_pct="World Bank WDI",
    REM_pct="World Bank WDI",
    lnGDP="World Bank WDI",
    lnEN="Our World in Data Energy Data"
  )

  source_reconciliation <- do.call(
    rbind,
    lapply(names(pair_map),function(nm) {

      a <- chk[[pair_map[[nm]][1]]]
      b <- chk[[pair_map[[nm]][2]]]

      ok <- is.finite(a) & is.finite(b)
      dif <- abs(a[ok]-b[ok])

      strict_exact_pass <- (
        sum(ok)==nrow(d) &&
        length(dif)>0L &&
        max(dif)<=SOURCE_ABS_TOL
      )

      accepted_pass <- if (nm=="lnCO2") {
        isTRUE(co2_source_verified)
      } else {
        strict_exact_pass
      }

      verification_basis <- if (nm=="lnCO2") {
        co2_source_verification_level
      } else {
        "Strict current-source reconciliation"
      }

      data.frame(
        Variable=nm,
        Source_used=unname(variable_source_name[nm]),
        matched_n=sum(ok),
        expected_n=nrow(d),
        missing_source=sum(!is.finite(b)),
        mean_abs_diff=if (length(dif)>0L) mean(dif) else NA_real_,
        max_abs_diff=if (length(dif)>0L) max(dif) else NA_real_,
        strict_exact_pass=strict_exact_pass,
        verification_basis=verification_basis,
        pass=accepted_pass,
        stringsAsFactors=FALSE
      )
    })
  )

  write.csv(
    source_reconciliation,
    file.path(AUDIT_DIR,"source_reconciliation.csv"),
    row.names=FALSE
  )

  # Classify current-release drift without rewriting the frozen study data.
  source_reconciliation$Release_status <- vapply(
    seq_len(nrow(source_reconciliation)),
    function(ii) {
      rr <- source_reconciliation[ii,]

      if (isTRUE(rr$pass) && isTRUE(rr$strict_exact_pass)) {
        return("EXACT_CURRENT_RELEASE")
      }

      if (rr$Variable=="lnCO2" && isTRUE(co2_source_verified)) {
        return("SOURCE_FAMILY_VERIFIED_RELEASE_VINTAGE")
      }

      if (rr$missing_source>0L) {
        return("CURRENT_RELEASE_INCOMPLETE_RELATIVE_TO_FROZEN_VINTAGE")
      }

      if (rr$matched_n==rr$expected_n &&
          is.finite(rr$max_abs_diff) &&
          rr$max_abs_diff>SOURCE_ABS_TOL) {
        return("CURRENT_RELEASE_REVISION_DIFFERENCE")
      }

      "RECONCILIATION_DIAGNOSTIC"
    },
    character(1)
  )

  source_reconciliation$Frozen_value_replaced <- FALSE

  write.csv(
    source_reconciliation,
    file.path(AUDIT_DIR,"source_reconciliation.csv"),
    row.names=FALSE
  )

  source_reconciliation_audit_complete <- (
    nrow(source_reconciliation)==5L &&
    setequal(
      source_reconciliation$Variable,
      c("lnCO2","FD_pct","REM_pct","lnGDP","lnEN")
    ) &&
    all(source_reconciliation$expected_n==nrow(d)) &&
    all(nchar(source_reconciliation$Source_used)>0L) &&
    all(source_reconciliation$Frozen_value_replaced==FALSE)
  )

  source_reconciliation_strict_all_current_pass <- all(
    source_reconciliation$strict_exact_pass %in% TRUE
  )

  source_release_summary <- data.frame(
    Audit_complete=source_reconciliation_audit_complete,
    All_current_releases_strictly_reproduce_frozen_extract=
      source_reconciliation_strict_all_current_pass,
    Frozen_analytic_panel_retained=TRUE,
    Main_regressions_reestimated_on_live_source_data=FALSE,
    Interpretation=paste(
      "The frozen submitted analytic panel is the replication target.",
      "Current WDI/OWID/EDGAR releases are used to verify indicator identity,",
      "document release-vintage revisions, and audit contemporary coverage;",
      "they do not overwrite the submitted regression data."
    ),
    stringsAsFactors=FALSE
  )

  write.csv(
    source_release_summary,
    file.path(AUDIT_DIR,"source_release_reconciliation_summary.csv"),
    row.names=FALSE
  )

  writeLines(
    c(
      "Source-release reconciliation note:",
      "The study retains the frozen submitted analytic panel for all reported main regressions.",
      "Current public releases are mutable and need not reproduce a frozen study extract byte-for-byte.",
      "The audit preserves strict current-release differences in source_reconciliation.csv rather than forcing them to PASS.",
      "FD is World Bank WDI FS.AST.PRVT.GD.ZS; the current release has missing historical observations relative to the frozen study vintage.",
      "REM is World Bank WDI BX.TRF.PWKR.DT.GD.ZS.",
      "lnGDP is log GDP per capita (constant 2015 US$), World Bank WDI NY.GDP.PCAP.KD.",
      "lnEN is log OWID energy_per_capita.",
      "lnCO2 lineage is handled by the separate IEA-EDGAR provenance audit.",
      "Release differences are documentation findings, not reasons to substitute live data into the submitted regressions."
    ),
    file.path(AUDIT_DIR,"source_release_reconciliation_note.txt")
  )

  # Eligibility audit with exact missing years.
  missing_year_string <- function(year,x) {
    yy <- year[!is.finite(x)]
    if (length(yy)==0L) "None"
    else paste(sort(unique(yy)),collapse=";")
  }

  eligibility <- do.call(
    rbind,
    lapply(ALL_SAARC,function(ctry) {

      z <- raw[
        raw$Country==ctry &
        raw$year>=START_YEAR &
        raw$year<=END_YEAR,
      ]

      z <- merge(
        data.frame(year=START_YEAR:END_YEAR),
        z,
        by="year",
        all.x=TRUE,
        sort=TRUE
      )

      complete_core <- complete.cases(z[,c(
        "lnCO2_src","FD_pct_src","REM_pct_src",
        "lnGDP_src","lnEN_src"
      )])

      data.frame(
        Country=ctry,
        target_years=END_YEAR-START_YEAR+1L,
        n_CO2=sum(is.finite(z$lnCO2_src)),
        missing_years_CO2=
          missing_year_string(z$year,z$lnCO2_src),
        n_FD=sum(is.finite(z$FD_pct_src)),
        missing_years_FD=
          missing_year_string(z$year,z$FD_pct_src),
        n_REM=sum(is.finite(z$REM_pct_src)),
        missing_years_REM=
          missing_year_string(z$year,z$REM_pct_src),
        n_GDP=sum(is.finite(z$lnGDP_src)),
        missing_years_GDP=
          missing_year_string(z$year,z$lnGDP_src),
        n_EN=sum(is.finite(z$lnEN_src)),
        missing_years_EN=
          missing_year_string(z$year,z$lnEN_src),
        complete_years=sum(complete_core),
        eligible_balanced_1993_2023=all(complete_core),
        stringsAsFactors=FALSE
      )
    })
  )

  write.csv(
    eligibility,
    file.path(CSV_DIR,"table_sample_eligibility_audit.csv"),
    row.names=FALSE
  )

  objective_eligible <- eligibility$Country[
    eligibility$eligible_balanced_1993_2023
  ]

  eligibility_flag <- data.frame(
    submitted_set=paste(sort(MAIN_COUNTRIES),collapse="; "),
    objectively_eligible_set=
      paste(sort(objective_eligible),collapse="; "),
    exact_match=setequal(MAIN_COUNTRIES,objective_eligible),
    co2_source_used=co2_source_selected,
    stringsAsFactors=FALSE
  )

  write.csv(
    eligibility_flag,
    file.path(AUDIT_DIR,"sample_selection_consistency_flag.csv"),
    row.names=FALSE
  )

  eligibility_interpretation <- data.frame(
    Frozen_submitted_sample=
      paste(MAIN_COUNTRIES,collapse="; "),
    Current_release_balanced_set=
      paste(objective_eligible,collapse="; "),
    Current_release_set_matches_frozen_sample=
      setequal(MAIN_COUNTRIES,objective_eligible),
    Frozen_main_panel_complete=
      all(panel_lock$complete_core) &&
      all(panel_lock$n==(END_YEAR-START_YEAR+1L)),
    Sample_changed_in_revision=FALSE,
    Interpretation=if (
      setequal(MAIN_COUNTRIES,objective_eligible)
    ) {
      "Current-release completeness reproduces the submitted five-country set."
    } else {
      paste(
        "Current-release completeness does not reproduce the submitted",
        "five-country set because public-source vintages have changed.",
        "The revision therefore retains the frozen submitted sample,",
        "reports the exact current-release missing years transparently,",
        "and does not claim that current full-data availability alone",
        "generated the original five-country selection."
      )
    },
    stringsAsFactors=FALSE
  )

  write.csv(
    eligibility_interpretation,
    file.path(AUDIT_DIR,"sample_eligibility_interpretation.csv"),
    row.names=FALSE
  )

  # Alternative fossil-CO2-per-capita outcome.
  d_alt <- merge(
    d,
    raw[
      raw$Country %in% MAIN_COUNTRIES,
      c("Country","year","lnCO2_pc")
    ],
    by=c("Country","year"),
    all.x=TRUE
  )

  alt_co2_ready <- all(is.finite(d_alt$lnCO2_pc))

  write.csv(
    d_alt,
    file.path(REP_DIR,"data_with_alt_co2_pc.csv"),
    row.names=FALSE
  )

} else {

  reason <- c(
    "Source reconstruction could not be completed.",
    paste("CO2 source verified:",co2_source_verified),
    paste("CO2 source selected:",co2_source_selected),
    if (inherits(wb_raw,"error"))
      paste("WDI core error:",conditionMessage(wb_raw)) else "",
    if (!isTRUE(wb_co2_candidate_available))
      "WDI legacy CO2 candidate unavailable or incomplete; optional." else "",
    if (inherits(owid_energy_raw,"error"))
      paste(
        "OWID energy error:",
        conditionMessage(owid_energy_raw)
      ) else "",
    if (inherits(owid_co2_raw,"error"))
      paste(
        "OWID CO2 error:",
        conditionMessage(owid_co2_raw)
      ) else "",
    paste(
      "EDGAR release parse status:",
      paste(
        edgar_release_audit$Release,
        edgar_release_audit$Download_parse_OK,
        sep="=",
        collapse="; "
      )
    )
  )

  writeLines(
    reason,
    file.path(AUDIT_DIR,"source_reconciliation_unavailable.txt")
  )
}

# Explicit lineage note for manuscript and response letter.
writeLines(
  c(
    "CO2 source-identification rule:",
    "The frozen submitted lnCO2 series is not assigned a source by assumption.",
    "The pipeline compares the complete 1993-2023 five-country series against official IEA-EDGAR CO2 releases (EDGAR_2024_GHG and EDGAR_2025_GHG), legacy World Bank CO2 when available, and the current OWID CO2/GHG series.",
    "Strict exact-current-release verification requires all 155 observations and max absolute log-scale difference <= SOURCE_ABS_TOL.",
    "If no exact current release passes, a separate conservative official-release vintage criterion may verify the IEA-EDGAR source family without altering the frozen main-regression outcome.",
    paste("Selected source:",co2_source_selected),
    paste("Verified:",co2_source_verified),
    paste("Verification level:",co2_source_verification_level),
    paste("Exact current-release match:",co2_source_exact_current_release),
    paste("Vintage-consistent official-source match:",co2_source_vintage_consistent),
    paste("Observed runner-up mean-distance ratio:",co2_source_advantage_ratio),
    paste("Multiple exact passing sources:",co2_source_ambiguous),
    paste("Exact passing sources:",if (length(passing_sources)>0L)
          paste(passing_sources,collapse="; ") else "None"),
    "For IEA-EDGAR, annual country totals are read from the official JRC workbook in kton CO2/year and converted to million tonnes before logging.",
    "The frozen submitted lnCO2 series remains unchanged in every main regression.",
    "The per-capita robustness outcome uses the verified current official CO2 numerator divided by World Bank WDI population (SP.POP.TOTL)."
  ),
  file.path(AUDIT_DIR,"co2_source_lineage_note.txt")
)

# EDGAR citation text for later manuscript/response-letter use.
writeLines(
  c(
    "Recommended source wording if an IEA-EDGAR candidate is verified:",
    "IEA-EDGAR CO2, a component of the EDGAR Community GHG Database, European Commission Joint Research Centre (JRC) and International Energy Agency (IEA), as modified by JRC.",
    "If verification_level indicates release-vintage differences, state that the analysis uses the frozen study extract and that its source family was reconciled against the current official EDGAR release; do not claim exact current-release identity.",
    "Dataset page (2024 release): https://edgar.jrc.ec.europa.eu/dataset_ghg2024",
    "Dataset page (2025 release): https://edgar.jrc.ec.europa.eu/dataset_ghg2025",
    "Do not insert this wording into the manuscript unless co2_source_verified == TRUE."
  ),
  file.path(AUDIT_DIR,"edgar_citation_note.txt")
)


# ============================================================
# 7. DESCRIPTIVE STATISTICS, VIF, AND CROSS-SECTION DEPENDENCE
# ============================================================

skewness_manual <- function(x) {
  x <- x[is.finite(x)]
  s <- sd(x)
  if (length(x)<3 || !is.finite(s) || s==0) return(NA_real_)
  mean(((x-mean(x))/s)^3)
}

kurtosis_manual <- function(x) {
  x <- x[is.finite(x)]
  s <- sd(x)
  if (length(x)<4 || !is.finite(s) || s==0) return(NA_real_)
  mean(((x-mean(x))/s)^4)
}

jb_manual <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  sk <- skewness_manual(x)
  ku <- kurtosis_manual(x)
  stat <- n/6 * (sk^2 + ((ku-3)^2)/4)
  p <- pchisq(stat, df=2, lower.tail=FALSE)
  c(stat=stat,p=p)
}

desc_vars <- c("lnCO2","FD_pct","REM_pct","INT_centered","lnGDP","lnEN")
tab_desc <- do.call(rbind, lapply(desc_vars, function(v) {
  x <- d[[v]]
  jb <- jb_manual(x)
  data.frame(
    Variable=v, N=sum(is.finite(x)), Mean=mean(x), Median=median(x),
    Std_Dev=sd(x), Min=min(x), Max=max(x),
    Skewness=skewness_manual(x), Kurtosis=kurtosis_manual(x),
    Jarque_Bera=jb["stat"], JB_p_value=jb["p"], Sig=sig_star(jb["p"])
  )
}))
write.csv(tab_desc, file.path(CSV_DIR, "table_descriptive_statistics.csv"), row.names=FALSE)

# VIF helper from OLS auxiliary regressions.
vif_manual <- function(df, vars) {
  out <- sapply(vars, function(v) {
    rhs <- setdiff(vars, v)
    fit <- lm(reformulate(rhs, response=v), data=df)
    r2 <- summary(fit)$r.squared
    1/(1-r2)
  })
  data.frame(Variable=names(out), VIF=as.numeric(out))
}

vif_raw <- vif_manual(d, c("FD_pct","REM_pct","INT_raw","lnGDP","lnEN"))
vif_raw$Specification <- "Raw interaction"
vif_grand <- vif_manual(d, c("FD_c","REM_c","INT_centered","lnGDP","lnEN"))
vif_grand$Specification <- "Grand-mean centered interaction"
vif_within <- vif_manual(d, c("FD_wc","REM_wc","INT_within","lnGDP","lnEN"))
vif_within$Specification <- "Within-country centered interaction"
tab_vif <- rbind(vif_raw, vif_grand, vif_within)
tab_vif <- tab_vif[, c("Specification","Variable","VIF")]
write.csv(tab_vif, file.path(CSV_DIR, "table_vif.csv"), row.names=FALSE)

# Explicit reviewer clarification: centering only addresses non-essential
# multicollinearity generated by the product term; it does not remove
# structural correlation among regressors.
writeLines(
  "Mean-centering is used to reduce non-essential multicollinearity associated with the interaction construction. It is not interpreted as a remedy for structural correlation among the underlying regressors.",
  file.path(AUDIT_DIR, "centering_interpretation_note.txt")
)

# BP-LM variable-level cross-sectional dependence.
bp_lm_manual <- function(data, var) {
  tmp <- reshape(data[, c("Country","year",var)],
                 idvar="year", timevar="Country", direction="wide")
  X <- as.matrix(tmp[, setdiff(names(tmp),"year"), drop=FALSE])
  R <- cor(X, use="pairwise.complete.obs")
  N <- ncol(X)
  Tbar <- nrow(X)
  val <- Tbar * sum(R[upper.tri(R)]^2)
  df <- N*(N-1)/2
  p <- pchisq(val, df=df, lower.tail=FALSE)
  data.frame(Variable=var,N=N,T=Tbar,BP_LM=val,df=df,p_value=p,Sig=sig_star(p))
}
tab_bp <- do.call(rbind, lapply(desc_vars, function(v) bp_lm_manual(d,v)))
write.csv(tab_bp, file.path(CSV_DIR, "table_bp_lm.csv"), row.names=FALSE)

# ============================================================
# 8. CIPS FINAL CHECKED:
#    COMMON-SAMPLE LAG SELECTION + LAG-ZERO-SAFE VERIFICATION
# ============================================================

# plm::cipstest() currently does not support lags = 0. Therefore:
#   * manual CADF/CIPS is estimated for p = 0,1,2;
#   * AIC/BIC comparisons use the same effective sample;
#   * plm::cipstest() is an independent verification ONLY for p >= 1;
#   * if BIC selects p = 0, the primary decision uses the manual CIPS
#     statistic and the published Pesaran critical-value rule used in
#     the submitted manuscript;
#   * no artificial p-value is fabricated for the zero-lag branch.

MAX_CIPS_LAG <- max(CIPS_LAGS)

cadf_one <- function(Y,j,p=0L,trend=TRUE,common_start=NULL) {
  y <- Y[,j]
  ybar <- rowMeans(Y,na.rm=TRUE)
  dy <- c(NA,diff(y))
  dybar <- c(NA,diff(ybar))

  Tn <- length(y)
  start_idx <- if (is.null(common_start)) p+2L else common_start
  idx <- seq.int(from=start_idx,to=Tn)

  if (length(idx)<8L) {
    return(list(
      t=NA_real_,AIC=NA_real_,BIC=NA_real_,n=length(idx)
    ))
  }

  dat <- data.frame(
    dep=dy[idx],
    ylag=y[idx-1L],
    ybar_lag=ybar[idx-1L],
    dybar0=dybar[idx],
    trend=idx
  )

  if (p>0L) {
    for (L in seq_len(p)) {
      dat[[paste0("dy_l",L)]] <- dy[idx-L]
      dat[[paste0("dybar_l",L)]] <- dybar[idx-L]
    }
  }

  dat <- dat[complete.cases(dat),]

  if (nrow(dat)<8L) {
    return(list(
      t=NA_real_,AIC=NA_real_,BIC=NA_real_,n=nrow(dat)
    ))
  }

  rhs <- c("ylag","ybar_lag","dybar0")
  if (p>0L) {
    rhs <- c(
      rhs,
      paste0("dy_l",1:p),
      paste0("dybar_l",1:p)
    )
  }
  if (trend) rhs <- c(rhs,"trend")

  fit <- lm(reformulate(rhs,response="dep"),data=dat)
  ct <- summary(fit)$coefficients

  tstat <- if ("ylag" %in% rownames(ct)) {
    ct["ylag","t value"]
  } else NA_real_

  list(
    t=tstat,
    AIC=AIC(fit),
    BIC=BIC(fit),
    n=nobs(fit)
  )
}

cips_manual <- function(
  data,var,p=0L,first_difference=FALSE,
  trend=TRUE,common_sample=TRUE
) {
  tmp <- reshape(
    data[,c("Country","year",var)],
    idvar="year",
    timevar="Country",
    direction="wide"
  )
  tmp <- tmp[order(tmp$year),]

  Y <- as.matrix(
    tmp[,setdiff(names(tmp),"year"),drop=FALSE]
  )
  storage.mode(Y) <- "double"

  if (first_difference) {
    Y <- apply(Y,2,diff)
    if (is.null(dim(Y))) Y <- matrix(Y,ncol=1)
  }

  common_start <- if (common_sample) {
    MAX_CIPS_LAG+2L
  } else NULL

  units <- colnames(Y)

  details <- lapply(
    seq_len(ncol(Y)),
    function(j)
      cadf_one(
        Y,j,p=p,trend=trend,
        common_start=common_start
      )
  )

  ts <- vapply(details,function(z) z$t,numeric(1))
  aic <- vapply(details,function(z) z$AIC,numeric(1))
  bic <- vapply(details,function(z) z$BIC,numeric(1))
  nn <- vapply(details,function(z) z$n,numeric(1))

  data.frame(
    Variable=var,
    Difference=ifelse(first_difference,1L,0L),
    Lag=p,
    Manual_CIPS=mean(ts,na.rm=TRUE),
    mean_AIC=mean(aic,na.rm=TRUE),
    mean_BIC=mean(bic,na.rm=TRUE),
    min_country_n=min(nn,na.rm=TRUE),
    max_country_n=max(nn,na.rm=TRUE),
    common_sample=common_sample,
    Country_t_stats=paste(
      units,round(ts,4),sep=":",collapse="; "
    ),
    stringsAsFactors=FALSE
  )
}

run_plm_cips <- function(
  data,var,p=0L,first_difference=FALSE,trend=TRUE
) {
  if (as.integer(p)==0L) {
    return(data.frame(
      PLM_supported=FALSE,
      PLM_CIPS=NA_real_,
      PLM_p_value=NA_real_,
      PLM_method="",
      PLM_error=paste(
        "Not run by design:",
        "plm::cipstest does not support lags = 0."
      ),
      stringsAsFactors=FALSE
    ))
  }

  pp <- pdata.frame(data,index=c("Country","year"))
  x <- pp[[var]]
  if (first_difference) x <- diff(x)

  out <- tryCatch(
    plm::cipstest(
      x,
      lags=as.integer(p),
      type=ifelse(trend,"trend","drift"),
      model="cmg",
      truncated=FALSE
    ),
    error=function(e)e
  )

  if (inherits(out,"error")) {
    return(data.frame(
      PLM_supported=TRUE,
      PLM_CIPS=NA_real_,
      PLM_p_value=NA_real_,
      PLM_method="",
      PLM_error=conditionMessage(out),
      stringsAsFactors=FALSE
    ))
  }

  data.frame(
    PLM_supported=TRUE,
    PLM_CIPS=unname(as.numeric(out$statistic)[1]),
    PLM_p_value=as.numeric(out$p.value)[1],
    PLM_method=as.character(out$method)[1],
    PLM_error="",
    stringsAsFactors=FALSE
  )
}

# Critical-value rule retained specifically for the zero-lag branch and
# as a transparent sensitivity display for all manual CIPS estimates.
legacy_cips_star <- function(stat,first_difference=FALSE) {
  if (!is.finite(stat)) return("")

  if (first_difference) {
    if (stat <= -2.45) return("***")
    if (stat <= -2.25) return("**")
  } else {
    if (stat <= -2.99) return("***")
    if (stat <= -2.76) return("**")
  }
  ""
}

cips_vars <- c(
  "lnCO2","FD_pct","REM_pct",
  "INT_centered","lnGDP","lnEN"
)

tab_cips_sens <- do.call(
  rbind,
  lapply(cips_vars,function(v) {
    do.call(
      rbind,
      lapply(CIPS_LAGS,function(p) {
        do.call(
          rbind,
          lapply(c(FALSE,TRUE),function(diff_flag) {

            mm <- cips_manual(
              d,v,p,
              first_difference=diff_flag,
              trend=!diff_flag,
              common_sample=TRUE
            )

            vv <- if (isTRUE(RUN_CIPS_PLM_DIAGNOSTIC)) {
              suppressWarnings(
                run_plm_cips(
                  d,v,p,
                  first_difference=diff_flag,
                  trend=!diff_flag
                )
              )
            } else {
              data.frame(
                PLM_supported=FALSE,
                PLM_CIPS=NA_real_,
                PLM_p_value=NA_real_,
                PLM_method="",
                PLM_error="Diagnostic disabled in EXECUTION FIX 10; manual/BIC CIPS is the locked analysis.",
                stringsAsFactors=FALSE
              )
            }

            cbind(mm,vv)
          })
        )
      })
    )
  })
)

tab_cips_sens$PLM_sig <- sig_star(
  tab_cips_sens$PLM_p_value
)

tab_cips_sens$Manual_critical_sig <- mapply(
  function(stat,diff_flag)
    legacy_cips_star(
      stat,first_difference=(diff_flag==1L)
    ),
  tab_cips_sens$Manual_CIPS,
  tab_cips_sens$Difference
)

write.csv(
  tab_cips_sens,
  file.path(CSV_DIR,"table_cips_lag_sensitivity.csv"),
  row.names=FALSE
)

# BIC-selected lag for each variable and level/difference state.
cips_bic_choice <- do.call(
  rbind,
  lapply(
    split(
      tab_cips_sens,
      interaction(
        tab_cips_sens$Variable,
        tab_cips_sens$Difference,
        drop=TRUE
      )
    ),
    function(z) {
      zz <- z[is.finite(z$mean_BIC),]
      if (nrow(zz)==0L) return(z[1,,drop=FALSE])
      zz[which.min(zz$mean_BIC),,drop=FALSE]
    }
  )
)
rownames(cips_bic_choice) <- NULL

write.csv(
  cips_bic_choice,
  file.path(CSV_DIR,"table_cips_bic_selected.csv"),
  row.names=FALSE
)

# Country-level IC audit, still on the common sample.
country_ic <- list()

for (v in cips_vars) {
  for (diff_flag in c(FALSE,TRUE)) {

    tmp <- reshape(
      d[,c("Country","year",v)],
      idvar="year",
      timevar="Country",
      direction="wide"
    )
    tmp <- tmp[order(tmp$year),]

    Y <- as.matrix(
      tmp[,setdiff(names(tmp),"year"),drop=FALSE]
    )
    storage.mode(Y) <- "double"

    if (diff_flag) Y <- apply(Y,2,diff)
    if (is.null(dim(Y))) Y <- matrix(Y,ncol=1)

    for (j in seq_len(ncol(Y))) {

      cand <- do.call(
        rbind,
        lapply(CIPS_LAGS,function(p) {
          z <- cadf_one(
            Y,j,p=p,trend=!diff_flag,
            common_start=MAX_CIPS_LAG+2L
          )

          data.frame(
            Variable=v,
            Difference=as.integer(diff_flag),
            Country=colnames(Y)[j],
            Lag=p,
            AIC=z$AIC,
            BIC=z$BIC,
            n=z$n
          )
        })
      )

      country_ic[[length(country_ic)+1L]] <- cand
    }
  }
}

country_ic <- do.call(rbind,country_ic)

country_ic$AIC_selected <- ave(
  country_ic$AIC,
  country_ic$Variable,
  country_ic$Difference,
  country_ic$Country,
  FUN=function(x) {
    if (all(!is.finite(x))) rep(FALSE,length(x))
    else x==min(x[is.finite(x)])
  }
)

country_ic$BIC_selected <- ave(
  country_ic$BIC,
  country_ic$Variable,
  country_ic$Difference,
  country_ic$Country,
  FUN=function(x) {
    if (all(!is.finite(x))) rep(FALSE,length(x))
    else x==min(x[is.finite(x)])
  }
)

write.csv(
  country_ic,
  file.path(
    CSV_DIR,
    "cips_country_information_criterion_audit.csv"
  ),
  row.names=FALSE
)

primary_eval <- function(
  data,var,selected_lag,first_difference=FALSE
) {
  if (!is.finite(selected_lag)) {
    return(data.frame(
      Lag=NA_integer_,
      Statistic=NA_real_,
      Sig="",
      Stationary=FALSE,
      PLM_p_value=NA_real_,
      Decision_basis="Unavailable",
      stringsAsFactors=FALSE
    ))
  }

  p <- as.integer(selected_lag)

  # Report the selected manual statistic on the largest usable sample.
  mm <- cips_manual(
    data,var,p,
    first_difference=first_difference,
    trend=!first_difference,
    common_sample=FALSE
  )

  st <- if (nrow(mm)==1L) mm$Manual_CIPS else NA_real_
  sg <- legacy_cips_star(
    st,first_difference=first_difference
  )

  # plm cross-check is non-mandatory and disabled in the final
  # publication freeze because N=5 can make the package diagnostic
  # drop every cross-sectional unit. The locked manual/BIC analysis
  # is unaffected.
  pv <- NA_real_
  if (p>0L && isTRUE(RUN_CIPS_PLM_DIAGNOSTIC)) {
    vv <- suppressWarnings(
      run_plm_cips(
        data,var,p,
        first_difference=first_difference,
        trend=!first_difference
      )
    )
    if ("PLM_p_value" %in% names(vv)) pv <- vv$PLM_p_value[1]
  }

  data.frame(
    Lag=p,
    Statistic=st,
    Sig=sg,
    Stationary=nchar(sg)>0L,
    PLM_p_value=pv,
    Decision_basis=paste(
      "Common-sample BIC lag selection;",
      "manual full-usable-sample CIPS reporting"
    ),
    stringsAsFactors=FALSE
  )
}

tab_cips_primary <- do.call(
  rbind,
  lapply(cips_vars,function(v) {

    lev_sel <- subset(
      cips_bic_choice,
      Variable==v & Difference==0
    )
    dif_sel <- subset(
      cips_bic_choice,
      Variable==v & Difference==1
    )

    lev_lag <- if (nrow(lev_sel)==1L) lev_sel$Lag[1] else NA_real_
    dif_lag <- if (nrow(dif_sel)==1L) dif_sel$Lag[1] else NA_real_

    lev <- primary_eval(
      d,v,lev_lag,first_difference=FALSE
    )
    dif <- primary_eval(
      d,v,dif_lag,first_difference=TRUE
    )

    decision <- if (isTRUE(lev$Stationary)) {
      "I(0)"
    } else if (isTRUE(dif$Stationary)) {
      "I(1)"
    } else {
      "Inconclusive"
    }

    data.frame(
      Variable=v,
      Level_lag=lev$Lag,
      Level_CIPS=lev$Statistic,
      Level_sig=lev$Sig,
      Level_plm_p=lev$PLM_p_value,
      FirstDiff_lag=dif$Lag,
      FirstDiff_CIPS=dif$Statistic,
      FirstDiff_sig=dif$Sig,
      FirstDiff_plm_p=dif$PLM_p_value,
      Decision=decision,
      Lag_selection_basis="Common-sample BIC over p=0,1,2",
      Reporting_basis="Manual full-usable-sample CIPS at selected lag",
      stringsAsFactors=FALSE
    )
  })
)

write.csv(
  tab_cips_primary,
  file.path(CSV_DIR,"table_cips_primary_bic.csv"),
  row.names=FALSE
)

manual_cips_pass <- all(
  is.finite(tab_cips_sens$Manual_CIPS)
)

selected_cips_output_pass <- (
  nrow(tab_cips_primary)==length(cips_vars) &&
  all(is.finite(tab_cips_primary$Level_CIPS)) &&
  all(is.finite(tab_cips_primary$FirstDiff_CIPS))
)

positive_rows <- tab_cips_sens$Lag>0
plm_positive_lag_pass <- if (isTRUE(RUN_CIPS_PLM_DIAGNOSTIC)) {
  all(
    is.finite(tab_cips_sens$PLM_CIPS[positive_rows]) &
    is.finite(tab_cips_sens$PLM_p_value[positive_rows])
  )
} else {
  NA
}

# Mandatory CIPS verification is the manual/BIC branch.
# plm is kept as an explicitly non-mandatory diagnostic.
cips_verification_pass <- isTRUE(
  manual_cips_pass && selected_cips_output_pass
)

write.csv(
  data.frame(
    Check=c(
      "Manual CIPS finite for all lag candidates",
      "BIC-selected full-sample CIPS outputs complete",
      "plm positive-lag cross-check (non-mandatory; disabled in final freeze)",
      "Lag-zero exemption documented",
      "Overall mandatory CIPS verification"
    ),
    Pass=c(
      manual_cips_pass,
      selected_cips_output_pass,
      plm_positive_lag_pass,
      TRUE,
      cips_verification_pass
    ),
    Required=c(
      TRUE,TRUE,FALSE,FALSE,TRUE
    ),
    stringsAsFactors=FALSE
  ),
  file.path(AUDIT_DIR,"cips_verification_audit.csv"),
  row.names=FALSE
)

writeLines(
  c(
    "CIPS FINAL CHECKED note:",
    "Manual CADF/CIPS is estimated for lags 0,1,2; BIC comparisons use a common effective sample.",
    "plm::cipstest(model='cmg') is not run in the final publication freeze because the N=5 panel can cause every unit to be dropped for insufficient degrees of freedom; the locked manual/BIC CIPS branch is unchanged.",
    "After BIC selects the lag, the manual CIPS statistic is re-estimated on the largest usable sample and evaluated with the published Pesaran critical-value convention used in the submitted manuscript.",
    "The disabled plm diagnostic does not determine audit PASS/FAIL and is not reported as evidence.",
    "No p-value is fabricated for the lag-zero branch.",
    "With N=5, all CIPS classifications remain diagnostic and are discussed cautiously."
  ),
  file.path(AUDIT_DIR,"cips_smallN_note.txt")
)

# ============================================================
# 9. WESTERLUND BOOTSTRAP COINTEGRATION — v6.1 EVIDENCE GATE
# ============================================================

westerlund_result <- NULL
westerlund_compact <- data.frame()

group_support <- NA
panel_support <- NA
strong_cointegration_support <- NA
partial_cointegration_support <- NA
cointegration_evidence_level <- "Unavailable"
cointegration_supported <- NA

if (HAS_WESTERLUND) {
  # Primary cointegration set excludes lnGDP if it is classified I(0);
  # the test focuses on variables behaving as I(1) under the primary
  # unit-root diagnostics. CS-ARDL itself may still include I(0) controls.
  westerlund_result <- tryCatch(
    Westerlund::westerlund_test(
      data=d,
      yvar="lnCO2",
      xvars=c("FD_c","REM_c","INT_centered","lnEN"),
      idvar="Country",
      timevar="year",
      constant=TRUE,
      trend=FALSE,
      lags=WESTERLUND_LAG_RANGE,
      leads=WESTERLUND_LEADS,
      westerlund=FALSE,
      aic=WESTERLUND_USE_AIC,
      bootstrap=WESTERLUND_BOOT,
      indiv.ecm=TRUE,
      lrwindow=2,
      verbose=FALSE
    ),
    error=function(e)e
  )

  if (!inherits(westerlund_result,"error")) {
    safe_capture(
      print(westerlund_result),
      file.path(SUM_DIR,"westerlund_bootstrap_summary.txt")
    )

    # ----------------------------------------------------------
    # EXECUTION FIX 4:
    # Westerlund package releases have used both upper/lower-case
    # names and slightly different list layouts. Avoid direct
    # indexing such as ts["gt"], which can return length zero.
    # ----------------------------------------------------------

    normalize_w_name <- function(x) {
      gsub("[^a-z0-9]","",tolower(as.character(x)))
    }

    scalar_num <- function(x) {
      if (is.null(x) || length(x)==0L) return(NA_real_)
      y <- suppressWarnings(as.numeric(unlist(x,recursive=TRUE,use.names=FALSE)))
      y <- y[is.finite(y)]
      if (length(y)==0L) NA_real_ else y[1]
    }

    get_named_numeric <- function(x,target,contains=FALSE) {
      if (is.null(x)) return(NA_real_)

      ux <- unlist(x,recursive=TRUE,use.names=TRUE)
      if (length(ux)==0L) return(NA_real_)

      nms <- names(ux)
      if (is.null(nms)) return(NA_real_)

      nn <- normalize_w_name(nms)
      tt <- normalize_w_name(target)

      idx <- if (contains) {
        grep(tt,nn,fixed=TRUE)
      } else {
        which(nn==tt)
      }

      if (length(idx)==0L) return(NA_real_)

      vals <- suppressWarnings(as.numeric(ux[idx]))
      vals <- vals[is.finite(vals)]
      if (length(vals)==0L) NA_real_ else vals[1]
    }

    # Keep an audit of the exact object structure returned by the
    # installed package version. This is useful for reproducibility.
    westerlund_structure_audit <- c(
      paste("class:",paste(class(westerlund_result),collapse="; ")),
      paste("top-level names:",
            paste(names(westerlund_result),collapse="; ")),
      paste("test_stats names:",
            paste(names(westerlund_result$test_stats),collapse="; ")),
      paste("boot_pvals names:",
            paste(names(westerlund_result$boot_pvals),collapse="; "))
    )
    writeLines(
      westerlund_structure_audit,
      file.path(AUDIT_DIR,"westerlund_object_structure.txt")
    )

    # First preference: the package's own summary table.
    wsum <- tryCatch(
      summary(westerlund_result),
      error=function(e)e
    )

    stats_table <- NULL
    if (!inherits(wsum,"error") &&
        !is.null(wsum$stats_table) &&
        is.data.frame(wsum$stats_table) &&
        nrow(wsum$stats_table)>=4L) {
      stats_table <- wsum$stats_table
    }

    extract_summary_row <- function(stat_label,col_candidates) {
      if (is.null(stats_table)) return(NA_real_)

      stat_col <- names(stats_table)[
        normalize_w_name(names(stats_table))=="statistic"
      ]
      if (length(stat_col)==0L) return(NA_real_)

      stat_norm <- normalize_w_name(stats_table[[stat_col[1]]])
      target_norm <- normalize_w_name(stat_label)
      rr <- which(stat_norm==target_norm)
      if (length(rr)==0L) return(NA_real_)

      for (cc in col_candidates) {
        hit <- names(stats_table)[
          normalize_w_name(names(stats_table))==normalize_w_name(cc)
        ]
        if (length(hit)>0L) {
          val <- suppressWarnings(as.numeric(stats_table[[hit[1]]][rr[1]]))
          if (length(val)==1L && is.finite(val)) return(val)
        }
      }
      NA_real_
    }

    # Raw-object fallback handles both:
    #   gt / ga / pt / pa
    # and
    #   Gt / Ga / Pt / Pa
    # as well as boot p-value names such as Gt or gt_pvalboot.
    ts <- westerlund_result$test_stats
    bp <- westerlund_result$boot_pvals

    raw_stat <- function(code) {
      val <- extract_summary_row(code,c("Value","Raw","Statistic_value"))
      if (is.finite(val)) return(val)
      get_named_numeric(ts,code,contains=FALSE)
    }

    z_stat <- function(code) {
      val <- extract_summary_row(code,c("Z_score","Z","Zscore"))
      if (is.finite(val)) return(val)

      candidates <- c(
        paste0(code,"_z"),
        paste0(code,"z")
      )
      for (cc in candidates) {
        vv <- get_named_numeric(ts,cc,contains=FALSE)
        if (is.finite(vv)) return(vv)
      }
      NA_real_
    }

    asym_p <- function(code) {
      val <- extract_summary_row(
        code,
        c("P_val_asymp","Asymptotic_p","P_asymp","Pvalue")
      )
      if (is.finite(val)) return(val)

      candidates <- c(
        paste0(code,"_pval"),
        paste0(code,"pval"),
        paste0(code,"_p"),
        paste0(code,"p")
      )
      for (cc in candidates) {
        vv <- get_named_numeric(ts,cc,contains=FALSE)
        if (is.finite(vv)) return(vv)
      }
      NA_real_
    }

    boot_p <- function(code) {
      val <- extract_summary_row(
        code,
        c("P_val_boot","Bootstrap_p","P_boot","Pval_boot")
      )
      if (is.finite(val)) return(val)

      # Exact possibilities first.
      candidates <- c(
        paste0(code,"_pvalboot"),
        paste0(code,"pvalboot"),
        paste0(code,"_boot"),
        paste0(code,"boot"),
        code
      )
      for (cc in candidates) {
        vv <- get_named_numeric(bp,cc,contains=FALSE)
        if (is.finite(vv)) return(vv)
      }

      # Last fallback: package versions may use longer names that
      # merely contain the statistic code.
      vv <- get_named_numeric(bp,code,contains=TRUE)
      if (is.finite(vv)) return(vv)

      NA_real_
    }

    stat_codes <- c("Gt","Ga","Pt","Pa")

    westerlund_compact <- data.frame(
      Statistic=c("G_t","G_a","P_t","P_a"),
      Family=c("Group","Group","Panel","Panel"),
      Raw=vapply(stat_codes,raw_stat,numeric(1)),
      Z=vapply(stat_codes,z_stat,numeric(1)),
      Asymptotic_p=vapply(stat_codes,asym_p,numeric(1)),
      Bootstrap_p=vapply(stat_codes,boot_p,numeric(1)),
      stringsAsFactors=FALSE
    )

    # Fail clearly if the installed package returned an unexpected
    # structure that cannot be parsed. Do not construct a malformed
    # 4-row table with zero-length components.
    westerlund_parse_ok <- (
      nrow(westerlund_compact)==4L &&
      all(is.finite(westerlund_compact$Raw)) &&
      all(is.finite(westerlund_compact$Bootstrap_p))
    )

    write.csv(
      data.frame(
        Statistic=westerlund_compact$Statistic,
        Raw_finite=is.finite(westerlund_compact$Raw),
        Z_finite=is.finite(westerlund_compact$Z),
        Asymptotic_p_finite=is.finite(westerlund_compact$Asymptotic_p),
        Bootstrap_p_finite=is.finite(westerlund_compact$Bootstrap_p),
        stringsAsFactors=FALSE
      ),
      file.path(AUDIT_DIR,"westerlund_parse_audit.csv"),
      row.names=FALSE
    )

    if (!isTRUE(westerlund_parse_ok)) {
      stop(
        paste(
          "Westerlund test ran, but its returned object could not be",
          "parsed into four finite raw statistics and bootstrap p-values.",
          "Inspect audits/westerlund_object_structure.txt and",
          "audits/westerlund_parse_audit.csv."
        )
      )
    }
    westerlund_compact$Bootstrap_sig <- sig_star(
      westerlund_compact$Bootstrap_p
    )
    write.csv(
      westerlund_compact,
      file.path(CSV_DIR,"table_westerlund_cointegration.csv"),
      row.names=FALSE
    )

    group_p <- westerlund_compact$Bootstrap_p[
      westerlund_compact$Family=="Group"
    ]
    panel_p <- westerlund_compact$Bootstrap_p[
      westerlund_compact$Family=="Panel"
    ]

    group_support <- any(group_p < 0.05,na.rm=TRUE)
    panel_support <- any(panel_p < 0.05,na.rm=TRUE)

    strong_cointegration_support <- isTRUE(group_support) &&
      isTRUE(panel_support)
    partial_cointegration_support <- xor(
      isTRUE(group_support),isTRUE(panel_support)
    )

    cointegration_evidence_level <- if (
      isTRUE(strong_cointegration_support)
    ) {
      "Strong"
    } else if (isTRUE(partial_cointegration_support)) {
      "Partial"
    } else {
      "No support at 5%"
    }

    # v6.1 long-run gate: full substantive long-run interpretation is
    # unlocked only when both the group and panel families provide
    # bootstrap evidence. One isolated rejection is treated as mixed
    # evidence, not as confirmation.
    cointegration_supported <- strong_cointegration_support

    if (!is.null(westerlund_result$unit_data)) {
      write.csv(
        westerlund_result$unit_data,
        file.path(CSV_DIR,"westerlund_country_ecm_details.csv"),
        row.names=FALSE
      )
    }
  } else {
    writeLines(
      conditionMessage(westerlund_result),
      file.path(AUDIT_DIR,"westerlund_error.txt")
    )
  }
} else {
  writeLines(
    "Package Westerlund is unavailable.",
    file.path(AUDIT_DIR,"westerlund_unavailable.txt")
  )
}

cointegration_gate <- data.frame(
  bootstrap_replications=WESTERLUND_BOOT,
  lag_range=paste(WESTERLUND_LAG_RANGE,collapse=":"),
  lag_selector=ifelse(WESTERLUND_USE_AIC,"AIC","BIC"),
  group_family_support_5pct=group_support,
  panel_family_support_5pct=panel_support,
  evidence_level=cointegration_evidence_level,
  strong_cointegration_support=strong_cointegration_support,
  partial_cointegration_support=partial_cointegration_support,
  long_run_interpretation_allowed=isTRUE(strong_cointegration_support),
  stringsAsFactors=FALSE
)
write.csv(
  cointegration_gate,
  file.path(AUDIT_DIR,"cointegration_gate.csv"),
  row.names=FALSE
)

# ============================================================
# 10. MAIN MODELS: CANONICAL CCE-MG + BENCHMARKS
# ============================================================

pdata <- pdata.frame(d,index=c("Country","year"))
main_formula <- lnCO2 ~ FD_c + REM_c + INT_centered + lnGDP + lnEN
within_formula <- lnCO2 ~ FD_wc + REM_wc + INT_within + lnGDP + lnEN

standardize_coef_table <- function(ct, model_name) {
  if (is.null(ct) || inherits(ct,"error")) return(NULL)
  ct <- as.matrix(ct)
  if (nrow(ct)==0L) return(NULL)
  rn <- rownames(ct)
  if (is.null(rn)) rn <- paste0("term_",seq_len(nrow(ct)))
  cn <- colnames(ct)

  pick <- function(patterns, default=NA_integer_) {
    for (p in patterns) {
      k <- grep(p,cn,ignore.case=TRUE)
      if (length(k)>0) return(k[1])
    }
    default
  }

  ie <- pick(c("^Estimate$","Coef","Coefficient"),1)
  is <- pick(c("Std","Error","SE","S\\.E"),ifelse(ncol(ct)>=2,2,NA))
  it <- pick(c("t-value","z-value","stat","Statistic"),ifelse(ncol(ct)>=3,3,NA))
  ip <- pick(c("Pr","p-value","p_value","P>"),ifelse(ncol(ct)>=4,4,NA))

  out <- data.frame(
    Model=model_name,term=rn,
    Estimate=safe_num(ct[,ie]),
    Std_Error=if (is.na(is)) NA_real_ else safe_num(ct[,is]),
    Statistic=if (is.na(it)) NA_real_ else safe_num(ct[,it]),
    p_value=if (is.na(ip)) NA_real_ else safe_num(ct[,ip]),
    stringsAsFactors=FALSE
  )
  if (all(is.na(out$Statistic)) && any(is.finite(out$Std_Error))) {
    out$Statistic <- out$Estimate/out$Std_Error
  }
  if (all(is.na(out$p_value)) && any(is.finite(out$Statistic))) {
    out$p_value <- 2*pnorm(abs(out$Statistic),lower.tail=FALSE)
  }
  out$Sig <- sig_star(out$p_value)
  out
}

extract_pcce <- function(model,name) {
  if (inherits(model,"error") || is.null(model)) return(NULL)

  sm <- tryCatch(summary(model),error=function(e) NULL)

  # Prefer an actual inference table. summary.pcce commonly stores this
  # as CoefTable. Do not use a bare coefficient vector as if it contained
  # standard errors, statistics, and p-values.
  if (!is.null(sm)) {
    for (nm in c("CoefTable","coefTable","coeftable","coefficients")) {
      obj <- sm[[nm]]
      if (!is.null(obj) &&
          (is.matrix(obj) || is.data.frame(obj)) &&
          nrow(as.matrix(obj)) > 0L &&
          ncol(as.matrix(obj)) >= 2L) {
        out <- standardize_coef_table(obj,name)
        if (!is.null(out) && any(is.finite(out$Std_Error))) return(out)
      }
    }
  }

  # Try lmtest::coeftest if the model exposes a compatible vcov method.
  ct <- tryCatch(lmtest::coeftest(model),error=function(e) NULL)
  if (!is.null(ct)) {
    out <- standardize_coef_table(ct,name)
    if (!is.null(out) && any(is.finite(out$Std_Error))) return(out)
  }

  beta <- tryCatch(stats::coef(model),error=function(e) NULL)

  # Mean-group fallback from cross-country coefficient dispersion.
  # This is used only when the package object does not expose its
  # coefficient table.
  if (!is.null(beta) && !is.null(model$indcoef)) {
    ic <- as.matrix(model$indcoef)

    unit_values <- function(term) {
      if (!is.null(rownames(ic)) && term %in% rownames(ic)) {
        return(safe_num(ic[term,,drop=TRUE]))
      }
      if (!is.null(colnames(ic)) && term %in% colnames(ic)) {
        return(safe_num(ic[,term,drop=TRUE]))
      }
      numeric(0)
    }

    rows <- lapply(names(beta),function(tt) {
      vv <- unit_values(tt)
      vv <- vv[is.finite(vv)]
      est <- safe_num(beta[tt])[1]
      se <- if (length(vv)>=2L) stats::sd(vv)/sqrt(length(vv)) else NA_real_
      stat <- if (is.finite(se) && se>0) est/se else NA_real_
      p <- if (is.finite(stat)) 2*pnorm(abs(stat),lower.tail=FALSE) else NA_real_

      data.frame(
        Model=name,
        term=tt,
        Estimate=est,
        Std_Error=se,
        Statistic=stat,
        p_value=p,
        Sig=sig_star(p),
        stringsAsFactors=FALSE
      )
    })

    out <- do.call(rbind,rows)
    if (nrow(out)>0L && any(is.finite(out$Std_Error))) return(out)
  }

  # General fallback from vcov.
  V <- tryCatch(stats::vcov(model),error=function(e) NULL)
  if (!is.null(beta) && !is.null(V)) {
    V <- as.matrix(V)
    terms <- intersect(names(beta),rownames(V))
    if (length(terms)>0L) {
      est <- safe_num(beta[terms])
      se <- sqrt(pmax(diag(V[terms,terms,drop=FALSE]),0))
      stat <- est/se
      p <- 2*pnorm(abs(stat),lower.tail=FALSE)

      return(data.frame(
        Model=name,
        term=terms,
        Estimate=est,
        Std_Error=se,
        Statistic=stat,
        p_value=p,
        Sig=sig_star(p),
        stringsAsFactors=FALSE
      ))
    }
  }

  # Preserve point estimates if no inference object is available.
  if (!is.null(beta)) {
    return(data.frame(
      Model=name,
      term=names(beta),
      Estimate=safe_num(beta),
      Std_Error=NA_real_,
      Statistic=NA_real_,
      p_value=NA_real_,
      Sig="",
      stringsAsFactors=FALSE
    ))
  }

  NULL
}

fe_main <- tryCatch(plm(main_formula,data=pdata,model="within",effect="twoways"),
                    error=function(e)e)
fe_within <- tryCatch(plm(within_formula,data=pdata,model="within",effect="twoways"),
                      error=function(e)e)

# Canonical FE-DK at lag 2.
fe_main_dk <- if (!inherits(fe_main,"error"))
  tryCatch(coeftest(fe_main,vcov.=vcovSCC(fe_main,type="HC1",maxlag=PRIMARY_DK_LAG)),
           error=function(e)e) else fe_main
fe_within_dk <- if (!inherits(fe_within,"error"))
  tryCatch(coeftest(fe_within,vcov.=vcovSCC(fe_within,type="HC1",maxlag=PRIMARY_DK_LAG)),
           error=function(e)e) else fe_within

cce_mg <- tryCatch(pcce(main_formula,data=pdata,model="mg"),error=function(e)e)
cce_pooled <- tryCatch(pcce(main_formula,data=pdata,model="p"),error=function(e)e)
cce_mg_within <- tryCatch(pcce(within_formula,data=pdata,model="mg"),error=function(e)e)

# Main coefficient table.
tabs <- list()
if (!inherits(cce_mg,"error")) tabs[[length(tabs)+1]] <- extract_pcce(cce_mg,"CCE-MG")
if (!inherits(cce_pooled,"error")) tabs[[length(tabs)+1]] <- extract_pcce(cce_pooled,"CCE pooled")
if (!inherits(fe_main_dk,"error")) tabs[[length(tabs)+1]] <- standardize_coef_table(fe_main_dk,"FE-DK")
tab_main <- do.call(rbind,tabs)
write.csv(tab_main,file.path(CSV_DIR,"table_main_models.csv"),row.names=FALSE)

# Within-centered robustness.
tabs_w <- list()
if (!inherits(cce_mg_within,"error")) tabs_w[[length(tabs_w)+1]] <- extract_pcce(cce_mg_within,"CCE-MG within-centered")
if (!inherits(fe_within_dk,"error")) tabs_w[[length(tabs_w)+1]] <- standardize_coef_table(fe_within_dk,"FE-DK within-centered")
tab_within <- do.call(rbind,tabs_w)
write.csv(tab_within,file.path(CSV_DIR,"table_within_centered_robustness.csv"),row.names=FALSE)

# Main model summaries.
if (!inherits(fe_main,"error")) safe_capture(summary(fe_main),file.path(SUM_DIR,"fe_main_summary.txt"))
if (!inherits(fe_main_dk,"error")) safe_capture(fe_main_dk,file.path(SUM_DIR,"fe_main_dk_summary.txt"))
if (!inherits(cce_mg,"error")) safe_capture(summary(cce_mg),file.path(SUM_DIR,"cce_mg_summary.txt"))
if (!inherits(cce_pooled,"error")) safe_capture(summary(cce_pooled),file.path(SUM_DIR,"cce_pooled_summary.txt"))

# ============================================================
# 11. FE-DK BANDWIDTH/LAG SENSITIVITY
# ============================================================

fe_dk_sensitivity <- do.call(rbind,lapply(FE_DK_LAGS,function(L){
  ct <- tryCatch(coeftest(fe_main,vcov.=vcovSCC(fe_main,type="HC1",maxlag=L)),
                 error=function(e)e)
  z <- standardize_coef_table(ct,paste0("FE-DK lag ",L))
  if (is.null(z)) return(NULL)
  z$DK_lag <- L
  z
}))
write.csv(fe_dk_sensitivity,file.path(CSV_DIR,"table_fe_dk_lag_sensitivity.csv"),row.names=FALSE)

# ============================================================
# 12. RESIDUAL CROSS-SECTIONAL DEPENDENCE
# ============================================================

extract_test <- function(obj,model_name) {
  if (inherits(obj,"error") || is.null(obj))
    return(data.frame(Model=model_name,Test=NA,Statistic=NA,p_value=NA,Sig=""))
  p <- obj$p.value
  data.frame(Model=model_name,Test=obj$method,
             Statistic=unname(obj$statistic),p_value=p,Sig=sig_star(p))
}

cd_list <- list()
if (!inherits(fe_main,"error")) {
  cd_list[[length(cd_list)+1]] <- extract_test(tryCatch(pcdtest(fe_main,test="lm"),error=function(e)e),"FE-DK")
  cd_list[[length(cd_list)+1]] <- extract_test(tryCatch(pcdtest(fe_main,test="cd"),error=function(e)e),"FE-DK")
}
if (!inherits(cce_mg,"error"))
  cd_list[[length(cd_list)+1]] <- extract_test(tryCatch(pcdtest(cce_mg,test="cd"),error=function(e)e),"CCE-MG")
if (!inherits(cce_pooled,"error"))
  cd_list[[length(cd_list)+1]] <- extract_test(tryCatch(pcdtest(cce_pooled,test="cd"),error=function(e)e),"CCE pooled")
if (!inherits(cce_mg_within,"error"))
  cd_list[[length(cd_list)+1]] <- extract_test(tryCatch(pcdtest(cce_mg_within,test="cd"),error=function(e)e),"CCE-MG within-centered")
tab_resid_cd <- do.call(rbind,cd_list)
write.csv(tab_resid_cd,file.path(CSV_DIR,"table_residual_cross_section_dependence.csv"),row.names=FALSE)

# ============================================================
# 13. MODEL-BY-MODEL SAMPLE SIZE AND FIT AUDIT
# ============================================================

model_audit <- data.frame(
  Model=c("FE-DK","CCE-MG","CCE pooled","CCE-MG within-centered"),
  Effective_observations=c(
    safe_nobs(fe_main),
    safe_nobs(cce_mg),
    safe_nobs(cce_pooled),
    safe_nobs(cce_mg_within)
  ),
  R_squared_or_available_fit=c(
    safe_r2(fe_main),
    safe_r2(cce_mg),
    safe_r2(cce_pooled),
    safe_r2(cce_mg_within)
  ),
  Fit_note=c(
    "Within/two-way FE model fit; DK changes covariance, not fitted values.",
    "CCE-MG model-reported R-squared if available.",
    "CCE pooled model-reported R-squared if available.",
    "Within-centered CCE-MG model-reported R-squared if available."
  )
)
write.csv(model_audit,file.path(CSV_DIR,"table_model_sample_fit_audit.csv"),row.names=FALSE)

# ============================================================
# 14. SMALL-N MEAN-GROUP SENSITIVITY
# ============================================================

# 14a. Country-specific coefficients underlying CCE-MG.
country_cce <- data.frame()
if (!inherits(cce_mg,"error") && !is.null(cce_mg$indcoef)) {
  ic <- as.matrix(cce_mg$indcoef)
  # In plm::pcce, individual coefficients are stored in indcoef.
  # Handle either countries-as-columns or countries-as-rows.
  if (ncol(ic) == length(MAIN_COUNTRIES)) {
    country_cce <- data.frame(
      Country=rep(colnames(ic),each=nrow(ic)),
      term=rep(rownames(ic),times=ncol(ic)),
      Estimate=as.vector(ic),
      stringsAsFactors=FALSE
    )
  } else if (nrow(ic) == length(MAIN_COUNTRIES)) {
    country_cce <- data.frame(
      Country=rep(rownames(ic),each=ncol(ic)),
      term=rep(colnames(ic),times=nrow(ic)),
      Estimate=as.vector(t(ic)),
      stringsAsFactors=FALSE
    )
  } else {
    # Preserve matrix even if orientation labels are not standard.
    write.csv(as.data.frame(ic),file.path(CSV_DIR,"cce_mg_indcoef_raw_matrix.csv"))
  }
}
if (nrow(country_cce)>0L)
  write.csv(country_cce,file.path(CSV_DIR,"table_country_specific_cce_coefficients.csv"),row.names=FALSE)

# 14b. Leave-one-country-out CCE-MG.
loo_list <- list()
for (drop_country in MAIN_COUNTRIES) {
  dd <- d[d$Country != drop_country,]
  pp <- pdata.frame(dd,index=c("Country","year"))
  mm <- tryCatch(pcce(main_formula,data=pp,model="mg"),error=function(e)e)
  if (inherits(mm,"error")) {
    loo_list[[drop_country]] <- data.frame(
      Dropped_country=drop_country,term=NA,Estimate=NA,Std_Error=NA,
      Statistic=NA,p_value=NA,Sig="",error=conditionMessage(mm)
    )
  } else {
    z <- extract_pcce(mm,paste0("LOO ",drop_country))
    z$Dropped_country <- drop_country
    z$error <- ""
    loo_list[[drop_country]] <- z
  }
}
tab_loo <- do.call(rbind,loo_list)
write.csv(tab_loo,file.path(CSV_DIR,"table_cce_leave_one_country_out.csv"),row.names=FALSE)

# 14c. Conservative t(df=N-1) inference sensitivity around canonical CCE-MG.
smallN_sensitivity <- data.frame()
if (!inherits(cce_mg,"error")) {
  z <- extract_pcce(cce_mg,"CCE-MG")
  df_small <- length(MAIN_COUNTRIES)-1L
  z$t_smallN <- z$Estimate/z$Std_Error
  z$p_smallN_t_df4 <- 2*pt(abs(z$t_smallN),df=df_small,lower.tail=FALSE)
  crit <- qt(0.975,df=df_small)
  z$CI95_smallN_lo <- z$Estimate-crit*z$Std_Error
  z$CI95_smallN_hi <- z$Estimate+crit*z$Std_Error
  z$smallN_note <- "Sensitivity only; t(df=N-1) is not presented as a formal replacement for the estimator's native inference."
  smallN_sensitivity <- z
  write.csv(z,file.path(CSV_DIR,"table_cce_smallN_inference_sensitivity.csv"),row.names=FALSE)
}

# ============================================================
# 15. CCE INFERENCE RECONCILIATION
# ============================================================

# The submitted manuscript duplicated the same static CCE point estimates
# in a dynamic robustness table using a second implementation, producing
# different standard errors. Revision policy:
#   - canonical static CCE-MG appears once, from plm::pcce(model="mg");
#   - dynamic table contains only CS-ARDL and AMG;
#   - no second static CCE row is allowed.
canonical_cce <- if (!inherits(cce_mg,"error")) extract_pcce(cce_mg,"Canonical plm::pcce CCE-MG") else data.frame()
if (nrow(canonical_cce)>0L)
  write.csv(canonical_cce,file.path(AUDIT_DIR,"canonical_cce_inference.csv"),row.names=FALSE)

cce_inference_extraction_pass <- (
  nrow(canonical_cce)>0L &&
  all(is.finite(canonical_cce$Estimate)) &&
  all(is.finite(canonical_cce$Std_Error)) &&
  all(is.finite(canonical_cce$p_value))
)

write.csv(
  data.frame(
    Check=c(
      "Canonical CCE-MG point estimates extracted",
      "Canonical CCE-MG standard errors extracted",
      "Canonical CCE-MG p-values extracted",
      "Overall CCE inference extraction"
    ),
    Pass=c(
      nrow(canonical_cce)>0L && all(is.finite(canonical_cce$Estimate)),
      nrow(canonical_cce)>0L && all(is.finite(canonical_cce$Std_Error)),
      nrow(canonical_cce)>0L && all(is.finite(canonical_cce$p_value)),
      cce_inference_extraction_pass
    ),
    stringsAsFactors=FALSE
  ),
  file.path(AUDIT_DIR,"cce_inference_extraction_audit.csv"),
  row.names=FALSE
)

writeLines(
  c(
    "CCE inference reconciliation policy:",
    "The revised pipeline uses plm::pcce(model='mg') as the single canonical static CCE-MG implementation.",
    "The previous duplicate static CCE row from the dcce robustness block is not reported.",
    "This prevents identical point estimates from being paired with different standard-error conventions across tables."
  ),
  file.path(AUDIT_DIR,"cce_inference_reconciliation_note.txt")
)

# ============================================================
# 16. CS-ARDL AND AMG ROBUSTNESS — FINAL CHECKED
#     PRIMARY CSA LAG = 1; SENSITIVITY = 1,2,3
# ============================================================

parse_dcce_summary_text <- function(txt,model_name) {
  rows <- list()
  section <- NA_character_

  for (ln in txt) {
    ln <- trimws(ln)
    if (!nchar(ln)) next

    if (grepl("^Short-run",ln)) {
      section <- "Short run"
      next
    }
    if (grepl("^Adjustment Term",ln)) {
      section <- "Adjustment"
      next
    }
    if (grepl("^Long-run",ln)) {
      section <- "Long run"
      next
    }
    if (grepl("^Mean Group Coefficients",ln)) {
      section <- "Mean group"
      next
    }

    if (grepl(
      paste0(
        "Coef\\.|Std\\.|P>\\|z\\||95%|^-+$|^=+$|",
        "Estimator|Dep\\.|Groups|Observations|R-sq|RMSE|Summary"
      ),
      ln
    )) next

    tok <- strsplit(ln,"\\s+")[[1]]
    tok <- tok[nchar(tok)>0]

    if (length(tok)<5 || is.na(section)) next

    term <- tok[1]
    rest <- tok[-1]
    rest <- rest[
      !(rest %in% c("***","**","*",".","<",">","[","]"))
    ]
    rest <- gsub("[<>]","",rest)

    ok <- grepl(
      "^[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?$",
      rest
    )

    nums <- safe_num(rest[ok])

    if (length(nums)>=4) {
      rows[[length(rows)+1L]] <- data.frame(
        Model=model_name,
        Section=section,
        term=term,
        Estimate=nums[1],
        Std_Error=nums[2],
        Statistic=nums[3],
        p_value=nums[4],
        stringsAsFactors=FALSE
      )
    }
  }

  if (!length(rows)) return(NULL)

  z <- do.call(rbind,rows)
  z$Sig <- sig_star(z$p_value)
  z
}

tab_dynamic <- data.frame()
tab_csardl_lag_sensitivity <- data.frame()
csardl_obj <- NULL
amg_obj <- NULL
csardl_sensitivity_objects <- list()
csardl_sensitivity_parsed <- list()

if (HAS_DCCE) {

  # ---------------------------
  # 16.1 CS-ARDL q = 1,2,3
  # ---------------------------
  for (q in CSARDL_CSA_LAGS) {

    obj_q <- tryCatch(
      dcce::dcce(
        data=d,
        unit_index="Country",
        time_index="year",
        formula=
          lnCO2 ~ L(lnCO2,1) +
          FD_c + REM_c + INT_centered + lnGDP + lnEN,
        model="csardl",
        cross_section_vars=
          ~ lnCO2 + FD_c + REM_c +
          INT_centered + lnGDP + lnEN,
        cross_section_lags=as.integer(q)
      ),
      error=function(e)e
    )

    csardl_sensitivity_objects[[as.character(q)]] <- obj_q

    if (!inherits(obj_q,"error")) {
      txt_q <- capture.output(summary(obj_q))
      writeLines(
        txt_q,
        file.path(
          SUM_DIR,
          paste0("csardl_csa_lag_",q,"_summary.txt")
        )
      )

      parsed_q <- parse_dcce_summary_text(
        txt_q,
        paste0("CS-ARDL CSA lag ",q)
      )

      if (!is.null(parsed_q)) {
        parsed_q$CSA_lag <- as.integer(q)
        csardl_sensitivity_parsed[[as.character(q)]] <- parsed_q
      }
    } else {
      writeLines(
        conditionMessage(obj_q),
        file.path(
          AUDIT_DIR,
          paste0("csardl_csa_lag_",q,"_error.txt")
        )
      )
    }
  }

  sens_ok <- csardl_sensitivity_parsed[
    !vapply(
      csardl_sensitivity_parsed,
      is.null,
      logical(1)
    )
  ]

  if (length(sens_ok)>0L) {
    tab_csardl_lag_sensitivity <- do.call(rbind,sens_ok)
  }

  write.csv(
    tab_csardl_lag_sensitivity,
    file.path(
      CSV_DIR,
      "table_csardl_csa_lag_sensitivity.csv"
    ),
    row.names=FALSE
  )

  csardl_obj <- csardl_sensitivity_objects[[
    as.character(PRIMARY_CSARDL_CSA_LAG)
  ]]

  # ---------------------------
  # 16.2 AMG
  # ---------------------------
  amg_obj <- tryCatch(
    dcce::dcce(
      data=d,
      unit_index="Country",
      time_index="year",
      formula=main_formula,
      model="amg"
    ),
    error=function(e)e
  )

  if (!inherits(amg_obj,"error")) {
    amg_txt <- capture.output(summary(amg_obj))
    writeLines(
      amg_txt,
      file.path(SUM_DIR,"amg_summary.txt")
    )
  } else {
    writeLines(
      conditionMessage(amg_obj),
      file.path(AUDIT_DIR,"amg_error.txt")
    )
  }

  # ---------------------------
  # 16.3 Main dynamic table:
  #      primary CS-ARDL q=1 + AMG only
  # ---------------------------
  parsed_main <- list()

  primary_parsed <- csardl_sensitivity_parsed[[
    as.character(PRIMARY_CSARDL_CSA_LAG)
  ]]

  if (!is.null(primary_parsed)) {
    pmain <- primary_parsed
    pmain$Model <- "CS-ARDL"
    parsed_main[[length(parsed_main)+1L]] <- pmain[
      ,setdiff(names(pmain),"CSA_lag"),drop=FALSE
    ]
  }

  if (!inherits(amg_obj,"error")) {
    amg_parsed <- parse_dcce_summary_text(
      capture.output(summary(amg_obj)),
      "AMG"
    )
    if (!is.null(amg_parsed)) {
      parsed_main[[length(parsed_main)+1L]] <- amg_parsed
    }
  }

  if (length(parsed_main)>0L) {
    tab_dynamic <- do.call(rbind,parsed_main)
  }

  write.csv(
    tab_dynamic,
    file.path(CSV_DIR,"table_dynamic_csardl_amg.csv"),
    row.names=FALSE
  )
}

# -----------------------------
# 16.4 Model metadata
# -----------------------------
dynamic_meta <- data.frame(
  Model=c(
    paste0(
      "CS-ARDL primary CSA lag ",
      PRIMARY_CSARDL_CSA_LAG
    ),
    "AMG"
  ),
  Effective_observations=c(
    safe_nobs(csardl_obj),
    safe_nobs(amg_obj)
  ),
  R_squared_or_available_fit=c(
    safe_r2(csardl_obj),
    safe_r2(amg_obj)
  ),
  stringsAsFactors=FALSE
)

write.csv(
  dynamic_meta,
  file.path(CSV_DIR,"table_dynamic_model_metadata.csv"),
  row.names=FALSE
)

has_dynamic_section <- function(
  data,model_name,section_name
) {
  if (
    nrow(data)==0L ||
    !all(c("Model","Section") %in% names(data))
  ) return(FALSE)

  any(
    data$Model==model_name &
    data$Section==section_name
  )
}

# -----------------------------
# 16.5 Execution + sensitivity audit
# -----------------------------
sens_exec_rows <- do.call(
  rbind,
  lapply(CSARDL_CSA_LAGS,function(q) {

    obj_q <- csardl_sensitivity_objects[[
      as.character(q)
    ]]

    dat_q <- if (
      nrow(tab_csardl_lag_sensitivity)>0L
    ) {
      tab_csardl_lag_sensitivity[
        tab_csardl_lag_sensitivity$CSA_lag==q,
        ,
        drop=FALSE
      ]
    } else data.frame()

    data.frame(
      CSA_lag=q,
      Object_estimated=
        !is.null(obj_q) &&
        !inherits(obj_q,"error"),
      Short_run_extracted=
        has_dynamic_section(
          dat_q,
          paste0("CS-ARDL CSA lag ",q),
          "Short run"
        ),
      Adjustment_extracted=
        has_dynamic_section(
          dat_q,
          paste0("CS-ARDL CSA lag ",q),
          "Adjustment"
        ),
      Long_run_extracted=
        has_dynamic_section(
          dat_q,
          paste0("CS-ARDL CSA lag ",q),
          "Long run"
        ),
      stringsAsFactors=FALSE
    )
  })
)

write.csv(
  sens_exec_rows,
  file.path(
    AUDIT_DIR,
    "csardl_csa_lag_sensitivity_audit.csv"
  ),
  row.names=FALSE
)

required_rows <- sens_exec_rows[
  sens_exec_rows$CSA_lag %in% CSARDL_REQUIRED_LAGS,
  ,
  drop=FALSE
]

csardl_lag_sensitivity_pass <- (
  nrow(required_rows)==length(CSARDL_REQUIRED_LAGS) &&
  all(
    required_rows$Object_estimated &
    required_rows$Short_run_extracted &
    required_rows$Adjustment_extracted &
    required_rows$Long_run_extracted
  )
)

csardl_optional_lag_attempted <- (
  length(CSARDL_OPTIONAL_LAGS)==0L ||
  all(
    as.character(CSARDL_OPTIONAL_LAGS) %in%
    names(csardl_sensitivity_objects)
  )
)

write.csv(
  data.frame(
    Required_lags=paste(CSARDL_REQUIRED_LAGS,collapse=","),
    Optional_lags=paste(CSARDL_OPTIONAL_LAGS,collapse=","),
    Required_sensitivity_pass=csardl_lag_sensitivity_pass,
    Optional_lag_attempted=csardl_optional_lag_attempted,
    Interpretation=paste(
      "q=1 is primary; q=2 is mandatory sensitivity;",
      "q=3 is attempted as a non-fatal feasibility diagnostic."
    ),
    stringsAsFactors=FALSE
  ),
  file.path(AUDIT_DIR,"csardl_lag_policy_audit.csv"),
  row.names=FALSE
)

dynamic_execution_audit <- data.frame(
  Check=c(
    "Primary CS-ARDL object estimated",
    "AMG object estimated",
    "Primary CS-ARDL short-run rows extracted",
    "Primary CS-ARDL adjustment row extracted",
    "Primary CS-ARDL long-run rows extracted",
    "AMG mean-group rows extracted",
    "Required CS-ARDL sensitivity q=1,2 completed",
    "Optional q=3 specification attempted"
  ),
  Pass=c(
    !is.null(csardl_obj) &&
      !inherits(csardl_obj,"error"),
    !is.null(amg_obj) &&
      !inherits(amg_obj,"error"),
    has_dynamic_section(
      tab_dynamic,"CS-ARDL","Short run"
    ),
    has_dynamic_section(
      tab_dynamic,"CS-ARDL","Adjustment"
    ),
    has_dynamic_section(
      tab_dynamic,"CS-ARDL","Long run"
    ),
    has_dynamic_section(
      tab_dynamic,"AMG","Mean group"
    ),
    csardl_lag_sensitivity_pass,
    csardl_optional_lag_attempted
  ),
  Required=c(
    TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,FALSE
  ),
  stringsAsFactors=FALSE
)

write.csv(
  dynamic_execution_audit,
  file.path(
    AUDIT_DIR,
    "dynamic_model_execution_audit.csv"
  ),
  row.names=FALSE
)

# -----------------------------
# 16.6 Key-sign stability across q=1,2,3
# -----------------------------
csardl_lag_stability <- data.frame()

if (nrow(tab_csardl_lag_sensitivity)>0L) {
  target_terms <- c(
    "FD_c","REM_c","INT_centered","lnGDP","lnEN"
  )

  csardl_lag_stability <- do.call(
    rbind,
    lapply(target_terms,function(tt) {

      z <- tab_csardl_lag_sensitivity[
        tab_csardl_lag_sensitivity$term==tt &
        tab_csardl_lag_sensitivity$Section=="Short run",
        ,
        drop=FALSE
      ]

      signs <- sign(
        z$Estimate[is.finite(z$Estimate)]
      )

      data.frame(
        term=tt,
        n_lags_available=nrow(z),
        sign_stable=
          length(signs)>0L &&
          length(unique(signs))==1L,
        min_estimate=
          if (nrow(z)>0L)
            min(z$Estimate,na.rm=TRUE)
          else NA_real_,
        max_estimate=
          if (nrow(z)>0L)
            max(z$Estimate,na.rm=TRUE)
          else NA_real_,
        stringsAsFactors=FALSE
      )
    })
  )
}

write.csv(
  csardl_lag_stability,
  file.path(
    CSV_DIR,
    "table_csardl_csa_lag_stability.csv"
  ),
  row.names=FALSE
)

# -----------------------------
# 16.7 Reviewer lnGDP duplication audit
# -----------------------------
lngdp_audit <- data.frame()

if (
  nrow(tab_dynamic)>0L &&
  !inherits(cce_mg,"error")
) {
  cce_gdp <- subset(
    tab_main,
    Model=="CCE-MG" & term=="lnGDP"
  )$Estimate

  cs_gdp <- subset(
    tab_dynamic,
    Model=="CS-ARDL" &
    Section=="Short run" &
    term=="lnGDP"
  )$Estimate

  if (length(cce_gdp)==1L &&
      length(cs_gdp)==1L) {

    lngdp_audit <- data.frame(
      CCE_MG_lnGDP=cce_gdp,
      CSARDL_short_run_lnGDP=cs_gdp,
      absolute_difference=abs(cce_gdp-cs_gdp),
      exact_or_near_duplicate=
        abs(cce_gdp-cs_gdp)<1e-10,
      stringsAsFactors=FALSE
    )

    write.csv(
      lngdp_audit,
      file.path(
        AUDIT_DIR,
        "csardl_lngdp_transcription_audit.csv"
      ),
      row.names=FALSE
    )
  }
}

# -----------------------------
# 16.8 Adjustment-speed diagnostic
# -----------------------------
adjustment_diag <- data.frame()

if (nrow(tab_dynamic)>0L) {
  adj <- subset(
    tab_dynamic,
    Model=="CS-ARDL" & Section=="Adjustment"
  )

  if (nrow(adj)>0L) {
    a <- adj$Estimate[1]
    remaining <- 1+a

    half_life_years <- if (
      is.finite(remaining) &&
      remaining>0 &&
      remaining<1
    ) {
      log(0.5)/log(remaining)
    } else NA_real_

    adjustment_diag <- data.frame(
      adjustment_coefficient=a,
      implied_fraction_corrected_per_year=-a,
      remaining_fraction=remaining,
      implied_half_life_years=half_life_years,
      caution=paste(
        "Descriptive only.",
        "With T=31, rapid estimated adjustment may be",
        "sensitive to dynamic-panel bias and the",
        "limited time dimension."
      ),
      stringsAsFactors=FALSE
    )

    write.csv(
      adjustment_diag,
      file.path(
        CSV_DIR,
        "csardl_adjustment_speed_diagnostic.csv"
      ),
      row.names=FALSE
    )
  }
}

# -----------------------------
# 16.9 Cointegration gate for narrative
# -----------------------------
writeLines(
  if (isTRUE(strong_cointegration_support)) {
    paste(
      "Strong bootstrap Westerlund evidence is present in both",
      "group and panel statistic families. A cautious long-run",
      "CS-ARDL interpretation is permitted, while the adjustment",
      "speed remains potentially fragile with T=31."
    )
  } else if (isTRUE(partial_cointegration_support)) {
    paste(
      "Bootstrap Westerlund evidence is mixed: only one statistic",
      "family supports cointegration at 5%. Treat CS-ARDL long-run",
      "coefficients as sensitivity evidence rather than as an",
      "established equilibrium relationship."
    )
  } else {
    paste(
      "Bootstrap Westerlund evidence does not establish",
      "cointegration strongly enough for a substantive long-run",
      "CS-ARDL interpretation. Retain CS-ARDL as dynamic",
      "robustness and avoid equilibrium language."
    )
  },
  file.path(
    AUDIT_DIR,
    "csardl_long_run_interpretation_rule.txt"
  )
)

# ============================================================
# 17. ALTERNATIVE ENVIRONMENTAL OUTCOME: CO2 PER CAPITA
# ============================================================

alt_out <- data.frame()
if (exists("d_alt") && isTRUE(alt_co2_ready)) {
  pp_alt <- pdata.frame(d_alt,index=c("Country","year"))
  f_alt <- lnCO2_pc ~ FD_c + REM_c + INT_centered + lnGDP + lnEN

  cce_alt <- tryCatch(pcce(f_alt,data=pp_alt,model="mg"),error=function(e)e)
  ccep_alt <- tryCatch(pcce(f_alt,data=pp_alt,model="p"),error=function(e)e)
  fe_alt <- tryCatch(plm(f_alt,data=pp_alt,model="within",effect="twoways"),error=function(e)e)
  fe_alt_dk <- if (!inherits(fe_alt,"error"))
    tryCatch(coeftest(fe_alt,vcov.=vcovSCC(fe_alt,type="HC1",maxlag=PRIMARY_DK_LAG)),
             error=function(e)e) else fe_alt

  zz <- list()
  if (!inherits(cce_alt,"error")) zz[[length(zz)+1]] <- extract_pcce(cce_alt,"CCE-MG, CO2 per capita")
  if (!inherits(ccep_alt,"error")) zz[[length(zz)+1]] <- extract_pcce(ccep_alt,"CCE pooled, CO2 per capita")
  if (!inherits(fe_alt_dk,"error")) zz[[length(zz)+1]] <- standardize_coef_table(fe_alt_dk,"FE-DK, CO2 per capita")
  if (length(zz)) alt_out <- do.call(rbind,zz)
  write.csv(alt_out,file.path(CSV_DIR,"table_alt_outcome_co2_per_capita.csv"),row.names=FALSE)
} else {
  writeLines("CO2-per-capita robustness could not be constructed.",
             file.path(AUDIT_DIR,"alt_co2_unavailable.txt"))
}

# ============================================================
# 18. MARGINAL EFFECTS — DELTA METHOD + SMALL-N SENSITIVITY
# ============================================================

get_model_vcov <- function(model) {
  if (inherits(model,"error") || is.null(model)) return(NULL)

  V <- tryCatch(stats::vcov(model),error=function(e) NULL)
  if (!is.null(V)) return(as.matrix(V))

  V <- tryCatch(
    plm::vcovHC(
      model,method="arellano",type="HC1",cluster="group"
    ),
    error=function(e) NULL
  )
  if (!is.null(V)) return(as.matrix(V))

  tryCatch(
    plm::vcovSCC(model,type="HC1",maxlag=PRIMARY_DK_LAG),
    error=function(e) NULL
  )
}

delta_linear_combo <- function(beta,V,weights,df_small=NULL) {
  if (is.null(V)) {
    return(c(
      Estimate=sum(weights*beta[names(weights)]),
      Std_Error=NA_real_,z=NA_real_,p_normal=NA_real_,
      CI95_lo=NA_real_,CI95_hi=NA_real_,
      p_smallN=NA_real_,CI95_smallN_lo=NA_real_,
      CI95_smallN_hi=NA_real_
    ))
  }

  nm <- intersect(names(weights),intersect(names(beta),rownames(V)))
  if (length(nm) != length(weights)) {
    return(c(
      Estimate=NA_real_,Std_Error=NA_real_,z=NA_real_,
      p_normal=NA_real_,CI95_lo=NA_real_,CI95_hi=NA_real_,
      p_smallN=NA_real_,CI95_smallN_lo=NA_real_,
      CI95_smallN_hi=NA_real_
    ))
  }

  w <- weights[nm]
  b <- beta[nm]
  VV <- V[nm,nm,drop=FALSE]
  est <- sum(w*b)
  vv <- as.numeric(t(w) %*% VV %*% w)
  se <- if (is.finite(vv) && vv >= 0) sqrt(vv) else NA_real_
  z <- est/se
  pz <- if (is.finite(z)) 2*pnorm(abs(z),lower.tail=FALSE) else NA_real_
  zcrit <- qnorm(.975)

  psmall <- NA_real_
  lo_small <- NA_real_
  hi_small <- NA_real_
  if (!is.null(df_small) && is.finite(se)) {
    tstat <- est/se
    psmall <- 2*pt(abs(tstat),df=df_small,lower.tail=FALSE)
    tc <- qt(.975,df=df_small)
    lo_small <- est-tc*se
    hi_small <- est+tc*se
  }

  c(
    Estimate=est,
    Std_Error=se,
    z=z,
    p_normal=pz,
    CI95_lo=est-zcrit*se,
    CI95_hi=est+zcrit*se,
    p_smallN=psmall,
    CI95_smallN_lo=lo_small,
    CI95_smallN_hi=hi_small
  )
}

marginal_effects_delta <- function(model,data=d) {
  if (inherits(model,"error") || is.null(model)) return(NULL)
  beta <- coef(model)
  V <- get_model_vcov(model)

  req <- c("FD_c","REM_c","INT_centered")
  if (!all(req %in% names(beta))) return(NULL)

  probs <- c(.10,.25,.50,.75,.90)
  fdq <- quantile(data$FD_c,probs=probs,na.rm=TRUE,names=TRUE)
  rq  <- quantile(data$REM_c,probs=probs,na.rm=TRUE,names=TRUE)
  df_small <- length(MAIN_COUNTRIES)-1L

  rem_rows <- do.call(rbind,lapply(seq_along(fdq),function(k) {
    res <- delta_linear_combo(
      beta,V,
      c(REM_c=1,INT_centered=as.numeric(fdq[k])),
      df_small=df_small
    )
    data.frame(
      percentile=names(fdq)[k],
      FD_c=as.numeric(fdq[k]),
      t(as.data.frame(res)),
      stringsAsFactors=FALSE
    )
  }))

  fd_rows <- do.call(rbind,lapply(seq_along(rq),function(k) {
    res <- delta_linear_combo(
      beta,V,
      c(FD_c=1,INT_centered=as.numeric(rq[k])),
      df_small=df_small
    )
    data.frame(
      percentile=names(rq)[k],
      REM_c=as.numeric(rq[k]),
      t(as.data.frame(res)),
      stringsAsFactors=FALSE
    )
  }))

  num_cols_rem <- setdiff(names(rem_rows),c("percentile"))
  num_cols_fd <- setdiff(names(fd_rows),c("percentile"))
  rem_rows[num_cols_rem] <- lapply(rem_rows[num_cols_rem],safe_num)
  fd_rows[num_cols_fd] <- lapply(fd_rows[num_cols_fd],safe_num)

  list(
    REM_given_FD=rem_rows,
    FD_given_REM=fd_rows,
    covariance_available=!is.null(V)
  )
}

me <- if (!inherits(cce_mg,"error")) marginal_effects_delta(cce_mg,d) else NULL
marginal_ci_available <- FALSE

if (!is.null(me)) {
  write.csv(
    me$REM_given_FD,
    file.path(CSV_DIR,"table_marginal_REM_given_FD.csv"),
    row.names=FALSE
  )
  write.csv(
    me$FD_given_REM,
    file.path(CSV_DIR,"table_marginal_FD_given_REM.csv"),
    row.names=FALSE
  )
  marginal_ci_available <- isTRUE(me$covariance_available) &&
    all(is.finite(me$REM_given_FD$Std_Error)) &&
    all(is.finite(me$FD_given_REM$Std_Error))
}

write.csv(
  data.frame(
    covariance_available=if (is.null(me)) FALSE else me$covariance_available,
    normal_95_CI_available=marginal_ci_available,
    smallN_df=length(MAIN_COUNTRIES)-1L,
    interpretation="Marginal effects remain illustrative when the interaction coefficient is not statistically robust.",
    stringsAsFactors=FALSE
  ),
  file.path(AUDIT_DIR,"marginal_effect_uncertainty_audit.csv"),
  row.names=FALSE
)

# ============================================================
# 19. REVISION FIGURES
# ============================================================

save_plot <- function(p,name,w=9,h=6) {
  ggsave(file.path(FIG_DIR,paste0(name,".png")),p,width=w,height=h,dpi=400)
  ggsave(file.path(FIG_DIR,paste0(name,".pdf")),p,width=w,height=h)
}

# 19a. Core-variable evolution.
long <- reshape(
  d[,c("Country","year","lnCO2","FD_pct","REM_pct","lnEN")],
  varying=c("lnCO2","FD_pct","REM_pct","lnEN"),
  v.names="Value",times=c("lnCO2","FD_pct","REM_pct","lnEN"),
  timevar="Variable",direction="long"
)
long$Variable <- factor(long$Variable,
  levels=c("FD_pct","REM_pct","lnCO2","lnEN"),
  labels=c("Financial development","Remittances","ln(CO2 emissions)","ln(Energy consumption)"))
p1 <- ggplot(long,aes(year,Value,group=Country))+
  geom_line(linewidth=.55)+
  facet_grid(Variable~Country,scales="free_y")+
  labs(title="Evolution of environmental, financial, remittance and energy indicators",
       x="Year",y="Value")+
  theme_minimal(base_size=11)+
  theme(plot.title=element_text(face="bold"),strip.text=element_text(face="bold"))
save_plot(p1,"fig01_core_variables",11,7)

# 19b. VIF.
tab_vif$Variable_label <- tab_vif$Variable
p2 <- ggplot(tab_vif,aes(x=reorder(Variable_label,VIF),y=VIF))+
  geom_col()+coord_flip()+
  facet_wrap(~Specification,scales="free_y")+
  geom_hline(yintercept=5,linetype="dashed")+
  labs(title="VIF diagnostics for raw and centered interaction specifications",
       x=NULL,y="Variance inflation factor")+
  theme_minimal(base_size=11)+
  theme(plot.title=element_text(face="bold"),strip.text=element_text(face="bold"))
save_plot(p2,"fig02_vif",11,6)

# 19c. Main coefficient comparison.
cp <- tab_main[tab_main$term %in% c("FD_c","REM_c","INT_centered","lnGDP","lnEN"),]
cp$lo <- cp$Estimate-1.96*cp$Std_Error
cp$hi <- cp$Estimate+1.96*cp$Std_Error
p3 <- ggplot(cp,aes(Model,Estimate))+
  geom_hline(yintercept=0,linetype="dashed")+
  geom_point(size=2)+
  geom_errorbar(aes(ymin=lo,ymax=hi),width=.15)+
  facet_wrap(~term,scales="free_y")+
  labs(title="Coefficient comparison across main estimators",
       x=NULL,y="Estimate with 95% interval")+
  theme_minimal(base_size=11)+
  theme(plot.title=element_text(face="bold"),
        axis.text.x=element_text(angle=25,hjust=1),
        strip.text=element_text(face="bold"))
save_plot(p3,"fig03_main_coefficients",10,7)

# 19d. Country-specific CCE interaction estimates (small-N reviewer figure).
if (nrow(country_cce)>0) {
  ci <- country_cce[country_cce$term=="INT_centered",]
  if (nrow(ci)>0) {
    p4 <- ggplot(ci,aes(Country,Estimate))+
      geom_hline(yintercept=0,linetype="dashed")+
      geom_point(size=2.4)+
      labs(title="Country-specific CCE interaction point estimates",
           x=NULL,y="Centered FD x REM coefficient")+
      theme_minimal(base_size=11)+
      theme(plot.title=element_text(face="bold"))
    save_plot(p4,"fig04_country_specific_interaction",8,5)
  }
}

# 19e. Leave-one-out interaction sensitivity.
loo_int <- tab_loo[tab_loo$term=="INT_centered",]
if (nrow(loo_int)>0) {
  p5 <- ggplot(loo_int,aes(Dropped_country,Estimate))+
    geom_hline(yintercept=0,linetype="dashed")+
    geom_point(size=2.4)+
    geom_errorbar(aes(ymin=Estimate-1.96*Std_Error,
                      ymax=Estimate+1.96*Std_Error),width=.15)+
    labs(title="Leave-one-country-out CCE-MG interaction sensitivity",
         x="Country omitted",y="Centered FD x REM coefficient")+
    theme_minimal(base_size=11)+
    theme(plot.title=element_text(face="bold"),
          axis.text.x=element_text(angle=25,hjust=1))
  save_plot(p5,"fig05_loo_interaction",9,5)
}

# 19f. Energy-CO2 association (descriptive only).
p6 <- ggplot(d,aes(lnEN,lnCO2))+
  geom_point(size=2,alpha=.8)+
  geom_smooth(method="lm",se=FALSE)+
  facet_wrap(~Country,scales="free")+
  labs(title="Association between energy consumption and CO2 emissions",
       x="ln(Energy consumption)",y="ln(CO2 emissions)")+
  theme_minimal(base_size=11)+
  theme(plot.title=element_text(face="bold"),strip.text=element_text(face="bold"))
save_plot(p6,"fig06_energy_co2_association",10,6)

# 19g. Marginal effect display with delta-method uncertainty.
if (!is.null(me)) {
  p7 <- ggplot(me$REM_given_FD,aes(FD_c,Estimate))
  if (all(is.finite(me$REM_given_FD$CI95_lo)) &&
      all(is.finite(me$REM_given_FD$CI95_hi))) {
    p7 <- p7 + geom_ribbon(
      aes(ymin=CI95_lo,ymax=CI95_hi),
      alpha=.20
    )
  }
  p7 <- p7 +
    geom_hline(yintercept=0,linetype="dashed")+
    geom_line(linewidth=.8)+
    geom_point(size=2)+
    labs(
      title="Illustrative marginal effect of remittances across financial-development levels",
      subtitle="Shaded area: delta-method 95% interval when covariance estimation is available",
      x="Centered financial-development quantiles",
      y="Marginal effect on ln(CO2 emissions)"
    )+
    theme_minimal(base_size=11)+
    theme(plot.title=element_text(face="bold"))
  save_plot(p7,"fig07_marginal_REM_by_FD",8,5)
}

# ============================================================
# 20. LATEX EXPORTS FOR REVISION TABLES
# ============================================================

write_tex_if <- function(df,filename,caption,label,
                         note=NULL,digits=4,
                         font_size="\\scriptsize") {
  if (is.null(df) || !is.data.frame(df) || nrow(df)==0L) return(FALSE)
  write_latex_table(
    df,
    file.path(TEX_DIR,filename),
    caption,label,
    digits=digits,
    note=note,
    font_size=font_size
  )
  TRUE
}

latex_export_status <- c(
  data_description=write_tex_if(
    variable_dictionary[,c(
      "Variable","Construct","Unit_before_transform",
      "Transformation","Source","Indicator_code"
    )],
    "table_data_description.tex",
    "Data description and measurement",
    "tab:data_description",
    "Exact source definitions are verified against the frozen analytical data in the revision audit."
  ),

  sample_eligibility=write_tex_if(
    if (nrow(eligibility)>0) eligibility[,c(
      "Country","n_CO2","missing_years_CO2",
      "n_FD","missing_years_FD",
      "n_REM","missing_years_REM",
      "n_GDP","missing_years_GDP",
      "n_EN","missing_years_EN",
      "complete_years","eligible_balanced_1993_2023"
    )] else data.frame(),
    "table_sample_eligibility_audit.tex",
    "Sample-eligibility audit for SAARC economies",
    "tab:sample_eligibility",
    "This table audits coverage in the current public-source releases and does not redefine the frozen five-country analytical sample. Current-release coverage may differ from the historical data vintage used to construct the submitted dataset; missing years are reported explicitly."
  ),

  cips_primary=write_tex_if(
    tab_cips_primary[,c(
      "Variable",
      "Level_lag","Level_CIPS","Level_sig",
      "FirstDiff_lag","FirstDiff_CIPS","FirstDiff_sig",
      "Decision"
    )],
    "table_cips_primary_bic.tex",
    "CIPS unit-root results using common-sample BIC lag selection",
    "tab:cips_primary",
    paste(
      "Lag candidates p=0,1,2 are compared using a common effective sample and BIC.",
      "At the selected lag, the manual CIPS statistic is re-estimated on the largest usable sample.",
      "Lag-zero classifications use the published Pesaran critical-value convention; no p-value is fabricated.",
      "With N=5, the classifications are treated as diagnostic."
    )
  ),

  cips_sensitivity=write_tex_if(
    tab_cips_sens[,c(
      "Variable","Difference","Lag","Manual_CIPS","mean_BIC"
    )],
    "table_cips_lag_sensitivity.tex",
    "CIPS lag-sensitivity results",
    "tab:cips_sensitivity",
    paste(
      "Lag candidates p=0,1,2 are compared using the manual CADF/CIPS implementation.",
      "Information-criterion values are computed on a common effective sample.",
      "The non-mandatory plm diagnostic is intentionally omitted from the publication table."
    )
  ),

  westerlund=write_tex_if(
    westerlund_compact[,c(
      "Statistic","Family","Raw","Bootstrap_p","Bootstrap_sig"
    )],
    "table_westerlund_cointegration.tex",
    "Bootstrap Westerlund panel cointegration results",
    "tab:westerlund",
    paste0(
      "Bootstrap p-values are the reported inferential quantities. ",
      "Long-run interpretation is permitted only when both group and panel statistic families provide bootstrap support at 5%. ",
      "Evidence level: ",cointegration_evidence_level,"."
    )
  ),

  main_models=write_tex_if(
    tab_main,
    "table_main_models.tex",
    "Main panel estimates",
    "tab:main_models",
    "CCE-MG is reported once using the canonical plm::pcce mean-group implementation; FE-DK and CCE pooled are comparison specifications."
  ),

  residual_cd=write_tex_if(
    tab_resid_cd,
    "table_residual_cross_section_dependence.tex",
    "Residual cross-sectional dependence diagnostics",
    "tab:residual_cd",
    "A non-rejection is interpreted as no evidence of remaining residual cross-sectional dependence, not proof of independence."
  ),

  fe_dk_lag=write_tex_if(
    fe_dk_sensitivity,
    "table_fe_dk_lag_sensitivity.tex",
    "FE-DK bandwidth sensitivity",
    "tab:fedk_lag",
    "Driscoll-Kraay covariance estimates are compared for lag truncation values 1, 2 and 3."
  ),

  model_fit=write_tex_if(
    model_audit,
    "table_model_sample_fit_audit.tex",
    "Model-specific effective sample size and available fit statistics",
    "tab:model_fit",
    "Fit statistics are reported only when they are defined and exposed by the corresponding estimator."
  ),

  smallN=write_tex_if(
    smallN_sensitivity,
    "table_cce_smallN_inference_sensitivity.tex",
    "Small-N inference sensitivity for CCE-MG",
    "tab:smallN",
    "The t(df=N-1) calculation is a sensitivity analysis and is not presented as a replacement for the estimator's native inference."
  ),

  country_cce=write_tex_if(
    country_cce,
    "table_country_specific_cce_coefficients.tex",
    "Country-specific coefficients underlying the CCE-MG average",
    "tab:country_cce",
    "Country-specific estimates are reported to make the small cross-sectional dimension and heterogeneity transparent."
  ),

  loo=write_tex_if(
    tab_loo,
    "table_cce_leave_one_country_out.tex",
    "Leave-one-country-out CCE-MG sensitivity",
    "tab:loo_cce",
    "Each specification omits one country and re-estimates the CCE-MG model."
  ),

  dynamic=write_tex_if(
    tab_dynamic,
    "table_dynamic_csardl_amg.tex",
    "Dynamic and heterogeneous-panel robustness estimates",
    "tab:dynamic",
    "The dynamic table contains the primary CS-ARDL specification with cross-sectional-average lag 1 and AMG; the duplicate static CCE row from the submitted manuscript is removed."
  ),

  csardl_lag_sensitivity=write_tex_if(
    tab_csardl_lag_sensitivity,
    "table_csardl_csa_lag_sensitivity.tex",
    "CS-ARDL cross-sectional-average lag sensitivity",
    "tab:csardl_csa_lag_sensitivity",
    "The primary specification uses cross-sectional-average lag 1; lag 2 is the required sensitivity check. Lag 3 is attempted only as a non-fatal feasibility diagnostic and is reported if estimable."
  ),

  alt_co2=write_tex_if(
    alt_out,
    "table_alt_outcome_co2_per_capita.tex",
    "Alternative outcome robustness using CO2 emissions per capita",
    "tab:alt_co2",
    "The robustness analysis addresses comparability concerns arising from large cross-country differences in economic and population size."
  ),

  marginal_rem=write_tex_if(
    if (!is.null(me)) me$REM_given_FD else data.frame(),
    "table_marginal_REM_given_FD.tex",
    "Illustrative marginal effect of remittances across financial-development levels",
    "tab:marginal_rem",
    "Normal delta-method intervals and t(df=N-1) sensitivity intervals are reported. Because the interaction is not robustly significant, these quantities are interpreted illustratively."
  ),

  marginal_fd=write_tex_if(
    if (!is.null(me)) me$FD_given_REM else data.frame(),
    "table_marginal_FD_given_REM.tex",
    "Illustrative marginal effect of financial development across remittance levels",
    "tab:marginal_fd",
    "Normal delta-method intervals and t(df=N-1) sensitivity intervals are reported."
  )
)

write.csv(
  data.frame(
    Table=names(latex_export_status),
    Exported=as.logical(latex_export_status),
    stringsAsFactors=FALSE
  ),
  file.path(AUDIT_DIR,"latex_export_audit.csv"),
  row.names=FALSE
)

publication_table_cleanup_audit <- data.frame(
  Check=c(
    "CIPS primary publication table excludes empty plm columns",
    "CIPS sensitivity publication table excludes empty plm columns",
    "Westerlund publication table excludes empty Z/asymptotic-p columns",
    "Sample eligibility note distinguishes current-release audit from frozen sample",
    "Country-specific interaction figure is explicitly labeled as point estimates"
  ),
  Pass=c(
    all(c(
      "Variable","Level_lag","Level_CIPS","Level_sig",
      "FirstDiff_lag","FirstDiff_CIPS","FirstDiff_sig","Decision"
    ) %in% names(tab_cips_primary)),
    all(c(
      "Variable","Difference","Lag","Manual_CIPS","mean_BIC"
    ) %in% names(tab_cips_sens)),
    all(c(
      "Statistic","Family","Raw","Bootstrap_p","Bootstrap_sig"
    ) %in% names(westerlund_compact)),
    TRUE,
    TRUE
  ),
  stringsAsFactors=FALSE
)

write.csv(
  publication_table_cleanup_audit,
  file.path(AUDIT_DIR,"publication_table_cleanup_audit.csv"),
  row.names=FALSE
)


# ============================================================
# 21. REVIEWER-ISSUE OUTPUT MAP
# ============================================================

# ============================================================

reviewer_map <- data.frame(
  Issue=c(
    "Small N mean-group fragility",
    "CCE standard-error discrepancy",
    "Exact variable definitions",
    "CS-ARDL fast adjustment",
    "Model N and fit statistics",
    "AMG vs CCE-MG FD inference",
    "CIPS lag zero",
    "FE-DK lag two",
    "Cointegration before CS-ARDL long run",
    "Country-specific heterogeneity",
    "Excluded SAARC members",
    "Total CO2 comparability",
    "Interaction sign instability",
    "Remittance estimator/horizon sensitivity",
    "Marginal-effect uncertainty",
    "Dynamic model execution integrity",
    "Exact missing-year sample justification",
    "Frozen CO2 source lineage",
    "CS-ARDL cross-sectional-average lag choice"
  ),
  Revision_output=c(
    "table_country_specific_cce_coefficients.csv; table_cce_leave_one_country_out.csv; table_cce_smallN_inference_sensitivity.csv",
    "canonical_cce_inference.csv; cce_inference_reconciliation_note.txt",
    "table_data_description.csv; source_reconciliation.csv",
    "csardl_adjustment_speed_diagnostic.csv; csardl_long_run_interpretation_rule.txt",
    "table_model_sample_fit_audit.csv; table_dynamic_model_metadata.csv",
    "table_main_models.csv; table_dynamic_csardl_amg.csv; explicit discussion required",
    "table_cips_lag_sensitivity.csv; table_cips_bic_selected.csv; cips_country_information_criterion_audit.csv",
    "table_fe_dk_lag_sensitivity.csv",
    "table_westerlund_cointegration.csv; cointegration_gate.csv",
    "table_country_specific_cce_coefficients.csv",
    "table_sample_eligibility_audit.csv; sample_selection_consistency_flag.csv",
    "table_alt_outcome_co2_per_capita.csv",
    "table_main_models.csv; table_dynamic_csardl_amg.csv; table_cce_leave_one_country_out.csv",
    "table_main_models.csv; table_dynamic_csardl_amg.csv",
    "table_marginal_REM_given_FD.csv; table_marginal_FD_given_REM.csv; marginal_effect_uncertainty_audit.csv",
    "dynamic_model_execution_audit.csv",
    "table_sample_eligibility_audit.csv",
    "co2_source_identification_audit.csv; co2_source_identification_choice.csv; co2_source_lineage_note.txt",
    "table_csardl_csa_lag_sensitivity.csv; table_csardl_csa_lag_stability.csv; csardl_csa_lag_sensitivity_audit.csv"
  ),
  stringsAsFactors=FALSE
)
write.csv(
  reviewer_map,
  file.path(AUDIT_DIR,"reviewer_issue_output_map.csv"),
  row.names=FALSE
)

# ============================================================
# 21B. DOCUMENTATION BLOCKER
# ============================================================

co2_documentation_blocker <- !isTRUE(co2_source_verified)

documentation_blockers <- data.frame(
  Blocker="Frozen CO2 source lineage unresolved",
  Active=co2_documentation_blocker,
  Consequence=paste(
    "Source reconciliation, eight-country eligibility, and",
    "alternative CO2-per-capita robustness remain documentation-blocked",
    "until either exact current-release identity or the conservative",
    "official-source release-vintage criterion verifies the lineage."
  ),
  Resolution=paste(
    "Run the official EDGAR lineage audit and retain the frozen submitted",
    "outcome in all main regressions. Accept source-family provenance only",
    "under the pre-specified conservative vintage-reconciliation gate."
  ),
  stringsAsFactors=FALSE
)

write.csv(
  documentation_blockers,
  file.path(AUDIT_DIR,"documentation_blockers.csv"),
  row.names=FALSE
)

# ============================================================
# 22. PUBLICATION AUDIT
# ============================================================

# Lock manifest must exist before the required-file check.
final_lock <- data.frame(
  Item=c(
    "Pipeline_version",
    "Research_question_locked",
    "Main_sample_locked",
    "Primary_CCE_locked",
    "Primary_FE_DK_lag_locked",
    "Primary_CSARDL_CSA_lag_locked",
    "Required_CSARDL_sensitivity_lags",
    "Optional_CSARDL_diagnostic_lags",
    "CIPS_lag_grid_locked",
    "Westerlund_bootstrap_locked",
    "Further_model_expansion_allowed"
  ),
  Value=c(
    "public replication pipeline 1.0.1",
    "FD x REM moderation of lnCO2",
    paste(MAIN_COUNTRIES,collapse="; "),
    "plm::pcce model='mg'",
    as.character(PRIMARY_DK_LAG),
    as.character(PRIMARY_CSARDL_CSA_LAG),
    paste(CSARDL_REQUIRED_LAGS,collapse=","),
    paste(CSARDL_OPTIONAL_LAGS,collapse=","),
    paste(CIPS_LAGS,collapse=","),
    as.character(WESTERLUND_BOOT),
    "NO — execution fixes only"
  ),
  stringsAsFactors=FALSE
)

write.csv(
  final_lock,
  file.path(AUDIT_DIR,"FINAL_LOCK_MANIFEST.csv"),
  row.names=FALSE
)

required_files <- c(
  file.path(CSV_DIR,"table_data_description.csv"),
  file.path(CSV_DIR,"table_descriptive_statistics.csv"),
  file.path(CSV_DIR,"table_vif.csv"),
  file.path(CSV_DIR,"table_bp_lm.csv"),
  file.path(CSV_DIR,"table_cips_lag_sensitivity.csv"),
  file.path(CSV_DIR,"table_cips_primary_bic.csv"),
  file.path(CSV_DIR,"table_main_models.csv"),
  file.path(CSV_DIR,"table_within_centered_robustness.csv"),
  file.path(CSV_DIR,"table_residual_cross_section_dependence.csv"),
  file.path(CSV_DIR,"table_fe_dk_lag_sensitivity.csv"),
  file.path(CSV_DIR,"table_model_sample_fit_audit.csv"),
  file.path(CSV_DIR,"table_cce_leave_one_country_out.csv"),
  file.path(CSV_DIR,"table_dynamic_csardl_amg.csv"),
  file.path(CSV_DIR,"table_dynamic_model_metadata.csv"),
  file.path(AUDIT_DIR,"canonical_cce_inference.csv"),
  file.path(AUDIT_DIR,"cointegration_gate.csv"),
  file.path(AUDIT_DIR,"dynamic_model_execution_audit.csv"),
  file.path(AUDIT_DIR,"marginal_effect_uncertainty_audit.csv"),
  file.path(AUDIT_DIR,"latex_export_audit.csv"),
  file.path(AUDIT_DIR,"reviewer_issue_output_map.csv"),
  file.path(AUDIT_DIR,"FINAL_LOCK_MANIFEST.csv"),
  file.path(AUDIT_DIR,"co2_source_identification_audit.csv"),
  file.path(AUDIT_DIR,"co2_source_identification_choice.csv"),
  file.path(AUDIT_DIR,"wdi_co2_api_availability_audit.csv"),
  file.path(AUDIT_DIR,"edgar_release_download_parse_audit.csv"),
  file.path(AUDIT_DIR,"edgar_parser_note.txt"),
  file.path(AUDIT_DIR,"edgar_citation_note.txt"),
  file.path(AUDIT_DIR,"co2_vintage_reconciliation_audit.csv"),
  file.path(AUDIT_DIR,"westerlund_object_structure.txt"),
  file.path(AUDIT_DIR,"westerlund_parse_audit.csv"),
  file.path(AUDIT_DIR,"cips_verification_audit.csv"),
  file.path(AUDIT_DIR,"csardl_csa_lag_sensitivity_audit.csv"),
  file.path(AUDIT_DIR,"csardl_lag_policy_audit.csv"),
  file.path(AUDIT_DIR,"cce_inference_extraction_audit.csv"),
  file.path(AUDIT_DIR,"documentation_blockers.csv"),
  file.path(AUDIT_DIR,"source_release_reconciliation_summary.csv"),
  file.path(AUDIT_DIR,"source_release_reconciliation_note.txt"),
  file.path(AUDIT_DIR,"sample_eligibility_interpretation.csv"),
  file.path(AUDIT_DIR,"publication_table_cleanup_audit.csv"),
  file.path(CSV_DIR,"table_csardl_csa_lag_sensitivity.csv"),
  file.path(CSV_DIR,"table_csardl_csa_lag_stability.csv")
)

if (exists("edgar_release_audit") &&
    any(edgar_release_audit$Download_parse_OK %in% TRUE)) {
  required_files <- c(
    required_files,
    file.path(AUDIT_DIR,"edgar_frozen_155_match_detail.csv")
  )
}

if (REQUIRE_ELIGIBILITY_AUDIT && isTRUE(co2_source_verified)) {
  required_files <- c(
    required_files,
    file.path(CSV_DIR,"table_sample_eligibility_audit.csv")
  )
}
if (REQUIRE_WESTERLUND) {
  required_files <- c(
    required_files,
    file.path(CSV_DIR,"table_westerlund_cointegration.csv")
  )
}
if (REQUIRE_ALT_CO2 && isTRUE(co2_source_verified)) {
  required_files <- c(
    required_files,
    file.path(CSV_DIR,"table_alt_outcome_co2_per_capita.csv")
  )
}

dynamic_models_pass <- if (exists("dynamic_execution_audit")) {
  req <- if ("Required" %in% names(dynamic_execution_audit)) {
    dynamic_execution_audit$Required
  } else {
    rep(TRUE,nrow(dynamic_execution_audit))
  }
  all(dynamic_execution_audit$Pass[req])
} else FALSE

latex_core_pass <- if (exists("latex_export_status")) {
  core_tex <- c(
    "data_description","cips_primary","main_models",
    "residual_cd","fe_dk_lag","model_fit","smallN",
    "loo","dynamic","csardl_lag_sensitivity","marginal_rem","marginal_fd"
  )
  all(latex_export_status[core_tex])
} else FALSE

source_reconciliation_ok <- (
  exists("source_reconciliation_audit_complete") &&
  isTRUE(source_reconciliation_audit_complete)
)

eligibility_ok <- (
  nrow(eligibility)>0L &&
  all(c(
    "missing_years_CO2","missing_years_FD",
    "missing_years_REM","missing_years_GDP",
    "missing_years_EN"
  ) %in% names(eligibility))
)

alt_co2_ok <- nrow(alt_out)>0L

audit <- data.frame(
  Check=c(
    "Frozen panel balanced and complete",
    "Legacy numerical fingerprint reproduced",
    "Raw interaction reconstruction exact",
    "Frozen CO2 source identified and verified",
    "Source reconciliation audit completed and release differences documented",
    "Eligibility audit completed with exact missing years",
    "CIPS manual/BIC verification completed",
    "Westerlund bootstrap cointegration executed",
    "Alternative CO2-per-capita robustness executed",
    "Canonical CCE-MG inference extracted",
    "No duplicate static CCE in dynamic table",
    "CS-ARDL and AMG executed and parsed",
    "Required CS-ARDL CSA lag sensitivity q=1,2 completed",
    "Optional CS-ARDL q=3 attempted",
    "LOO CCE-MG sensitivity completed",
    "Country-specific CCE coefficients extracted",
    "FE-DK lag sensitivity completed",
    "Model observation/fit audit completed",
    "Marginal-effect uncertainty estimated",
    "Core LaTeX revision tables exported",
    "Required computational output files exist"
  ),
  Pass=c(
    all(panel_lock$complete_core) &&
      all(panel_lock$n==(END_YEAR-START_YEAR+1L)),
    all(legacy_check$pass),
    max(abs(d$INT_check_diff),na.rm=TRUE)<1e-6,
    if (co2_documentation_blocker) NA else isTRUE(co2_source_verified),
    if (co2_documentation_blocker) NA else source_reconciliation_ok,
    if (co2_documentation_blocker) NA else eligibility_ok,
    (!REQUIRE_CIPS_MANUAL_VERIFY) || isTRUE(cips_verification_pass),
    (!REQUIRE_WESTERLUND) ||
      (!is.null(westerlund_result) &&
       !inherits(westerlund_result,"error") &&
       exists("westerlund_parse_ok") &&
       isTRUE(westerlund_parse_ok) &&
       nrow(westerlund_compact)==4L),
    if (co2_documentation_blocker) NA else
      ((!REQUIRE_ALT_CO2) || alt_co2_ok),
    !inherits(cce_mg,"error") &&
      isTRUE(cce_inference_extraction_pass),
    !(nrow(tab_dynamic)>0 &&
      any(
        tab_dynamic$Model %in% c("static_cce","Static CCE"),
        na.rm=TRUE
      )),
    (!REQUIRE_DYNAMIC_MODELS) || dynamic_models_pass,
    (!REQUIRE_CSARDL_LAG_SENSITIVITY) ||
      isTRUE(csardl_lag_sensitivity_pass),
    isTRUE(csardl_optional_lag_attempted),
    nrow(tab_loo)>0,
    nrow(country_cce)>0,
    nrow(fe_dk_sensitivity)>0,
    nrow(model_audit)>0,
    (!REQUIRE_MARGINAL_CI) || isTRUE(marginal_ci_available),
    latex_core_pass,
    all(file.exists(required_files))
  ),
  Status=c(
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    if (co2_documentation_blocker) "DOCUMENTATION_BLOCKER" else "COMPUTATIONAL",
    if (co2_documentation_blocker) "BLOCKED_BY_CO2_LINEAGE" else "COMPUTATIONAL",
    if (co2_documentation_blocker) "BLOCKED_BY_CO2_LINEAGE" else "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    if (co2_documentation_blocker) "BLOCKED_BY_CO2_LINEAGE" else "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "OPTIONAL_DIAGNOSTIC",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL",
    "COMPUTATIONAL"
  ),
  stringsAsFactors=FALSE
)

write.csv(
  audit,
  file.path(AUDIT_DIR,"publication_audit.csv"),
  row.names=FALSE
)

computational_rows <- audit$Status=="COMPUTATIONAL"
computational_audit_passed <- all(
  audit$Pass[computational_rows] %in% TRUE
)

publication_ready <- (
  computational_audit_passed &&
  !co2_documentation_blocker
)

publication_status <- data.frame(
  Computational_audit_passed=computational_audit_passed,
  CO2_documentation_blocker_active=co2_documentation_blocker,
  Publication_ready=publication_ready,
  Note=if (publication_ready) {
    "All computational and documentation gates passed."
  } else if (computational_audit_passed && co2_documentation_blocker) {
    paste(
      "Computational revision pipeline passed.",
      "Publication readiness remains blocked only by unresolved",
      "frozen CO2 source lineage and its dependent documentation outputs."
    )
  } else {
    "At least one mandatory computational gate failed."
  },
  stringsAsFactors=FALSE
)

write.csv(
  publication_status,
  file.path(AUDIT_DIR,"publication_status.csv"),
  row.names=FALSE
)

# Additional scientific flags that do not automatically fail the code,
# but MUST be addressed in the manuscript/response letter.
scientific_flags <- data.frame(
  Flag=c(
    "Objective eligibility set differs from submitted 5-country set",
    "CS-ARDL short-run lnGDP exactly duplicates CCE-MG lnGDP",
    "Westerlund evidence is not strong in both statistic families",
    "CCE-MG interaction sign unstable under leave-one-out",
    "Primary interaction remains statistically insignificant",
    "AMG and CCE-MG differ materially in FD inference",
    "CIPS primary classification contains an inconclusive variable",
    "Marginal-effect confidence intervals include zero throughout",
    "Multiple CO2 sources reproduce the frozen series within strict tolerance",
    "CO2 source family verified with minor release-vintage differences",
    "At least one current public source release differs from the frozen study vintage",
    "CS-ARDL short-run interaction sign changes across CSA lags"
  ),
  Triggered=c(
    if (exists("eligibility_flag") && nrow(eligibility_flag)>0)
      !eligibility_flag$exact_match else NA,
    if (nrow(lngdp_audit)>0)
      lngdp_audit$exact_or_near_duplicate else NA,
    if (is.na(strong_cointegration_support)) NA
      else !strong_cointegration_support,
    if (nrow(loo_int)>0)
      length(unique(sign(
        loo_int$Estimate[is.finite(loo_int$Estimate)]
      )))>1 else NA,
    if (nrow(tab_main)>0) {
      p <- subset(
        tab_main,Model=="CCE-MG" & term=="INT_centered"
      )$p_value
      length(p)==1 && p>=0.05
    } else NA,
    if (nrow(tab_dynamic)>0 && nrow(tab_main)>0) {
      p1 <- subset(
        tab_main,Model=="CCE-MG" & term=="FD_c"
      )$p_value
      p2 <- subset(
        tab_dynamic,
        Model=="AMG" & Section=="Mean group" & term=="FD_c"
      )$p_value
      length(p1)==1 && length(p2)==1 &&
        ((p1<0.05)!=(p2<0.05))
    } else NA,
    if (nrow(tab_cips_primary)>0)
      any(tab_cips_primary$Decision=="Inconclusive")
      else NA,
    if (!is.null(me) && marginal_ci_available)
      all(me$REM_given_FD$CI95_lo <= 0 &
          me$REM_given_FD$CI95_hi >= 0)
      else NA,
    if (exists("co2_source_ambiguous"))
      isTRUE(co2_source_ambiguous) else NA,
    if (exists("co2_source_vintage_consistent") &&
        exists("co2_source_exact_current_release"))
      isTRUE(co2_source_vintage_consistent) &&
      !isTRUE(co2_source_exact_current_release) else NA,
    if (exists("source_reconciliation") &&
        nrow(source_reconciliation)>0L)
      any(!source_reconciliation$strict_exact_pass,na.rm=TRUE) else NA,
    if (nrow(tab_csardl_lag_sensitivity)>0) {
      zz <- subset(
        tab_csardl_lag_sensitivity,
        Section=="Short run" & term=="INT_centered"
      )
      sg <- sign(zz$Estimate[is.finite(zz$Estimate)])
      length(sg)>0 && length(unique(sg))>1
    } else NA
  ),
  Required_action=c(
    "If TRUE, do not defend the five-country sample solely on full-data availability. Reassess the sample rule or explain the objective exclusion criterion with exact missing years.",
    "If TRUE, inspect the CS-ARDL object/extraction before using the result.",
    "If TRUE, do not frame CS-ARDL long-run coefficients as an established equilibrium relation; describe the evidence as partial or absent.",
    "If TRUE, emphasize small-N sensitivity and avoid directional moderation claims.",
    "Use 'no statistically robust evidence' language; never infer absence of moderation.",
    "Discuss estimator-dependent FD inference explicitly; do not claim FD is uniformly insignificant.",
    "If TRUE, describe integration evidence as mixed for the affected variable and avoid overconfident order-of-integration language.",
    "If TRUE, present the marginal-effect profile as descriptive/illustrative and avoid claiming a statistically supported moderation gradient.",
    "If TRUE, report the source-identification ambiguity transparently and do not claim a unique lineage unless additional metadata resolves it.",
    "If TRUE, state that the frozen study extract is retained for the submitted regressions and that the current official IEA-EDGAR release differs only by minor retrospective vintage revisions; do not claim exact current-release identity.",
    "If TRUE, report current-release revisions or missing historical observations transparently, retain the frozen study-vintage panel, and do not claim that live-source data are numerically identical to the study extract.",
    "If TRUE, discuss CS-ARDL sensitivity to the cross-sectional-average lag and avoid directional claims based on a single q choice."
  ),
  stringsAsFactors=FALSE
)
write.csv(
  scientific_flags,
  file.path(AUDIT_DIR,"scientific_revision_flags.csv"),
  row.names=FALSE
)

# Session info and reproducibility manifest.
capture.output(sessionInfo(),file=file.path(REP_DIR,"sessionInfo.txt"))
manifest <- data.frame(
  file=list.files(OUT_DIR,recursive=TRUE,full.names=TRUE),
  stringsAsFactors=FALSE
)
manifest$size_bytes <- file.info(manifest$file)$size
manifest$relative_path <- sub(paste0("^",gsub("\\\\","/",normalizePath(OUT_DIR,winslash="/")),"/"),"",
                              gsub("\\\\","/",normalizePath(manifest$file,winslash="/",mustWork=FALSE)))
write.csv(manifest[,c("relative_path","size_bytes")],
          file.path(REP_DIR,"output_manifest.csv"),row.names=FALSE)

# ============================================================
# 23. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================================\n")
cat("SAARC REPLICATION PIPELINE 1.0.1 COMPLETED\n")
cat("============================================================\n")
cat("Output directory:",OUT_DIR,"\n")
cat("Computational audit passed:",computational_audit_passed,"\n")
cat("CO2 documentation blocker active:",co2_documentation_blocker,"\n")
cat("Publication ready:",publication_ready,"\n\n")

print(audit)

cat("\nPublication status:\n")
print(publication_status)

cat("\nScientific flags requiring manuscript-level judgment:\n")
print(scientific_flags)

if (!computational_audit_passed) {
  stop(
    paste(
      "Mandatory computational audit failed.",
      "Inspect the audits directory before revising the manuscript."
    )
  )
}

if (co2_documentation_blocker) {
  stop(
    paste(
      "Computational audit PASSED, but publication readiness is blocked",
      "only by unresolved frozen CO2 source lineage.",
      "Inspect documentation_blockers.csv and",
      "co2_source_identification_audit.csv."
    )
  )
}

cat("\nAll computational and documentation revision gates passed.\n")
cat("Next step: lock results, revise the manuscript, and prepare the point-by-point response.\n")
