
# ============================================================
# SEM ANALYSIS — WVS WAVE 7, INDIA
# Economic insecurity, interpersonal trust and confidence
# in political and legal institutions
#
# KU Leuven | Structural Equation Modelling
#
# Input: F00017091-WVS_Wave_7_India_Excel_v6.0.xlsx
# Output: CSV tables, model summaries and diagnostics
#
# Run from the top in a fresh R session.
# ============================================================


# ============================================================
# 0. SETTINGS AND PACKAGES
# ============================================================

# Set TRUE to run the time-consuming PSU bootstrap.
# First test the full script with FALSE.
RUN_BOOTSTRAP <- FALSE

# Set 20 for a pilot, 1000 for the main sensitivity analysis.
BOOTSTRAP_REPS <- 1000
BOOTSTRAP_SEED <- 20261130

# Save results to a folder in the current working directory.
OUTPUT_DIR <- "results"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

required_packages <- c("readxl", "lavaan")

missing_packages <- setdiff(
  required_packages,
  rownames(installed.packages())
)

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(readxl)
library(lavaan)

cat("lavaan version:", as.character(packageVersion("lavaan")), "\n")

save_csv <- function(x, filename) {
  write.csv(
    x,
    file.path(OUTPUT_DIR, filename),
    row.names = FALSE,
    na = ""
  )
}

save_summary <- function(fit, filename) {
  capture.output(
    summary(
      fit,
      standardized = TRUE,
      fit.measures = TRUE,
      rsquare = TRUE,
      ci = TRUE
    ),
    file = file.path(OUTPUT_DIR, filename)
  )
}

check_fit <- function(fit, name) {
  if (!lavInspect(fit, "converged")) {
    stop(paste(name, "did not converge."))
  }
  cat(name, ": converged\n")
}

extract_effects <- function(fit, model_name) {
  p <- parameterEstimates(
    fit,
    standardized = TRUE,
    ci = TRUE
  )
  
  labels <- c(
    "a", "b", "cprime", "indirect",
    "indirect_probit_product", "direct", "total"
  )
  
  p <- p[
    p$label %in% labels,
    c(
      "label", "est", "se", "pvalue",
      "ci.lower", "ci.upper", "std.all"
    ),
    drop = FALSE
  ]
  
  p$model <- model_name
  rownames(p) <- NULL
  p
}

extract_fit <- function(fit, model_name) {
  metrics <- c(
    "chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.scaled", "tli.scaled", "rmsea.scaled",
    "srmr"
  )
  
  values <- fitMeasures(fit, metrics)
  
  data.frame(
    model = model_name,
    n = lavInspect(fit, "nobs"),
    as.list(values),
    check.names = FALSE
  )
}


# ============================================================
# 1. INTERACTIVE DATA IMPORT
# ============================================================

# REQUIRED DATASET:
# F00017091-WVS_Wave_7_India_Excel_v6.0.xlsx
#
# Download the original WVS Wave 7 India Excel v6.0
# dataset from the World Values Survey.
#
# When the file browser opens, select that Excel file.
# Do not select the codebook or questionnaire PDF.
#
# No system-specific file location is needed.

cat("\nSelect the WVS Wave 7 India Excel dataset.\n")

input_file <- file.choose()

if (!grepl("\\.xlsx?$", input_file, ignore.case = TRUE)) {
  stop("Please select an Excel .xlsx or .xls file.")
}

raw <- read_excel(
  input_file,
  .name_repair = "minimal"
)

# Original headers may contain descriptions after a colon.
# Keep the WVS variable identifiers only.
names(raw) <- trimws(sub(":.*$", "", names(raw)))

if (anyDuplicated(names(raw))) {
  stop("Duplicate variable names after cleaning headers.")
}

cat("Imported observations:", nrow(raw), "\n")
cat("Imported variables:", ncol(raw), "\n")

# The previously analyzed India v6.0 file had N = 1692.
if (nrow(raw) != 1692) {
  stop(
    "Unexpected sample size. Expected 1692 rows. ",
    "Verify the selected WVS India v6.0 file."
  )
}


# ============================================================
# 2. VARIABLES AND DATA PREPARATION
# ============================================================

insecurity_items <- c("Q51", "Q53", "Q54", "Q55")

trust_items <- c(
  "Q59", "Q60", "Q61", "Q62", "Q63"
)

distant_trust_items <- c("Q61", "Q62", "Q63")

confidence_items <- c(
  "Q69", "Q70", "Q71", "Q72", "Q73", "Q74"
)

ordered_items <- c(
  insecurity_items,
  trust_items,
  confidence_items
)

controls <- c(
  "Q260", "Q262", "Q275", "Q279", "H_URBRURAL"
)

design_variables <- c(
  "W_WEIGHT", "I_PSU", "N_REGION_ISO"
)

required_variables <- unique(c(
  ordered_items,
  "Q57",
  controls,
  design_variables
))

missing_variables <- setdiff(
  required_variables,
  names(raw)
)

if (length(missing_variables) > 0) {
  stop(
    "Required WVS variables missing: ",
    paste(missing_variables, collapse = ", ")
  )
}

# Convert required variables to numeric.
# Preserve original respondent row order.
dat4 <- as.data.frame(
  lapply(
    raw[, required_variables],
    function(x) suppressWarnings(as.numeric(x))
  )
)

# WVS negative codes denote non-substantive responses.
# Do not apply this rule to survey weights or design IDs.
survey_vars <- design_variables
substantive_vars <- setdiff(
  required_variables,
  survey_vars
)

dat4[substantive_vars] <- lapply(
  dat4[substantive_vars],
  function(x) {
    x[!is.na(x) & x < 0] <- NA_real_
    x
  }
)

# Validate original four-category response scales.
for (v in ordered_items) {
  if (!all(is.na(dat4[[v]]) | dat4[[v]] %in% 1:4)) {
    stop(paste("Unexpected ordinal coding in", v))
  }
}

# Reverse-code indicators:
# Economic insecurity: higher = more insecurity
# Interpersonal trust: higher = more trust
# Institutional confidence: higher = more confidence
#
# All selected items originally use four categories,
# with lower numbers representing more of the construct
# for trust/confidence, or more frequent deprivation.

dat4[ordered_items] <- lapply(
  dat4[ordered_items],
  function(x) 5 - x
)

# Generalized trust: Q57
# 1 = most people can be trusted -> 1
# 2 = need to be careful       -> 0
dat4$GeneralTrust <- ifelse(
  dat4$Q57 == 1, 1,
  ifelse(dat4$Q57 == 2, 0, NA_real_)
)

# Covariates
# Q260: 1 male, 2 female
dat4$female <- ifelse(
  dat4$Q260 %in% c(1, 2),
  as.numeric(dat4$Q260 == 2),
  NA_real_
)

# Age in decades, centered at 40 years
dat4$age10 <- (dat4$Q262 - 40) / 10

# Education: original ISCED-coded variable, 0-8
# Treated as a numeric covariate, as in prior analysis.
dat4$education <- ifelse(
  dat4$Q275 %in% 0:8,
  dat4$Q275,
  NA_real_
)

# Employment: Q279 categories 1-8
# Reference category = 1, full-time employee
employment_names <- c(
  "parttime",
  "selfemployed",
  "retired",
  "homemaker",
  "student",
  "unemployed",
  "other"
)

dat4$Q279[!dat4$Q279 %in% 1:8] <- NA_real_

for (j in 2:8) {
  nm <- employment_names[j - 1]
  
  dat4[[nm]] <- ifelse(
    is.na(dat4$Q279),
    NA_real_,
    as.numeric(dat4$Q279 == j)
  )
}

# H_URBRURAL: 1 urban, 2 rural
stopifnot(
  all(is.na(dat4$H_URBRURAL) |
        dat4$H_URBRURAL %in% c(1, 2))
)

dat4$area_group2 <- ifelse(
  is.na(dat4$H_URBRURAL),
  NA_real_,
  as.numeric(dat4$H_URBRURAL == 2)
)

covariates <- c(
  "female", "age10", "education",
  employment_names, "area_group2"
)

# Survey design information
dat4$survey_weight <- dat4$W_WEIGHT
dat4$survey_psu <- dat4$I_PSU
dat4$survey_region <- dat4$N_REGION_ISO

# Validate weights and PSU identifiers
if (any(
  !is.finite(dat4$survey_weight) |
  dat4$survey_weight <= 0
)) {
  stop("Invalid W_WEIGHT values.")
}

if (anyNA(dat4$survey_psu)) {
  stop("Missing PSU identifiers.")
}

cat("\n===== DATA PREPARATION COMPLETE =====\n")
cat("Original N:", nrow(dat4), "\n")
cat("Unique PSUs:", length(unique(dat4$survey_psu)), "\n")
cat("Regions:", length(unique(dat4$survey_region)), "\n")


# ============================================================
# 3. DESCRIPTIVE STATISTICS AND MISSINGNESS
# ============================================================

descriptive_variables <- unique(c(
  ordered_items,
  "GeneralTrust",
  covariates
))

item_missingness <- data.frame(
  variable = descriptive_variables,
  valid_n = sapply(
    descriptive_variables,
    function(v) sum(!is.na(dat4[[v]]))
  )
)

item_missingness$missing_n <-
  nrow(dat4) - item_missingness$valid_n

item_missingness$missing_pct <- round(
  100 * item_missingness$missing_n / nrow(dat4),
  2
)

save_csv(
  item_missingness,
  "01_item_missingness.csv"
)

response_distributions <- do.call(
  rbind,
  lapply(ordered_items, function(v) {
    x <- table(dat4[[v]], useNA = "no")
    
    data.frame(
      variable = v,
      response = names(x),
      n = as.integer(x),
      pct = round(100 * as.numeric(x) / sum(x), 2)
    )
  })
)

save_csv(
  response_distributions,
  "02_response_distributions.csv"
)


# ============================================================
# 4. PRIMARY COMPLETE-CASE SAMPLE
# ============================================================

needed_primary <- c(ordered_items, covariates)

analysis_dat <- dat4[
  complete.cases(dat4[, needed_primary, drop = FALSE]),
  ,
  drop = FALSE
]

cat("\nPrimary complete-case N:", nrow(analysis_dat), "\n")

# Previously obtained N = 1335.
# Stop if the result differs rather than silently
# reproducing a different analysis.
if (nrow(analysis_dat) != 1335) {
  stop(
    "Primary N differs from the previous analysis ",
    "(expected 1335). Check coding and data version."
  )
}

# Check that all employment dummies vary.
stopifnot(
  all(vapply(
    analysis_dat[employment_names],
    function(x) length(unique(x)) > 1,
    logical(1)
  ))
)

# Confirm full-time reference category exists.
stopifnot(
  any(
    rowSums(
      analysis_dat[, employment_names, drop = FALSE]
    ) == 0
  )
)

cov_string <- paste(covariates, collapse = " + ")


# ============================================================
# 5. CONFIRMATORY FACTOR ANALYSIS
# ============================================================

measurement <- '
  Insecurity =~ Q51 + Q53 + Q54 + Q55

  Trust =~ Q59 + Q60 + Q61 + Q62 + Q63

  Confidence =~ Q69 + Q70 + Q71 +
                Q72 + Q73 + Q74
'

fit_cfa <- cfa(
  measurement,
  data = analysis_dat,
  ordered = ordered_items,
  estimator = "WLSMV",
  std.lv = TRUE
)

check_fit(fit_cfa, "Three-factor CFA")

save_summary(
  fit_cfa,
  "03_CFA_summary.txt"
)

save_csv(
  subset(
    parameterEstimates(
      fit_cfa,
      standardized = TRUE,
      ci = TRUE
    ),
    op == "=~"
  ),
  "04_CFA_factor_loadings.csv"
)

save_csv(
  extract_fit(fit_cfa, "Three-factor CFA"),
  "05_CFA_fit.csv"
)


# ============================================================
# 6. PRIMARY MEDIATION SEM
# ============================================================

# Baseline model: no demographic controls
baseline <- paste0(
  measurement, '
  Trust ~ a*Insecurity
  Confidence ~ b*Trust + cprime*Insecurity

  indirect := a*b
  direct := cprime
  total := cprime + a*b
'
)

# Adjusted model: same respondents, with controls
adjusted <- paste0(
  measurement,
  "\nTrust ~ a*Insecurity + ", cov_string,
  "\nConfidence ~ b*Trust + cprime*Insecurity + ",
  cov_string,
  "\nindirect := a*b",
  "\ndirect := cprime",
  "\ntotal := cprime + a*b"
)

fit_base_same <- sem(
  baseline,
  data = analysis_dat,
  ordered = ordered_items,
  estimator = "WLSMV",
  missing = "listwise",
  std.lv = TRUE
)

fit_adjusted <- sem(
  adjusted,
  data = analysis_dat,
  ordered = ordered_items,
  estimator = "WLSMV",
  missing = "listwise",
  std.lv = TRUE
)

check_fit(fit_base_same, "Baseline SEM")
check_fit(fit_adjusted, "Adjusted SEM")

save_summary(
  fit_base_same,
  "06_baseline_SEM_summary.txt"
)

save_summary(
  fit_adjusted,
  "07_adjusted_SEM_summary.txt"
)

primary_effects <- rbind(
  extract_effects(fit_base_same, "Baseline"),
  extract_effects(fit_adjusted, "Adjusted")
)

save_csv(
  primary_effects,
  "08_primary_effects.csv"
)

primary_fit <- rbind(
  extract_fit(fit_base_same, "Baseline"),
  extract_fit(fit_adjusted, "Adjusted")
)

save_csv(
  primary_fit,
  "09_primary_model_fit.csv"
)

primary_r2 <- inspect(fit_adjusted, "r2")

save_csv(
  data.frame(
    variable = names(primary_r2),
    r_squared = as.numeric(primary_r2)
  ),
  "10_adjusted_R_squared.csv"
)

cat("\n===== PRIMARY SEM RESULTS =====\n")
print(primary_effects)


# ============================================================
# 7. SENSITIVITY: DISTANT INTERPERSONAL TRUST
# ============================================================

# Alternative mediator:
# Q61 = first-time met
# Q62 = other religion
# Q63 = other nationality
#
# All other model specifications remain unchanged.

measurement_distant <- '
  Insecurity =~ Q51 + Q53 + Q54 + Q55

  DistantTrust =~ Q61 + Q62 + Q63

  Confidence =~ Q69 + Q70 + Q71 +
                Q72 + Q73 + Q74
'

model_distant <- paste0(
  measurement_distant,
  "\nDistantTrust ~ a*Insecurity + ", cov_string,
  "\nConfidence ~ b*DistantTrust + cprime*Insecurity + ",
  cov_string,
  "\nindirect := a*b",
  "\ndirect := cprime",
  "\ntotal := cprime + a*b"
)

ordered_distant <- c(
  insecurity_items,
  distant_trust_items,
  confidence_items
)

needed_distant <- c(
  ordered_distant,
  covariates
)

dat_distant <- dat4[
  complete.cases(dat4[, needed_distant, drop = FALSE]),
  ,
  drop = FALSE
]

fit_distant <- sem(
  model_distant,
  data = dat_distant,
  ordered = ordered_distant,
  estimator = "WLSMV",
  missing = "listwise",
  std.lv = TRUE
)

check_fit(fit_distant, "Distant-trust SEM")

save_summary(
  fit_distant,
  "11_distant_trust_summary.txt"
)


# ============================================================
# 8. SENSITIVITY: BINARY GENERALIZED TRUST
# ============================================================

# Q57 is a single binary mediator.
# The regression to GeneralTrust is on a probit scale.
# Its coefficient product is NOT a natural indirect
# effect on the probability scale.

measurement_general <- '
  Insecurity =~ Q51 + Q53 + Q54 + Q55

  Confidence =~ Q69 + Q70 + Q71 +
                Q72 + Q73 + Q74
'

model_general <- paste0(
  measurement_general,
  "\nGeneralTrust ~ a*Insecurity + ", cov_string,
  "\nConfidence ~ b*GeneralTrust + cprime*Insecurity + ",
  cov_string,
  "\nindirect_probit_product := a*b",
  "\ndirect := cprime"
)

ordered_general <- c(
  insecurity_items,
  confidence_items,
  "GeneralTrust"
)

needed_general <- c(
  ordered_general,
  covariates
)

dat_general <- dat4[
  complete.cases(dat4[, needed_general, drop = FALSE]),
  ,
  drop = FALSE
]

fit_general <- sem(
  model_general,
  data = dat_general,
  ordered = ordered_general,
  estimator = "WLSMV",
  missing = "listwise",
  std.lv = TRUE
)

check_fit(fit_general, "Generalized-trust SEM")

save_summary(
  fit_general,
  "12_generalized_trust_summary.txt"
)

sensitivity_effects <- rbind(
  extract_effects(fit_adjusted, "Five-item trust"),
  extract_effects(fit_distant, "Distant trust"),
  extract_effects(fit_general, "Generalized trust")
)

save_csv(
  sensitivity_effects,
  "13_sensitivity_effects.csv"
)

sensitivity_fit <- rbind(
  extract_fit(fit_adjusted, "Five-item trust"),
  extract_fit(fit_distant, "Distant trust"),
  extract_fit(fit_general, "Generalized trust")
)

save_csv(
  sensitivity_fit,
  "14_sensitivity_fit.csv"
)


# ============================================================
# 9. COMMON-SAMPLE SENSITIVITY COMPARISON
# ============================================================

# Restrict all three mediator specifications to the
# same respondents, including valid Q57 responses.

needed_common <- unique(c(
  ordered_items,
  "GeneralTrust",
  covariates
))

dat_common <- dat4[
  complete.cases(dat4[, needed_common, drop = FALSE]),
  ,
  drop = FALSE
]

cat("\nCommon-sample N:", nrow(dat_common), "\n")

# Previous analysis used N = 1316.
if (nrow(dat_common) != 1316) {
  warning(
    "Common-sample N differs from previous N = 1316. ",
    "Inspect before interpreting comparisons."
  )
}

fit_common_five <- sem(
  adjusted,
  data = dat_common,
  ordered = ordered_items,
  estimator = "WLSMV",
  std.lv = TRUE
)

fit_common_distant <- sem(
  model_distant,
  data = dat_common,
  ordered = ordered_distant,
  estimator = "WLSMV",
  std.lv = TRUE
)

fit_common_general <- sem(
  model_general,
  data = dat_common,
  ordered = ordered_general,
  estimator = "WLSMV",
  std.lv = TRUE
)

check_fit(fit_common_five, "Common-sample five-item")
check_fit(fit_common_distant, "Common-sample distant")
check_fit(fit_common_general, "Common-sample generalized")

common_effects <- rbind(
  extract_effects(fit_common_five, "Five-item trust"),
  extract_effects(fit_common_distant, "Distant trust"),
  extract_effects(fit_common_general, "Generalized trust")
)

save_csv(
  common_effects,
  "15_common_sample_effects.csv"
)

common_fit <- rbind(
  extract_fit(fit_common_five, "Five-item trust"),
  extract_fit(fit_common_distant, "Distant trust"),
  extract_fit(fit_common_general, "Generalized trust")
)

save_csv(
  common_fit,
  "16_common_sample_fit.csv"
)


# ============================================================
# 10. SURVEY-WEIGHTED SEM
# ============================================================

# W_WEIGHT = post-stratification weight
# I_PSU = primary sampling unit
# N_REGION_ISO = geographic region; not assumed to be
# a verified sampling stratum.
#
# WLSMV + sampling.weights is supported in lavaan.
# WLSMV + ordered indicators + cluster is not supported
# in lavaan 0.6-21, hence the separate PSU bootstrap.

weighted_dat <- analysis_dat

stopifnot(
  all(is.finite(weighted_dat$survey_weight)),
  all(weighted_dat$survey_weight > 0),
  !anyNA(weighted_dat$survey_psu)
)

model_weighted <- adjusted

fit_unweighted_check <- sem(
  model_weighted,
  data = weighted_dat,
  ordered = ordered_items,
  estimator = "WLSMV",
  std.lv = TRUE
)

fit_weighted <- sem(
  model_weighted,
  data = weighted_dat,
  ordered = ordered_items,
  estimator = "WLSMV",
  sampling.weights = "survey_weight",
  sampling.weights.normalization = "total",
  std.lv = TRUE
)

check_fit(fit_unweighted_check, "Unweighted check")
check_fit(fit_weighted, "Weighted SEM")

weighted_results <- rbind(
  extract_effects(
    fit_unweighted_check,
    "Unweighted"
  ),
  extract_effects(
    fit_weighted,
    "Weighted"
  )
)

weighted_fit <- rbind(
  extract_fit(fit_unweighted_check, "Unweighted"),
  extract_fit(fit_weighted, "Weighted")
)

save_csv(
  weighted_results,
  "17_weighted_unweighted_effects.csv"
)

save_csv(
  weighted_fit,
  "18_weighted_unweighted_fit.csv"
)

save_summary(
  fit_weighted,
  "19_weighted_SEM_summary.txt"
)

# Kish effective sample size due to unequal weights only
w <- weighted_dat$survey_weight

kish_n <- sum(w)^2 / sum(w^2)

design_summary <- data.frame(
  sample_n = nrow(weighted_dat),
  kish_effective_n = kish_n,
  unique_psus = length(unique(weighted_dat$survey_psu)),
  geographic_regions = length(unique(weighted_dat$survey_region)),
  mean_weight = mean(w),
  min_weight = min(w),
  max_weight = max(w)
)

save_csv(
  design_summary,
  "20_survey_design_summary.csv"
)

cat("\n===== WEIGHTED SEM RESULTS =====\n")
print(weighted_results)


# ============================================================
# 11. OPTIONAL PSU CLUSTER BOOTSTRAP
# ============================================================

# Resamples entire PSUs with replacement.
#
# This is a cluster-bootstrap sensitivity analysis.
# It is not a fully design-consistent variance estimator
# for every feature of the original WVS survey design.
#
# The bootstrap estimates are UNSTANDARDIZED.
#
# For initial testing:
#   RUN_BOOTSTRAP <- TRUE
#   BOOTSTRAP_REPS <- 20
#
# For the final sensitivity analysis:
#   RUN_BOOTSTRAP <- TRUE
#   BOOTSTRAP_REPS <- 1000

if (RUN_BOOTSTRAP) {
  
  set.seed(BOOTSTRAP_SEED)
  
  psu_data <- split(
    weighted_dat,
    as.character(weighted_dat$survey_psu)
  )
  
  psu_ids <- names(psu_data)
  
  parameter_names <- c(
    "a", "b", "cprime", "indirect", "total"
  )
  
  boot_full <- matrix(
    NA_real_,
    nrow = BOOTSTRAP_REPS,
    ncol = length(parameter_names),
    dimnames = list(NULL, parameter_names)
  )
  
  boot_status <- rep("not_run", BOOTSTRAP_REPS)
  boot_warnings <- character(BOOTSTRAP_REPS)
  
  for (i in seq_len(BOOTSTRAP_REPS)) {
    
    sampled_psus <- sample(
      psu_ids,
      size = length(psu_ids),
      replace = TRUE
    )
    
    boot_dat <- do.call(
      rbind,
      psu_data[sampled_psus]
    )
    
    rownames(boot_dat) <- NULL
    
    warning_messages <- character(0)
    
    fit_boot <- tryCatch(
      withCallingHandlers(
        sem(
          model_weighted,
          data = boot_dat,
          ordered = ordered_items,
          estimator = "WLSMV",
          sampling.weights = "survey_weight",
          sampling.weights.normalization = "total",
          std.lv = TRUE
        ),
        warning = function(w) {
          warning_messages <<- c(
            warning_messages,
            conditionMessage(w)
          )
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) NULL
    )
    
    boot_warnings[i] <- paste(
      unique(warning_messages),
      collapse = " | "
    )
    
    if (is.null(fit_boot)) {
      
      boot_status[i] <- "error"
      
    } else if (!lavInspect(fit_boot, "converged")) {
      
      boot_status[i] <- "not_converged"
      
    } else {
      
      estimates <- parameterEstimates(fit_boot)
      
      values <- sapply(
        parameter_names,
        function(nm) {
          x <- estimates$est[
            estimates$label == nm
          ]
          
          if (length(x) == 1) x else NA_real_
        }
      )
      
      if (all(is.finite(values))) {
        boot_full[i, ] <- values
        boot_status[i] <- "success"
      } else {
        boot_status[i] <- "invalid_estimates"
      }
    }
    
    # Checkpoint every 100 replications
    if (i %% 100 == 0) {
      
      saveRDS(
        list(
          estimates = boot_full,
          status = boot_status,
          warnings = boot_warnings,
          completed = i
        ),
        file.path(
          OUTPUT_DIR,
          "bootstrap_checkpoint.rds"
        )
      )
      
      cat(
        "Bootstrap:", i, "/", BOOTSTRAP_REPS,
        "| successful:",
        sum(boot_status == "success"),
        "\n"
      )
    }
  }
  
  cat("\n===== BOOTSTRAP STATUS =====\n")
  print(table(boot_status))
  
  successful <- boot_full[
    boot_status == "success",
    ,
    drop = FALSE
  ]
  
  if (nrow(successful) < 100) {
    warning(
      "Fewer than 100 successful replications. ",
      "Do not interpret percentile intervals as final."
    )
  }
  
  if (nrow(successful) >= 100) {
    
    original <- parameterEstimates(fit_weighted)
    
    original_est <- sapply(
      parameter_names,
      function(nm) {
        original$est[original$label == nm]
      }
    )
    
    boot_summary <- data.frame(
      Parameter = parameter_names,
      Original_Estimate = as.numeric(original_est),
      Bootstrap_Mean = colMeans(successful),
      Bootstrap_SE = apply(successful, 2, sd),
      CI_Lower = apply(
        successful, 2, quantile, probs = 0.025
      ),
      CI_Upper = apply(
        successful, 2, quantile, probs = 0.975
      ),
      row.names = NULL
    )
    
    boot_summary$Excludes_Zero <- with(
      boot_summary,
      CI_Lower > 0 | CI_Upper < 0
    )
    
    save_csv(
      boot_summary,
      "21_cluster_bootstrap_results.csv"
    )
    
    print(boot_summary, digits = 4)
  }
  
  saveRDS(
    list(
      estimates = boot_full,
      status = boot_status,
      warnings = boot_warnings,
      seed = BOOTSTRAP_SEED
    ),
    file.path(
      OUTPUT_DIR,
      "cluster_bootstrap_full.rds"
    )
  )
  
} else {
  
  cat(
    "\nPSU bootstrap skipped. ",
    "Set RUN_BOOTSTRAP <- TRUE to run it.\n"
  )
}


# ============================================================
# 12. SESSION INFORMATION AND FINAL CHECKS
# ============================================================

capture.output(
  sessionInfo(),
  file = file.path(
    OUTPUT_DIR,
    "22_session_info.txt"
  )
)

cat("\n========================================\n")
cat("SEM ANALYSIS COMPLETED\n")
cat("========================================\n")
cat("Original sample:", nrow(dat4), "\n")
cat("Primary sample:", nrow(analysis_dat), "\n")
cat("Common sample:", nrow(dat_common), "\n")
cat("Results folder:", normalizePath(OUTPUT_DIR), "\n")
cat("Bootstrap enabled:", RUN_BOOTSTRAP, "\n")
cat("========================================\n")
round(
  fitMeasures(
    fit_cfa,
    c(
      "chisq.scaled",
      "df.scaled",
      "pvalue.scaled",
      "cfi.scaled",
      "tli.scaled",
      "rmsea.scaled",
      "rmsea.ci.lower.scaled",
      "rmsea.ci.upper.scaled",
      "srmr"
    )
  ),
  4
)
loadings_cfa <- subset(
  parameterEstimates(
    fit_cfa,
    standardized = TRUE,
    ci = TRUE
  ),
  op == "=~",
  select = c(
    lhs, rhs, est, se, pvalue,
    ci.lower, ci.upper, std.all
  )
)

print(loadings_cfa)
round(
  lavInspect(fit_cfa, "cor.lv"),
  3
)
lavInspect(fit_cfa, "converged")

lavInspect(fit_cfa, "post.check")

lavInspect(fit_cfa, "theta")
lavResiduals(
  fit_cfa,
  type = "cor"
)
fit_indices <- c(
  "npar",
  "chisq.scaled",
  "df.scaled",
  "pvalue.scaled",
  "cfi.scaled",
  "tli.scaled",
  "rmsea.scaled",
  "rmsea.ci.lower.scaled",
  "rmsea.ci.upper.scaled",
  "srmr"
)

round(
  rbind(
    Baseline = fitMeasures(fit_base_same, fit_indices),
    Adjusted = fitMeasures(fit_adjusted, fit_indices),
    Weighted = fitMeasures(fit_weighted, fit_indices)
  ),
  4
)
round(
  rbind(
    Baseline = lavInspect(fit_base_same, "r2")[
      c("Trust", "Confidence")
    ],
    Adjusted = lavInspect(fit_adjusted, "r2")[
      c("Trust", "Confidence")
    ],
    Weighted = lavInspect(fit_weighted, "r2")[
      c("Trust", "Confidence")
    ]
  ),
  4
)
models <- list(
  Baseline = fit_base_same,
  Adjusted = fit_adjusted,
  Weighted = fit_weighted
)

diagnostics <- do.call(
  rbind,
  lapply(names(models), function(nm) {
    
    fit <- models[[nm]]
    
    data.frame(
      Model = nm,
      Converged = lavInspect(fit, "converged"),
      Admissible = lavInspect(fit, "post.check"),
      Min_indicator_residual_variance =
        min(diag(lavInspect(fit, "theta"))),
      Min_latent_covariance_eigenvalue =
        min(eigen(
          lavInspect(fit, "cov.lv"),
          symmetric = TRUE
        )$values)
    )
  })
)

print(diagnostics)
lavInspect(fit_adjusted, "psi")
print(common_effects, digits = 4)
print(common_fit, digits = 4)
print(design_summary, digits = 4)

summary(weighted_dat$survey_weight)

summary(table(weighted_dat$survey_psu))

sum(table(weighted_dat$survey_psu) == 1)
cfa_std <- standardizedSolution(fit_cfa)

reliability_results <- do.call(
  rbind,
  lapply(
    c("Insecurity", "Trust", "Confidence"),
    function(factor_name) {
      
      lambda <- cfa_std$est.std[
        cfa_std$lhs == factor_name &
          cfa_std$op == "=~"
      ]
      
      theta <- 1 - lambda^2
      
      CR <- sum(lambda)^2 /
        (sum(lambda)^2 + sum(theta))
      
      AVE <- sum(lambda^2) /
        (sum(lambda^2) + sum(theta))
      
      data.frame(
        Construct = factor_name,
        Composite_Reliability = CR,
        AVE = AVE
      )
    }
  )
)

print(reliability_results, digits = 4)
