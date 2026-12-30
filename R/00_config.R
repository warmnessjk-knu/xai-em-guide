## =============================================================================
## 00_config.R  --  central settings for the worked example
## -----------------------------------------------------------------------------
## Data: emergency department public-use files of the National Hospital Ambulatory
## Medical Care Survey (NHAMCS), 2016 to 2019, National Center for Health Statistics, CDC.
## R/00_get_nhamcs.R downloads them into data/nhamcs/ (one .sav file per year).
## =============================================================================

cfg <- list(
  ## ---- data locations --------------------------------------------------------
  raw_dir = Sys.getenv("NHAMCS_DIR", unset = "data/nhamcs"),   # folder with the yearly .sav files
  out_dir = Sys.getenv("XAI_OUT_DIR", unset = "output"),       # set XAI_OUT_DIR to write somewhere else and leave output/ untouched

  ## ---- cohort definition ----------------------------------------------------
  min_age = 18,
  max_age = 93,              # the files give the oldest patients as "93 years and over" (some years 94); capped so that the years agree

  ## ---- data split: by survey year ---------------------------------------------
  ## The model is built on the earlier years and judged on the last one, as it would be used.
  years = list(train = 2016:2017,   # the models are fitted to these visits
               valid = 2018,        # chooses the number of boosting rounds; every explanation and check is made here
               test  = 2019),       # used once, for performance
  explain_partition = "valid",      # explanations are part of model development, so they do not touch the test visits

  ## ---- model settings -------------------------------------------------------
  ## The XGBoost settings below were set in advance. The number of boosting rounds is the one
  ## thing chosen from the data: early stopping on the validation visits, at most xgb_max_rounds.
  seed = 2026,
  xgb_params = list(objective = "binary:logistic", eval_metric = "logloss",
                    eta = 0.05, max_depth = 5, min_child_weight = 20,
                    subsample = 0.8, colsample_bytree = 0.8, lambda = 1, nthread = 2),
  xgb_max_rounds = 3000,
  xgb_early_stop = 100,

  ## ---- explanation settings -------------------------------------------------
  n_boot      = 200,      # bootstrap resamples for importance-rank stability
  n_refit     = 30,       # refits of the model on resampled training visits
  n_perm_rep  = 5,        # repeats for permutation importance

  ## ---- figure settings ------------------------------------------------------
  ## Every figure is drawn at its printed size, 181 mm wide (see R/utils.R and R/07_figures.R).
  fig_dpi = 600,
  fig_format = c("png", "pdf")
)

## Predictors used by BOTH models (items intended to describe the patient at triage)
cfg$features_numeric <- c("age", "acuity", "temperature_c", "heartrate", "resprate",
                          "o2sat", "sbp", "dbp", "pain", "arrival_hour")
cfg$features_binary  <- c("male", "ambulance", "weekend")
cfg$features_factor  <- c("cc_group")

## Human-readable labels for figures
cfg$feature_labels <- c(
  age = "Age (years)", acuity = "Triage level (1-5)", temperature_c = "Temperature (\u00B0C)",
  heartrate = "Heart rate (/min)", resprate = "Respiratory rate (/min)", o2sat = "Oxygen saturation (%)",
  sbp = "Systolic BP (mmHg)", dbp = "Diastolic BP (mmHg)", pain = "Pain score (0-10)",
  arrival_hour = "Hour of arrival", male = "Male sex", weekend = "Weekend arrival",
  ambulance = "Arrival by ambulance", cc_group = "Reason for visit",
  n_tests = "Number of tests during the visit", heartrate_dup = "Duplicate of heart rate"
)

dir.create(file.path(cfg$out_dir, "figures", "panels"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(cfg$out_dir, "tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(cfg$out_dir, "models"),  recursive = TRUE, showWarnings = FALSE)
