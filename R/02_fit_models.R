## =============================================================================
## 02_fit_models.R  --  two models for the same question
## -----------------------------------------------------------------------------
##   (1) interpretable-by-design : logistic regression with restricted cubic splines
##   (2) black box               : gradient boosting (XGBoost)
## Both use exactly the triage-time features listed in 00_config.R. The point
## of the guide is that you should look at (1) BEFORE you start explaining (2),
## and that an explanation is only worth reading if the model discriminates and
## is calibrated -- so performance is checked here, on the test visits (the last
## survey year, which played no part in fitting the models or in choosing the
## number of boosting rounds).
## =============================================================================

source("R/00_config.R"); source("R/utils.R")
suppressPackageStartupMessages({ library(rms); library(xgboost); library(pROC) })

cohort <- readRDS(file.path(cfg$out_dir, "cohort.rds"))
dt <- cohort$data; fs <- cohort$feature_spec
train <- dt[partition == "train"]; valid <- dt[partition == "valid"]; test <- dt[partition == "test"]

## =============================================================================
## (1) Spline logistic regression (rms)
## -----------------------------------------------------------------------------
## Regression needs complete rows. We use single median imputation learned on
## the TRAINING data plus missing-indicator variables. (Multiple imputation is
## better practice for a real study; the simple version keeps the guide readable.)
## Every imputed predictor has its indicator in the model except diastolic pressure,
## which is nearly always missing in the same visits as systolic pressure.
## For arrival by ambulance the median is 0 ("no"), so that the indicator
## miss_ambulance alone carries what an unknown arrival mode means.
## =============================================================================
impute_cols <- c("temperature_c", "heartrate", "resprate", "o2sat", "sbp", "dbp", "pain", "arrival_hour", "ambulance")
medians <- sapply(impute_cols, function(v) median(train[[v]], na.rm = TRUE))

prep_lr <- function(d) {
  d <- data.table::copy(d)
  for (v in impute_cols) {
    d[, paste0("miss_", v) := as.integer(is.na(get(v)))]
    d[is.na(get(v)), (v) := medians[[v]]]
  }
  d[, acuity_f := factor(ifelse(is.na(acuity), "missing", as.character(acuity)),
                         levels = c("3", "1", "2", "4", "5", "missing"))]   # level 3 = reference; "missing" = not triaged or unknown
  d
}
train_lr <- prep_lr(train); test_lr <- prep_lr(test)

f_lr <- admitted ~ rcs(age, 4) + male + ambulance + cc_group + acuity_f +
  rcs(temperature_c, 4) + rcs(heartrate, 4) + rcs(resprate, 3) + rcs(o2sat, 3) +
  rcs(sbp, 4) + dbp + pain + rcs(arrival_hour, 4) + weekend +
  miss_temperature_c + miss_heartrate + miss_resprate + miss_o2sat + miss_sbp + miss_pain + miss_arrival_hour + miss_ambulance
dd <- model_datadist(train_lr, f_lr); options(datadist = "dd")     # ranges of the model's variables only (see utils.R)
fit_lr <- fit_lrm(f_lr, train_lr)                                  # lrm(), with a second try for awkward designs (see utils.R)
if (is.null(fit_lr)) stop("The spline logistic regression could not be fitted. Look for a predictor that is constant ",
                          "or a category with no admissions or no discharges in the training data.", call. = FALSE)
p_lr_test <- as.numeric(predict(fit_lr, newdata = test_lr, type = "fitted"))

## =============================================================================
## (2) XGBoost
## -----------------------------------------------------------------------------
## Missing values are handled natively (learned default direction per split), so
## the raw, un-imputed features are used. The settings of the model (learning rate,
## tree depth and so on: cfg$xgb_params in 00_config.R) were set in advance. One
## thing is chosen from the data: the number of boosting rounds, by early stopping
## on the validation visits (2018). The model is then refitted on the training
## partition with that number of rounds so that every tree is used.
## =============================================================================
X_train <- make_xgb_matrix(train, fs); X_valid <- make_xgb_matrix(valid, fs); X_test <- make_xgb_matrix(test, fs)
set.seed(cfg$seed)
bst_es <- fit_xgb(X_train, train$admitted, cfg$xgb_params, nrounds = cfg$xgb_max_rounds,
                  X_valid = X_valid, y_valid = valid$admitted,
                  early_stopping_rounds = cfg$xgb_early_stop)
n_rounds <- best_iteration(bst_es)
if (is.null(n_rounds)) n_rounds <- 400L
message(sprintf("XGBoost: best number of rounds = %d", n_rounds))
set.seed(cfg$seed)
bst <- fit_xgb(X_train, train$admitted, cfg$xgb_params, nrounds = n_rounds)
p_xgb_test <- predict_xgb(bst, X_test)

## =============================================================================
## Performance on the test visits (Table 2; Figure 2)
## =============================================================================
perf <- rbind(performance_summary(test$admitted, p_lr_test,  "Spline logistic regression"),
              performance_summary(test$admitted, p_xgb_test, "XGBoost"))
print(perf, digits = 3)
fwrite(perf, file.path(cfg$out_dir, "tables", "table2_performance.csv"))

## difference in AUROC on the same test visits (paired DeLong test)
auc_test <- roc.test(roc(test$admitted, p_xgb_test, quiet = TRUE, direction = "<"), roc(test$admitted, p_lr_test, quiet = TRUE, direction = "<"),
                     method = "delong", paired = TRUE)
auc_diff <- data.table(comparison = "XGBoost - spline logistic regression", difference = unname(auc_test$estimate[1] - auc_test$estimate[2]),
                       lower = auc_test$conf.int[1], upper = auc_test$conf.int[2], p_value = auc_test$p.value)
print(auc_diff, digits = 3)
fwrite(auc_diff, file.path(cfg$out_dir, "tables", "auroc_difference.csv"))

## Two models with similar global metrics can still give different risks to the same patient:
## how often do their predicted probabilities differ by more than 0.10 or 0.20?
p_diff <- abs(p_xgb_test - p_lr_test)
agreement <- data.table(n = length(p_diff), pearson_r = cor(p_lr_test, p_xgb_test),
                        pct_abs_diff_gt_0.10 = 100 * mean(p_diff > 0.10), pct_abs_diff_gt_0.20 = 100 * mean(p_diff > 0.20))
print(agreement, digits = 3)
fwrite(agreement, file.path(cfg$out_dir, "tables", "model_agreement.csv"))

## ---- Figure 2: the two models are told apart by color, line type and point shape -----------
## (the numbers -- AUROC, calibration intercept and slope, agreement -- are in the tables above)
model_levels <- c("XGBoost", "Spline logistic regression")
model_colour <- setNames(unname(pal[c("xgb", "lr")]), model_levels)
model_line   <- setNames(c("solid", "dashed"), model_levels)
model_shape  <- setNames(c(17, 21), model_levels)                    # filled triangle, open circle
unit_scales  <- list(scale_x_continuous(breaks = seq(0, 1, 0.25), labels = c("0", "0.25", "0.50", "0.75", "1")),
                     scale_y_continuous(breaks = seq(0, 1, 0.25), labels = c("0", "0.25", "0.50", "0.75", "1")),
                     coord_equal(xlim = c(0, 1), ylim = c(0, 1)))

## ---- Figure 2A: ROC curves ---------------------------------------------------------
roc_df <- rbindlist(lapply(list(XGBoost = p_xgb_test, `Spline logistic regression` = p_lr_test), function(p) {
  r <- roc(test$admitted, p, quiet = TRUE, direction = "<")
  data.table(fpr = 1 - r$specificities, tpr = r$sensitivities)
}), idcol = "model")
roc_df[, model := factor(model, levels = model_levels)]
p_roc <- ggplot(roc_df[order(model, fpr, tpr)], aes(fpr, tpr, colour = model, linetype = model)) +
  geom_abline(slope = 1, intercept = 0, colour = "gray60", linewidth = 0.25) +
  geom_path(linewidth = 0.5) +
  scale_colour_manual(values = model_colour) + scale_linetype_manual(values = model_line) +
  unit_scales +
  labs(x = "1 \u2212 specificity", y = "Sensitivity", title = "Discrimination") +
  theme(legend.position = "none")              # the legend of panel B serves both panels

## ---- Figure 2B: calibration ----------------------------------------------------------
## curves: loess-smoothed observed proportion; points: tenths of predicted probability with 95% CI
## Each curve is fitted to ALL test visits (the fit that geom_smooth(method = "loess") makes) and is
## drawn from the 0.5th to the 99.5th percentile of the predicted probabilities of its model. Beyond
## those percentiles (0.5% of the test visits at each end) there are too few visits to carry a curve,
## and it can leave the plot.
calibration_curve <- function(y, p, q = c(0.005, 0.995), n = 80) {
  fit  <- stats::loess(y ~ x, data = data.frame(x = p, y = y), span = 0.75)
  rng  <- quantile(p, q)
  grid <- seq(rng[1], rng[2], length.out = n)
  data.table(p = grid, observed = as.numeric(predict(fit, newdata = data.frame(x = grid))))
}
cal_bins <- rbind(calibration_bins(test$admitted, p_xgb_test)[, model := "XGBoost"],
                  calibration_bins(test$admitted, p_lr_test)[, model := "Spline logistic regression"])
cal_curve <- rbind(calibration_curve(test$admitted, p_xgb_test)[, model := "XGBoost"],
                   calibration_curve(test$admitted, p_lr_test)[, model := "Spline logistic regression"])
cal_bins[, model := factor(model, levels = model_levels)]; cal_curve[, model := factor(model, levels = model_levels)]
for (m in model_levels)                                  # nothing is cut off: a curve that passed 1 would show here
  message(sprintf("Calibration curve, %s: drawn for predicted probabilities %.3f to %.3f (0.5th to 99.5th percentile); highest point of the curve %.3f",
                  m, min(cal_curve[model == m, p]), max(cal_curve[model == m, p]), max(cal_curve[model == m, observed])))
p_cal <- ggplot() +
  geom_abline(slope = 1, intercept = 0, colour = "gray60", linewidth = 0.25) +
  geom_line(data = cal_curve, aes(p, observed, colour = model, linetype = model), linewidth = 0.5) +
  geom_errorbar(data = cal_bins, aes(expected, ymin = observed - 1.96 * se, ymax = observed + 1.96 * se,
                                     colour = model), width = 0, linewidth = 0.3, show.legend = FALSE) +
  geom_point(data = cal_bins, aes(expected, observed, colour = model, shape = model), size = 1.2, stroke = 0.4, fill = "white") +
  scale_colour_manual(values = model_colour) + scale_linetype_manual(values = model_line) + scale_shape_manual(values = model_shape) +
  unit_scales +
  labs(x = "Predicted probability", y = "Observed event proportion",      # event = admission or transfer
       colour = NULL, linetype = NULL, shape = NULL, title = "Calibration") +
  theme(legend.position = "bottom", legend.key.width = grid::unit(9, "mm"))

## ---- Figure 2C: the same patients through both models ------------------------------------
## Each dot is one test visit: predicted probability from the spline regression (x) against
## XGBoost (y). Inside the gray band the two differ by at most 0.10; the dashed lines mark 0.20.
sc <- data.table(lr = p_lr_test, xgb = p_xgb_test)
p_agree <- ggplot(sc, aes(lr, xgb)) +
  annotate("ribbon", x = c(0, 1), ymin = c(-0.10, 0.90), ymax = c(0.10, 1.10), fill = "gray85") +
  geom_abline(slope = 1, intercept = c(-0.20, 0.20), colour = "gray35", linetype = "dashed", linewidth = 0.25) +
  geom_abline(slope = 1, intercept = 0, colour = "gray35", linewidth = 0.25) +
  geom_point(colour = "black", alpha = 0.2, size = 0.5, shape = 16, stroke = 0) +
  unit_scales +
  labs(x = "Spline logistic regression:\npredicted probability", y = "XGBoost: predicted probability",
       title = "Agreement between models")

save_panel(p_roc, "fig2A_roc", 60, 62); save_panel(p_cal, "fig2B_calibration", 60, 70); save_panel(p_agree, "fig2C_agreement", 60, 65)

## ---- persist everything the later scripts need --------------------------------------------
invisible(xgb.save(bst, file.path(cfg$out_dir, "models", "xgb_admission.ubj")))
saveRDS(list(fit_lr = fit_lr, f_lr = f_lr, train_lr = train_lr), file.path(cfg$out_dir, "models", "lr_admission.rds"))
saveRDS(list(n_rounds = n_rounds, X_train = X_train, X_valid = X_valid), file.path(cfg$out_dir, "models", "xgb_admission_meta.rds"))
fwrite(data.table(quantity = "boosting rounds chosen by early stopping on the validation visits", value = n_rounds),
       file.path(cfg$out_dir, "tables", "xgboost_rounds.csv"))
message("Models fitted and saved.")
