## =============================================================================
## 03_explain_global.R  --  Q1 "What does the model rely on overall?"
##                          Q2 "How does risk change with a variable?"
## -----------------------------------------------------------------------------
## TreeSHAP values (exact for tree ensembles) are computed for every VALIDATION visit:
## looking at explanations is part of developing a model, so the test visits stay
## untouched for the final performance. The one-hot columns of the reason for visit are
## collapsed back into one feature, so plots talk about "reason for visit" rather than
## 24 dummy variables. SHAP values of a binary:logistic XGBoost model live on the
## LOG-ODDS scale; the guide converts to probabilities in the text.
## =============================================================================

source("R/00_config.R"); source("R/utils.R")
suppressPackageStartupMessages({ library(xgboost); library(shapviz); library(rms) })

cohort <- readRDS(file.path(cfg$out_dir, "cohort.rds")); dt <- cohort$data; fs <- cohort$feature_spec
meta <- readRDS(file.path(cfg$out_dir, "models", "xgb_admission_meta.rds"))
bst  <- xgb.load(file.path(cfg$out_dir, "models", "xgb_admission.ubj"))
lr   <- readRDS(file.path(cfg$out_dir, "models", "lr_admission.rds"))
fit_lr <- lr$fit_lr; dd <- model_datadist(lr$train_lr, lr$f_lr); options(datadist = "dd")

## ---- the explained visits ----------------------------------------------------------------
D_exp <- dt[partition == cfg$explain_partition]
X_exp <- meta[[paste0("X_", cfg$explain_partition)]]
feat_cols <- c(fs$numeric, fs$binary, fs$factor)

shp <- shapviz(bst, X_pred = X_exp, X = as.data.frame(D_exp[, feat_cols, with = FALSE]),
               collapse = collapse_list(fs))
saveRDS(list(shp = shp, D_exp = D_exp, X_exp = X_exp), file.path(cfg$out_dir, "models", "shap_explained_visits.rds"))

shp_lab <- relabel_shapviz(shp)   # human-readable feature names for the importance plots

## =============================================================================
## Figure 3 -- global importance: bar (A) and beeswarm (B)
## =============================================================================
## (suppressMessages: the x scale that shapviz sets is replaced, to leave room for the numbers at the printed size)
p_bar <- suppressMessages(
  sv_importance(shp_lab, kind = "bar", show_numbers = TRUE, fill = unname(pal["xgb"]), max_display = 14,
                number_size = pt(fig_pt$tick), format_fun = function(x) sprintf("%.2f", x)) +   # two decimals, as in the text
    scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(x = "Mean |SHAP value| (log-odds)") +
    theme(panel.grid.major.y = element_blank()))                               # (no grid lines behind the numbers)

## In the beeswarm the color shows whether the value of the feature is high or low (the scale runs
## from dark to light, so it also reads in black and white). Reason for visit has no high or low:
## its dots are drawn in gray, like missing values of the other features.
## The features are in the same order in both panels, so panel B does not repeat their names.
X_bee <- get_feature_values(shp_lab); X_bee[[cfg$feature_labels[["cc_group"]]]] <- NA_real_
shp_bee <- shapviz(get_shap_values(shp_lab), X = X_bee, baseline = get_baseline(shp_lab))
stopifnot(identical(names(sv_importance(shp_lab, kind = "no")), names(sv_importance(shp_bee, kind = "no"))))
p_bee <- suppressWarnings(sv_importance(shp_bee, kind = "beeswarm", max_display = 14, bee_width = 0.35, alpha = 0.6,
                                        color_bar_title = "Predictor value",     # (shapviz says "Feature value"; the article says predictor)
                                        size = 0.7, shape = 16, stroke = 0)) +   # (a column without values: min and max warn)
  beeswarm_colorbar(35) +
  labs(x = "SHAP value (log-odds)") +
  theme(legend.position = "right", axis.text.y = element_blank())

save_panel(p_bar, "fig3A_shap_bar", 80, 90)
save_panel(p_bee, "fig3B_shap_beeswarm", 100, 90)

## =============================================================================
## Figure 4 -- shape of the effect: SHAP dependence + spline-LR partial effect + PDP
## -----------------------------------------------------------------------------
## Three views of the same question on the same (log-odds) scale:
##   dots                 : per-patient SHAP values (XGBoost)
##   dashed line          : partial dependence of the XGBoost model
##   solid line and band  : partial effect of the interpretable spline logistic regression, 95% CI
## The two curves are centered so that their average over the explained visits is zero.
## The SHAP values of these three variables average almost exactly zero as well (the
## means are listed in output/tables/shap_global_importance.csv), so the three views
## can be laid over each other.
## =============================================================================
pdp_xgb <- function(bst, X, v, grid, n = 2000, seed = 1) {
  set.seed(seed)
  Xs <- X[sample(nrow(X), min(n, nrow(X))), , drop = FALSE]
  sapply(grid, function(g) { Xs[, v] <- g; mean(qlogis(pmin(pmax(predict_xgb(bst, Xs), 1e-6), 1 - 1e-6))) })
}

lr_partial <- function(fit, v, grid) {
  args <- c(list(fit), setNames(list(grid), v), list(ref.zero = TRUE))
  pr <- as.data.frame(do.call(Predict, args))
  data.table(x = pr[[v]], y = pr$yhat, lower = pr$lower, upper = pr$upper)
}

center_on_data <- function(curve, x_obs) {
  ## subtract the average of the curve over the observed feature values
  y_at_obs <- approx(curve$x, curve$y, xout = x_obs, rule = 2)$y
  shift <- mean(y_at_obs, na.rm = TRUE)
  curve[, y := y - shift]
  if ("lower" %in% names(curve)) curve[, `:=`(lower = lower - shift, upper = upper - shift)]
  curve
}

dependence_curves <- function(v, q = c(0.005, 0.995)) {
  x_obs <- D_exp[[v]]
  rng   <- quantile(x_obs, q, na.rm = TRUE)
  grid  <- seq(rng[1], rng[2], length.out = 80)
  lr_curve  <- center_on_data(lr_partial(fit_lr, v, grid), x_obs)
  pdp_curve <- center_on_data(data.table(x = grid, y = pdp_xgb(bst, X_exp, v, grid)), x_obs)
  data.table(feature = v, x = grid, xgb_partial_dependence = pdp_curve$y, lr_partial_effect = lr_curve$y,
             lr_lower = lr_curve$lower, lr_upper = lr_curve$upper)
}

## Colors, line types and sizes of the three views, the same in every panel of Figure 4. The dots are
## light, the dashed line is dark and the solid line is in between, so that the three can be told
## apart in black and white as well. The legend is drawn once, under panel D (see below).
fig4_style <- list(dot_colour = unname(pal["xgb"]), pd_colour = unname(pal["xgb_dark"]), lr_colour = unname(pal["lr"]),
                   dot_size = 0.7, line_width = 0.55, band_alpha = 0.2, zero = "gray45")
fig4_y_title <- "Contribution to predicted log-odds"       # (of the outcome: admission or transfer)

dependence_panel <- function(cv, y_title = TRUE) {
  v <- cv$feature[1]
  sv_dependence(shp, v = v, color_var = NULL, color = fig4_style$dot_colour, alpha = 0.2,
                size = fig4_style$dot_size, shape = 16, stroke = 0) +
    geom_hline(yintercept = 0, colour = fig4_style$zero, linewidth = 0.25) +
    geom_ribbon(data = cv, aes(x, ymin = lr_lower, ymax = lr_upper),
                fill = fig4_style$lr_colour, alpha = fig4_style$band_alpha, inherit.aes = FALSE) +
    geom_line(data = cv, aes(x, lr_partial_effect), colour = fig4_style$lr_colour, linewidth = fig4_style$line_width, inherit.aes = FALSE) +
    geom_line(data = cv, aes(x, xgb_partial_dependence), colour = fig4_style$pd_colour, linetype = "dashed",
              linewidth = fig4_style$line_width, inherit.aes = FALSE) +
    coord_cartesian(xlim = range(cv$x)) +
    labs(x = cfg$feature_labels[[v]], y = if (y_title) fig4_y_title else NULL)     # the y-axis title only on the leftmost panel of the row
}

vars_fig4 <- c("heartrate", "sbp", "temperature_c")
curves4 <- lapply(setNames(vars_fig4, vars_fig4), dependence_curves)
for (v in vars_fig4) save_panel(dependence_panel(curves4[[v]], y_title = v == vars_fig4[1]), paste0("fig4_dependence_", v), 60, 62)
fwrite(rbindlist(curves4), file.path(cfg$out_dir, "tables", "dependence_curves.csv"))
## where each curve is lowest, and its value at both ends of the plotted range
curve_summary <- function(cv, col) data.table(
  feature = cv$feature[1], curve = col, x_at_lowest = cv$x[which.min(cv[[col]])], lowest = min(cv[[col]]),
  x_lower_end = cv$x[1], at_lower_end = cv[[col]][1], x_upper_end = cv$x[nrow(cv)], at_upper_end = cv[[col]][nrow(cv)])
fwrite(rbindlist(lapply(curves4, function(cv) rbind(curve_summary(cv, "xgb_partial_dependence"), curve_summary(cv, "lr_partial_effect")))),
       file.path(cfg$out_dir, "tables", "dependence_summary.csv"))

## The curves of the two models part most where there are few visits. How many of the explained
## visits lie in those sparse ends of the ranges (measured values only; a missing value is in no region)?
sparse_regions <- list(temperature_c = list("below 36.0", function(x) x < 36.0),
                       sbp           = list("210 or higher", function(x) x >= 210),
                       heartrate     = list("below 55", function(x) x < 55))
fwrite(rbindlist(lapply(names(sparse_regions), function(v) {
  x <- D_exp[[v]]; r <- sparse_regions[[v]]
  data.table(feature = v, label = cfg$feature_labels[[v]], region = r[[1]], n_visits = sum(r[[2]](x), na.rm = TRUE),
             n_measured = sum(!is.na(x)), pct_of_measured = round(100 * sum(r[[2]](x), na.rm = TRUE) / sum(!is.na(x)), 1))
})), file.path(cfg$out_dir, "tables", "sparse_region_counts.csv"))

## ---- Figure 4D: does the effect of one variable depend on another? ------------------
## The SHAP values of AGE are shown separately for four reasons for visit. If the model had
## learned the same age effect for everyone, the four panels would look alike. The same three
## things as in panels A-C are drawn in each panel:
##   dots                : SHAP values of age (XGBoost) of the visits with that reason
##   dashed line         : XGBoost partial dependence of age WITHIN that reason
##                         (every patient assigned that reason, age varied)
##   solid line and band : the spline regression, which is additive and therefore has one
##                         age curve for everyone (the same curve and 95% CI in every panel)
## The curves are anchored to 0 at the mean age of the explained visits. Note that SHAP
## shares an interaction between the two features involved, so the dots spread about
## half as much as the partial dependence.
## This panel carries the one legend of Figure 4; its three entries describe panels A-C as well.
show_cc <- c("chest_pain", "fall_trauma", "abdominal_pain", "psychiatric_substance")
stopifnot(all(show_cc %in% levels(D_exp$cc_group)))

pdp_xgb_within <- function(bst, X, v, grid, set_col, n = 2000, seed = 1) {
  set.seed(seed)
  Xs <- X[sample(nrow(X), min(n, nrow(X))), , drop = FALSE]
  Xs[, grep("^cc_group=", colnames(Xs))] <- 0; Xs[, set_col] <- 1           # everyone gets this reason for visit
  sapply(grid, function(g) { Xs[, v] <- g; mean(qlogis(pmin(pmax(predict_xgb(bst, Xs), 1e-6), 1 - 1e-6))) })
}
S <- get_shap_values(shp)
age_by_reason_panel <- function(q = c(0.005, 0.995)) {
  rng <- quantile(D_exp$age, q); grid <- seq(rng[1], rng[2], length.out = 60)
  x_ref <- mean(D_exp$age)
  anchor <- function(curve) {
    y0 <- approx(curve$x, curve$y, xout = x_ref, rule = 2)$y; curve[, y := y - y0]
    if ("lower" %in% names(curve)) curve[, `:=`(lower = lower - y0, upper = upper - y0)]
    curve
  }
  reason_levels <- pretty_cc(show_cc)
  dots <- data.table(x = D_exp$age, y = S[, "age"], cc = as.character(D_exp$cc_group))[cc %in% show_cc]
  dots[, reason := factor(pretty_cc(cc), levels = reason_levels)]
  lr_curve <- anchor(lr_partial(fit_lr, "age", grid))
  pd_curves <- rbindlist(lapply(show_cc, function(cc) {
    ## drawn only over the age range actually observed for that reason
    rng_cc  <- quantile(D_exp$age[D_exp$cc_group == cc], c(0.025, 0.975))
    grid_cc <- seq(rng_cc[1], rng_cc[2], length.out = 50)
    anchor(data.table(x = grid_cc, y = pdp_xgb_within(bst, X_exp, "age", grid_cc, paste0("cc_group=", cc))))[
      , reason := factor(pretty_cc(cc), levels = reason_levels)]
  }))
  what <- c(dots = "SHAP value (XGBoost)", pd = "Partial dependence (XGBoost)",
            lr = "Spline logistic regression: partial effect (95% CI)")
  dots[, view := what[["dots"]]]; lr_curve[, view := what[["lr"]]]; pd_curves[, view := what[["pd"]]]
  ggplot() +
    geom_point(data = dots, aes(x, y, colour = view), alpha = 0.3, size = fig4_style$dot_size, shape = 16, stroke = 0) +
    geom_hline(yintercept = 0, colour = fig4_style$zero, linewidth = 0.25) +
    geom_ribbon(data = lr_curve, aes(x, ymin = lower, ymax = upper), fill = fig4_style$lr_colour, alpha = fig4_style$band_alpha) +
    geom_line(data = lr_curve, aes(x, y, colour = view), linewidth = fig4_style$line_width, key_glyph = draw_key_line_band) +
    geom_line(data = pd_curves, aes(x, y, colour = view), linetype = "dashed", linewidth = fig4_style$line_width) +
    facet_wrap(~ reason, nrow = 1) +
    scale_colour_manual(values = setNames(c(fig4_style$dot_colour, fig4_style$pd_colour, fig4_style$lr_colour), what[c("dots", "pd", "lr")]),
                        breaks = unname(what), name = NULL) +
    ## each legend key shows its own mark only: a dot, a dashed line, a solid line on its band
    guides(colour = guide_legend(override.aes = list(shape = c(16, NA, NA), linetype = c("blank", "dashed", "solid"),
                                                     alpha = 1, size = 1.6, linewidth = fig4_style$line_width))) +
    coord_cartesian(xlim = rng) +
    labs(x = cfg$feature_labels[["age"]], y = fig4_y_title) +
    theme(legend.position = "bottom", legend.key.width = grid::unit(9, "mm"), legend.key.height = grid::unit(4, "mm"),
          legend.key.spacing.x = grid::unit(5, "mm"))
}
save_panel(age_by_reason_panel(), "fig4_dependence_age_by_reason", 181, 78)

## the same in numbers: how much the log-odds rise from age 30 to age 70
lr_30_70 <- diff(lr_partial(fit_lr, "age", c(30, 70))$y)
age_tab <- rbindlist(lapply(show_cc, function(cc) {
  i <- D_exp$cc_group == cc; pd <- pdp_xgb_within(bst, X_exp, "age", c(30, 70), paste0("cc_group=", cc))
  data.table(reason = pretty_cc(cc), n_explained = sum(i), xgb_partial_dependence_age70_minus_age30 = pd[2] - pd[1],
             lr_partial_effect_age70_minus_age30 = lr_30_70,
             n_age_18_39 = sum(i & D_exp$age < 40), mean_shap_age_18_39 = mean(S[i & D_exp$age < 40, "age"]),
             n_age_70_plus = sum(i & D_exp$age >= 70), mean_shap_age_70_plus = mean(S[i & D_exp$age >= 70, "age"]))
}))
fwrite(age_tab, file.path(cfg$out_dir, "tables", "dependence_age_by_reason.csv"))

## =============================================================================
## Supplementary -- PDP versus ALE for two correlated features (SBP and DBP)
## -----------------------------------------------------------------------------
## PDP asks the model about combinations that never occur (e.g. SBP 80 with DBP
## 110). ALE only uses local differences within the observed data, so it is the
## safer choice when features are strongly correlated.
## =============================================================================
ale_xgb <- function(bst, X, v, K = 25) {
  x <- X[, v]; ok <- !is.na(x); Xo <- X[ok, , drop = FALSE]; xo <- x[ok]
  brks <- unique(quantile(xo, probs = seq(0, 1, length.out = K + 1)))
  bin  <- cut(xo, brks, include.lowest = TRUE, labels = FALSE)
  eff  <- sapply(seq_len(length(brks) - 1), function(k) {
    rows <- which(bin == k); if (length(rows) == 0) return(0)
    Xl <- Xo[rows, , drop = FALSE]; Xu <- Xl
    Xl[, v] <- brks[k]; Xu[, v] <- brks[k + 1]
    f <- function(M) qlogis(pmin(pmax(predict_xgb(bst, M), 1e-6), 1 - 1e-6))
    mean(f(Xu) - f(Xl))
  })
  ale <- c(0, cumsum(eff))
  w   <- c(0, tabulate(bin, nbins = length(brks) - 1))
  ale <- ale - sum(ale * w) / sum(w)
  data.table(x = brks, y = ale)
}
ale_pdp_panel <- function(v) {
  x_obs <- D_exp[[v]]; rng <- quantile(x_obs, c(0.005, 0.995), na.rm = TRUE)
  grid <- seq(rng[1], rng[2], length.out = 60)
  methods <- c("Partial dependence", "Accumulated local effects")
  pdp <- center_on_data(data.table(x = grid, y = pdp_xgb(bst, X_exp, v, grid)), x_obs)[, method := methods[1]]
  ale <- ale_xgb(bst, X_exp, v)[, method := methods[2]]
  both <- rbind(pdp, ale)[, method := factor(method, levels = methods)]
  ggplot(both, aes(x, y, colour = method, linetype = method)) +
    geom_hline(yintercept = 0, colour = "gray45", linewidth = 0.25) +
    geom_line(linewidth = 0.55) +
    scale_colour_manual(values = setNames(unname(pal[c("xgb_dark", "green")]), methods)) +      # dark dashed, lighter solid
    scale_linetype_manual(values = setNames(c("dashed", "solid"), methods)) +
    coord_cartesian(xlim = rng) +
    labs(x = cfg$feature_labels[[v]], y = "Centered effect (log-odds)", colour = NULL, linetype = NULL) +
    theme(legend.key.width = grid::unit(9, "mm"))
}
save_panel(ale_pdp_panel("sbp"), "figS_pdp_ale_sbp", 90, 70)
save_panel(ale_pdp_panel("dbp"), "figS_pdp_ale_dbp", 90, 70)

## ---- numbers quoted in the text -----------------------------------------------------------
## The baseline of TreeSHAP for an XGBoost model with a yes/no outcome is not the average of the
## predicted log-odds: the trees weight the visits by how uncertain their prediction is. It comes
## out close to the log-odds of the overall admission proportion. Most visits have a lower risk
## than that, so the SHAP values of a feature need not average zero (column mean_shap).
p_exp <- plogis(get_baseline(shp) + rowSums(S))
## Additivity: for every explained visit, the baseline and the contributions must add up to the
## log-odds that the model itself predicts for that visit (asked for here directly, all trees).
## The largest difference over the visits should be no more than rounding error.
lp_direct <- as.numeric(predict(bst, xgb.DMatrix(X_exp), outputmargin = TRUE))
additivity_gap <- max(abs(get_baseline(shp) + rowSums(S) - lp_direct))
imp <- sort(colMeans(abs(S)), decreasing = TRUE)
fwrite(data.table(feature = names(imp), mean_abs_shap = imp, rank = seq_along(imp), mean_shap = colMeans(S)[names(imp)]),
       file.path(cfg$out_dir, "tables", "shap_global_importance.csv"))
fwrite(data.table(quantity = c("TreeSHAP baseline, log-odds", "TreeSHAP baseline, as a probability", "admitted, explained visits (proportion)",
                               "mean predicted probability, explained visits", "median predicted probability, explained visits",
                               "mean predicted log-odds, explained visits", "number of explained visits",
                               "largest absolute difference between baseline + contributions and the predicted log-odds"),
                  value = c(get_baseline(shp), plogis(get_baseline(shp)), mean(D_exp$admitted), mean(p_exp), median(p_exp), mean(qlogis(p_exp)), nrow(S),
                            additivity_gap)),
       file.path(cfg$out_dir, "tables", "shap_baseline.csv"))
message(sprintf("SHAP values for %s visits. Baseline = %.3f log-odds  ->  P(admission) = %.1f%% (admitted among the explained visits: %.1f%%)",
                format(nrow(S), big.mark = ","), get_baseline(shp), 100 * plogis(get_baseline(shp)), 100 * mean(D_exp$admitted)))
message(sprintf("Additivity: largest |baseline + contributions - predicted log-odds| over the %s explained visits = %.2e",
                format(nrow(S), big.mark = ","), additivity_gap))
print(round(imp, 3))
