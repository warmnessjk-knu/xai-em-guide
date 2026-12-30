## =============================================================================
## 06_pitfalls.R  --  Q4 "Is the model relying on something it should not?"
##                    and three demonstrations that "an explanation is not a validation"
## -----------------------------------------------------------------------------
##   (A) LEAKAGE     : add the number of tests ordered during the visit (known only
##                     afterward) -> it dominates
##   (B) PROXY       : arrival by ambulance carries information the model does not see
##   (C) CORRELATION : a near-duplicate of heart rate splits SHAP credit and hides
##                     importance from permutation methods
##   (D) NULL MODEL  : a model trained on shuffled outcomes still produces a
##                     convincing-looking beeswarm plot
## These checks are part of model development: like the explanations, they use the
## validation visits and leave the test visits alone.
## =============================================================================

source("R/00_config.R"); source("R/utils.R")
suppressPackageStartupMessages({ library(xgboost); library(shapviz); library(pROC) })

cohort <- readRDS(file.path(cfg$out_dir, "cohort.rds")); dt <- cohort$data; fs <- cohort$feature_spec
train <- dt[partition == "train"]
meta <- readRDS(file.path(cfg$out_dir, "models", "xgb_admission_meta.rds"))
bst  <- xgb.load(file.path(cfg$out_dir, "models", "xgb_admission.ubj"))
sh   <- readRDS(file.path(cfg$out_dir, "models", "shap_explained_visits.rds"))
pool <- sh$D_exp; X_pool <- sh$X_exp                                 # the validation visits
cl   <- collapse_list(fs)
lab  <- function(x) ifelse(x %in% names(cfg$feature_labels), cfg$feature_labels[x], x)
auc_of <- function(y, p) as.numeric(auc(roc(y, p, quiet = TRUE, direction = "<")))
mean_abs_shap <- function(b, X) colMeans(abs(shap_matrix(b, X, cl)))
auc_main <- auc_of(pool$admitted, predict_xgb(bst, X_pool))

## =============================================================================
## (A) leakage: how many tests were ordered is known only when the visit is over
## =============================================================================
## (The survey also records the length of the visit, the classic example of such a
## variable, but not in 2016 and 2017.)
X_train_leak <- cbind(meta$X_train, n_tests = train$n_tests)
X_pool_leak  <- cbind(X_pool, n_tests = pool$n_tests)
set.seed(cfg$seed)
bst_leak <- fit_xgb(X_train_leak, train$admitted, cfg$xgb_params, nrounds = meta$n_rounds)
auc_leak <- auc_of(pool$admitted, predict_xgb(bst_leak, X_pool_leak))
imp_leak <- sort(mean_abs_shap(bst_leak, X_pool_leak), decreasing = TRUE)
leak_dt <- data.table(feature = names(imp_leak), value = imp_leak)
fwrite(leak_dt[, .(feature, mean_abs_shap = value, rank = seq_len(.N))], file.path(cfg$out_dir, "tables", "pitfall_leak_importance.csv"))
leak_dt <- leak_dt[1:10]
leak_dt[, label := factor(lab(feature), levels = rev(lab(feature)))]
leak_dt[, leak := feature == "n_tests"]
## the leaked variable differs from the other bars in color, in lightness and by its outline
pA <- ggplot(leak_dt, aes(value, label, fill = leak, colour = leak)) + geom_col(width = 0.7, linewidth = 0.35) +
  scale_fill_manual(values = c(`TRUE` = unname(pal["warn"]), `FALSE` = unname(pal["xgb"])), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = unname(pal["xgb"])), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
  scale_y_discrete(labels = function(x) vapply(x, function(s) paste(strwrap(s, 24), collapse = "\n"), "")) +   # long names on two lines
  labs(x = "Mean |SHAP value| (log-odds)", y = NULL, title = "Leakage")
save_panel(pA, "fig6A_leakage", 90, 72)

## =============================================================================
## (B) proxy: the ambulance effect within each triage level
## =============================================================================
S <- get_shap_values(sh$shp)
prox <- data.table(shap = S[, "ambulance"], ambulance = pool$ambulance, acuity = pool$acuity)[!is.na(acuity) & !is.na(ambulance)]
prox[, arrival := factor(ambulance, levels = c(0, 1), labels = c("Not by ambulance", "By ambulance"))]
fwrite(prox[, .(n = .N, median_shap = median(shap)), keyby = .(triage_level = acuity, arrival)], file.path(cfg$out_dir, "tables", "pitfall_proxy_ambulance.csv"))
## How many of the explained visits are in this plot? A visit needs both a triage level and a known arrival mode.
no_level <- is.na(pool$acuity); no_mode <- is.na(pool$ambulance)
stopifnot(nrow(prox) == nrow(pool) - sum(no_level) - sum(no_mode) + sum(no_level & no_mode))
fwrite(data.table(quantity = c("explained visits", "no triage level", "arrival mode unknown", "no triage level and arrival mode unknown",
                               "in the plot: triage level and arrival mode both known", "in the plot and arrived by ambulance"),
                  n = c(nrow(pool), sum(no_level), sum(no_mode), sum(no_level & no_mode), nrow(prox), sum(prox$ambulance == 1))),
       file.path(cfg$out_dir, "tables", "pitfall_proxy_counts.csv"))
## (the table above keeps its wording; the figure names the two groups in full. Filled boxes against
## white boxes can be told apart in black and white.)
prox[, arrival_fig := factor(ambulance, levels = c(1, 0), labels = c("Arrival by ambulance", "Other arrival"))]
pB <- ggplot(prox, aes(x = factor(acuity), y = shap, fill = arrival_fig)) +
  geom_hline(yintercept = 0, colour = "gray45", linewidth = 0.25) +
  geom_boxplot(outlier.size = 0.5, outlier.stroke = 0, outlier.shape = 16, width = 0.7, linewidth = 0.3,
               position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = c(`Arrival by ambulance` = unname(pal["gold"]), `Other arrival` = "white"), name = NULL) +
  labs(x = "Triage level (1 = immediate, 5 = nonurgent)", y = "SHAP value of arrival by ambulance (log-odds)",
       title = "Possible proxy")
save_panel(pB, "fig6B_proxy_ambulance", 90, 72)

## =============================================================================
## (C) correlated features: add a near-duplicate of heart rate
## =============================================================================
set.seed(cfg$seed)
X_train_dup <- cbind(meta$X_train, heartrate_dup = train$heartrate + rnorm(nrow(train), 0, 1))
X_pool_dup  <- cbind(X_pool,       heartrate_dup = pool$heartrate  + rnorm(nrow(pool), 0, 1))
bst_dup <- fit_xgb(X_train_dup, train$admitted, cfg$xgb_params, nrounds = meta$n_rounds)

perm_drop <- function(b, X, y, cols, n_rep = cfg$n_perm_rep) {
  base <- auc_of(y, predict_xgb(b, X))
  mean(replicate(n_rep, { Xp <- X; i <- sample(nrow(X)); Xp[, cols] <- Xp[i, cols, drop = FALSE]; base - auc_of(y, predict_xgb(b, Xp)) }))
}
set.seed(cfg$seed)
imp_main <- colMeans(abs(S))
imp_dup  <- mean_abs_shap(bst_dup, X_pool_dup)
corr_dt <- rbind(
  data.table(model = "Original model", feature = "Heart rate", method = "SHAP (mean |value|)", value = imp_main["heartrate"]),
  data.table(model = "With duplicate",  feature = "Heart rate", method = "SHAP (mean |value|)", value = imp_dup["heartrate"]),
  data.table(model = "With duplicate",  feature = "Heart rate, duplicate", method = "SHAP (mean |value|)", value = imp_dup["heartrate_dup"]),
  data.table(model = "Original model", feature = "Heart rate", method = "Permutation (drop in AUROC)", value = perm_drop(bst, X_pool, pool$admitted, "heartrate")),
  data.table(model = "With duplicate",  feature = "Heart rate", method = "Permutation (drop in AUROC)", value = perm_drop(bst_dup, X_pool_dup, pool$admitted, "heartrate")),
  data.table(model = "With duplicate",  feature = "Heart rate, duplicate", method = "Permutation (drop in AUROC)", value = perm_drop(bst_dup, X_pool_dup, pool$admitted, "heartrate_dup"))
)
fwrite(corr_dt, file.path(cfg$out_dir, "tables", "pitfall_correlated_duplicate.csv"))
## (the table above keeps its wording; the figure uses the labels of the article. The duplicate is
## lighter than heart rate and outlined, so that the two bars can be told apart in black and white.)
corr_fig <- copy(corr_dt)
corr_fig[, feature := factor(feature, levels = c("Heart rate", "Heart rate, duplicate"), labels = c("Heart rate", cfg$feature_labels[["heartrate_dup"]]))]
corr_fig[, method := factor(method, levels = c("Permutation (drop in AUROC)", "SHAP (mean |value|)"),
                            labels = c("Permutation importance\n(drop in AUROC)", "Mean |SHAP value|\n(log-odds)"))]
pC <- ggplot(corr_fig, aes(x = model, y = value, fill = feature, colour = feature)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, linewidth = 0.35) +
  facet_wrap(~ method, scales = "free_y") +
  scale_fill_manual(values = setNames(unname(pal[c("xgb", "warn")]), levels(corr_fig$feature)), name = NULL) +
  scale_colour_manual(values = setNames(c(unname(pal["xgb"]), "black"), levels(corr_fig$feature)), name = NULL) +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x)) +                  # two lines, so that the two names do not meet
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = NULL, title = "Correlated predictors") +
  theme(strip.text = element_text(face = "plain"), strip.clip = "off", panel.grid.major.x = element_blank(),
        panel.spacing.x = grid::unit(4, "mm"))
save_panel(pC, "fig6C_correlated_duplicate", 90, 72)

## =============================================================================
## (D) null model: shuffle the outcome, keep everything else
## =============================================================================
## The outcome column is shuffled among the training visits and among the validation visits:
## a data set in which no predictor can tell anything about admission. Everything else is as
## for the main model: the same settings and the same number of boosting rounds. (Early
## stopping would end such a model after a few rounds; a fixed number of rounds is what
## happens when settings are copied from somewhere else.)
## The AUROC of this model on the validation visits is computed twice:
##  - against their SHUFFLED outcomes: outcomes that have nothing to do with any predictor. Any
##    model, good or bad, is expected to give 0.5 here, so this number does not say how well the
##    model predicts what happened to the patients; it shows what "nothing to predict" looks like.
##  - against their REAL outcomes: this one does. A model trained on noise need not give exactly
##    0.5 here but something a little above or below, because by chance its predictions follow
##    age or triage level a little, upward or downward, and these do predict the outcome.
set.seed(cfg$seed)
y_train_null <- sample(train$admitted); y_pool_null <- sample(pool$admitted)
bst_null <- fit_xgb(meta$X_train, y_train_null, cfg$xgb_params, nrounds = meta$n_rounds)
p_null <- predict_xgb(bst_null, X_pool)
auc_null <- auc_of(y_pool_null, p_null)                                           # against the shuffled outcomes of the validation visits
auc_null_real <- auc_of(pool$admitted, p_null)                                    # against their real outcomes
auc_null_train <- auc_of(y_train_null, predict_xgb(bst_null, meta$X_train))      # what the model "achieves" on the data it was fitted to
feat_cols <- c(fs$numeric, fs$binary, fs$factor)
shp_null <- shapviz(bst_null, X_pred = X_pool, X = as.data.frame(pool[, feat_cols, with = FALSE]), collapse = cl)
Sn <- get_shap_values(shp_null); Xn <- get_feature_values(shp_null)

## The beeswarm of the shuffled-outcome model looks like a result. How large are its SHAP values?
## For comparison: mean |SHAP value| of every feature in the original model and in the
## shuffled-outcome model, side by side, for the same validation visits. The message below gives
## the full range of the SHAP values of each model.
null_imp <- data.table(feature = colnames(S), label = unname(lab(colnames(S))), mean_abs_shap_original = colMeans(abs(S)),
                       mean_abs_shap_shuffled_outcome = colMeans(abs(Sn))[colnames(S)])
null_imp[, `:=`(rank_original = rank(-mean_abs_shap_original), rank_shuffled_outcome = rank(-mean_abs_shap_shuffled_outcome))]
fwrite(null_imp[order(rank_original)], file.path(cfg$out_dir, "tables", "pitfall_null_importance.csv"))
message(sprintf("Range of the SHAP values of the %s validation visits (log-odds): original model %.3f to %.3f | shuffled-outcome model %.3f to %.3f",
                format(nrow(S), big.mark = ","), min(S), max(S), min(Sn), max(Sn)))

colnames(Sn) <- lab(colnames(Sn)); colnames(Xn) <- lab(colnames(Xn))
Xn[[lab("cc_group")]] <- NA_real_                           # no high or low for a reason for visit: gray dots, as in Figure 3B
shp_null <- shapviz(Sn, X = Xn, baseline = get_baseline(shp_null))
pD <- suppressWarnings(sv_importance(shp_null, kind = "beeswarm", max_display = 10, bee_width = 0.35, alpha = 0.6,
                                     color_bar_title = "Predictor value", size = 0.7, shape = 16, stroke = 0)) +
  beeswarm_colorbar(25) +
  labs(x = "SHAP value (log-odds)", title = "Shuffled outcome") +
  theme(legend.position = "right")
save_panel(pD, "fig6D_null_model", 90, 72)

## (The column is called auroc_validation; "shuffled outcome (null)" is the AUROC against the shuffled
## outcomes of the validation visits, and the fourth row is computed in the training visits.)
fwrite(data.table(model = c("main", "with number of tests during the visit (leak)", "shuffled outcome (null)", "shuffled outcome (null), in its own training visits",
                            "shuffled outcome (null), against the real outcomes of the validation visits"),
                  auroc_validation = c(auc_main, auc_leak, auc_null, auc_null_train, auc_null_real)),
       file.path(cfg$out_dir, "tables", "pitfall_aurocs.csv"))
message(sprintf("AUROC main %.3f | leak %.3f | null %.3f against the shuffled and %.3f against the real outcomes of the validation visits (%.3f in its own training visits)",
                auc_main, auc_leak, auc_null, auc_null_real, auc_null_train))
