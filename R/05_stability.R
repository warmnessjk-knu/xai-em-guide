## =============================================================================
## 05_stability.R  --  Q5 "Are these explanations stable?"
## -----------------------------------------------------------------------------
## Three checks that cost little and belong in every XAI results section:
##   (A) bootstrap the explained patients      -> uncertainty of importance RANKS
##   (B) refit the model on resampled training data -> variability of a PATIENT's explanation
##   (C) compare importance across methods     -> SHAP vs permutation vs spline-LR Wald chi2
## =============================================================================

source("R/00_config.R"); source("R/utils.R")
suppressPackageStartupMessages({ library(xgboost); library(shapviz); library(rms); library(pROC) })

cohort <- readRDS(file.path(cfg$out_dir, "cohort.rds")); dt <- cohort$data; fs <- cohort$feature_spec
train <- dt[partition == "train"]
meta <- readRDS(file.path(cfg$out_dir, "models", "xgb_admission_meta.rds"))
bst  <- xgb.load(file.path(cfg$out_dir, "models", "xgb_admission.ubj"))
sh   <- readRDS(file.path(cfg$out_dir, "models", "shap_explained_visits.rds"))    # the explained (validation) visits
pat  <- readRDS(file.path(cfg$out_dir, "models", "local_example_patients.rds"))   # the two invented patients of Figure 5
lr   <- readRDS(file.path(cfg$out_dir, "models", "lr_admission.rds"))
fit_lr <- lr$fit_lr; dd <- model_datadist(lr$train_lr, lr$f_lr); options(datadist = "dd")

S <- get_shap_values(sh$shp)                 # patients x features (one-hot collapsed)
feat <- colnames(S)
lab  <- function(x) ifelse(x %in% names(cfg$feature_labels), cfg$feature_labels[x], x)

## =============================================================================
## (A) bootstrap distribution of importance ranks (no refitting needed)
## =============================================================================
## Many published studies compute SHAP on a few hundred patients. How many explained
## patients does it take before the ranking settles? Resample n patients (n = 200,
## 1,000 and all) with replacement and recompute the ranking each time.
set.seed(cfg$seed)
n_levels <- unique(pmin(c(200L, 1000L, nrow(S)), nrow(S)))
rank_dt <- rbindlist(lapply(n_levels, function(n) {
  rank_mat <- replicate(cfg$n_boot, {
    i <- sample(nrow(S), n, replace = TRUE)
    rank(-colMeans(abs(S[i, , drop = FALSE])))
  })
  data.table(n_explained = n, feature = feat,
             median = apply(rank_mat, 1, median),
             lo = apply(rank_mat, 1, quantile, 0.025),
             hi = apply(rank_mat, 1, quantile, 0.975),
             p_top5 = rowMeans(rank_mat <= 5))
}))
order_full <- rank_dt[n_explained == max(n_explained)][order(median), feature]
rank_dt[, label := factor(lab(feature), levels = rev(lab(order_full)))]
n_label <- function(n) sprintf("n = %s", format(n, big.mark = ",", trim = TRUE))
rank_dt[, n_lab := factor(n_label(n_explained), levels = n_label(sort(unique(n_explained))))]
fwrite(rank_dt, file.path(cfg$out_dir, "tables", "stability_bootstrap_ranks.csv"))

## the three sample sizes differ in color, in lightness (light to dark) and in point shape
pA <- ggplot(rank_dt, aes(y = label, colour = n_lab, shape = n_lab)) +
  geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.5, position = position_dodge(width = 0.7)) +
  geom_point(aes(x = median), size = 1.1, position = position_dodge(width = 0.7)) +
  scale_x_continuous(breaks = seq(1, length(feat), 1), trans = "reverse") +
  scale_colour_manual(values = unname(pal[c("gold", "green", "xgb_dark")]), name = "Visits explained", labels = function(x) sub("^n = ", "", x)) +
  scale_shape_manual(values = c(16, 17, 15), name = "Visits explained", labels = function(x) sub("^n = ", "", x)) +
  labs(x = "Importance rank (median and 95% interval)", y = NULL, title = "Resampling the explained visits")
save_panel(pA, "fig7A_bootstrap_ranks", 90, 80)

## =============================================================================
## (B) refit on resampled training data; explanation of patient A across refits
## =============================================================================
## Would another sample of hospitals have given this patient the same explanation? The
## training data are resampled with replacement and the model is fitted again with the
## same settings and the same number of rounds. Whole hospitals (within a survey year)
## are resampled, because the visits of one hospital resemble each other.
cl <- collapse_list(fs)
X_two <- pat$X_pat                                   # row 1 = patient A, row 2 = patient B
rows_of_unit <- split(seq_len(nrow(train)), train$hospital_year)
shap_original <- shap_matrix(bst, X_two, cl); imp_original <- colMeans(abs(S))
refits <- rbindlist(lapply(seq_len(cfg$n_refit), function(r) {
  set.seed(cfg$seed + r)
  i <- unlist(rows_of_unit[sample(length(rows_of_unit), replace = TRUE)], use.names = FALSE)
  b_r <- fit_xgb(meta$X_train[i, , drop = FALSE], train$admitted[i], cfg$xgb_params, nrounds = meta$n_rounds)
  S_r <- shap_matrix(b_r, X_two, cl); p_r <- predict_xgb(b_r, X_two)
  g_r <- colMeans(abs(shap_matrix(b_r, sh$X_exp, cl)))
  rbind(data.table(refit = r, patient = "A", feature = colnames(S_r), value = S_r[1, ], kind = "SHAP value"),
        data.table(refit = r, patient = "B", feature = colnames(S_r), value = S_r[2, ], kind = "SHAP value"),
        data.table(refit = r, patient = c("A", "B"), feature = NA_character_, value = p_r, kind = "predicted probability"),
        data.table(refit = r, patient = NA_character_, feature = names(g_r), value = g_r, kind = "mean |SHAP|, explained visits"))
}))
fwrite(refits, file.path(cfg$out_dir, "tables", "stability_refits.csv"))

p_range <- refits[kind == "predicted probability", .(lowest = min(value), median = median(value), highest = max(value)), keyby = patient]
p_range[, original := pat$patients$probability[match(patient, pat$patients$patient)]]
rho_refit <- refits[kind == "mean |SHAP|, explained visits", .(rho = cor(value[match(names(imp_original), feature)], imp_original, method = "spearman")), by = refit]$rho
refit_summary <- rbind(
  p_range[, .(quantity = paste("predicted probability, patient", patient), original, lowest, median, highest)],
  data.table(quantity = "Spearman rho of the global importance ranking, refit vs original model", original = 1,
             lowest = min(rho_refit), median = median(rho_refit), highest = max(rho_refit)))
fwrite(refit_summary, file.path(cfg$out_dir, "tables", "stability_refit_summary.csv"))
print(refit_summary, digits = 3)

topA <- names(sort(abs(shap_original[1, ]), decreasing = TRUE))[1:8]         # the eight largest contributions of Figure 5A
locA <- refits[kind == "SHAP value" & patient == "A" & feature %in% topA]
locA[, label := factor(lab(feature), levels = rev(lab(topA)))]
origA <- data.table(label = factor(lab(topA), levels = rev(lab(topA))), value = shap_original[1, topA])
who <- c("Original model", "Refit")
locA[, model := who[2]]; origA[, model := who[1]]     # (a column of the data, so that the saved panel needs nothing else)
pB <- ggplot(locA, aes(x = value, y = label, colour = model, shape = model, size = model)) +
  geom_vline(xintercept = 0, colour = "gray45", linewidth = 0.25) +
  geom_point(alpha = 0.5, stroke = 0, position = position_jitter(width = 0, height = 0.18, seed = 1)) +
  geom_point(data = origA) +
  scale_colour_manual(values = setNames(c("black", unname(pal["xgb"])), who), breaks = who, name = NULL) +
  scale_shape_manual(values = setNames(c(18, 16), who), breaks = who, name = NULL) +          # black diamond, blue dot
  scale_size_manual(values = setNames(c(2.4, 1.5), who), breaks = who, name = NULL) +
  guides(colour = guide_legend(override.aes = list(alpha = 1))) +
  labs(x = "SHAP value for patient A (log-odds)", y = NULL, title = "Refitting on resampled training data")
save_panel(pB, "fig7B_refit_local", 90, 80)

## =============================================================================
## (C) do different importance methods agree?
##   SHAP (mean |SHAP|)  vs  permutation importance (drop in AUROC)  vs  LR Wald chi2 - df
## =============================================================================
perm_importance <- function(bst, X, y, groups, n_rep) {
  base <- as.numeric(auc(roc(y, predict_xgb(bst, X), quiet = TRUE, direction = "<")))
  rbindlist(lapply(names(groups), function(g) {
    cols <- groups[[g]]
    drops <- replicate(n_rep, {
      Xp <- X; i <- sample(nrow(X))
      Xp[, cols] <- Xp[i, cols, drop = FALSE]      # permute the whole group jointly
      base - as.numeric(auc(roc(y, predict_xgb(bst, Xp), quiet = TRUE, direction = "<")))
    })
    data.table(feature = g, drop_auc = mean(drops), sd = sd(drops))
  }))
}
groups <- c(setNames(as.list(c(fs$numeric, fs$binary)), c(fs$numeric, fs$binary)), cl)
set.seed(cfg$seed)
pfi <- perm_importance(bst, sh$X_exp, sh$D_exp$admitted, groups, cfg$n_perm_rep)   # on the explained (validation) visits

an <- as.data.frame(anova(fit_lr))
an$term <- trimws(rownames(an))
an <- an[an$term %in% feat | an$term == "acuity_f", ]
an$feature <- ifelse(an$term == "acuity_f", "acuity", an$term)
lr_imp <- data.table(feature = an$feature, chi2_minus_df = an[["Chi-Square"]] - an[["d.f."]])

agree <- merge(merge(data.table(feature = feat, shap = colMeans(abs(S))), pfi[, .(feature, pfi = drop_auc)], by = "feature"),
               lr_imp, by = "feature", all.x = TRUE)
agree[, `:=`(rank_shap = rank(-shap), rank_pfi = rank(-pfi), rank_lr = rank(-chi2_minus_df, na.last = "keep"))]
fwrite(agree, file.path(cfg$out_dir, "tables", "stability_method_agreement.csv"))
rho <- cor(agree$rank_shap, agree$rank_pfi, method = "spearman")
rho_lr <- cor(agree$rank_shap, agree$rank_lr, method = "spearman", use = "complete.obs")

message(sprintf("Spearman rho of the ranks: SHAP vs permutation %.2f, SHAP vs spline logistic regression %.2f", rho, rho_lr))

## One line per predictor across the three methods. Most lines are gray. A predictor whose rank
## differs by 3 or more between two of the methods is drawn in a color, a line type and a point
## shape of its own, and is named at the right end of its line as well. (Six such styles are set
## below; with more than six such predictors they would repeat.)
bump <- melt(agree[, .(feature, shap = rank_shap, pfi = rank_pfi, lr = rank_lr)],
             id.vars = "feature", variable.name = "method", value.name = "rank")
method_labels <- c(shap = "SHAP\n(XGBoost)", pfi = "Permutation\n(XGBoost)", lr = "Wald \u03C7\u00B2 \u2212 df\n(spline logistic\nregression)")
bump[, xnum := match(as.character(method), names(method_labels))]
bump[, label := lab(feature)]
movers <- bump[, .(spread = max(rank, na.rm = TRUE) - min(rank, na.rm = TRUE)), by = .(feature, label)][spread >= 3]
movers <- movers[order(agree$rank_shap[match(feature, agree$feature)])]
n_movers <- nrow(movers)
bump[, highlight := feature %in% movers$feature]
bump[, label_highlight := factor(label, levels = movers$label)]
pC <- ggplot(bump, aes(x = xnum, y = rank, group = feature)) +
  geom_line(data = bump[highlight == FALSE], colour = "gray65", linewidth = 0.35) +
  geom_point(data = bump[highlight == FALSE], colour = "gray65", size = 1.1) +
  geom_line(data = bump[highlight == TRUE], aes(colour = label_highlight, linetype = label_highlight), linewidth = 0.55) +
  geom_point(data = bump[highlight == TRUE], aes(colour = label_highlight, shape = label_highlight), size = 1.6) +
  geom_text(data = bump[xnum == 1], aes(x = xnum - 0.1, label = label), hjust = 1, size = pt(fig_pt$tick)) +
  geom_text(data = bump[xnum == 3 & highlight == TRUE], aes(x = xnum + 0.1, label = label), hjust = 0, size = pt(fig_pt$tick)) +
  scale_x_continuous(breaks = seq_along(method_labels), labels = unname(method_labels), expand = expansion(add = c(1.5, 1.45))) +   # room for the names at both ends
  scale_y_continuous(trans = "reverse", breaks = seq(1, length(feat))) +
  scale_colour_manual(values = rep_len(c("black", unname(pal[c("xgb_dark", "lr", "green", "warn", "gold")])), n_movers), guide = "none") +
  scale_linetype_manual(values = rep_len(c("42", "73", "1343", "11", "621212", "22"), n_movers), guide = "none") +
  scale_shape_manual(values = rep_len(c(17, 15, 18, 4, 8, 6), n_movers), guide = "none") +     # triangle, square, diamond, cross, star, open triangle
  labs(x = NULL, y = "Importance rank", title = "Three importance methods") +
  theme(panel.grid.major.x = element_blank())
save_panel(pC, "fig7C_method_agreement", 110, 72)
message("Stability analyses done.")
