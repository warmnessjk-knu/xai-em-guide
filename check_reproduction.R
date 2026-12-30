## =============================================================================
## check_reproduction.R  --  did your run give the numbers of the article?
##     source("check_reproduction.R")        (after source("run_all.R"))
## -----------------------------------------------------------------------------
## Compares the key numbers in output/tables/ with the values printed in the article
## (obtained on Windows 11 with R 4.6.2, xgboost 3.2.1.1, shapviz 0.10.4, rms 8.3-0; the
## complete tables of that run are in expected_output/tables/). With other versions
## of the packages the third decimal can move; that is expected, and the conclusions
## should not change.
## =============================================================================

local({
  tab <- function(f) {
    p <- file.path(Sys.getenv("XAI_OUT_DIR", unset = "output"), "tables", f)
    if (!file.exists(p)) stop("Not found: ", p, "\n  Run  source(\"run_all.R\")  first.", call. = FALSE)
    as.data.frame(data.table::fread(p))
  }
  perf <- tab("table2_performance.csv"); agr <- tab("model_agreement.csv"); pit <- tab("pitfall_aurocs.csv")
  imp <- tab("shap_global_importance.csv"); flow <- tab("cohort_flow.csv"); met <- tab("stability_method_agreement.csv")
  one <- function(x) if (length(x) == 1) x else NA_real_          # a row that is not found counts as different
  rho <- function(a, b) stats::cor(a, b, method = "spearman", use = "complete.obs")
  checks <- list(
    list("Visits in the cohort, 2016-2019",                       flow$n[nrow(flow)],                                        56361,  0),
    list("Test visits, 2019",                                     flow$test[nrow(flow)],                                     14218,  0),
    list("AUROC, spline logistic regression",                     one(perf$auroc[perf$model == "Spline logistic regression"]), 0.809, 0.004),
    list("AUROC, XGBoost",                                        one(perf$auroc[perf$model == "XGBoost"]),                  0.812,  0.004),
    list("Calibration slope, regression",                         one(perf$cal_slope[perf$model == "Spline logistic regression"]), 0.94, 0.03),
    list("Calibration slope, XGBoost",                            one(perf$cal_slope[perf$model == "XGBoost"]),              0.95,   0.03),
    list("% of test visits differing by > 0.10 (two models)",     agr[["pct_abs_diff_gt_0.10"]][1],                          8.2,    0.8),
    list("Mean |SHAP|, age",                                      one(imp$mean_abs_shap[imp$feature == "age"]),              0.53,   0.03),
    list("Mean |SHAP|, reason for visit",                         one(imp$mean_abs_shap[imp$feature == "cc_group"]),         0.48,   0.03),
    list("AUROC with the number of tests added (leak)",           one(pit$auroc_validation[pit$model == "with number of tests during the visit (leak)"]), 0.858, 0.004),
    list("AUROC, shuffled-outcome model, shuffled 2018 outcomes", one(pit$auroc_validation[pit$model == "shuffled outcome (null)"]), 0.50, 0.02),
    list("Rank agreement, SHAP vs permutation (Spearman)",        rho(met$rank_shap, met$rank_pfi),                          0.87,   0.03),
    list("Rank agreement, SHAP vs regression (Spearman)",         rho(met$rank_shap, met$rank_lr),                           0.93,   0.03))
  cat(sprintf("%-55s %10s %10s   %s\n", "", "article", "your run", ""))
  ok <- vapply(checks, function(k) {
    d <- if (k[[3]] >= 100) 0 else if (k[[4]] < 0.01) 3 else if (k[[3]] > 2) 1 else 2
    same <- !is.na(k[[2]]) && abs(k[[2]] - k[[3]]) <= k[[4]] + 0.5 * 10^-d
    cat(sprintf("%-55s %10s %10s   %s\n", k[[1]], formatC(k[[3]], format = "f", digits = d, big.mark = ","),
                if (is.na(k[[2]])) "not found" else formatC(k[[2]], format = "f", digits = d, big.mark = ","),
                if (same) "ok" else "DIFFERENT"))
    same }, logical(1))
  cat("\n")
  if (all(ok)) cat("All", length(ok), "key numbers agree with the article.\n")
  else cat(sum(!ok), "of", length(ok), "numbers differ by more than rounding and version noise.\n",
           "Compare your package versions (output/sessionInfo.txt) with those in expected_output/sessionInfo.txt.\n",
           "Did R/00_get_nhamcs.R report a data file that differs from the one used for the article?\n",
           "Was anything changed in R/00_config.R?\n")
  invisible(all(ok))
})
