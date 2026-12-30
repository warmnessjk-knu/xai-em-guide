## =============================================================================
## 04_explain_local.R  --  Q3 "Why is THIS patient predicted to be admitted?"
## -----------------------------------------------------------------------------
## Two patients are explained with a SHAP waterfall plot of the XGBoost model:
##   A : a high-risk presentation  (older, ambulance, urgent triage level, abnormal vital signs)
##   B : a borderline presentation (a young man with chest pain and a fast heart rate, brought
##       by ambulance: signals pointing in both directions)
##
## The two patients are INVENTED profiles, typed in below; they are not records of
## the survey. A local explanation needs nothing but the values of the predictors,
## and the survey's conditions of use restrict its files to statistical analysis.
## Change the numbers and run the script again to see how the explanation moves.
## =============================================================================

source("R/00_config.R"); source("R/utils.R")
suppressPackageStartupMessages({ library(xgboost); library(shapviz) })

cohort <- readRDS(file.path(cfg$out_dir, "cohort.rds")); fs <- cohort$feature_spec
meta <- readRDS(file.path(cfg$out_dir, "models", "xgb_admission_meta.rds"))
bst  <- xgb.load(file.path(cfg$out_dir, "models", "xgb_admission.ubj"))

## ---- the two patients ---------------------------------------------------------------------
patients <- data.table(
  patient       = c("A",       "B"),
  age           = c(81,        32),
  male          = c(0,         1),            # 1 = man, 0 = woman
  ambulance     = c(1,         1),            # 1 = arrived by ambulance
  acuity        = c(2,         2),            # triage level, 1 = immediate ... 5 = nonurgent
  cc_group      = c("dyspnea", "chest_pain"), # one of the groups of R/utils.R
  temperature_c = c(37.9,      36.8),
  heartrate     = c(100,       124),
  resprate      = c(24,        22),
  o2sat         = c(93,        98),
  sbp           = c(104,       148),
  dbp           = c(58,        88),
  pain          = c(2,         7),
  arrival_hour  = c(4,         14),
  weekend       = c(0,         0))
stopifnot(all(patients$cc_group %in% fs$levels$cc_group))
patients[, cc_group := factor(cc_group, levels = fs$levels$cc_group)]
feat_cols <- c(fs$numeric, fs$binary, fs$factor)
X_pat <- make_xgb_matrix(patients, fs)
shp <- shapviz(bst, X_pred = X_pat, X = as.data.frame(patients[, feat_cols, with = FALSE]), collapse = collapse_list(fs))
S <- get_shap_values(shp); b <- get_baseline(shp)
patients[, log_odds := b + rowSums(S)]               # SHAP values add up to the prediction
patients[, probability := plogis(log_odds)]
stopifnot(isTRUE(all.equal(patients$probability, predict_xgb(bst, X_pat), tolerance = 1e-4)))
fwrite(patients, file.path(cfg$out_dir, "tables", "local_example_patients.csv"))

## every contribution of both patients, largest first
contrib <- rbindlist(lapply(seq_len(nrow(patients)), function(r)
  data.table(patient = patients$patient[r], feature = colnames(S), label = unname(cfg$feature_labels[colnames(S)]),
             value = sapply(colnames(S), function(v) as.character(patients[[v]][r])), shap = S[r, ])[order(-abs(shap))]))
fwrite(contrib, file.path(cfg$out_dir, "tables", "local_contributions.csv"))

## How many of the visits that the model learned from share the broad profile of each patient?
## Counted for three features: age group, arrival by ambulance and triage level (a visit in which
## the arrival mode or the triage level is missing is not counted as a match). The fewer such
## visits, the less the model has seen of patients like this one.
train <- cohort$data[partition == "train"]
profile_support <- function(patient, profile, same) data.table(
  patient = patient, profile = profile, n_matching_training_visits = sum(same), n_training_visits = nrow(train),
  pct_of_training_visits = round(100 * mean(same), 2))
fwrite(rbind(profile_support("A", "age 80 years or older, arrival by ambulance, triage level 2",
                             train$age >= 80 & train$ambulance %in% 1 & train$acuity %in% 2),
             profile_support("B", "age 18 to 39 years, arrival by ambulance, triage level 2",
                             train$age < 40 & train$ambulance %in% 1 & train$acuity %in% 2)),
       file.path(cfg$out_dir, "tables", "local_profile_support.csv"))

## The starting point of a waterfall plot is the baseline that xgboost returns with the SHAP
## values. It is NOT the average predicted log-odds of the training visits: the trees weight
## the visits by how uncertain their prediction is, and the result comes out close to the
## log-odds of the overall admission proportion, which is higher (a mean of log-odds is not
## the log-odds of the mean).
lp_train <- predict(bst, xgb.DMatrix(meta$X_train), outputmargin = TRUE)
fwrite(data.table(quantity = c("TreeSHAP baseline as returned by xgboost, log-odds", "TreeSHAP baseline, as a probability",
                               "mean predicted log-odds of the training visits", "mean predicted probability of the training visits"),
                  value = c(b, plogis(b), mean(lp_train), mean(plogis(lp_train)))),
       file.path(cfg$out_dir, "tables", "local_baselines.csv"))

## ---- readable names and values on the SHAP object -------------------------------------------
shp_lab <- relabel_shapviz(shp)
X_disp <- get_feature_values(shp_lab)
yes_no <- function(x) ifelse(is.na(x), NA_character_, ifelse(x == 1, "yes", "no"))
X_disp[["Reason for visit"]] <- pretty_cc(X_disp[["Reason for visit"]])
for (v in cfg$feature_labels[fs$binary]) X_disp[[v]] <- yes_no(X_disp[[v]])
shp_lab <- shapviz(get_shap_values(shp_lab), X = X_disp, baseline = get_baseline(shp_lab))

## the profile in words, written under the title of each panel (no abbreviations)
describe_patient <- function(r) {
  d <- patients[r]
  sprintf(paste0("%s, %d years, %s, triage level %s, %s;\n",
                 "heart rate %s/min, blood pressure %s/%s mmHg, respiratory rate %s/min, oxygen saturation %s%%, temperature %.1f \u00B0C"),
          ifelse(d$male == 1, "Man", "Woman"), as.integer(d$age), ifelse(d$ambulance == 1, "arrival by ambulance", "arrival not by ambulance"),
          d$acuity, tolower(pretty_cc(d$cc_group)), d$heartrate, d$sbp, d$dbp, d$resprate, d$o2sat, d$temperature_c)
}

## =============================================================================
## Figure 5 -- SHAP waterfall for patients A and B
## =============================================================================
## Each arrow is one contribution: dark arrows pointing right raise the log-odds of admission, light
## arrows pointing left lower them. The plot starts at E[f(x)], the TreeSHAP baseline, and ends at
## f(x), the prediction for this patient (both in log-odds).
## Two things are drawn here rather than by shapviz, because the figure is drawn at its printed size:
##  - shapviz writes each contribution inside its arrow and shrinks the number until it fits, so that
##    short arrows get numbers too small to read, or none. Those labels are removed and every
##    contribution is written beside the tip of its arrow, all in the same size;
##  - the labels E[f(x)] and f(x), with the text of shapviz, are placed below the last and above the
##    first arrow, each with a short line to the value it names (the dashed lines of shapviz run into
##    the labels when the rows are this close together).
## All numbers in the figure have two decimals, as in the text of the article (shapviz would give
## three significant digits; output/tables/local_contributions.csv has the unrounded values, and
## rounded contributions need not add up exactly to the rounded difference between f(x) and E[f(x)]).
## The row that collects the smallest contributions is called "6 other features" by shapviz; the
## article says predictors.
waterfall_panel <- function(r) {
  p <- sv_waterfall(shp_lab, row_id = r, max_display = 9, show_annotation = FALSE,
                    fill_colors = c(unname(pal["xgb"]), "gray80"))          # toward admission = blue, away from it = light gray
  p$layers <- p$layers[!vapply(p$layers, function(l) inherits(l$geom, "GeomFitText"), logical(1))]
  p$data$label <- sub(" other features$", " other predictors", p$data$label)
  d <- as.data.table(p$data)                                                # one row per arrow: S (contribution), from, to, i (row; 1 = bottom)
  d[, `:=`(text = sprintf("%+.2f", S), up = to >= from)]
  m <- nrow(d); ends <- c(d$to[m], d$from[1])                               # f(x) above the top row, E[f(x)] below the bottom row
  ends_text <- paste0(c("f(x)=", "E[f(x)]="), sprintf("%.2f", ends))
  p + geom_text(data = d, aes(x = to, y = i, label = text, hjust = ifelse(up, -0.12, 1.12)), size = pt(fig_pt$tick), inherit.aes = FALSE) +
    annotate("segment", x = ends, xend = ends, y = c(m + 0.4, 1 - 0.4), yend = c(m + 0.8, 1 - 0.8), linewidth = 0.25) +
    annotate("text", x = ends, y = c(m + 1.12, 1 - 1.0), vjust = c(0, 1), label = ends_text, size = pt(fig_pt$tick)) +
    scale_x_continuous(expand = expansion(mult = c(0.10, 0.12))) +          # room for the numbers beside the arrows
    scale_y_discrete(expand = expansion(add = 1.9)) + coord_cartesian(clip = "off") +
    labs(title = sprintf("Patient %s", patients$patient[r]), subtitle = describe_patient(r), x = "Predicted log-odds") +
    theme_guide() +
    theme(panel.grid.major.x = element_blank(), axis.line.x = element_line(linewidth = 0.25, colour = "black"),
          axis.ticks.x = element_line(linewidth = 0.25, colour = "black"), axis.ticks.length.x = grid::unit(1, "mm"),
          plot.subtitle = element_text(size = fig_pt$axis, lineheight = 1.05))
}
save_panel(waterfall_panel(1), "fig5A_waterfall_patientA", 181, 62)
save_panel(waterfall_panel(2), "fig5B_waterfall_patientB", 181, 62)

saveRDS(list(patients = patients, X_pat = X_pat), file.path(cfg$out_dir, "models", "local_example_patients.rds"))
print(patients[, .(patient, age, cc_group, log_odds = round(log_odds, 3), probability = round(probability, 3))])
print(contrib, digits = 3)
