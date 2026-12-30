## =============================================================================
## utils.R  --  shared helpers: plotting theme, color palette, small functions
## =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
})

## axis labels use a few non-ASCII characters (degree sign, Greek letters); make sure the
## session is UTF-8 so they survive on every platform
if (!grepl("UTF-8|utf8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE))
  suppressWarnings(try(invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8")), silent = TRUE))

## ---- color-blind-safe palette (Okabe-Ito) -----------------------------------
## One color per MODEL is used consistently across all figures. A journal may print the
## figures in black and white, so no figure relies on color alone: line types, point
## shapes and differences in lightness say the same thing.
pal <- c(
  xgb      = "#0072B2",   # blue        : gradient boosting (XGBoost)
  xgb_dark = "#00456E",   # dark blue   : a second XGBoost element that has to stand out from the first
  lr       = "#D55E00",   # vermillion  : spline logistic regression
  warn     = "#CC79A7",   # purple-pink : leakage / things that should not happen
  gray     = "#7F7F7F",
  green    = "#009E73",
  gold     = "#E69F00"
)

## ---- figure sizes: every figure is drawn at its printed size ----------------------------
## All figures are 181 mm wide, the full text width of a two-column journal page, and are
## saved at exactly the size at which they are printed (save_figure() takes millimeters).
## A font size below is therefore the size on the printed page, in points: nothing is
## smaller than 6.5 pt. No line is thinner than 0.5 pt (a ggplot linewidth of 0.25 is 0.53 pt).
fig_width_mm <- 181
fig_pt <- list(tick = 6.5,     # axis tick labels, numbers and notes inside a plot
               axis = 7,       # axis titles, legends, facet titles
               title = 8,      # panel titles (bold)
               tag = 9)        # panel letters A, B, C (bold)
pt <- function(x) x / ggplot2::.pt      # points -> the size unit of geom_text() and annotate("text")

theme_guide <- function() {
  theme_minimal(base_size = fig_pt$axis) +
    theme(text = element_text(colour = "black"),
          axis.text = element_text(size = fig_pt$tick, colour = "gray15"),
          axis.title = element_text(size = fig_pt$axis),
          legend.text = element_text(size = fig_pt$axis),
          legend.title = element_text(size = fig_pt$axis),
          strip.text = element_text(size = fig_pt$axis, face = "bold"),
          plot.title = element_text(size = fig_pt$title, face = "bold"),
          plot.subtitle = element_text(size = fig_pt$axis),
          plot.tag = element_text(size = fig_pt$tag, face = "bold"),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(linewidth = 0.25, colour = "gray88"),
          legend.position = "bottom",
          legend.key.size = grid::unit(3.5, "mm"),
          legend.margin = margin(0, 0, 0, 0),
          legend.box.spacing = grid::unit(1.5, "mm"),
          plot.margin = margin(1.5, 2, 1.5, 2, unit = "mm"))
}
theme_set(theme_guide())

## color bar of a beeswarm plot (low to high feature value), sized for the printed figure
## (without the two hairline tick marks at its ends, which mark nothing that the words Low and High do not)
beeswarm_colorbar <- function(height_mm = 30)
  guides(colour = guide_colorbar(theme = theme(legend.key.width = grid::unit(2, "mm"), legend.key.height = grid::unit(height_mm, "mm"),
                                               legend.ticks = element_blank(), legend.title.position = "left",
                                               legend.title = element_text(angle = 90, hjust = 0.5, vjust = 0, size = fig_pt$axis))))

## legend key of a curve with its confidence band: the line on a band of the same color
draw_key_line_band <- function(data, params, size)
  grid::grobTree(grid::rectGrob(gp = grid::gpar(col = NA, fill = ggplot2::alpha(data$colour, 0.2))),
                 ggplot2::draw_key_path(data, params, size))

## ggplot warns for every figure in which a patient with a missing value cannot be drawn
## ("Removed 321 rows containing missing values ..."). That is expected here, so it is not shown.
quiet_plot <- function(expr)
  withCallingHandlers(expr, warning = function(w) if (grepl("Removed [0-9]+ rows", conditionMessage(w))) invokeRestart("muffleWarning"))

save_panel <- function(p, name, width_mm = 88, height_mm = 70) {
  ## Saves a ggplot both as an object (for final assembly in 07_figures.R) and as a
  ## quick-look PNG in output/figures/panels. The size is in millimeters: about the
  ## size the panel has in the printed figure.
  ## (saveRDS can warn that "'package:stats' may not be available when loading"; it always is)
  suppressWarnings(saveRDS(p, file.path(cfg$out_dir, "figures", "panels", paste0(name, ".rds"))))
  quiet_plot(ggsave(file.path(cfg$out_dir, "figures", "panels", paste0(name, ".png")), p,
                    width = width_mm / 25.4, height = height_mm / 25.4, dpi = 200, bg = "white"))
  invisible(p)
}

## PDF copies of the figures are written with R's Cairo device, which embeds the special characters
## of the axis labels (>=, degree sign, Greek letters) correctly. That device does not exist on every
## computer: on a Mac it needs XQuartz (https://www.xquartz.org). Where it is missing, no PDF is
## written (the basic PDF device would replace those characters by dots) and a note says so once.
## The PNG files are always written and are complete.
save_pdf <- function(p, file, width, height) {
  old <- grDevices::dev.cur()
  opened <- !isTRUE(getOption("xai.no_cairo")) && {
    try(suppressWarnings(grDevices::cairo_pdf(file, width = width, height = height, bg = "white")), silent = TRUE)
    grDevices::dev.cur() != old                      # the device opened only if it is now the current one
  }
  if (!opened) {
    if (!isTRUE(getOption("xai.pdf_note_shown"))) {
      cat("Note: PDF copies of the figures are not written on this computer, because R's Cairo graphics\n",
          "      device is not available (on a Mac: install XQuartz from https://www.xquartz.org, restart R).\n",
          "      The PNG files are complete; nothing else is affected.\n", sep = "")
      options(xai.pdf_note_shown = TRUE)
    }
    return(invisible(FALSE))
  }
  quiet <- function(expr) withCallingHandlers(expr, warning = function(w)
    if (grepl("Removed [0-9]+ rows|font|glyph", conditionMessage(w))) invokeRestart("muffleWarning"))
  ok <- tryCatch({ quiet(print(p)); TRUE }, error = function(e) FALSE)
  grDevices::dev.off()
  if (old > 1 && old %in% grDevices::dev.list()) grDevices::dev.set(old)
  if (!ok) unlink(file)
  invisible(ok)
}

## width_mm and height_mm are the PRINTED size of the figure (the PNG is written at cfg$fig_dpi)
save_figure <- function(p, name, width_mm = fig_width_mm, height_mm) {
  width <- width_mm / 25.4; height <- height_mm / 25.4        # the graphics devices work in inches
  for (fmt in cfg$fig_format) {
    f <- file.path(cfg$out_dir, "figures", paste0(name, ".", fmt))
    if (fmt == "pdf") save_pdf(p, f, width, height)
    else quiet_plot(ggsave(f, p, width = width, height = height, dpi = cfg$fig_dpi, bg = "white"))
  }
  invisible(p)
}

## ---- performance metrics -----------------------------------------------------
auc_ci <- function(y, p) {
  r <- pROC::roc(y, p, quiet = TRUE, direction = "<")
  ci <- as.numeric(pROC::ci.auc(r, method = "delong"))
  c(auc = ci[2], lower = ci[1], upper = ci[3])
}

brier <- function(y, p) mean((p - y)^2)

calibration_intercept_slope <- function(y, p) {
  ## Cox (1958) recalibration: logit(y) = a + b * logit(p); ideal a = 0, b = 1.
  ## The intercept is estimated with the slope held at 1 (calibration-in-the-large).
  ## Each estimate comes with its 95% Wald confidence interval.
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  m_slope <- glm(y ~ lp, family = binomial()); m_int <- glm(y ~ 1 + offset(lp), family = binomial())
  ci <- function(m, k) { est <- unname(coef(m)[k]); se <- unname(sqrt(diag(vcov(m)))[k]); c(est, est - qnorm(0.975) * se, est + qnorm(0.975) * se) }
  i <- ci(m_int, 1); s <- ci(m_slope, 2)
  c(intercept = i[1], intercept_lo = i[2], intercept_hi = i[3], slope = s[1], slope_lo = s[2], slope_hi = s[3])
}

calibration_bins <- function(y, p, bins = 10) {
  ## Observed vs expected by decile of predicted risk (for calibration plots).
  dt <- data.table(y = y, p = p)
  dt[, bin := cut(p, breaks = quantile(p, probs = seq(0, 1, length.out = bins + 1)),
                  include.lowest = TRUE, labels = FALSE)]
  dt[, .(expected = mean(p), observed = mean(y), n = .N,
         se = sqrt(mean(y) * (1 - mean(y)) / .N)), by = bin][order(bin)]
}

performance_summary <- function(y, p, model) {
  a <- auc_ci(y, p); cs <- calibration_intercept_slope(y, p)
  data.table(model = model, n = length(y), events = sum(y),
             auroc = a["auc"], auroc_lo = a["lower"], auroc_hi = a["upper"],
             brier = brier(y, p),
             cal_intercept = cs["intercept"], cal_intercept_lo = cs["intercept_lo"], cal_intercept_hi = cs["intercept_hi"],
             cal_slope = cs["slope"], cal_slope_lo = cs["slope_lo"], cal_slope_hi = cs["slope_hi"])
}

## ---- regression helpers (rms) --------------------------------------------------
## rms needs the ranges of the predictors (datadist). Only the variables of the model
## are passed on: a column that is empty in every row, as some exports contain, would
## otherwise stop datadist() although the model never uses it.
model_datadist <- function(d, formula) {
  v <- intersect(all.vars(formula), names(d))
  rms::datadist(as.data.frame(d)[, v, drop = FALSE])
}

## lrm() with a second try for designs that are estimable but numerically awkward
## (many dummy and spline columns in a large table). The first try is the plain call,
## so that results do not change where it works. Older versions of rms (< 6.9) then
## get a stricter tolerance, at which they no longer call such a design singular;
## newer versions center and orthogonalize the columns (transx). Returns NULL when
## the model cannot be fitted, so that the caller can try a simpler one.
fit_lrm <- function(formula, data) {
  attempt <- function(...) {
    fit <- NULL                                   # capture.output: lrm.fit prints its own note when a design is singular
    utils::capture.output(fit <- tryCatch(suppressWarnings(rms::lrm(formula, data = data, x = TRUE, y = TRUE, maxit = 50, ...)),
                                          error = function(e) NULL))
    if (is.null(fit) || isTRUE(fit$fail) || anyNA(fit$coefficients)) NULL else fit
  }
  fit <- attempt()
  if (is.null(fit)) fit <- if ("transx" %in% names(formals(rms::lrm.fit))) attempt(transx = TRUE) else attempt(tol = 1e-13)
  fit
}

## ---- feature engineering helpers -------------------------------------------
fahrenheit_to_celsius <- function(x) {
  ## NHAMCS records temperature in degrees Fahrenheit. Values outside 25-45 C are set to NA.
  out <- (x - 32) * 5 / 9
  out[!is.na(out) & (out < 25 | out > 45)] <- NA
  round(out, 1)
}

clean_range <- function(x, lo, hi) { x[!is.na(x) & (x < lo | x > hi)] <- NA; x }

## ---- reason for visit ---------------------------------------------------------------
## NHAMCS codes the patient's own reason for the visit with the NCHS Reason for Visit
## Classification (RVC), a five-digit code whose first four digits name the complaint.
## The first-listed reason is grouped here into 23 groups (and "other"): the modules of
## the classification, with frequent presenting symptoms kept as groups of their own.
## The numbers are four-digit RVC codes; a:b means every code from a to b.
cc_groups <- list(
  abdominal_pain        = 1545,
  chest_pain            = c(1050, 1265),
  dyspnea               = c(1415, 1420, 1425, 1430, 2620, 2625, 2630, 2640, 5836),
  cough_uri             = c(1400, 1440, 1445, 1450, 1455, 1460, 1470, 1475, 2600, 2605, 2610, 2635),
  fever                 = c(1005, 1010, 1012),
  weakness              = c(1015, 1020, 1025, 1230),
  dizziness_syncope     = c(1030, 1225),
  altered_mental_status = c(1215, 5840, 5841, 5842),
  headache              = c(1210, 2365),
  neurological_other    = c(1200, 1205, 1207, 1220, 1235, 1240, 2350:2360, 2370, 2525),
  psychiatric_substance = c(1100:1165, 2300:2330, 3130, 4518, 5818, 5820, 5910, 5915, 5916),
  nausea_vomiting       = c(1525, 1530, 1595),
  gi_other              = c(1520, 1535, 1540, 1565:1590, 1600:1615, 2545, 2650:2675),
  back_neck_pain        = c(1900, 1905, 1910),
  limb_pain             = c(1055, 1060, 1915:1980, 2900:2910),
  fall_trauma           = c(5005:5050, 5505, 5515, 5520, 5525, 5575, 5805, 5810, 5815, 5830),
  minor_injury          = c(5105:5130, 5205:5230, 5305:5325, 5405:5430, 5510, 5530:5570, 5600:5620, 5705:5750, 5755, 5760),
  urinary_genital       = c(1640:1720, 2700:2710, 2736),
  pregnancy_gyn         = c(1730:1810, 2715:2735, 3200:3225, 3500:3520),
  skin                  = c(1830:1895, 2800:2825),
  eye_ent_dental        = c(1305:1365, 1405, 1410, 1435, 1480, 1500:1515, 2400:2455),
  cardiovascular_other  = c(1035, 1260, 1270, 1280, 2500:2520, 2535, 2540, 2550, 5837, 5839),
  care_related          = c(3100, 3230:3415, setdiff(4100:4800, 4518), 5905, 5930, 6100:6700, 7100:7140))
stopifnot(!anyDuplicated(unlist(cc_groups)))

group_reason_for_visit <- function(rfv4) {
  out <- rep("other", length(rfv4))
  for (g in names(cc_groups)) out[!is.na(rfv4) & rfv4 %in% cc_groups[[g]]] <- g
  factor(out, levels = c(names(cc_groups), "other"))
}

pretty_cc <- function(x) {
  ## labels for figures and tables
  lab <- c(abdominal_pain = "Abdominal pain", chest_pain = "Chest pain", dyspnea = "Dyspnea",
           cough_uri = "Cough or upper airway", fever = "Fever", weakness = "Weakness or fatigue",
           dizziness_syncope = "Dizziness or syncope", altered_mental_status = "Altered consciousness",
           headache = "Headache", neurological_other = "Other neurological",
           psychiatric_substance = "Psychiatric or substance", nausea_vomiting = "Nausea, vomiting, diarrhea",
           gi_other = "Other gastrointestinal", back_neck_pain = "Back or neck pain", limb_pain = "Limb or other pain",
           fall_trauma = "Trauma", minor_injury = "Minor injury", urinary_genital = "Urinary or genital",
           pregnancy_gyn = "Pregnancy or gynecological", skin = "Skin", eye_ent_dental = "Eye, ear, nose, mouth",
           cardiovascular_other = "Other cardiovascular", care_related = "Medication, test, follow-up", other = "Other")
  out <- unname(lab[as.character(x)]); out[is.na(out)] <- as.character(x)[is.na(out)]; out
}

## ---- model-matrix helpers (shared by 02_ and later scripts) -----------------
## XGBoost needs a numeric matrix. Factors are one-hot encoded; shapviz later
## collapses the dummies back into a single feature for the plots.
make_xgb_matrix <- function(dt, feature_spec) {
  num <- as.matrix(dt[, c(feature_spec$numeric, feature_spec$binary), with = FALSE])
  dummies <- lapply(feature_spec$factor, function(f) {
    lv <- feature_spec$levels[[f]]
    m <- sapply(lv, function(l) as.numeric(dt[[f]] == l))
    if (is.null(dim(m))) m <- matrix(m, nrow = nrow(dt))
    colnames(m) <- paste0(f, "=", lv)
    m
  })
  X <- cbind(num, do.call(cbind, dummies))
  storage.mode(X) <- "double"
  X
}

collapse_list <- function(feature_spec) {
  ## tells shapviz which one-hot columns belong to the same original feature
  setNames(lapply(feature_spec$factor, function(f) paste0(f, "=", feature_spec$levels[[f]])),
           feature_spec$factor)
}

## Wrapper around xgb.train that works with the 1.7.x, 2.x and 3.x R APIs
fit_xgb <- function(X, y, params, nrounds, X_valid = NULL, y_valid = NULL,
                    early_stopping_rounds = NULL, verbose = 0) {
  dtrain <- xgboost::xgb.DMatrix(X, label = y)
  args <- list(params = params, data = dtrain, nrounds = nrounds, verbose = verbose)
  if (!is.null(X_valid)) {
    dvalid <- xgboost::xgb.DMatrix(X_valid, label = y_valid)
    ev <- list(valid = dvalid)
    if (utils::packageVersion("xgboost") >= "2.1.0") args$evals <- ev else args$watchlist <- ev
    args$early_stopping_rounds <- early_stopping_rounds
  }
  do.call(xgboost::xgb.train, args)
}

best_iteration <- function(bst) {
  ## the attribute lives in different places depending on the xgboost version
  bi <- tryCatch(xgboost::xgb.attr(bst, "best_iteration"), error = function(e) NULL)
  if (is.null(bi) || length(bi) == 0 || is.na(bi)) bi <- tryCatch(attributes(bst)$best_iteration, error = function(e) NULL)
  if (is.null(bi) || length(bi) == 0 || is.na(bi)) bi <- tryCatch(bst$best_iteration, error = function(e) NULL)
  if (is.null(bi) || length(bi) == 0 || is.na(bi)) {
    ## fall back to the evaluation log: the round with the lowest validation loss
    lg <- tryCatch(attributes(bst)$evaluation_log, error = function(e) NULL)
    if (is.null(lg)) lg <- tryCatch(bst$evaluation_log, error = function(e) NULL)
    if (is.null(lg)) return(NULL)
    lg <- as.data.frame(lg); metric <- setdiff(names(lg), "iter")[1]
    return(as.integer(lg$iter[which.min(lg[[metric]])]))
  }
  bi <- as.integer(bi)
  if (utils::packageVersion("xgboost") >= "2.0.0") bi + 1L else bi   # 0-based in newer versions
}

predict_xgb <- function(bst, X) as.numeric(predict(bst, xgboost::xgb.DMatrix(X)))

## ---- SHAP helpers shared by 03-06 --------------------------------------------------
## xgboost names the bias column "BIAS" (<= 2.0) or "(Intercept)" (>= 2.1)
drop_bias <- function(S) S[, !colnames(S) %in% c("BIAS", "(Intercept)"), drop = FALSE]

## sum the SHAP values of one-hot columns back into their original feature
collapse_shap <- function(S, cl) {
  keep <- setdiff(colnames(S), unlist(cl)); out <- S[, keep, drop = FALSE]
  for (g in names(cl)) out <- cbind(out, rowSums(S[, cl[[g]], drop = FALSE]))
  colnames(out) <- c(keep, names(cl)); out
}

## SHAP matrix (collapsed, bias removed) for any xgboost model and matrix
shap_matrix <- function(bst, X, cl) collapse_shap(drop_bias(predict(bst, xgboost::xgb.DMatrix(X), predcontrib = TRUE)), cl)

## same shapviz object with human-readable feature names
relabel_shapviz <- function(shp, labels = cfg$feature_labels) {
  S <- shapviz::get_shap_values(shp); X <- shapviz::get_feature_values(shp)
  nm <- colnames(S); new <- ifelse(nm %in% names(labels), labels[nm], nm)
  colnames(S) <- new; colnames(X) <- new
  shapviz::shapviz(S, X = X, baseline = shapviz::get_baseline(shp))
}
