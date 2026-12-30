## =============================================================================
## 07_figures.R  --  assemble the publication figures from the saved panels
## -----------------------------------------------------------------------------
## Figure 1  decision map (conceptual; drawn here in ggplot)
## Figure 2  performance, calibration, agreement  (from 02_fit_models.R)
## Figure 3  global importance: bar + beeswarm    (from 03_explain_global.R)
## Figure 4  shape of effects: A-C, D age by reason for visit (from 03_explain_global.R)
## Figure 5  two patients, SHAP waterfall         (from 04_explain_local.R)
## Figure 6  pitfalls A-D                         (from 06_pitfalls.R)
## Figure 7  stability A-C                        (from 05_stability.R)
## Figure S1 partial dependence versus ALE        (from 03_explain_global.R)
##
## Every figure is drawn at the size at which it is printed: 181 mm wide (the full text width
## of a two-column journal page), with the height given to save_figure() in millimeters. The
## font sizes are therefore the sizes on the page (6.5 pt or more; see R/utils.R). To change the
## size of a figure, change the height here and look at the result at 100%; do not rescale the
## files afterward.
## Every figure is also written in grayscale to check that it survives black-and-white printing.
## =============================================================================

source("R/00_config.R"); source("R/utils.R")
panel <- function(name) readRDS(file.path(cfg$out_dir, "figures", "panels", paste0(name, ".rds")))
tag_panels <- plot_annotation(tag_levels = "A")        # panel letters A, B, C ... (9 pt bold, set in theme_guide)

## ---- Figure 1: decision map ----------------------------------------------------------------------
## Coordinates are millimeters of the printed figure (181 x 57 mm), so the text sizes below are
## true sizes in points. The boxes are read from left to right. What a box is about is said by its
## text; the fill colors (orange: interpretable model, blue: black-box model, pink: checks) only
## repeat it.
fig1_decision_map <- function(checklist = "Table 4") {
  H <- 56; ink <- "gray25"
  light_xgb <- "#D6E6F2"; light_lr <- "#F7DECF"; light_warn <- "#F2DCEA"; light_gray <- "#EBEBEB"
  bx <- function(x0, x1, y0, y1, label, fill)
    list(annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill, colour = ink, linewidth = 0.3),
         annotate("text", x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = label, size = pt(fig_pt$tick), lineheight = 0.95))
  ar <- function(x1, y1, x2, y2)
    annotate("segment", x = x1, y = y1, xend = x2, yend = y2, colour = ink, linewidth = 0.3,
             arrow = grid::arrow(length = grid::unit(1.4, "mm"), type = "closed"))
  sg <- function(x1, y1, x2, y2) annotate("segment", x = x1, y = y1, xend = x2, yend = y2, colour = ink, linewidth = 0.3)
  lb <- function(x, y, label)
    annotate("text", x = x, y = y, label = label, size = pt(fig_pt$tick), lineheight = 0.9, fontface = "italic")
  ggplot() +
    ## starting point, across the first two columns
    bx(0, 87, H - 8, H, "A prediction model is being built or read. What do you want to know?", light_gray) +
    ar(18, H - 8, 18, H - 14) +
    ## column 1: decision 1 and its "yes" branch
    bx(0, 36, H - 35, H - 14, "Can an interpretable model\ndo the job?\n(spline logistic regression,\nclinical score / AutoScore,\nGAM)", light_lr) +
    ar(18, H - 35, 18, H - 43) + lb(22.5, H - 39, "yes") +
    bx(0, 36, H - 56, H - 43, "Use it and read its\ncoefficients and effect plots.\nEvaluation, Q4 and Q5\nstill apply", light_lr) +
    ## column 2: the black box, evaluated before it is explained
    ar(36, H - 24.5, 56, H - 24.5) + lb(46, H - 20.6, "no, or you want\nboth views") +
    bx(56, 87, H - 31, H - 18, "Black-box model\n(e.g., gradient boosting)", light_xgb) +
    ar(71.5, H - 31, 71.5, H - 37) +
    bx(56, 87, H - 56, H - 37, "Check performance and\ncalibration; compare with\nthe interpretable model\npatient by patient (Fig. 2)\nbefore explaining", light_xgb) +
    ## column 3: which question? (Q1-Q3)
    sg(87, H - 46.5, 89.75, H - 46.5) + sg(89.75, H - 46.5, 89.75, H - 26) + ar(89.75, H - 26, 92.5, H - 26) +
    annotate("rect", xmin = 92.5, xmax = 139.5, ymin = H - 50, ymax = H, fill = "#F6F6F6", colour = ink, linewidth = 0.3) +
    annotate("text", x = 116, y = H - 3.6, label = "Which question?", size = pt(fig_pt$axis), fontface = "bold") +
    bx(94.25, 137.75, H - 19.5, H - 7.5, "Q1 What does the model rely on?\n\u2192 mean |SHAP|,\npermutation importance", light_xgb) +
    bx(94.25, 137.75, H - 33.5, H - 21.5, "Q2 How does risk change with X?\n\u2192 SHAP dependence, PDP / ALE,\ncompare with spline LR", light_xgb) +
    bx(94.25, 137.75, H - 48, H - 35.5, "Q3 Why this patient?\n\u2192 SHAP waterfall plot", light_xgb) +
    ## column 4: the checks that always follow, then the report
    ar(139.5, H - 7.5, 144, H - 7.5) +
    bx(144, 180, H - 15, H, "Q4 Sanity checks: leakage,\nproxies, correlated predictors,\nshuffled-outcome model", light_warn) +
    ar(162, H - 15, 162, H - 20) +
    bx(144, 180, H - 34, H - 20, "Q5 Stability: bootstrap ranks,\nrefits on resampled data,\nother methods", light_warn) +
    ar(162, H - 34, 162, H - 39.5) +
    bx(144, 180, H - 56, H - 39.5, sprintf("Report what was explained,\nhow, on which data, and how\nstable it was (%s)", checklist), light_gray) +
    coord_fixed(xlim = c(-0.5, 180.5), ylim = c(-0.5, H + 0.5), expand = FALSE) + theme_void()
}
save_figure(fig1_decision_map(), "Fig1_decision_map", height_mm = 57)

## ---- Figure 2 ------------------------------------------------------------------------------------
## One legend, under panels A and B, which it describes (panel C has no model to tell apart).
fig2 <- panel("fig2A_roc") + panel("fig2B_calibration") + panel("fig2C_agreement") + guide_area() +
  plot_layout(design = "ABC\nDD#", heights = c(1, 0.06), guides = "collect") + tag_panels
save_figure(fig2, "Fig2_performance_calibration", height_mm = 75)

## ---- Figure 3 ------------------------------------------------------------------------------------
## The rows of the two panels are the same features in the same order; their names are on the left of A.
fig3 <- panel("fig3A_shap_bar") + panel("fig3B_shap_beeswarm") + plot_layout(widths = c(0.75, 1.25)) + tag_panels
save_figure(fig3, "Fig3_global_importance", height_mm = 95)

## ---- Figure 4 ------------------------------------------------------------------------------------
## Top row A-C, bottom row D (four reasons for visit). The legend under D is the legend of the whole figure.
fig4 <- (panel("fig4_dependence_heartrate") + panel("fig4_dependence_sbp") + panel("fig4_dependence_temperature_c")) /
        panel("fig4_dependence_age_by_reason") +
  plot_layout(heights = c(1, 1.05)) + tag_panels
save_figure(fig4, "Fig4_shape_of_effects", height_mm = 150)

## ---- Figure 5 ------------------------------------------------------------------------------------
fig5 <- panel("fig5A_waterfall_patientA") / panel("fig5B_waterfall_patientB") + tag_panels
save_figure(fig5, "Fig5_local_explanations", height_mm = 125)

## ---- Figure 6 ------------------------------------------------------------------------------------
## Panel C has short axis labels: free() lets it use the room that the long names of panel A leave empty below them.
fig6 <- (panel("fig6A_leakage") + panel("fig6B_proxy_ambulance")) /
        (free(panel("fig6C_correlated_duplicate"), side = "l") + panel("fig6D_null_model")) + tag_panels
save_figure(fig6, "Fig6_pitfalls", height_mm = 150)

## ---- Figure 7 ------------------------------------------------------------------------------------
## Top row A and B; bottom row C, about two thirds of the width (the names at both ends of its lines need the room).
fig7 <- (panel("fig7A_bootstrap_ranks") + panel("fig7B_refit_local")) /
        (plot_spacer() + panel("fig7C_method_agreement") + plot_spacer() + plot_layout(widths = c(0.17, 0.66, 0.17))) +
  plot_layout(heights = c(1.1, 1)) + tag_panels
save_figure(fig7, "Fig7_stability", height_mm = 150)

## ---- Supplementary --------------------------------------------------------------------------------
figS1 <- panel("figS_pdp_ale_sbp") + panel("figS_pdp_ale_dbp") +
  plot_layout(guides = "collect", axis_titles = "collect") + tag_panels & theme(legend.position = "bottom")
save_figure(figS1, "FigS1_pdp_vs_ale", height_mm = 80)

## ---- grayscale check ---------------------------------------------------------------------------------
figs <- list.files(file.path(cfg$out_dir, "figures"), pattern = "^Fig.*\\.png$", full.names = TRUE)
for (f in figs[!grepl("_grayscale", figs)]) {
  img <- png::readPNG(f)
  g <- 0.299 * img[, , 1] + 0.587 * img[, , 2] + 0.114 * img[, , 3]
  png::writePNG(g, sub("\\.png$", "_grayscale.png", f), dpi = cfg$fig_dpi)
  rm(img, g)
}
message("Figures assembled in ", file.path(cfg$out_dir, "figures"))
