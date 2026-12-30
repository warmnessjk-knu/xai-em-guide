# Explainable AI for emergency medicine research — a practical guide (R)

Companion code for the article *Explainable artificial intelligence for emergency medicine
research: a practical guide with a reproducible worked example* (manuscript in preparation).

## What it is

One small worked example that is run from public data with one command. It predicts **admission
to the hospital or transfer to another hospital** from 14 variables intended to describe the
patient at ED triage. An interpretable spline logistic regression and an XGBoost model are
fitted side by side; the XGBoost model is then explained (SHAP importance, dependence plots,
two example patients), checked for four common pitfalls and tested for the stability of its
explanations. The settings of the XGBoost model were set in advance; only its number of
boosting rounds was chosen from the data, by early stopping on the 2018 visits.

The example is kept simple on purpose. It shows the order of the steps and how to read the
plots. It is not a prediction model for clinical use.

## The data

The emergency department public-use files of the **National Hospital Ambulatory Medical Care
Survey (NHAMCS), 2016 to 2019**, of the United States National Center for Health Statistics.

- The data are **not in this repository**. `run_all.R` downloads the 4 yearly files (about 12 MB)
  from the server of the National Center for Health Statistics and compares each with a checksum
  of the file used for the article. If the download is blocked, see `data/nhamcs/README.md`.
- By downloading the files you accept the conditions of use of the survey (statistical analysis
  only; no attempt to identify a person or an establishment). See `DATA-NOTICE.md`.
- The 56,361 adult visits are split by survey year: **2016-2017 training** (26,945 visits),
  **2018 validation** (15,198 visits: chooses the number of boosting rounds; every explanation and
  check is made here), **2019 test** (14,218 visits: performance only, used once).
- Visits with no answer to the disposition item of the survey (`NODISP = 1`; 584 adult visits)
  are not in the cohort: the files do not say how these visits ended, so their outcome is unknown.
  The outcome is an admission to the hospital or a transfer to another hospital; 1,762 of the
  8,900 events are transfers without an admission (`outcome_components.csv`).
- Survey weights are not used. No number here is a national estimate.

## One command

```r
source("install_packages.R")      # once: installs what is missing, updates what is too old
source("run_all.R")               # downloads the data on the first run, then a few minutes
source("check_reproduction.R")    # compares your key numbers with those of the article
```

Open the project first by double-clicking `xai-em-guide.Rproj` (RStudio), or start R in this
folder; from a terminal, `Rscript run_all.R` does the same. Nothing is sent anywhere: every
calculation runs on your computer. Results are written to `output/`. To keep the survey files
somewhere else, set `Sys.setenv(NHAMCS_DIR = "D:/data/nhamcs")` before `source("run_all.R")`; to
write the results somewhere else, set `XAI_OUT_DIR` in the same way.

| Script | What it does | In the article |
|---|---|---|
| `R/00_get_nhamcs.R`, `R/00_harmonize_nhamcs.R` | download and check the files; one table with the same codes in every year | |
| `R/01_build_cohort.R` | cohort (disposition recorded), outcome, cleaning, 24 reason-for-visit groups, split by year | cohort tables |
| `R/02_fit_models.R` | spline logistic regression (rms) and XGBoost; performance on 2019 | Table 2, Fig 2 |
| `R/03_explain_global.R` | TreeSHAP importance; dependence plots with partial dependence | Fig 3, Fig 4, Fig S1 |
| `R/04_explain_local.R` | SHAP waterfall plots of two invented patients | Fig 5 |
| `R/05_stability.R` | bootstrap ranks, refits on resampled training data, agreement of methods | Fig 7 |
| `R/06_pitfalls.R` | leakage, proxy, correlated duplicate, shuffled-outcome model | Fig 6 |
| `R/07_figures.R` | assembles the figures at their printed size (color, grayscale copies) | Fig 1-7, S1 |

`R/00_config.R` holds the years, the model settings and the seeds; `R/utils.R` the shared helpers
and the reason-for-visit groups; `R/00_requirements.R` the list of packages.

## What is in expected_output

The results of the run that the article reports, for comparison with your own `output/`:

- `tables/`: cohort flow, partition counts, cohort description, missing values by partition,
  reason-for-visit groups and their codes (`reason_for_visit_mapping.csv` gives counts only);
  what the events are made of (`outcome_components.csv`), the triage codes of the survey as they
  are in the files (`triage_level_codes.csv`) and the visits whose age or sex was imputed by the
  National Center for Health Statistics (`nchs_imputed_values.csv`);
  performance with 95% confidence intervals of the AUROC and of the calibration intercept and
  slope (`table2_performance.csv`), AUROC difference and agreement of the two models; SHAP
  importance and baseline, with the largest difference between baseline + contributions and
  the predicted log-odds (`shap_baseline.csv`); the curves of Fig 4, their summaries and the
  number of visits in the sparse ends of the ranges (`sparse_region_counts.csv`); the two example
  patients with every contribution, and the number of training visits with a similar profile
  (`local_profile_support.csv`); the stability and pitfall tables, among them the number of
  visits in Fig 6B (`pitfall_proxy_counts.csv`), the mean absolute SHAP values of the original
  and the shuffled-outcome model side by side (`pitfall_null_importance.csv`), and the AUROC of
  the shuffled-outcome model against the shuffled and against the real outcomes of the 2018
  visits (`pitfall_aurocs.csv`).
- `figures/`: Fig 1 to 7 and S1 as PNG (600 dpi) and PDF, and a grayscale copy of every PNG
  (`*_grayscale.png`).
- `sessionInfo.txt`: R and package versions of that run.

The figures are drawn at the size at which they are printed: every figure is 181 mm wide, the
full text width of a two-column journal page, and no text in them is smaller than 6.5 pt. The
heights are set in `R/07_figures.R`. Place the files at 100%; do not rescale them.

Only aggregate results and the two invented patients are included; the intermediate files that
hold survey records stay in your own `output/` and must not be shared (see `DATA-NOTICE.md`).

## Package versions

The article's run: Windows 11, R 4.6.2, data.table 1.18.6.1, haven 2.5.5, ggplot2 4.0.4,
patchwork 1.3.2, png 0.1-9, rms 8.3-0, pROC 1.19.1, xgboost 3.2.1.1, shapviz 0.10.4. The oldest
versions the scripts are meant to run with are listed in `R/00_requirements.R`;
`install_packages.R` updates what is older.

- Random seeds are fixed in `R/00_config.R` and XGBoost runs with `nthread = 2`. Four complete
  runs on the same computer, the last of them from an empty data folder with freshly downloaded
  survey files (December 30, 2026), gave byte-identical tables (all 34) and byte-identical PNG
  figures. The PDF copies of the figures carry their time of creation and therefore differ. With
  other versions of xgboost, or on another operating system, the third decimal can move. The
  scripts have not been run on macOS or Linux.
- SHAP values of a `binary:logistic` XGBoost model are on the log-odds scale.
- PDF copies of the figures need R's Cairo device (on a Mac: XQuartz, <https://www.xquartz.org>);
  without it only the PNG files are written. Fonts in the figures differ between computers.

## License

Code: MIT (see `LICENSE`). The data are not part of this repository (see `DATA-NOTICE.md`). The
figures and tables in `expected_output/` are those of the article; their reuse follows the license
of the article once it is published.

An AI coding assistant was used in analysing this code; see the Acknowledgments of the article.
