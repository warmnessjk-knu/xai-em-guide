## =============================================================================
## run_all.R  --  reproduce every table and figure of the worked example
## -----------------------------------------------------------------------------
## Usage (from the repository root):
##   source("run_all.R")               # in RStudio, after opening xai-em-guide.Rproj
##   Rscript run_all.R                 # or from a terminal
## On the first run the data (NHAMCS emergency department files 2016-2019, about 12 MB)
## are downloaded from the server of the National Center for Health Statistics; see
## R/00_get_nhamcs.R for the conditions of use. Run time after that: a few minutes
## on a laptop.
## =============================================================================

if (!file.exists("R/01_build_cohort.R"))
  stop("R is not looking at the project folder (it is looking at ", getwd(), ").\n",
       "  Open the project by double-clicking 'xai-em-guide.Rproj', or in RStudio use\n",
       "  Session > Set Working Directory > To Project Directory, and try again.", call. = FALSE)
source("R/00_requirements.R")
xai_require_packages(c("data.table", "haven", "ggplot2", "patchwork", "png", "rms", "pROC", "xgboost", "shapviz"))

source("R/00_get_nhamcs.R")            # downloads what is missing and checks every file

steps <- c("R/00_harmonize_nhamcs.R", "R/01_build_cohort.R", "R/02_fit_models.R", "R/03_explain_global.R",
           "R/04_explain_local.R", "R/05_stability.R", "R/06_pitfalls.R", "R/07_figures.R")
for (s in steps) {
  message("\n########## ", s, " ##########")
  t0 <- Sys.time()
  source(s, echo = FALSE)
  message(sprintf("finished in %.1f s", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
out <- Sys.getenv("XAI_OUT_DIR", unset = "output")
writeLines(capture.output(sessionInfo()), file.path(out, "sessionInfo.txt"))
message("\nAll done. Figures: ", out, "/figures, tables: ", out, "/tables, session info: ", out, "/sessionInfo.txt",
        "\nTo compare your numbers with those of the article:  source(\"check_reproduction.R\")")
