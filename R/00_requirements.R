## =============================================================================
## 00_requirements.R  --  the packages this guide needs
## -----------------------------------------------------------------------------
## Used by install_packages.R and run_all.R, so that the list
## exists in one place only.
##
## The number after a package is the oldest version the scripts are meant to run
## with. An installation that is older is updated by install_packages.R instead
## of failing later with a message that is hard to understand. The reasons:
##   xgboost  changed its R interface and its tree algorithm in version 3; the
##            numbers of the article were obtained with 3.2.1.1
##   shapviz  0.10.3 is the first version that works with ggplot2 4.0
##   ggplot2, patchwork: the figures were written and checked with these versions
##   rms      the numbers of the article were obtained with 8.3-0; the scripts are
##            written to work with versions before the fitting routine was rewritten
##            (rms 6.9) as well, back to 6.7-1
## NA means: any version.
## =============================================================================

xai_packages <- c(data.table = "1.14.8",    # fast tables
                  haven      = NA,          # reads the survey files (SPSS format)
                  ggplot2    = "4.0.0",     # figures
                  patchwork  = "1.3.2",     # several panels in one figure
                  png        = NA,          # grayscale copies of the figures
                  rms        = "6.7-1",     # logistic regression with splines
                  pROC       = "1.18.0",    # AUROC and its confidence interval
                  xgboost    = "3.2.0",     # gradient boosting (the black box)
                  shapviz    = "0.10.3")    # SHAP values and their plots

## "ok", "missing" or "old" for each package. Nothing is loaded: a package that is
## loaded cannot be updated on Windows.
xai_package_status <- function(pkgs = names(xai_packages)) {
  vapply(pkgs, function(p) {
    if (!nzchar(system.file(package = p))) return("missing")
    need <- xai_packages[[p]]
    if (!is.na(need) && utils::packageVersion(p) < need) "old" else "ok"
  }, character(1))
}

## Stops with a readable message if a package is missing or too old.
xai_require_packages <- function(pkgs) {
  st <- xai_package_status(pkgs)
  if (all(st == "ok")) return(invisible(TRUE))
  old <- pkgs[st == "old"]
  msg <- c(if (any(st == "missing")) paste0("These packages are not installed yet: ", paste(pkgs[st == "missing"], collapse = ", ")),
           if (length(old)) paste0("These packages are older than the versions this guide needs: ",
                                   paste(sprintf("%s %s (needs %s or newer)", old, vapply(old, function(p) as.character(utils::packageVersion(p)), ""),
                                                 xai_packages[old]), collapse = ", ")))
  stop(paste(msg, collapse = "\n"), "\n  Run  source(\"install_packages.R\")  once, then try again.", call. = FALSE)
}

## R prints its own messages (errors, warnings) in the language of the computer. The guide switches
## them to English for this session, so that they can be searched for on the internet. To keep your
## language: options(xai.keep_language = TRUE) before running the scripts.
if (!isTRUE(getOption("xai.keep_language")))
  suppressWarnings(try(if (exists("Sys.setLanguage", mode = "function")) Sys.setLanguage("en") else Sys.setenv(LANGUAGE = "en"), silent = TRUE))
