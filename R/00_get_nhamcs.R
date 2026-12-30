## =============================================================================
## 00_get_nhamcs.R  --  fetch the data of the worked example
## -----------------------------------------------------------------------------
## The worked example uses the emergency department public-use files of the National
## Hospital Ambulatory Medical Care Survey (NHAMCS), 2016-2019, of the National Center
## for Health Statistics (NCHS), Centers for Disease Control and Prevention, USA.
## The files are free to download but are not part of this repository: every user
## obtains them from NCHS and thereby accepts its conditions of use. In short (the
## exact wording is in the documentation of each survey year):
##   - the data are used for statistical reporting and analysis only;
##   - no attempt is made to learn the identity of any person or establishment, and
##     an identity discovered by accident is not used and is reported to NCHS;
##   - the files are not linked with individually identifiable data.
##
## What this script does, for each of the 4 years:
##   1. if the data file (.sav) is already in the data folder, it is only checked;
##   2. otherwise, if the archive (.zip) is in the data folder (for example because
##      you downloaded it with a browser), it is checked and unpacked;
##   3. otherwise the archive is downloaded from the NCHS server, checked and unpacked.
## "Checked" means: the file is compared with a fingerprint (MD5) of the file that
## was used for the article. A file that differs is not rejected -- NCHS sometimes
## re-issues a file -- but you are told, because the numbers may then differ.
##
## The data folder is data/nhamcs, or the folder named in the environment variable
## NHAMCS_DIR. Total download about 12 MB; unpacked about 120 MB.
## =============================================================================

source("R/00_config.R")

nhamcs_files <- read.table(header = TRUE, stringsAsFactors = FALSE, text = "
year  zip               zip_md5                           sav_md5
2016  ed2016-spss.zip   fd8f5d43c3d5753ec85d401a820ea413  8c231261003abf1c7b08524943dfb856
2017  ED2017-spss.zip   df0352e9f96a1e50f24ae95ad35e7924  518a0a7e14e1887212f1bae3d302219b
2018  ED2018-spss.zip   328623a853e685b38f58f908d4185188  04f5f670e6dc5bd66e3cb849d2df9234
2019  ED2019-spss.zip   d07726aa4dfbcbe74a709027d995e06b  271123c1eb8268db02478e973f599df0
")
nhamcs_url <- "https://ftp.cdc.gov/pub/health_statistics/nchs/dataset_documentation/NHAMCS/spss/"

get_nhamcs <- function(dir = cfg$raw_dir, years = unlist(cfg$years)) {
  stopifnot(all(years %in% nhamcs_files$year))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  md5 <- function(f) unname(tools::md5sum(f))
  find_file <- function(name) {                       # file names are matched without regard to upper and lower case
    hit <- list.files(dir, recursive = TRUE, full.names = TRUE)
    hit <- hit[tolower(basename(hit)) == tolower(name)]
    if (length(hit)) hit[1] else NA_character_
  }
  status <- character(0); old_timeout <- getOption("timeout"); options(timeout = max(600, old_timeout)); on.exit(options(timeout = old_timeout))
  for (i in which(nhamcs_files$year %in% years)) {
    f <- nhamcs_files[i, ]; sav_name <- sub("\\.zip$", ".sav", f$zip)
    sav <- find_file(sav_name)
    if (is.na(sav)) {
      zip <- find_file(f$zip)
      if (is.na(zip)) {
        zip <- file.path(dir, f$zip)
        message(sprintf("%d: downloading %s", f$year, f$zip))
        ok <- tryCatch(utils::download.file(paste0(nhamcs_url, f$zip), zip, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE, warning = function(w) FALSE)
        if (!ok || !file.exists(zip)) {
          unlink(zip)
          stop("The file ", f$zip, " could not be downloaded.\n  Open ", nhamcs_url, " in a browser, save the ", nrow(nhamcs_files), " files named in R/00_get_nhamcs.R\n",
               "  into the folder ", normalizePath(dir, winslash = "/"), " and run this script again.", call. = FALSE)
        }
      }
      if (!identical(md5(zip), f$zip_md5))
        warning(sprintf("%s is not identical to the archive used for the article (NCHS may have re-issued it, or the download is incomplete).", basename(zip)), call. = FALSE)
      utils::unzip(zip, exdir = dir)
      sav <- find_file(sav_name)
      if (is.na(sav)) stop("The archive ", basename(zip), " did not contain ", sav_name, ".", call. = FALSE)
    }
    same <- identical(md5(sav), f$sav_md5)
    if (!same) warning(sprintf("%s is not identical to the file used for the article; results for %d may differ.", basename(sav), f$year), call. = FALSE)
    status[as.character(f$year)] <- if (same) "identical to the file used for the article" else "DIFFERENT from the file used for the article"
  }
  message(sprintf("NHAMCS files in %s: %d of %d years present, %d identical to the files used for the article.",
                  normalizePath(dir, winslash = "/"), length(status), length(years), sum(startsWith(status, "identical"))))
  invisible(data.frame(year = as.integer(names(status)), status = unname(status)))
}

## run when the script is sourced or called with Rscript (not when only the function is wanted)
if (!isTRUE(getOption("xai.get_nhamcs.define_only"))) nhamcs_status <- get_nhamcs()
