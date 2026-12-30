## =============================================================================
## 00_harmonize_nhamcs.R  --  the yearly NHAMCS ED files as ONE table with the same
##                             names and codes in every year
## -----------------------------------------------------------------------------
## The worked example uses the files of 2016 to 2019, in which the items below have the
## same names and codes. The survey changed some of them in other years; the rules for
## those years (checked against the value labels stored in the files, 2007-2022) are kept,
## so that the script still works if years are added in 00_config.R and 00_get_nhamcs.R:
##
##   item          years      variable    codes                               here
##   arrival       2007-08    ARRIVE      1 ambulance, 2 public service,      ambulance 1/0
##                                         3 personal transport
##                 2009-      ARREMS      1 yes, 2 no
##   triage level  2007-08    IMMED       1 immediate, 2 1-14 min, 3 15-60    triage 1-5;
##                                         min, 4 >1-2 h, 5 >2-24 h,           triage_code and
##                                         6 no triage, -8 unknown             triage_label as coded
##                 2009-11    IMMEDR      1-5, 7 ED does not triage
##                                         (missing values imputed by NCHS)
##                 2012-      IMMEDR      1-5, 0 no triage for this visit,
##                                         7 ED does not triage, -8, -9
##   pain          2007-08    PAIN        1 none, 2 mild, 3 moderate,         0, 2, 5, 8
##                                         4 severe
##                 2009-      PAINSCALE   0-10                                0-10
##   left early    2007-09    LEFTBMSE, LEFTAMSE (before / after medical      left_before,
##                            screening examination)                          left_after
##                 2010-15    LEFTBTRI, LEFTATRI (before / after triage)
##                 2016-      LWBS, LBTC (without being seen / before
##                            treatment was complete)
##   transfer      2007-08    TRANSFER (to a different hospital)              transfer_hosp
##                 2009-      TRANOTH (other hospital) or TRANPSYC
##                            (psychiatric hospital)
##   disposition   2007-      NODISP      1 no answer to the disposition      no_disp 1/0
##   not answered                         item, 0 one or more answers
##   imputed by    2007-      BDATEFL,    1 imputed, 0 not imputed            age_imputed,
##   NCHS                     SEXFL       (birth date; sex)                   sex_imputed 1/0
##   age           2007-10    highest value 100; 2011- 93 or 94 = "and over"  capped in 01_build_cohort.R
##
## In every year: negative codes (-9 blank, -8 unknown, -7 not applicable) mean "no
## value"; temperature is stored in tenths of a degree Fahrenheit; 998 in PULSE and
## BPDIAS means "Doppler" or "palpation" (no number); SEX is 1 = female, 2 = male;
## "admitted to this hospital" (ADMITHOS) includes admission after a stay in the
## observation unit; TOTDIAG is the number of diagnostic services (blood tests, imaging
## and so on) ordered or provided during the visit. The five-digit reason-for-visit codes
## kept their meaning over the whole period; codes were only added.
## The disposition item is a list of boxes to check (admitted, transferred, left, died and so
## on). In a visit with NODISP = 1 none of them is checked (so it is in the files of 2016 to
## 2019), and the file does not say how the visit ended: a 0 in ADMITHOS then means "not
## recorded", not "not admitted". Such visits are left out of the cohort in 01_build_cohort.R.
## The files hold a few values that NCHS filled in: a missing birth date (and with it the
## age) and a missing sex. The flags BDATEFL and SEXFL mark them (in 2016 to 2019, AGEFL = -9
## marks the same records as BDATEFL = 1). The triage level is not imputed in 2012 and later
## (the files of 2007 to 2011 have a flag for it, IMMEDFL or IMMEDRFL, which is not read here).
## Nothing is imputed here and no record is dropped.
## =============================================================================

source("R/00_config.R")
suppressPackageStartupMessages({ library(haven); library(data.table) })

## the files of the years named in 00_config.R (the year is part of the file name: ed2016-spss.sav)
files <- sort(list.files(cfg$raw_dir, pattern = "\\.sav$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
file_year <- 2000L + as.integer(sub("^ed(20)?([0-9]{2}).*$", "\\2", tolower(basename(files))))
files <- files[file_year %in% unlist(cfg$years)]
missing_years <- setdiff(unlist(cfg$years), file_year)
if (length(missing_years)) stop("No NHAMCS file (.sav) found in ", cfg$raw_dir, " for ", paste(missing_years, collapse = ", "),
                                ". Run R/00_get_nhamcs.R first.", call. = FALSE)

num <- function(d, v) { if (!v %in% names(d)) return(rep(NA_real_, nrow(d))); as.numeric(zap_labels(d[[v]])) }
lab <- function(d, v) { if (!v %in% names(d)) return(rep(NA_character_, nrow(d))); as.character(as_factor(d[[v]])) }
neg_na <- function(x) fifelse(!is.na(x) & x < 0, NA_real_, x)
yes01  <- function(x) fifelse(is.na(x), 0L, as.integer(x == 1))
has    <- function(d, v) v %in% names(d)

one_file <- function(f) {
  d <- read_sav(f); names(d) <- toupper(names(d)); n <- nrow(d)
  yr <- if (has(d, "YEAR")) as.integer(num(d, "YEAR")[1]) else NA_integer_
  if (is.na(yr)) yr <- { y <- as.integer(sub("^ed(20)?([0-9]{2}).*$", "\\2", tolower(basename(f)))); 2000L + y }
  o <- data.table(year = rep(yr, n), row_in_file = seq_len(n))
  o[, hospcode := num(d, "HOSPCODE")]
  o[, `:=`(age = num(d, "AGE"), sex = fifelse(num(d, "SEX") == 1, "F", "M"))]
  ## values filled in by NCHS: 1 = the birth date (and so the age) or the sex was imputed
  o[, `:=`(age_imputed = as.integer(num(d, "BDATEFL") == 1), sex_imputed = as.integer(num(d, "SEXFL") == 1))]
  o[, `:=`(vdayr = num(d, "VDAYR"), arrtime = neg_na(num(d, "ARRTIME")))]

  ## arrival by ambulance
  arrive_code <- num(d, if (has(d, "ARREMS")) "ARREMS" else "ARRIVE")
  o[, ambulance := if (has(d, "ARREMS")) fifelse(arrive_code == 1, 1L, fifelse(arrive_code == 2, 0L, NA_integer_))
                   else                   fifelse(arrive_code == 1, 1L, fifelse(arrive_code %in% c(2, 3), 0L, NA_integer_))]

  ## triage level: 1-5, and the code and its label exactly as they are in the file (they say why a level is missing)
  triage_var <- if (has(d, "IMMEDR")) "IMMEDR" else "IMMED"
  triage_code <- num(d, triage_var)
  o[, triage := fifelse(triage_code %in% 1:5, as.integer(triage_code), NA_integer_)]
  o[, `:=`(triage_code = as.integer(triage_code), triage_label = lab(d, triage_var))]

  ## pain
  if (has(d, "PAINSCALE")) { p <- neg_na(num(d, "PAINSCALE")); o[, pain := fifelse(p >= 0 & p <= 10, p, NA_real_)] }
  else                     { p <- num(d, "PAIN");              o[, pain := fifelse(p %in% 1:4, c(0, 2, 5, 8)[pmax(p, 1)], NA_real_)] }

  ## vital signs at triage
  o[, tempf := neg_na(num(d, "TEMPF")) / 10]
  o[, pulse := { x <- neg_na(num(d, "PULSE")); fifelse(x == 998, NA_real_, x) }]
  o[, resp  := neg_na(num(d, "RESPR"))]
  o[, sbp   := neg_na(num(d, "BPSYS"))]
  o[, dbp   := { x <- neg_na(num(d, "BPDIAS")); fifelse(x == 998, NA_real_, x) }]
  o[, spo2  := neg_na(num(d, "POPCT"))]

  ## reason for visit: first-listed reason, five-digit code and its label
  o[, rfv1 := num(d, "RFV1")]; o[, rfv1_label := lab(d, "RFV1")]

  ## what happened during the visit (known only afterward; used for the leakage demonstration)
  o[, totdiag := neg_na(num(d, "TOTDIAG"))]

  ## how the visit ended
  ## (no_disp: 1 = no answer to the disposition item, so that none of the items below is checked;
  ##  missing if a file has no NODISP, which stops 01_build_cohort.R)
  o[, no_disp := as.integer(num(d, "NODISP") == 1)]
  o[, `:=`(doa = yes01(num(d, "DOA")), died_ed = yes01(num(d, "DIEDED")), left_ama = yes01(num(d, "LEFTAMA")),
           admit_hos = yes01(num(d, "ADMITHOS")))]
  first_of <- function(candidates) { v <- candidates[candidates %in% names(d)]; if (length(v)) yes01(num(d, v[1])) else rep(NA_integer_, n) }
  o[, left_before := first_of(c("LEFTBTRI", "LEFTBMSE", "LWBS"))]
  o[, left_after  := first_of(c("LEFTATRI", "LEFTAMSE", "LBTC"))]
  o[, transfer_hosp := if (has(d, "TRANSFER")) yes01(num(d, "TRANSFER"))
                       else as.integer(yes01(num(d, "TRANOTH")) == 1L | yes01(num(d, "TRANPSYC")) == 1L)]
  o[]
}

all <- rbindlist(lapply(files, function(f) { message("reading ", basename(f)); one_file(f) }), use.names = TRUE)
setorder(all, year, row_in_file)
all[, visit_id := as.integer(year * 100000L + row_in_file)]
setcolorder(all, c("visit_id", "year"))
saveRDS(all, file.path(cfg$out_dir, "nhamcs_harmonized.rds"))
by_year <- all[, .(records = .N, adults = sum(age >= cfg$min_age)), keyby = year]
fwrite(by_year, file.path(cfg$out_dir, "tables", "records_by_year.csv"))
message(sprintf("Harmonized %s records from %d files (%d-%d)", format(nrow(all), big.mark = ","), length(files), min(all$year), max(all$year)))
print(by_year)
