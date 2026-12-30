## =============================================================================
## 01_build_cohort.R  --  from the harmonized NHAMCS table to an analysis-ready cohort
## -----------------------------------------------------------------------------
## Steps (each one is a common source of error in ED prediction studies):
##   1. who is in: adults whose disposition was recorded, who were seen and left the ED alive
##   2. the outcome: admitted to this hospital or transferred to another hospital
##   3. predictors: items intended to describe the patient AT TRIAGE; impossible values become missing
##   4. the visits are split by survey year into training, validation and test visits
## Missing values are kept: both models can deal with them (see 02_fit_models.R).
## =============================================================================

source("R/00_config.R"); source("R/utils.R")

h <- readRDS(file.path(cfg$out_dir, "nhamcs_harmonized.rds"))

## ---- partitions: by survey year ---------------------------------------------------------
part_of_year <- unlist(lapply(names(cfg$years), function(p) setNames(rep(p, length(cfg$years[[p]])), cfg$years[[p]])))
h[, partition := factor(part_of_year[as.character(year)], levels = names(cfg$years))]
h <- h[!is.na(partition)]

## ---- 1. cohort -------------------------------------------------------------------------
## A visit with no answer to the disposition item (NODISP = 1) has none of the disposition boxes
## checked. Its outcome is unknown: counted as "not admitted" it would be a wrong 0 in the fitting,
## the explanations and the evaluation. It is left out, before the steps that read those boxes.
if (anyNA(h$no_disp)) stop("The disposition item (NODISP) could not be read for ", paste(h[is.na(no_disp), unique(year)], collapse = ", "),
                           ": the visits without a recorded disposition cannot be told apart.", call. = FALSE)
steps <- list(
  "All ED visit records"                                   = quote(rep(TRUE, .N)),
  "Age 18 years or older"                                  = quote(age >= cfg$min_age),
  "Disposition recorded"                                   = quote(no_disp != 1),
  "Not dead on arrival"                                    = quote(doa != 1),
  "Did not leave before being seen, before the visit was complete, or against medical advice" =
                                                             quote(left_before != 1 & left_after != 1 & left_ama != 1),
  "Did not die in the ED"                                  = quote(died_ed != 1))
keep_row <- rep(TRUE, nrow(h)); flow <- list()
for (s in names(steps)) {
  keep_row <- keep_row & h[, eval(steps[[s]])]
  flow[[s]] <- cbind(data.table(step = s, n = sum(keep_row)), as.data.table(as.list(table(h$partition[keep_row]))))
}
flow <- rbindlist(flow)
dt <- h[keep_row]

## ---- 2. outcome ------------------------------------------------------------------------
dt[, admitted := as.integer(admit_hos == 1 | transfer_hosp == 1)]   # transfer to another hospital, psychiatric hospitals included

## ---- 3. predictors ---------------------------------------------------------------------
dt[, age := pmin(age, cfg$max_age)]
dt[, male := as.integer(sex == "M")]
dt[, ambulance := as.numeric(ambulance)]                 # 1 = arrived by ambulance, 0 = did not, missing = unknown
dt[, acuity := as.numeric(triage)]                       # 1 = immediate ... 5 = nonurgent; missing when not triaged or unknown
dt[, temperature_c := fahrenheit_to_celsius(tempf)]
dt[, heartrate := clean_range(pulse, 20, 250)]
dt[, resprate  := clean_range(resp, 4, 60)]
dt[, o2sat     := clean_range(spo2, 50, 100)]
dt[, sbp       := clean_range(sbp, 40, 300)]
dt[, dbp       := clean_range(dbp, 20, 200)]
swapped <- !is.na(dt$sbp) & !is.na(dt$dbp) & dt$dbp >= dt$sbp
dt[swapped, `:=`(sbp = NA_real_, dbp = NA_real_)]        # diastolic >= systolic: unreliable pair
message(sprintf("Set %d systolic/diastolic pairs to NA (diastolic >= systolic)", sum(swapped)))
dt[, arrival_hour := as.numeric(arrtime %/% 100)]        # ARRTIME is HHMM; missing in 2.4% of the cohort's visits
dt[, weekend := as.integer(vdayr %in% c(1, 7))]          # VDAYR: 1 = Sunday ... 7 = Saturday
dt[, rfv4 := fifelse(rfv1 < 0, NA_real_, rfv1 %/% 10)]   # five-digit reason-for-visit code -> four digits
dt[, cc_group := group_reason_for_visit(rfv4)]
## A group that does not occur in the training visits cannot be learned: it is counted as "other".
seen <- dt[partition == "train", unique(as.character(cc_group))]
dt[!as.character(cc_group) %in% seen, cc_group := "other"]
dt[, cc_group := droplevels(cc_group)]
## The number of tests ordered during the visit is FUTURE information relative to triage. It is
## kept only for the leakage demonstration in 06_pitfalls.R and is never a predictor.
dt[, n_tests := totdiag]
## The survey has no patient identifier, but its visits come in clusters: each sampled hospital
## contributes the visits of a four-week period. The hospital within a survey year is the unit
## that is resampled in 05_stability.R (the hospital codes are not the same from one year to the next).
dt[, hospital_year := sprintf("%d-%s", year, hospcode)]

## ---- feature specification shared by every later script -----------------------
feature_spec <- list(
  numeric = cfg$features_numeric,
  binary  = cfg$features_binary,
  factor  = cfg$features_factor,
  levels  = list(cc_group = levels(dt$cc_group)),
  outcome = "admitted"
)

## ---- descriptive tables ---------------------------------------------------------------------
parts <- levels(dt$partition)
by_part <- function(f) c(list(all = f(dt)), lapply(setNames(parts, parts), function(p) f(dt[partition == p])))
desc_num <- function(x) sprintf("%.0f (%.0f-%.0f)", median(x, na.rm = TRUE), quantile(x, 0.25, na.rm = TRUE), quantile(x, 0.75, na.rm = TRUE))
desc_pct <- function(x) sprintf("%.1f%%", 100 * mean(x, na.rm = TRUE))
one <- function(label, f) cbind(data.table(variable = label), as.data.table(by_part(f)))
description <- rbind(
  one("Visits, n", function(x) format(nrow(x), big.mark = ",")),
  one("Admitted or transferred", function(x) desc_pct(x$admitted)),
  one("Age, median (IQR)", function(x) desc_num(x$age)),
  one("Male sex", function(x) desc_pct(x$male)),
  one("Arrival by ambulance, of visits with known mode", function(x) desc_pct(x$ambulance)),
  one("Triage level 1-2, of visits with a level", function(x) desc_pct(x$acuity <= 2)),
  one("Heart rate, median (IQR)", function(x) desc_num(x$heartrate)),
  one("Systolic BP, median (IQR)", function(x) desc_num(x$sbp)),
  one("Any of five vital signs missing", function(x) desc_pct(!complete.cases(x[, .(heartrate, sbp, resprate, o2sat, temperature_c)]))))
fwrite(description, file.path(cfg$out_dir, "tables", "table_cohort_description.csv"))

## percentage of visits in which each predictor has no value (for the reason for visit: no code recorded)
feat_cols <- c(cfg$features_numeric, cfg$features_binary, cfg$features_factor)
pct_missing <- function(x) sapply(feat_cols, function(v) round(100 * mean(if (v == "cc_group") is.na(x$rfv4) else is.na(x[[v]])), 1))
missingness <- cbind(data.table(feature = feat_cols, label = unname(cfg$feature_labels[feat_cols])), as.data.table(by_part(pct_missing)))
fwrite(missingness, file.path(cfg$out_dir, "tables", "missingness_by_partition.csv"))

fwrite(flow, file.path(cfg$out_dir, "tables", "cohort_flow.csv"))
fwrite(dt[, .(years = paste(unique(range(year)), collapse = "-"), hospital_years = uniqueN(hospital_year), n = .N, admitted = sum(admitted),
              admitted_pct = round(100 * mean(admitted), 1)), keyby = partition],
       file.path(cfg$out_dir, "tables", "partition_counts.csv"))

## one row per partition and one for all visits together
rows_by_part <- function(f) rbindlist(c(lapply(setNames(parts, parts), function(p) f(dt[partition == p])), list(all = f(dt))), idcol = "partition")

## what the outcome is made of: an event is an admission to this hospital or a transfer to another
## hospital. "Transfer only" = a transfer is recorded and an admission to this hospital is not.
fwrite(rows_by_part(function(x) x[, .(n = .N, events = sum(admitted), events_admitted_to_this_hospital = sum(admit_hos == 1),
                                      events_transfer_only = sum(admit_hos != 1 & transfer_hosp == 1))])[
         , transfer_only_pct_of_events := round(100 * events_transfer_only / events, 1)],
       file.path(cfg$out_dir, "tables", "outcome_components.csv"))

## why a triage level is missing: the codes of the survey as they are in the files. Only the codes
## 1 to 5 are a triage level; every other code is a missing value of the predictor.
tri <- dcast(dt[, .N, by = .(code = triage_code, meaning = triage_label, partition)], code + meaning ~ partition,
             value.var = "N", fill = 0L, drop = c(TRUE, FALSE))
tri[, all := rowSums(.SD), .SDcols = parts]
tri[, used_as := fifelse(code %in% 1:5, "triage level", "missing")]
setcolorder(tri, c("code", "meaning", "used_as", "all", parts))
fwrite(tri[order(code)], file.path(cfg$out_dir, "tables", "triage_level_codes.csv"))

## values that NCHS filled in before releasing the files (see 00_harmonize_nhamcs.R): visits whose
## birth date, and with it the age, was imputed, and visits whose sex was imputed. They are used as they are.
fwrite(rows_by_part(function(x) x[, .(n = .N, age_imputed = sum(age_imputed == 1), age_imputed_pct = round(100 * mean(age_imputed == 1), 3),
                                      sex_imputed = sum(sex_imputed == 1), sex_imputed_pct = round(100 * mean(sex_imputed == 1), 3))]),
       file.path(cfg$out_dir, "tables", "nchs_imputed_values.csv"))

train <- dt[partition == "train"]
fwrite(train[, .(n = .N, pct = round(100 * .N / nrow(train), 1), admitted_pct = round(100 * mean(admitted), 1)),
             by = .(group = as.character(cc_group), label = pretty_cc(cc_group))][order(-n)],
       file.path(cfg$out_dir, "tables", "reason_for_visit_groups.csv"))
## which codes went into which group (counts only: many codes occur once or twice, and a percentage
## admitted for such a code would disclose what happened to a single visit)
fwrite(train[, .(n = .N),
             by = .(group = as.character(cc_group), rvc_code = rfv4, rvc_label = rfv1_label)][order(group, -n)],
       file.path(cfg$out_dir, "tables", "reason_for_visit_mapping.csv"))

keep <- c("visit_id", "year", "partition", "admitted", feat_cols, "n_tests", "hospital_year")
saveRDS(list(data = dt[, ..keep], feature_spec = feature_spec, flow = flow), file.path(cfg$out_dir, "cohort.rds"))
message(sprintf("Cohort: %s visits, %.1f%% admitted; partitions: %s", format(nrow(dt), big.mark = ","), 100 * mean(dt$admitted),
                paste(names(table(dt$partition)), table(dt$partition), collapse = ", ")))
print(flow)
print(fread(file.path(cfg$out_dir, "tables", "partition_counts.csv")))
print(missingness)
