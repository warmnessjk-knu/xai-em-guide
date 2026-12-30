# Data notice

This repository contains **no data**. The worked example uses the emergency department
public-use files of the National Hospital Ambulatory Medical Care Survey (NHAMCS), 2016 to
2019, of the National Center for Health Statistics (NCHS), Centers for Disease Control and
Prevention, USA. Each user downloads the files from NCHS (`R/00_get_nhamcs.R` does this) and
thereby accepts the conditions of use stated in the documentation of each survey year. In short:

- the data are used for statistical reporting and analysis only;
- no attempt is made to learn the identity of any person or establishment, and an identity
  discovered by accident is not used and is reported to NCHS;
- the files are not linked with individually identifiable data.

For the same reason:

- the intermediate files that `run_all.R` writes to `output/` (`nhamcs_harmonized.rds`,
  `cohort.rds`, `models/`, and the `.rds` files in `figures/panels/`) hold visit-level values and are excluded from version
  control. Do not share them;
- the tables and figures in `expected_output/` are aggregate results;
- the two patients of Figure 5 are invented profiles, not survey records.

The analyses, interpretations and conclusions are those of the authors and not of NCHS, which
is responsible only for the initial data. Survey weights are not used: no number in this
repository is a national estimate, and nothing here is a prediction model for clinical use.

Documentation of the survey: <https://www.cdc.gov/nchs/nhamcs/documentation/index.html>
