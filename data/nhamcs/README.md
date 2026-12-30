# data/nhamcs

This folder is empty on purpose. `source("run_all.R")` downloads the 4 emergency
department public-use files of the National Hospital Ambulatory Medical Care Survey
(2016 to 2019, SPSS format) into it and checks each of them.

If the download is blocked on your network, open
<https://ftp.cdc.gov/pub/health_statistics/nchs/dataset_documentation/NHAMCS/spss/>
in a browser, save the 4 archives listed in `R/00_get_nhamcs.R` (`ed2016-spss.zip`,
`ED2017-spss.zip`, `ED2018-spss.zip`, `ED2019-spss.zip`) here, and run
`source("run_all.R")` again.

Do not add these files to version control and do not pass them on: see `DATA-NOTICE.md`.
