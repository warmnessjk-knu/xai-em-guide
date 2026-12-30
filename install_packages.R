## =============================================================================
## install_packages.R  --  run ONCE, before anything else:
##     source("install_packages.R")
## It installs the R packages that the guide needs (those that are missing) and
## updates those that are older than the versions the guide was written with.
## Then it prints the versions on your computer. It needs an internet connection
## and takes a few minutes the first time.
## Run it in a fresh R session (in RStudio: Session > Restart R), because a
## package that is in use cannot be updated.
## =============================================================================

if (!file.exists("R/00_requirements.R"))
  stop("R is not looking at the project folder (it is looking at ", getwd(), ").\n",
       "  Open the project by double-clicking 'xai-em-guide.Rproj', or in RStudio use\n",
       "  Session > Set Working Directory > To Project Directory, and try again.", call. = FALSE)
if (getRversion() < "4.3.0")
  stop("Your R is version ", getRversion(), ". Please install the current version of R from https://cran.r-project.org, then run this file again.", call. = FALSE)

source("R/00_requirements.R")     # the list of packages and the versions needed

status <- xai_package_status()
todo <- names(status)[status != "ok"]
if (length(todo)) {
  if (any(status == "missing")) cat("Installing:", paste(names(status)[status == "missing"], collapse = ", "), "\n")
  if (any(status == "old"))     cat("Updating (older than the version the guide needs):", paste(names(status)[status == "old"], collapse = ", "), "\n")
  install.packages(todo, repos = "https://cloud.r-project.org")
} else cat("All packages are already installed.\n")

status <- xai_package_status()
cat("\nPackage versions on this computer (R ", as.character(getRversion()), "):\n", sep = "")
for (p in names(status)) {
  if (status[[p]] == "missing") next
  cat(sprintf("  %-11s %s%s\n", p, as.character(utils::packageVersion(p)),
              if (status[[p]] == "old") sprintf("   <- too old: %s or newer is needed", xai_packages[[p]]) else ""))
}
if (any(status != "ok")) {
  if (any(status == "missing")) cat("\nNOT installed: ", paste(names(status)[status == "missing"], collapse = ", "), "\n", sep = "")
  if (any(status == "old"))     cat("\nNOT updated: ", paste(names(status)[status == "old"], collapse = ", "), "\n", sep = "")
  cat("Read the messages above for the reason. The usual ones:\n",
      "  - no internet connection, or a hospital firewall (try another network, or ask your IT department)\n",
      "  - on Windows, a question 'install from sources?': answer 'no'\n",
      "  - the package was in use: restart R (in RStudio: Session > Restart R) and run this file first\n",
      if (getRversion() < "4.5.0") paste0("  - R itself is old (yours is ", getRversion(), "): CRAN provides ready-made packages only for recent\n",
                                          "    versions of R. Install the current R from https://cran.r-project.org and run this file again\n"),
      "Then run  source(\"install_packages.R\")  again.\n", sep = "")
} else cat("\nEverything is ready. Next:  source(\"run_all.R\")\n")
