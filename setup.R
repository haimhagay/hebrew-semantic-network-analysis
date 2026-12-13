# Setup for Hebrew Semantic Network Analysis.
#
# From a terminal in the project folder:
#   Rscript setup.R              install missing required + optional packages
#   Rscript setup.R --snapshot   record the exact package versions in renv.lock
#   Rscript setup.R --restore    reinstall exactly the versions in renv.lock
#
# From the RStudio console (project opened with SemanticNetworkAnalysis.Rproj):
#   source("setup.R")                                   install
#   SETUP_MODE <- "--snapshot"; source("setup.R")       snapshot
#   SETUP_MODE <- "--restore";  source("setup.R")       restore
#
# Reproducibility: when the analysis for a paper is final, run --snapshot on
# the computer that produced the results and keep renv.lock with the project.
# Every saved result also records R and package versions in its manifest.

local({
  args <- commandArgs(trailingOnly = TRUE)
  if (exists("SETUP_MODE", envir = globalenv())) args <- c(args, get("SETUP_MODE", envir = globalenv()))
  source(file.path("R", "packages.R"), local = TRUE)
  if (is.null(getOption("repos")) || identical(unname(getOption("repos")["CRAN"]), "@CRAN@"))
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  missing_of <- function(p) p[!vapply(p, requireNamespace, logical(1), quietly = TRUE)]

  if ("--snapshot" %in% args) {
    if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
    renv::snapshot(lockfile = "renv.lock", packages = c(pkgs, intersect(optional_pkgs, rownames(utils::installed.packages()))),
                   prompt = FALSE, force = TRUE)
    message("Wrote renv.lock. Keep it with the project.")
  } else if ("--restore" %in% args) {
    if (!file.exists("renv.lock")) stop("No renv.lock here. Create it with --snapshot on the computer that produced the results.")
    if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
    renv::restore(lockfile = "renv.lock", prompt = FALSE)
    message("Packages restored from renv.lock.")
  } else {
    need <- missing_of(pkgs)
    if (length(need)) {
      message("Installing required packages: ", paste(need, collapse = ", "))
      install.packages(need)
    }
    opt <- missing_of(c(optional_pkgs, test_pkgs))
    if (length(opt)) {
      message("Installing optional packages: ", paste(opt, collapse = ", "))
      for (p in opt) tryCatch(install.packages(p), error = function(e) message("  skipped ", p, ": ", conditionMessage(e)))
    }
    still <- missing_of(pkgs)
    if (length(still)) stop("Still missing: ", paste(still, collapse = ", "), ". See the messages above.")
    skipped <- missing_of(optional_pkgs)
    if (length(skipped)) message("Optional packages not installed (their features stay off): ", paste(skipped, collapse = ", "))
    message("All required packages are installed. Start the app: open app.R and click Run App, or run shiny::runApp(\".\")")
  }
})
if (exists("SETUP_MODE", envir = globalenv())) rm("SETUP_MODE", envir = globalenv())
