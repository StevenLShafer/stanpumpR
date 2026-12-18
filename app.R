# stanpumpR's entry point.
#
# On shinyapps.io the production deploy installs the package from GitHub at
# the commit being deployed (`remotes::install_github()`), so the installed
# package is what runs and the first branch below is taken, exactly as before.
#
# Posit Connect Cloud installs only the dependencies that renv.lock names and
# then runs this file from the repository checkout, where stanpumpR itself is
# not installed; without the fallback the app stops at once with "there is no
# package called 'stanpumpR'" (2026-12-10, the first publish there).
if (!requireNamespace("stanpumpR", quietly = TRUE)) {
  if (!requireNamespace("pkgload", quietly = TRUE))
    stop("stanpumpR is not installed, and pkgload is not available to load it ",
         "from the source tree.  Install stanpumpR, or add pkgload to the ",
         "environment this app is published into.")
  pkgload::load_all(".", export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE, quiet = TRUE)
}

# Which app runs is the deployment's to choose (R/standalone-apps.R).  Connect
# Cloud runs THIS file whatever primary file the content names, so GasEngineR
# and TDMEngineR are selected by the content environment variable
# STANPUMPR_APP rather than by their own entry point files, which is how
# shinyapps.io selects them.  Unset, as every deployment before this line had
# it, runs stanpumpR.
stanpumpR::run_selected_app()
