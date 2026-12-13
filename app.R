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

stanpumpR::run_app()
