# Every HTTP API of the package, for a host that publishes a plumber API
# from git (Posit Connect; NOT Posit Connect Cloud, which publishes no R
# content but Shiny apps, so the public service is a container on Google
# Cloud Run, deploy/cloudrun/Dockerfile): the Simulation API at /, the TCI API at
# /tci/v1, the gas engine's at /gas/v1 and therapeutic drug monitoring's at
# /tdm/v1 (stanpumpR::apiRouter(), R/api-engines.R).  Serve it locally with
# stanpumpR::run_apis().
#
# As in app.R: such a host installs what renv.lock names and runs this file
# from the checkout, where stanpumpR itself is not installed, so the package
# is loaded from the source tree.
if (!requireNamespace("stanpumpR", quietly = TRUE)) {
  if (!requireNamespace("pkgload", quietly = TRUE))
    stop("stanpumpR is not installed, and pkgload is not available to load it ",
         "from the source tree.")
  pkgload::load_all(".", export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE, quiet = TRUE)
}

#* @plumber
function(pr) {
  stanpumpR::apiRouter(pr)
}
