# GasEngineR, the real-time gas simulator (R/gasEngineApp.R), as
# shinyapps.io runs it: the production deploy copies this file and deploys it
# as an app of its own (.github/workflows/shiny-deploy-production.yaml).
#
# This file is how shinyapps.io runs GasEngineR, and only shinyapps.io: a
# host that runs the repository's root app.R whatever entry point it is
# pointed at -- Posit Connect Cloud does -- selects this app with the
# content environment variable STANPUMPR_APP instead (R/standalone-apps.R).
stanpumpR::run_gas_app()
