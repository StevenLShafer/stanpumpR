# TDMEngineR, the therapeutic-drug-monitoring workflow (R/tdmEngineApp.R), as
# the production host runs it: the deploy copies this file and deploys it as
# an app of its own (.github/workflows/shiny-deploy-production.yaml), only
# while the Actions variable TDMENGINE_APP_NAME names it (phase 4).
#
# This file is how shinyapps.io runs TDMEngineR, and only shinyapps.io: a
# host that runs the repository's root app.R whatever entry point it is
# pointed at -- Posit Connect Cloud does -- selects this app with the
# content environment variable STANPUMPR_APP instead (R/standalone-apps.R).
stanpumpR::run_tdm_app()
