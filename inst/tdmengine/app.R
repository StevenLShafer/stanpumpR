# TDMEngineR, the therapeutic-drug-monitoring workflow (R/tdmEngineApp.R), as
# the production host runs it: the deploy copies this file and deploys it as
# an app of its own (.github/workflows/shiny-deploy-production.yaml), only
# while the Actions variable TDMENGINE_APP_NAME names it (phase 4).
stanpumpR::run_tdm_app()
