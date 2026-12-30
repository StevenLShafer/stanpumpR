# AmiodaroneR, therapeutic drug monitoring of long-term oral amiodarone
# (R/amiodaroneApp.R), for a host that runs the file it is pointed at, as
# shinyapps.io does.
#
# A host that runs the repository's root app.R whatever entry point it is
# pointed at -- Posit Connect Cloud does, and it is where AmiodaroneR is
# published -- selects this app with the content environment variable
# STANPUMPR_APP=amiodarone instead (R/standalone-apps.R).
stanpumpR::run_amiodarone_app()
