# The Visualizer runs behind the pictures of the gas teaching scenarios
# (inst/www/help/scenario-<id>-visualizer.png), written as JSON for
# data-raw/help-scenario-visualizers.mjs, which draws each in the 2D view, the
# 3D view and the machine screen and sets the three side by side.
#
# Each run is made as the app makes it when Visualizer is pressed on the
# loaded scenario: the scenario's gases through the engine with its patient
# and its physiology events (helpScenarioGasRun()), the plot's entries
# (gasDrugEntries()), and viewerGasRun() for the agent named here.
#
# From the repository root:
#   Rscript data-raw/help-scenario-visualizers.R <directory for the runs>
#   node data-raw/help-scenario-visualizers.mjs <the same directory>
# The second step needs Chrome (CHROME_PATH) and puppeteer-core, which
# tools/viewer/build already installs for the Visualizer's own tests
# (npm install there first).  It writes the pictures into inst/www/help/.

devtools::load_all(".", quiet = TRUE)

# The scenario, the agent drawn and the minute shown: a time at which the
# picture shows the scenario's point
pictures <- list(
  list(id = "low-flow-anesthesia",      agent = "sevoflurane",  minute = 60),
  list(id = "diffusion-hypoxia",        agent = "nitrousOxide", minute = 47),
  list(id = "endobronchial-intubation", agent = "sevoflurane",  minute = 25),
  list(id = "low-cardiac-output",       agent = "sevoflurane",  minute = 45),
  list(id = "desflurane-at-altitude",   agent = "desflurane",   minute = 30),
  list(id = "rising-metabolism",        agent = "sevoflurane",  minute = 39)
)

out <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(out)) stop("Give the directory to write the runs into.")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

manifest <- lapply(pictures, function(p) {
  s <- helpScenarioById(p$id)
  sim <- helpScenarioGasRun(s)
  doses <- s$doses[isGasDrug(s$doses$Drug), , drop = FALSE]
  entries <- gasDrugEntries(sim, doses, maximum = s$options$maximum, age = s$patient$age,
                            bloodGases = "carbonDioxide")
  run <- viewerGasRun(entries[[p$agent]], 0, s$options$maximum)
  file <- paste0(p$id, ".json")
  writeLines(jsonlite::toJSON(run, auto_unbox = TRUE, digits = 6, null = "null"),
             file.path(out, file))
  list(id = p$id, run = file, seconds = 60 * p$minute)
})
writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE),
           file.path(out, "manifest.json"))
cat("Wrote", length(manifest), "runs to", out, "\n")
