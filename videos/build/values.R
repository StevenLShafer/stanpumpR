# Resolve an episode's `values:` from the package, so that no number spoken in
# a video is typed into the narration (docs/video-series.md §5.4).
#
#   Rscript videos/build/values.R videos/episodes/01-first-simulation.yaml
#
# Not --vanilla: the project .Rprofile activates renv, and without it the
# package's imports are missing.
#
# prints JSON of name -> formatted string.  Sources:
#
#   from: library    a column of the drug's drugDefaults_global.csv row
#   from: drug       a field of the drug's PK set, for THIS episode's patient
#   from: dose       a dose computed for this episode's patient (per_kg x weight)
#   from: scenario   a covariate of the scenario the episode loads
#   from: engine     a quantity read off a simulation of the episode's scenario
#
# The patient is the one the episode's scenario opens with, not the library's
# reference patient: propofol-bolus loads a 40-year-old, and resolving tPeak or
# a per-kilogram dose against the reference 35-year-old would describe a
# different patient from the one on screen (CodeRabbit, PR #1250).

suppressWarnings(suppressMessages({
  if (!requireNamespace("pkgload", quietly = TRUE)) stop("pkgload is needed")
  pkgload::load_all(quiet = TRUE)
}))

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("give a storyboard path")

# An episode is a storyboard: Markdown with YAML frontmatter
# (videos/build/storyboard.mjs).  Only the frontmatter is YAML, so read the
# block between the first two `---` lines; a plain .yaml manifest is read whole.
readStoryboardFrontmatter <- function(path) {
  if (!grepl("[.]md$", path)) return(yaml::read_yaml(path))
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  fences <- which(trimws(lines) == "---")
  if (length(fences) < 2 || fences[[1]] != 1L)
    stop(path, " has no YAML frontmatter")
  yaml::yaml.load(paste(lines[(fences[[1]] + 1):(fences[[2]] - 1)], collapse = "\n"))
}

manifest <- readStoryboardFrontmatter(args[[1]])
values <- manifest$values
if (is.null(values)) values <- list()

# The scenario's own patient where the episode loads one; otherwise the
# library's reference patient (docs/weight-adjustment.md: 70 kg, 170 cm, 35
# years, man), which is an anchor and not a typical patient.
scenarioPatient <- function(id) {
  if (is.null(id)) return(NULL)
  hit <- Find(function(s) identical(s$id, id), helpScenarios())
  if (is.null(hit)) stop("no scenario called ", id)
  # helpScenario() keeps the covariates in $patient, not at the top level.
  hit[["patient"]]
}

patient <- scenarioPatient(manifest$scenario)
if (is.null(patient))
  patient <- list(weight = 70, height = 170, age = 35, sex = SEX_MALE,
                  creatinine = NULL, albumin = NULL, ast = NULL)

libraryRow <- function(drug) {
  # expand = FALSE keeps Units as the comma-separated string the CSV holds.
  tbl <- getDrugDefaultsGlobal(expand = FALSE)
  row <- tbl[tbl$Drug == drug, , drop = FALSE]
  if (!nrow(row)) stop("no library row for ", drug)
  row[1, , drop = FALSE]
}

concentrationWord <- function(x) {
  # "mcg" in the library means mcg/mL on the plot; spoken as a phrase.
  # American, like the rest of the script (videos/README.md, "An American
  # script in a British voice"): these words are SPOKEN, and they reach the
  # narration through a `values:` entry rather than through the storyboard,
  # so the test that holds the episodes to American words cannot see them.
  switch(as.character(x),
         mcg = "micrograms per milliliter",
         ng  = "nanograms per milliliter",
         pg  = "picograms per milliliter",
         mmol = "millimoles per liter",
         IU  = "international units per milliliter",
         as.character(x))
}

# One simulation of the episode's scenario, run on first use and reused: an
# episode that speaks several simulated numbers must not pay for several
# simulations.  plotRecovery = TRUE because the time until threshold is a
# column of the result rather than a separate call, and an episode that asks
# for it is the reason this source exists.
engineRun <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    id <- manifest$scenario
    if (is.null(id))
      stop("values.from = 'engine' needs the episode to load a `scenario:`")
    s <- Find(function(x) identical(x$id, id), helpScenarios())
    if (is.null(s)) stop("no scenario called ", id)
    # helpScenarioDoseTable() writes the table as the dose GRID shows it: every
    # column a string, and Time in the scenario's own display units.  The app
    # cleans it and converts the times before the engine sees it, and so must
    # this, or Time reaches the engine as character and the simulation fails
    # on arithmetic several frames deep (app_server.R, doseTableClean).
    doses <- cleanDoseTable(helpScenarioDoseTable(s, blankRows = 0))
    unit <- timeFormat(s$options$timeUnits, "relative")[["unit"]]
    doses$Time <- displayTimeToMinutes(doses$Time, REFERENCE_TIME_NONE, unit)
    cached <<- simulateDrugsWithCovariates(
      dose = doses,
      events = helpScenarioEventTable(s),
      weight = patient$weight, height = patient$height,
      age = patient$age, sex = patient$sex,
      maximum = s$options$maximum,
      plotRecovery = TRUE
    )
    cached
  }
})

engineWide <- function(drug) {
  if (is.null(drug)) stop("values.from = 'engine' needs a `drug:`")
  entry <- engineRun()[[drug]]
  if (is.null(entry) || is.null(entry$wide))
    stop("the scenario does not simulate ", drug)
  entry$wide
}

resolve <- function(spec) {
  from <- spec$from
  out <- if (identical(from, "library")) {
    row <- libraryRow(spec$drug)
    # A column that does not exist indexes to NULL, which serialises as [] and
    # would leave the sentence with an empty gap where its number should be
    # (CodeRabbit, PR #1250): name it instead.
    if (is.null(spec$column) || !spec$column %in% names(row))
      stop("no column ", spec$column, " in the library row for ", spec$drug)
    row[[spec$column]]
  } else if (identical(from, "drug")) {
    pk <- getDrugPK(
      drug = spec$drug, weight = patient$weight, height = patient$height,
      age = patient$age, sex = patient$sex
    )
    field <- spec$field
    if (is.null(field) || is.null(pk[[field]]))
      stop("no field ", field, " for ", spec$drug)
    pk[[field]]
  } else if (identical(from, "dose")) {
    as.numeric(spec$per_kg) * patient$weight
  } else if (identical(from, "scenario")) {
    field <- spec$field
    if (is.null(field) || !field %in% names(patient))
      stop("no patient field ", field)
    value <- patient[[field]]
    if (is.null(value)) stop("the scenario leaves ", field, " unset")
    value
  } else if (identical(from, "engine")) {
    w <- engineWide(spec$drug)
    field <- spec$field
    if (is.null(field) || !field %in% names(w))
      stop("no column ", field, " in the simulation of ", spec$drug,
           " (it has ", paste(names(w), collapse = ", "), ")")
    column <- w[[field]]
    if (!is.null(spec$reduce)) {
      if (identical(spec$reduce, "max")) max(column)
      else if (identical(spec$reduce, "at_max")) w$Time[[which.max(column)]]
      else stop("unknown reduce: ", spec$reduce, " (max, at_max)")
    } else {
      at <- if (is.null(spec$at)) 0 else as.numeric(spec$at)
      hit <- which.min(abs(w$Time - at))
      # Read AT a point of the simulation's own time line, never interpolated
      # between two of them.  Reading a sparse grid is precisely the error
      # that Time until threshold exists to avoid: between 33.55 and 40.89
      # minutes this scenario has no point at all, and a value interpolated
      # there would be wrong by minutes while looking perfectly reasonable.
      if (!length(hit) || abs(w$Time[[hit]] - at) > 1e-6)
        stop("the simulation of ", spec$drug, " has no point at ", at,
             " minutes; its nearest is ", w$Time[[hit]])
      column[[hit]]
    }
  } else {
    stop("unknown values source: ", from)
  }

  if (length(out) != 1L || is.na(out)) stop("resolved to no single value")
  if (identical(spec$transform, "concentration")) return(concentrationWord(out))
  if (!is.null(spec$format) && is.numeric(out)) return(sprintf(spec$format, out))
  as.character(out)
}

resolved <- lapply(values, function(spec) {
  tryCatch(resolve(spec), error = function(e) paste0("<<", conditionMessage(e), ">>"))
})

# An episode may declare no `values:` at all -- episode 2 is about the papers,
# and every number in it is a paper's rather than the package's.  lapply over
# nothing returns an UNNAMED empty list, which toJSON writes as `[]`: a JSON
# array where build.mjs is promised an object, so it finds no line beginning
# with `{` and the render dies at its first stage with "values.R printed no
# JSON".  An empty set of values is a legal answer and has to say so in the
# shape the caller expects.
if (length(resolved) == 0L) resolved <- stats::setNames(list(), character(0))

cat(jsonlite::toJSON(resolved, auto_unbox = TRUE))
