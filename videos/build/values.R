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
#   from: library   a column of the drug's drugDefaults_global.csv row
#   from: drug      a field of the drug's PK set at the reference patient
#   from: dose      a dose computed for the reference patient (per_kg x weight)
#   from: engine    a quantity read off a simulation of the episode's scenario

suppressWarnings(suppressMessages({
  if (!requireNamespace("pkgload", quietly = TRUE)) stop("pkgload is needed")
  pkgload::load_all(quiet = TRUE)
}))

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("give a manifest path")
manifest <- yaml::read_yaml(args[[1]])
values <- manifest$values
if (is.null(values)) values <- list()

# The reference patient, which is also the patient every scenario opens with
# unless it says otherwise: 70 kg, 170 cm, 35 years, man (docs/weight-adjustment.md).
patient <- list(weight = 70, height = 170, age = 35, sex = "male")

libraryRow <- function(drug) {
  # expand = FALSE keeps Units as the comma-separated string the CSV holds.
  tbl <- getDrugDefaultsGlobal(expand = FALSE)
  row <- tbl[tbl$Drug == drug, , drop = FALSE]
  if (!nrow(row)) stop("no library row for ", drug)
  row[1, , drop = FALSE]
}

concentrationWord <- function(x) {
  # "mcg" in the library means mcg/mL on the plot; spoken as a phrase.
  switch(as.character(x),
         mcg = "micrograms per millilitre",
         ng  = "nanograms per millilitre",
         pg  = "picograms per millilitre",
         mmol = "millimoles per litre",
         IU  = "international units per millilitre",
         as.character(x))
}

resolve <- function(spec) {
  from <- spec$from
  out <- if (identical(from, "library")) {
    libraryRow(spec$drug)[[spec$column]]
  } else if (identical(from, "drug")) {
    pk <- getDrugPK(
      drug = spec$drug, weight = patient$weight, height = patient$height,
      age = patient$age, sex = patient$sex
    )
    field <- spec$field
    if (!is.null(pk[[field]])) pk[[field]] else stop("no field ", field, " for ", spec$drug)
  } else if (identical(from, "dose")) {
    as.numeric(spec$per_kg) * patient$weight
  } else if (identical(from, "engine")) {
    stop("values.from = 'engine' is not implemented yet: ",
         "add it when an episode needs a simulated quantity")
  } else {
    stop("unknown values source: ", from)
  }

  if (identical(spec$transform, "concentration")) return(concentrationWord(out))
  if (!is.null(spec$format) && is.numeric(out)) return(sprintf(spec$format, out))
  as.character(out)
}

resolved <- lapply(values, function(spec) {
  tryCatch(resolve(spec), error = function(e) paste0("<<", conditionMessage(e), ">>"))
})

cat(jsonlite::toJSON(resolved, auto_unbox = TRUE))
