#' Process a dose table for multiple drugs using the internal defaults for each drug
#'
#' See \code{vignette("stanpumpR-multi-PK", package = "stanpumpR")} for an example
#'
#' @param dose table of individual doses
#' @param events table of events
#' @param weight weight in kg
#' @param height height in cm
#' @param age age in years
#' @param sex sex as string: "female" or "male"
#' @param maximum end of the simulation, in minutes.  As in \code{simCpCe()},
#'   each drug's result covers 0 to \code{maximum} only: doses at or after it
#'   are ignored.
#' @param plotRecovery should the "time until threshold" be calculated?  See
#'   \code{simCpCe()}.
#' @param cyp2d6 CYP2D6 metaboliser phenotype, one of \code{CYP2D6_VALUES}.
#' @param cyp2c19 CYP2C19 metaboliser phenotype, one of \code{CYP2C19_VALUES}.
#'   Only drugs whose model declares it are affected.
#' @param cyp2c9 CYP2C9 metaboliser phenotype, one of \code{CYP2C9_VALUES}.
#'   Only drugs whose model declares it (phenytoin) are affected.
#' @param vkorc1 VKORC1 -1639G>A genotype, one of \code{VKORC1_VALUES}.
#'   Only drugs whose model declares it (warfarin) are affected.
#' @param cyp4f2 CYP4F2 rs2108622 genotype, one of \code{CYP4F2_VALUES}.
#'   Only drugs whose model declares it (warfarin) are affected.
#' @param cyp2b6 CYP2B6 metaboliser phenotype, one of \code{CYP2B6_VALUES}.
#'   Only drugs whose model declares it (methadone) are affected.
#' @param osmolality baseline serum osmolality in mOsm/kg.  Only an osmotic
#'   agent (mannitol), which is reported as serum osmolality, is affected.
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#'   value for the patient's age and sex.  Only the renally cleared models are
#'   affected.
#' @param adjustToFFM scale each model's volumes and clearances to the patient's
#'   fat-free mass (the default) rather than total body weight; see
#'   `docs/weight-adjustment.md`.
#' @param pregnant is the patient pregnant?  TRUE or FALSE (the default); TRUE
#'   requires \code{sex = "female"}.  Only the models that name it apply the
#'   changes of late pregnancy measured for that drug
#'   (inst/extdata/pregnancyRegistry.csv); see \code{getDrugPK()}.
#' @param gestationalAge gestational age at birth in weeks, or NULL for a term
#'   birth.  Only the neonatal models that declare it (dobutamineNeonatal)
#'   are affected.
#' @param albumin serum albumin in g/dL, or NULL for each model's reference
#'   value.  Only the models that declare it (methotrexate,
#'   methotrexatePediatric) are affected.
#' @param ast serum aspartate aminotransferase in U/L, or NULL for each
#'   model's reference value.  Only the models that declare it (epirubicin)
#'   are affected.
#' @param factorBaselines the patient's own clotting-factor activities, a
#'   named list (\code{factorVIIIBaseline}, \code{factorIXBaseline}, \code{factorIIBaseline}, \code{factorVIIBaseline}, \code{factorXBaseline}, in IU/dL), or NULL for each factor
#'   concentrate's source population's; see \code{R/factorBaselines.R}.
#' @param antiseizureInteractions apply the pharmacokinetic interactions among
#'   the antiseizure drugs (\code{R/antiseizureInteractions.R},
#'   \code{antiseizureInteractionRegistry()})?  FALSE (the default) simulates
#'   every drug on its own.  A changed drug's entry carries
#'   \code{interaction}, the segments of its multipliers and the rows that
#'   produced them.
#' @param opioidTolerance the Patient Profile's Opioid tolerance, one of
#'   \code{OPIOID_TOLERANCE_VALUES} ("none", the default).  It multiplies
#'   each opioid's MEAC, band and time-until-threshold value
#'   (\code{endCe}) by its factor (\code{OPIOID_TOLERANCE_FACTORS}), as the
#'   app does; the concentrations are unchanged.
#' @param physiology NULL (normal), or the physiology sliders' factors, a
#'   numeric vector named \code{liver}, \code{renal}, \code{cardiac},
#'   \code{gi} (multiples of normal function, 0.1 to 10); see
#'   \code{getDrugPK()}.
#'   With a Physiology row in \code{events} (a \code{Settings} column; see
#'   \code{physiologyEventEncode()}, R/physiologyEvents.R), physiology is
#'   normal from time 0 and each event's from its time, and this is not used.
#' @param pulmonaryHypertension does the patient have pulmonary arterial
#'   hypertension?  TRUE or FALSE (the default); read only by sildenafil and
#'   tadalafil (see \code{getDrugPK()}).
#' @param heartFailure does the patient have heart failure?  TRUE or FALSE
#'   (the default); read only by the models that fitted it (see
#'   \code{getDrugPK()} and \code{R/heartFailure.R}).
#' @param infection the patient's infection, one of \code{INFECTION_VALUES}
#'   (\code{"none"} by default); read only by the models with an infection
#'   term (see \code{getDrugPK()} and \code{R/infection.R}).
#' @param race the patient's race, one of \code{RACE_VALUES}
#'   (\code{"notEntered"} by default, each model's own reference group); read
#'   only by the models with a race term (see \code{R/race.R}).
#' @param ethnicity Hispanic or Latino ethnicity, one of
#'   \code{ETHNICITY_VALUES} (\code{"notEntered"} by default); read only by
#'   the models with an ethnicity term (see \code{R/race.R}).
#' @param pkMultipliers NULL (the default), or a named list by drug of the
#'   patient's own pharmacokinetics as multiples of the model's: a named
#'   numeric vector of any of \code{v1}, \code{v2}, \code{v3}, \code{cl1},
#'   \code{cl2}, \code{cl3} (\code{PK_MULTIPLIER_PARAMETERS}).  ke0 is
#'   solved again from the model's time to peak effect on the patient's
#'   disposition, and a TCI pump plans on the population model, so a target row
#'   shows what the pump delivers to this patient.  Only for a drug with a
#'   plain mammillary model.
#'
#' @returns a list of data frames with the output of the a single drug
#'   simulation.  A drug that forms an active metabolite adds its contribution
#'   to the metabolite drug's entry, which is created if that drug was not
#'   dosed directly.
#'
#' @export
simulateDrugsWithCovariates <- function (dose, events, weight, height, age, sex,
                                         maximum, plotRecovery,
                                         cyp2d6 = CYP2D6_DEFAULT,
                                         adjustToFFM = TRUE,
                                         osmolality = OSMOLALITY_DEFAULT,
                                         creatinine = NULL,
                                         cyp2c19 = CYP2C19_DEFAULT,
                                         cyp2c9 = CYP2C9_DEFAULT,
                                         cyp2b6 = CYP2B6_DEFAULT,
                                         pregnant = FALSE,
                                         # Appended last so a positional call
                                         # that passed cyp2b6/pregnant keeps its
                                         # binding (this function is exported).
                                         vkorc1 = VKORC1_DEFAULT,
                                         antiseizureInteractions = FALSE,
                                         cyp4f2 = CYP4F2_DEFAULT,
                                         gestationalAge = NULL,
                                         opioidTolerance = OPIOID_TOLERANCE_DEFAULT,
                                         albumin = NULL,
                                         ast = NULL,
                                         physiology = NULL,
                                         pulmonaryHypertension = FALSE,
                                         infection = INFECTION_DEFAULT,
                                         factorBaselines = NULL,
                                         race = RACE_DEFAULT,
                                         ethnicity = ETHNICITY_DEFAULT,
                                         pkMultipliers = NULL,
                                         # Appended last, for the reason the
                                         # comment above gives: inserted after
                                         # pulmonaryHypertension it shifted
                                         # infection, factorBaselines, race,
                                         # ethnicity and pkMultipliers
                                         # (CodeRabbit's review of PR 1504).
                                         heartFailure = FALSE)
{
  if (length(sex) != 1 || !sex %in% SEX_VALUES) {
    stop("Invalid sex: ", paste(sex, collapse = ", "),
         ". Must be one of: ", paste(SEX_VALUES, collapse = ", "))
  }
  # A combination product (Coartem) is simulated as its components, each its
  # own drug (R/combination-products.R).
  # A table from before Zosyn was a drug doses piperacillin "mg pip-tazo",
  # which is the product (Devin's review of PR #1041); a plain unit is the
  # component itself and stays.
  pipTazo <- dose$Drug == "piperacillin" & grepl(" pip-tazo", dose$Units, fixed = TRUE)
  if (any(pipTazo, na.rm = TRUE)) {
    pipTazo <- pipTazo & !is.na(pipTazo)
    dose$Drug <- as.character(dose$Drug)
    dose$Units <- as.character(dose$Units)
    dose$Drug[pipTazo] <- "Zosyn"
    dose$Units[pipTazo] <- sub(" pip-tazo", "", dose$Units[pipTazo], fixed = TRUE)
  }
  dose <- expandCombinationProducts(dose)
  drugList <- unique(dose$Drug)
  # The inhaled gases are simulated by simulateGases() / advanceClosedFormGas(),
  # not here: they have no drugs_*.R covariate function and no mass dose, so
  # getDrugPK() and simCpCe() cannot handle them.
  drugList <- drugList[!isGasDrug(drugList)]
  output <- c()
  pks <- list()

  attach <- function(output, drug, PK, drugDefaults) {
    output[[drug]]$Drug                <- drugDefaults$Drug
    output[[drug]]$Concentration.Units <- drugDefaults$Concentration.Units
    output[[drug]]$Color               <- drugDefaults$Color
    output[[drug]]$endCe               <- drugDefaults$endCe
    # the band, which simulationPlot() reads for every entry (Carbon's
    # repository audit, 2026-11-18: without it the plot stopped on this
    # function's output)
    output[[drug]]$typical             <- drugDefaults$Typical
    output[[drug]]$lowerTypical        <- drugDefaults$Lower
    output[[drug]]$upperTypical        <- drugDefaults$Upper
    # foldMetabolites() finishes the receiving drug's row, which needs the
    # drug's name and MEAC, so carry the resolved PK alongside the defaults.
    output[[drug]]$drug           <- PK$drug
    output[[drug]]$MEAC           <- PK$MEAC
    output[[drug]]$metaboliteName <- PK$metaboliteName
    output
  }

  # Physiology events in the event table (R/physiologyEvents.R): with any,
  # physiology is normal from time 0 and each event's from its time, and
  # `physiology` is not used.
  physiologyEvents <- physiologyEventsFrom(events)
  for (drug in drugList)
  {
    drugDefaults <- opioidToleranceDefaults(getDrugDefaults(drug), opioidTolerance)
    # A patient whose own V1 to CL3 are multiples of the model's
    # (pkMultipliers): the drug is that patient's, and a TCI pump still
    # plans on the population model, as a real pump does (tciModel, simCpCe())
    multipliers <- pkMultipliers[[drug]]
    individual <- if (is.null(multipliers)) NULL else
      list(clearance = 1, volume = 1, parameters = multipliers)
    build <- function(phys, individual = NULL)
      getDrugPK(drug, weight, height, age, sex, drugDefaults, cyp2d6 = cyp2d6,
                individual = individual,
                cyp2c19 = cyp2c19, cyp2c9 = cyp2c9, vkorc1 = vkorc1,
                cyp4f2 = cyp4f2,
                cyp2b6 = cyp2b6,
                osmolality = osmolality, creatinine = creatinine,
                pregnant = pregnant, adjustToFFM = adjustToFFM,
                gestationalAge = gestationalAge, albumin = albumin,
                ast = ast, physiology = phys,
                pulmonaryHypertension = pulmonaryHypertension,
                heartFailure = heartFailure,
                infection = infection, factorBaselines = factorBaselines,
                race = race, ethnicity = ethnicity)
    PK <- if (nrow(physiologyEvents) > 0)
            physiologyEventPK(function(phys) build(phys, individual), physiologyEvents)
          else build(physiology, individual)
    currentDT <- dose[dose$Drug == drug,]
    # The population model is built only for a pump to plan on, so only where
    # this drug has a target row (pumpPlansOnPopulation(), below)
    if (pumpPlansOnPopulation(individual, currentDT$Units))
      PK$tciModel <- if (nrow(physiologyEvents) > 0) physiologyEventPK(build, physiologyEvents)
                     else build(physiology)
    pks[[drug]] <- PK
    X <- simCpCe(currentDT, events, PK, maximum, plotRecovery)

    output <- attach(output, drug, PK, drugDefaults)
    output[[drug]]$DT                  <- currentDT
    output[[drug]]$ET                  <- events

    output[[drug]]$results             <- X$results
    output[[drug]]$equiSpace           <- X$equiSpace
    output[[drug]]$max                 <- X$max

    output[[drug]]$wideOwn             <- X$wide
    output[[drug]]$wide                <- X$wide
    output[[drug]]$metaboliteSeries    <- X$metaboliteSeries
    # foldMetabolites() solves the receiving drug's time until threshold from
    # these; see R/recoveryStates.R.
    output[[drug]]$recoveryStatesOwn        <- X$recoveryStates
    output[[drug]]$metaboliteRecoveryStates <- X$metaboliteRecoveryStates
    output[[drug]]$tci                 <- X$tci
    output[[drug]]$scheduled           <- X$scheduled
    # Why the physiology events were not applied to this dose table (simCpCe())
    output[[drug]]$physiologyEventsIgnored <- X$physiologyEventsIgnored
    # Why the drug keeps normal physiology through the events
    # (physiologyEventsBlocked(); Gemini's round-5 audit, E-05)
    output[[drug]]$physiologyStepsSkipped <- PK[["physiologyStepsSkipped"]]
    # The peripheral concentrations and the depot; see R/compartments.R.
    output[[drug]]$compartmentsOwn        <- X$compartments
    output[[drug]]$compartments           <- X$compartments
    output[[drug]]$metaboliteCompartments <- X$metaboliteCompartments
  }

  # The antiseizure interactions re-simulate the drugs they change, which
  # needs each drug's resolved PK beside its simulation.
  if (isTRUE(antiseizureInteractions) && length(pks) > 0)
  {
    full <- lapply(stats::setNames(names(pks), names(pks)),
                   function(d) utils::modifyList(pks[[d]], output[[d]]))
    full <- applyAntiseizureInteractions(full, dose, events, maximum, plotRecovery)
    keep <- c("results", "equiSpace", "max", "wideOwn", "wide",
              "metaboliteSeries", "recoveryStatesOwn", "metaboliteRecoveryStates",
              "tci", "scheduled", "compartmentsOwn", "compartments",
              "metaboliteCompartments", "interaction")
    for (d in names(full))
      if (!is.null(full[[d]]$interaction))
        for (field in keep) output[[d]][[field]] <- full[[d]][[field]]
  }

  # A metabolite that was never given directly still needs a row to appear in.
  for (drug in drugList)
  {
    target <- output[[drug]]$metaboliteName
    if (is.null(target) || !nzchar(target)) next
    if (target %in% drugList) next
    targetDefaults <- opioidToleranceDefaults(getDrugDefaults(target), opioidTolerance)
    targetPK <- getDrugPK(target, weight, height, age, sex, targetDefaults,
                          cyp2d6 = cyp2d6, cyp2c19 = cyp2c19, cyp2c9 = cyp2c9,
                          vkorc1 = vkorc1, cyp4f2 = cyp4f2,
                          cyp2b6 = cyp2b6, osmolality = osmolality,
                          creatinine = creatinine, pregnant = pregnant,
                          adjustToFFM = adjustToFFM,
                          gestationalAge = gestationalAge, albumin = albumin,
                          ast = ast, physiology = physiology,
                          pulmonaryHypertension = pulmonaryHypertension,
                          heartFailure = heartFailure,
                          infection = infection, factorBaselines = factorBaselines,
                          race = race, ethnicity = ethnicity)
    output <- attach(output, target, targetPK, targetDefaults)
  }

  return(foldMetabolites(output, maximum, plotRecovery))
}

#' Whether a drug's population model is needed beside the patient's own
#'
#' A patient given `pkMultipliers` is simulated on a model of their own, and a
#' TCI pump still plans on the population model, as a real pump does
#' (`PK$tciModel`, which `simCpCe()` hands `tciSchedule()`).  That is the only
#' thing that reads it: `simCpCe()` asks for it inside its own test for a
#' target row, and nothing it does to the dose rows before that test makes a
#' target row out of another.  So it is built only where the drug's rows hold
#' a target (`isTciUnit()`, the test `simCpCe()` and the Bayesian update use).
#'
#' Until 2026-12-29 it was built for every patient with multipliers, which is
#' every sampled patient of `targetAttainment()` from a script and of
#' `POST /tdm/v1/attainment`: a second build of the model per sample for a
#' pump no such dose table has (measured in R/targetAttainment.R, *WHAT IT
#' COSTS*).  The output is identical either way, which the test holds by
#' putting the old rule back in this function's place.
#'
#' @param individual the patient's own scaling (`getDrugPK(individual =)`),
#'   NULL for a patient who is the model's
#' @param units the Units of this drug's dose rows
#' @return TRUE or FALSE
#' @noRd
pumpPlansOnPopulation <- function(individual, units) {
  !is.null(individual) && any(isTciUnit(units))
}
