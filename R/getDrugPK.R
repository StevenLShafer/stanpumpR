#' Get the pharmacokinetic and pharmacodynamic values for a drug based on
#' patient covariates
#'
#' See \code{vignette("stanpumpR-single-PK", package = "stanpumpR")} for an example
#'
#' @param drug name of drug (string)
#' @param weight weight in kg
#' @param height height in cm
#' @param age age in years
#' @param sex sex as string: "female" or "male"
#' @param drugDefaults output from \code{getDrugDefaults(drug)}
#' @param cyp2d6 CYP2D6 metaboliser phenotype, one of \code{CYP2D6_VALUES}.
#'   Passed only to drug models that declare it; the rest ignore it.
#' @param cyp2c19 CYP2C19 metaboliser phenotype, one of \code{CYP2C19_VALUES}.
#'   Passed only to drug models that declare it (escitalopram, citalopram).
#' @param cyp2c9 CYP2C9 metaboliser phenotype, one of \code{CYP2C9_VALUES};
#'   passed only to models that name it (phenytoin).
#' @param vkorc1 VKORC1 -1639G>A genotype, one of \code{VKORC1_VALUES};
#'   passed only to models that name it (warfarin).
#' @param cyp4f2 CYP4F2 rs2108622 genotype, one of \code{CYP4F2_VALUES};
#'   passed only to models that name it (warfarin).
#' @param cyp2b6 CYP2B6 metaboliser phenotype, one of \code{CYP2B6_VALUES};
#'   passed only to models that name it (methadone).
#' @param resolveMetabolite should a drug that names an active metabolite have
#'   that metabolite's coefficients built?  Set FALSE when resolving the
#'   metabolite itself, which stops a cascade from recursing.
#' @param adjustToFFM scale the model's volumes and clearances to the patient's
#'   fat-free mass (the default) rather than total body weight; see
#'   `docs/weight-adjustment.md`.  Ignored by models that carry their own
#'   fat-free-mass covariate (propofol, remifentanil).
#' @param osmolality baseline serum osmolality in mOsm/kg, before any osmotic
#'   agent.  Passed only to drug models that declare it (mannitol); the rest
#'   ignore it.
#' @param creatinine serum creatinine in mg/dL, or NULL (the default) for the
#'   assumed normal value for the patient's age and sex.  Passed only to the renal
#'   models that declare it (mannitol, vancomycin, gentamicin, cefazolin,
#'   sugammadex, gabapentin, pregabalin, oxycodone, meloxicam intravenous); see
#'   `R/renalFunction.R`.
#' @param pregnant is the patient pregnant?  TRUE or FALSE (the default).
#'   Passed only to the models that name it (R/pregnancy.R lists them), which
#'   apply drug-specific, derived, or renal-physiology adjustments for late
#'   pregnancy as documented in the pregnancy registry
#'   (inst/extdata/pregnancyRegistry.csv); every other model ignores it.
#'   TRUE requires \code{sex = "female"}.
#' @param gestationalAge gestational age at birth in weeks, or NULL (the
#'   default) for a term birth.  Passed only to the neonatal models that
#'   declare it (dobutamineNeonatal), whose clearance matures with
#'   postmenstrual age (\code{postmenstrualAge()}).
#' @param albumin serum albumin in g/dL, or NULL (the default), in which case
#'   each model holds its own reference value.  Passed only to the models that
#'   declare it (methotrexate, methotrexatePediatric, docetaxel,
#'   paclitaxelProteinBound, tolcapone).
#' @param ast serum aspartate aminotransferase in U/L, or NULL (the default),
#'   in which case each model holds its own reference value.  Passed only to
#'   the models that declare it (epirubicin).
#' @param physiology NULL (normal), or the physiology sliders' factors, a
#'   numeric vector named \code{liver}, \code{renal}, \code{cardiac},
#'   \code{gi} (multiples of normal function, 0.1 to 10); applied only to a
#'   drug with a row in \code{inst/extdata/physiologyParameters.csv}.  See
#'   \code{R/physiology.R}.
#' @param pulmonaryHypertension does the patient have pulmonary arterial
#'   hypertension?  TRUE or FALSE (the default).  Passed only to the models
#'   of a drug with a separate PAH population (sildenafil, tadalafil); see
#'   \code{R/pulmonaryHypertension.R}.
#' @param heartFailure does the patient have heart failure?  TRUE or FALSE
#'   (the default).  Passed only to the models that name it (ampicillin,
#'   whose source fitted a 52 percent fall in clearance); see
#'   \code{R/heartFailure.R}.
#' @param offsetScale PROTOTYPE (Shafer, 2026-11-20): the Buprenorphine
#'   onset/offset control, a multiple of the model's time to peak effect
#'   (\code{tPeak}, from which ke0 is solved); 1 (the default) is the model's
#'   own.  Above 1 the effect site equilibrates more slowly, so both onset and
#'   offset are slower; below 1 both are faster.  Passed only to the models
#'   that declare it (buprenorphine), which hold it to
#'   \code{BUPRENORPHINE_OFFSET_MIN} to \code{BUPRENORPHINE_OFFSET_MAX} (0.5 to
#'   2) through \code{orOffsetScale()}; see
#'   \code{R/opioidReceptorInteraction.R}.
#' @param infection the patient's infection, one of \code{INFECTION_VALUES}
#'   (\code{INFECTION_DEFAULT}, \code{"none"}, by default).  Passed only to the
#'   models with an infection term; see \code{R/infection.R}.
#' @param race the patient's race, one of \code{RACE_VALUES}
#'   (\code{RACE_DEFAULT}, \code{"notEntered"}, by default, each model's own
#'   reference group).  Passed only to the models with a race term; see
#'   \code{R/race.R}.
#' @param ethnicity Hispanic or Latino ethnicity, one of
#'   \code{ETHNICITY_VALUES} (\code{ETHNICITY_DEFAULT}, \code{"notEntered"},
#'   by default).  Passed only to the models with an ethnicity term; see
#'   \code{R/race.R}.
#' @param factorBaselines the patient's own clotting-factor activities, a
#'   named list (names from \code{names(FACTOR_BASELINE_FIELDS)}, each in its
#'   field's units), or NULL; a blank entry takes the model's source
#'   population's.  Passed only to the factor concentrates that name a field;
#'   see \code{R/factorBaselines.R}.
#' @param model internal: a model's output to use in place of calling the
#'   drug's own function.  \code{getDrugPK()} sets it to build the PK sets of a
#'   drug's parallel systems (see \code{parallelSystemSets()}); leave NULL.
#' @param individual NULL (the default) for the model's own patient, or the
#'   individual's pharmacokinetics as a list of \code{clearance} and
#'   \code{volume}, each a multiple of the model's, as the Bayesian update
#'   estimates them (\code{bayesianUpdateDrugs()}, \code{individualizeModel()}).
#' @param metaboliteIndividual NULL (the default), or the individual's
#'   pharmacokinetics of the drug's active metabolite, in the form of
#'   \code{individual}: the metabolite it forms is then formed into the
#'   individual's metabolite, as the Bayesian update estimates it from the
#'   metabolite's measured concentrations.  The parent's own formation is the
#'   model's (it moves with \code{individual}).
#' @param libraryDefaults NULL (the default) for the package's drug library,
#'   or the session's (\code{recalculatePK()} passes it), from which an
#'   active metabolite's row is read: its \code{Concentration.Units} set the
#'   scale of the metabolite formed, so a metabolite the Drug Library shows in
#'   other units is formed in those units.
#'
#' @returns a list: the drug's PK sets (\code{PK}, one per PK event), its
#'   \code{tPeak} and \code{reference}, the covariates, and the library's
#'   values for the drug -- among them \code{MEAC} and \code{endCe}, the
#'   effect-site threshold of the recovery time that \code{simCpCe()}
#'   computes when \code{plotRecovery = TRUE}.
#'
#' @examples
#' PK <- stanpumpR::getDrugPK(
#'   drug = "remifentanil",
#'   weight = 70,
#'   height = 170,
#'   age = 50,
#'   sex = "male",
#'   stanpumpR::getDrugDefaults('remifentanil')
#' )
#'
#' @export
getDrugPK <- function(
  drug,
  weight,
  height,
  age,
  sex,
  drugDefaults = getDrugDefaults(drug),
  cyp2d6 = CYP2D6_DEFAULT,
  resolveMetabolite = TRUE,
  adjustToFFM = TRUE,
  osmolality = OSMOLALITY_DEFAULT,
  creatinine = NULL,
  cyp2c19 = CYP2C19_DEFAULT,
  cyp2c9 = CYP2C9_DEFAULT,
  cyp2b6 = CYP2B6_DEFAULT,
  pregnant = FALSE,
  # Appended after the pre-existing arguments so a positional call that passed
  # cyp2b6 or pregnant keeps its binding (getDrugPK() is exported).
  vkorc1 = VKORC1_DEFAULT,
  model = NULL,
  cyp4f2 = CYP4F2_DEFAULT,
  gestationalAge = NULL,
  albumin = NULL,
  ast = NULL,
  individual = NULL,
  libraryDefaults = NULL,
  metaboliteIndividual = NULL,
  physiology = NULL,
  pulmonaryHypertension = FALSE,
  offsetScale = 1,
  infection = INFECTION_DEFAULT,
  factorBaselines = NULL,
  race = RACE_DEFAULT,
  ethnicity = ETHNICITY_DEFAULT,
  # Appended LAST, after ethnicity, for the same reason as vkorc1 above: a
  # positional call that passed offsetScale, infection, factorBaselines, race
  # or ethnicity keeps its binding.  Inserted after pulmonaryHypertension it
  # shifted all five (CodeRabbit's review of PR 1504).
  heartFailure = FALSE
)
{
  drugList <- getDrugDefaultsGlobal()$Drug
  # A supplied model needs no library row: Single Paper Review builds its
  # drug in memory (R/paper-review-model.R, docs/paper-review.md).
  if (is.null(model) && !drug %in% drugList) stop("Unknown drug: ", drug)
  if (length(sex) != 1 || !sex %in% SEX_VALUES) {
    stop("Invalid sex: ", paste(sex, collapse = ", "),
         ". Must be one of: ", paste(SEX_VALUES, collapse = ", "))
  }
  if (length(cyp2d6) != 1 || !cyp2d6 %in% CYP2D6_VALUES) {
    stop("Invalid cyp2d6: ", paste(cyp2d6, collapse = ", "),
         ". Must be one of: ", paste(CYP2D6_VALUES, collapse = ", "))
  }
  if (length(cyp2c19) != 1 || !cyp2c19 %in% CYP2C19_VALUES) {
    stop("Invalid cyp2c19: ", paste(cyp2c19, collapse = ", "),
         ". Must be one of: ", paste(CYP2C19_VALUES, collapse = ", "))
  }
  if (length(cyp2c9) != 1 || !cyp2c9 %in% CYP2C9_VALUES) {
    stop("Invalid cyp2c9: ", paste(cyp2c9, collapse = ", "),
         ". Must be one of: ", paste(CYP2C9_VALUES, collapse = ", "))
  }
  if (length(vkorc1) != 1 || !vkorc1 %in% VKORC1_VALUES) {
    stop("Invalid vkorc1: ", paste(vkorc1, collapse = ", "),
         ". Must be one of: ", paste(VKORC1_VALUES, collapse = ", "))
  }
  if (length(cyp4f2) != 1 || !cyp4f2 %in% CYP4F2_VALUES) {
    stop("Invalid cyp4f2: ", paste(cyp4f2, collapse = ", "),
         ". Must be one of: ", paste(CYP4F2_VALUES, collapse = ", "))
  }
  if (length(cyp2b6) != 1 || !cyp2b6 %in% CYP2B6_VALUES) {
    stop("Invalid cyp2b6: ", paste(cyp2b6, collapse = ", "),
         ". Must be one of: ", paste(CYP2B6_VALUES, collapse = ", "))
  }
  # One library row: given the whole table (getDrugDefaultsGlobal()), every
  # field became a vector of hundreds and simCpCe() stopped later on
  # switch(PK$Concentration.Units, ...) (Carbon's repository audit,
  # 2026-11-18).  The drug's own row is taken where it is there.
  if (is.data.frame(drugDefaults) && nrow(drugDefaults) != 1L) {
    own <- drugDefaults[drugDefaults$Drug %in% drug, , drop = FALSE]
    if (nrow(own) != 1L)
      stop("drugDefaults must be the drug's one library row; ", nrow(own),
           " of the ", nrow(drugDefaults), " rows given are ", drug,
           "'s (Carbon's second repository audit, A2-F11).")
    drugDefaults <- own
  }
  pregnant <- checkPregnant(pregnant, sex)
  # The Patient Profile's Pulmonary hypertension, read only by the models of a
  # drug given both for pulmonary arterial hypertension and for something else
  # (sildenafil, tadalafil), whose patients' pharmacokinetics differ
  pulmonaryHypertension <- checkPulmonaryHypertension(pulmonaryHypertension)
  # The Patient Profile's Heart failure, read only by the models that fitted it
  # (ampicillin: clearance roughly halved; R/heartFailure.R)
  heartFailure <- checkHeartFailure(heartFailure)
  # The Patient Profile's Infection, read only by the models with an infection
  # term (R/infection.R)
  infection <- checkInfection(infection)
  # The Patient Profile's Race and Hispanic or Latino ethnicity, each read only
  # by the models with such a term (R/race.R)
  race <- checkRace(race)
  ethnicity <- checkEthnicity(ethnicity)
  if (!is_valid_number(osmolality, MIN_OSMOLALITY, MAX_OSMOLALITY)) {
    stop("Invalid osmolality: ", paste(osmolality, collapse = ", "),
         ". Must be a number between ", MIN_OSMOLALITY, " and ",
         MAX_OSMOLALITY, " mOsm/kg")
  }
  # An empty creatinine field reports NA: that means "not entered", the same
  # as NULL, and the models fall back to the assumed normal value.  NaN is
  # not blank: it falls through to the check below and is rejected.
  if (!is.null(creatinine) && length(creatinine) == 1 && is.na(creatinine) &&
      !(is.numeric(creatinine) && is.nan(creatinine)))
    creatinine <- NULL
  if (!is.null(creatinine) &&
      !is_valid_number(creatinine, MIN_CREATININE, MAX_CREATININE)) {
    stop("Invalid creatinine: ", paste(creatinine, collapse = ", "),
         ". Must be a number between ", MIN_CREATININE, " and ",
         MAX_CREATININE, " mg/dL, or NULL for the assumed normal value")
  }
  # The gestational age at birth is optional in the same way: blank (NA) is
  # NULL, a term birth; NaN is rejected.
  if (!is.null(gestationalAge) && length(gestationalAge) == 1 &&
      is.na(gestationalAge) &&
      !(is.numeric(gestationalAge) && is.nan(gestationalAge)))
    gestationalAge <- NULL
  if (!is.null(gestationalAge) &&
      !is_valid_number(gestationalAge, MIN_GESTATIONAL_AGE, MAX_GESTATIONAL_AGE)) {
    stop("Invalid gestationalAge: ", paste(gestationalAge, collapse = ", "),
         ". Must be a number of weeks between ", MIN_GESTATIONAL_AGE, " and ",
         MAX_GESTATIONAL_AGE, ", or NULL for a term birth")
  }
  # The serum albumin likewise: blank (NA) is NULL, the model's reference;
  # NaN is rejected.
  if (!is.null(albumin) && length(albumin) == 1 && is.na(albumin) &&
      !(is.numeric(albumin) && is.nan(albumin)))
    albumin <- NULL
  if (!is.null(albumin) &&
      !is_valid_number(albumin, MIN_ALBUMIN, MAX_ALBUMIN)) {
    stop("Invalid albumin: ", paste(albumin, collapse = ", "),
         ". Must be a number between ", MIN_ALBUMIN, " and ", MAX_ALBUMIN,
         " g/dL, or NULL for the model's reference value")
  }
  # And the AST, the same way.
  if (!is.null(ast) && length(ast) == 1 && is.na(ast) &&
      !(is.numeric(ast) && is.nan(ast)))
    ast <- NULL
  if (!is.null(ast) && !is_valid_number(ast, MIN_AST, MAX_AST)) {
    stop("Invalid ast: ", paste(ast, collapse = ", "),
         ". Must be a number between ", MIN_AST, " and ", MAX_AST,
         " U/L, or NULL for the model's reference value")
  }

  # And the clotting-factor baselines (R/factorBaselines.R): a named list,
  # each entry blank or within its field's bounds.
  factorBaselines <- checkFactorBaselines(factorBaselines)

  # Every model takes the four patient covariates.  A pharmacogenetic
  # phenotype goes only to models that name it, so that a drug whose kinetics
  # depend on one can add it to its signature without every other drug model
  # having to change, and so that a model taking only ... is not handed an
  # argument it cannot forward.
  #
  # Both lookups below must search the SAME place, and get() is used rather
  # than match.fun() for exactly that reason.  exists() and get() default to
  # the calling frame, whose enclosure is this package's namespace, so they
  # find the drug functions whether the package is loaded or installed.
  # match.fun() does not: it searches parent.frame(2), the environment of
  # getDrugPK's own CALLER.  Under devtools::load_all() the drug functions
  # happen to be visible there and it resolved; in an installed package they
  # are internal and the caller is the user's workspace, so it failed with
  # "object 'remifentanil' of mode 'function' was not found".
  #
  # That combination passed all 1504 tests and broke R CMD check on four
  # platforms, because nothing in the suite runs against an installed
  # package.  Two lookups of the same name, one line apart, resolving in
  # different environments.
  covariates <- list(weight = weight, height = height, age = age, sex = sex)
  if (exists(drug, mode = "function") &&
      "cyp2d6" %in% names(formals(get(drug, mode = "function"))))
    covariates$cyp2d6 <- cyp2d6
  if (exists(drug, mode = "function") &&
      "cyp2c19" %in% names(formals(get(drug, mode = "function"))))
    covariates$cyp2c19 <- cyp2c19
  if (exists(drug, mode = "function") &&
      "cyp2c9" %in% names(formals(get(drug, mode = "function"))))
    covariates$cyp2c9 <- cyp2c9
  if (exists(drug, mode = "function") &&
      "vkorc1" %in% names(formals(get(drug, mode = "function"))))
    covariates$vkorc1 <- vkorc1
  if (exists(drug, mode = "function") &&
      "cyp4f2" %in% names(formals(get(drug, mode = "function"))))
    covariates$cyp4f2 <- cyp4f2
  if (exists(drug, mode = "function") &&
      "cyp2b6" %in% names(formals(get(drug, mode = "function"))))
    covariates$cyp2b6 <- cyp2b6
  # Likewise the fat-free-mass switch: every drug model in the library
  # declares it, but a mocked model taking only ... need not.
  if (exists(drug, mode = "function") &&
      "adjustToFFM" %in% names(formals(get(drug, mode = "function"))))
    covariates$adjustToFFM <- adjustToFFM
  # And the baseline serum osmolality, which only an osmotic agent reads.
  if (exists(drug, mode = "function") &&
      "osmolality" %in% names(formals(get(drug, mode = "function"))))
    covariates$osmolality <- osmolality
  # And the serum creatinine, which only the renally cleared models read.
  if (exists(drug, mode = "function") &&
      "creatinine" %in% names(formals(get(drug, mode = "function"))))
    covariates["creatinine"] <- list(creatinine)
  # And the gestational age at birth, which only the neonatal models read.
  if (exists(drug, mode = "function") &&
      "gestationalAge" %in% names(formals(get(drug, mode = "function"))))
    covariates["gestationalAge"] <- list(gestationalAge)
  # And the serum albumin, which only the models with an albumin term read.
  if (exists(drug, mode = "function") &&
      "albumin" %in% names(formals(get(drug, mode = "function"))))
    covariates["albumin"] <- list(albumin)
  # And the AST, which only the models with an AST term read.
  if (exists(drug, mode = "function") &&
      "ast" %in% names(formals(get(drug, mode = "function"))))
    covariates["ast"] <- list(ast)
  # And the pregnancy flag, which only the models with a measured change in
  # pregnancy read (R/pregnancy.R, inst/extdata/pregnancyRegistry.csv).
  if (exists(drug, mode = "function") &&
      "pregnant" %in% names(formals(get(drug, mode = "function"))))
    covariates$pregnant <- pregnant
  # And the pulmonary hypertension flag, which only the models of a drug with
  # a separate PAH population read (Steven L. Shafer, 2026-11-17).
  if (exists(drug, mode = "function") &&
      "pulmonaryHypertension" %in% names(formals(get(drug, mode = "function"))))
    covariates$pulmonaryHypertension <- pulmonaryHypertension
  # And the heart failure flag, which only the models that fitted it read
  # (Steven L. Shafer, 2026-12-31; R/heartFailure.R).
  if (exists(drug, mode = "function") &&
      "heartFailure" %in% names(formals(get(drug, mode = "function"))))
    covariates$heartFailure <- heartFailure
  # And the infection, which only the models with an infection term read
  # (Steven L. Shafer, 2026-11-18; R/infection.R).
  if (exists(drug, mode = "function") &&
      "infection" %in% names(formals(get(drug, mode = "function"))))
    covariates$infection <- infection
  # And the race and ethnicity, which only the models with such a term read
  # (Steven L. Shafer, 2026-11-29; R/race.R).
  if (exists(drug, mode = "function") &&
      "race" %in% names(formals(get(drug, mode = "function"))))
    covariates$race <- race
  if (exists(drug, mode = "function") &&
      "ethnicity" %in% names(formals(get(drug, mode = "function"))))
    covariates$ethnicity <- ethnicity
  # And the patient's own clotting-factor activity, which only the factor
  # concentrates read, each its own factor's (R/factorBaselines.R)
  covariates <- c(covariates, factorBaselineArgs(drug, factorBaselines))
  # And the buprenorphine onset/offset speed (a biophase tPeak multiplier),
  # which only a model with an offsetScale term reads (PROTOTYPE, Shafer
  # 2026-11-20; R/opioidReceptorInteraction.R).
  if (exists(drug, mode = "function") &&
      "offsetScale" %in% names(formals(get(drug, mode = "function"))))
    covariates$offsetScale <- offsetScale
  # Dispatch on the name, not the resolved function, so that a drug with no
  # covariate function at all -- an inhaled gas, which belongs on the gas path
  # and never reaches here -- still fails with R's own "could not find
  # function", which is what test-gas-routing.R pins.
  pediatricScalingTraceReset()
  X <- if (is.null(model)) do.call(drug, covariates) else model
  # An adult model's clearance scaled to a child under 5 by size alone
  # (R/pediatricScaling.R): read before anything else calls a model
  adultScalingInChild <- is.null(model) &&
    pediatricScalingFlag(drug, X[["modelChosen"]], pediatricScalingTraceRecorded())
  adultScalingRoutes <- pediatricScalingTraceRoutes()
  # The Bayesian update (R/bayesian.R): the patient's own clearance and
  # volume, estimated from measured concentrations, as multiples of the
  # model's.  Applied to the model's parameters before anything is derived
  # from them, so every engine, the effect site and the metabolite see the
  # individual's drug.
  individual <- validateIndividual(individual, drug)
  if (!is.null(individual[["parameters", exact = TRUE]])) {
    problem <- pkParameterProblem(X)
    if (!is.null(problem))
      stop("PK multipliers are not available for ", drug, ": ", problem, ".")
  }
  if (!is.null(individual)) X <- individualizeModel(X, individual)
  # With PK multipliers ke0 is solved again from the model's tPeak on the
  # changed disposition (below), as for the Bayesian individual: the time
  # to peak effect is a clinical observation, and it anchors the
  # equilibration of plasma and effect site in the patient as observed.
  # The physiology sliders (R/physiology.R): liver function, renal function,
  # cardiac output and GI absorption change this drug's parameters here,
  # before anything below reads them, if the drug has an applied row in
  # inst/extdata/physiologyParameters.csv.  ke0 is the normal one scaled by
  # cardiac output (brain flow), so it is solved first, from the unchanged
  # model.  It acts after the Bayesian update above: the individual's
  # drug is the starting point of the what-if.
  physiology <- checkPhysiology(physiology)
  physiologyApplies <- !physiologyIsNormal(physiology) && !is.null(physiologyRow(drug))
  # A drug whose model the program chooses by population (R/modelSelection.R)
  # may choose, for this patient, a candidate the sliders cannot scale
  # (vincristinePediatric's target binding, cyclophosphamideMcCune's
  # autoinduction, oxaliplatinBastian's biliary store): the row then does not
  # apply to this patient, and the panel says so (slidersSkipped).
  slidersSkipped <- FALSE
  if (physiologyApplies && physiologyUnsupported(X) && !is.null(X$modelChosen))
  {
    physiologyApplies <- FALSE
    slidersSkipped <- TRUE
  }
  if (physiologyApplies)
  {
    if (physiologyUnsupported(X))
      stop("Internal error: ", drug, " has a physiology row, but its model ",
           "carries elimination the physiology sliders cannot scale.")
    nominalKe0 <- NULL
    if (!is.null(X$ke0) && is_valid_number(X$ke0) && X$ke0 > 0)
    {
      # A model that supplies ke0 (etomidate): every set starts from it.
      nominalKe0 <- lapply(X$PK, function(set) X$ke0)
    } else if (isTRUE(X[["tPeak", exact = TRUE]] > 0))
    {
      nominal <- getDrugPK(
        drug = drug, weight = weight, height = height, age = age, sex = sex,
        drugDefaults = drugDefaults, cyp2d6 = cyp2d6, resolveMetabolite = FALSE,
        adjustToFFM = adjustToFFM, osmolality = osmolality,
        creatinine = creatinine, cyp2c19 = cyp2c19, cyp2c9 = cyp2c9,
        cyp2b6 = cyp2b6, pregnant = pregnant, vkorc1 = vkorc1, model = X,
        cyp4f2 = cyp4f2, gestationalAge = gestationalAge, infection = infection,
        race = race, ethnicity = ethnicity
      )
      nominalKe0 <- lapply(nominal$PK, function(set) set$ke0)
    }
    X <- applyPhysiology(X, physiologyRow(drug), physiology, nominalKe0)
  }
  # A subcutaneous model writes its absorption as ka_SC and the rest; the
  # engines carry it on the tissue-depot (RA) fields.  See R/subcutaneous.R.
  tissueRoute <- modelTissueRoute(X$PK)
  # Exenatide's subcutaneous absorption is in its Michaelis-Menten block.
  if (!is.null(X$michaelisMenten$saturableSC)) tissueRoute <- ROUTE_SC
  X$PK <- lapply(X$PK, subcutaneousToTissueDepot, drug = drug)
  # An oral dose released at a constant rate into the gut before it is
  # absorbed (canagliflozin, Hoeben 2016): carried on the tissue depot, whose
  # zero-order release into the depot is already exact.  See
  # oralReleaseToTissueDepot() in R/subcutaneous.R.
  zeroOrderPO <- validateZeroOrderPO(X$zeroOrderPO, X, drug)
  if (!is.null(zeroOrderPO))
  {
    X$PK <- lapply(X$PK, oralReleaseToTissueDepot)
    X$zeroOrderSC <- list(fraction = zeroOrderPO$fraction, duration = zeroOrderPO$duration,
                          into = zeroOrderPO$into, lag = zeroOrderPO$lag)
  }
  zeroOrderSC <- validateZeroOrderSC(X$zeroOrderSC, X$PK, drug)
  # A continuous enteral infusion through the gut's absorption (the levodopa
  # intestinal gels; R/enteral.R).  A drug absorbed through a transit chain
  # takes the rate into the head of its chain (R/advanceTransitChain.R); any
  # other is carried on the tissue depot, like the oral release above.
  enteralInfusion <- validateEnteralInfusion(X$enteralInfusion, X, drug)
  if (enteralInfusion && is.null(X$transitChain))
    X$PK <- lapply(X$PK, oralReleaseToTissueDepot)

  # Zero-order oral release (carvedilol, R/oral-zero-order.R): validated and
  # its incompatibilities refused up front, before the absorption checks
  # below, so that a drug declaring both gets told which combination is the
  # problem rather than that it has no first-order oral absorption.  Each of
  # these paths reads or rewrites the oral dose rows itself, and a zero-order
  # release leaves no row flagged PO for them to act on.
  # An ACTIVE first-order oral depot is refused too: expandOralZeroOrder()
  # rewrites the PO rows as rate rows, which the depot path no longer sees, so
  # a ka_PO declared beside a zero-order release would be silently ignored
  # rather than applied.  Only a positive ka is a depot -- a model that writes
  # ka_PO = 0 to say it has none is not declaring two absorption models -- and
  # tlag_PO alone opens no depot, so neither is rejected.  Pulsed release is
  # refused for the same reason: expandOralPulses() runs first and turns each
  # pulse into an ordinary PO row, which this mode would then release at a
  # constant rate instead of with the pulse's own absorption.
  zeroOrder <- validateOralZeroOrder(X$oralZeroOrder, drug)
  firstOrderPO <- any(vapply(X$PK, function(set)
    isTRUE(set$ka_PO > 0) || isTRUE(set$ka_PO2 > 0), logical(1)))
  if (!is.null(zeroOrder) &&
      (!is.null(X$metabolite) || !is.null(X$oralFormulations) ||
       !is.null(X$oralSaturation) || !is.null(X$sublingualSaturation) ||
       !is.null(X$parallelSystems) || !is.null(X$michaelisMenten) ||
       !is.null(X$osmotic) || !is.null(X$molar) ||
       !is.null(X$oralPulses) || firstOrderPO))
    stop("Invalid oralZeroOrder for ", drug, ": not available with an active ",
         "metabolite, several oral formulations, saturable oral or ",
         "sublingual absorption, parallel systems, Michaelis-Menten ",
         "elimination, an osmotic or molar dose basis, pulsed oral release, ",
         "or an active first-order oral depot.")
  tPeak <- X[["tPeak", exact = TRUE]]   # exact: X$tPeak would match tPeakRoute
  # A model that supplies ke0 directly may leave tPeak out altogether (NULL):
  # the time to peak effect is then solved below, per PK set, as the moment
  # the effect site peaks after a bolus with that ke0 and that disposition.
  # The TCI controller searches out to tPeak and vdPeakEffect is read at it,
  # so a model with a published ke0 still gets a true tPeak rather than a
  # placeholder.  Minto's remifentanil, whose ke0 is a function of age
  # (R/alternativeModels.R), is the case.  A tPeak of 0 beside a ke0
  # (desmetramadol) still means what it did: no tPeak is reported.
  solveTPeak <- is.null(tPeak)
  if (solveTPeak) {
    if (is.null(X$ke0) || !is_valid_number(X$ke0) || X$ke0 <= 0)
      stop("No tPeak for ", drug, ": a model may leave tPeak out only when it supplies ke0.")
    tPeak <- 0
  }
  tPeakSolved <- list()
  # A ke0 held at its value at normal physiology (above) moves the time to
  # peak effect, which is then solved per set as for a model that gave ke0.
  if (any(vapply(X$PK, function(set) isTRUE(set$ke0Physiology > 0), logical(1))))
    solveTPeak <- TRUE
  # Which curve tPeak was measured against.  Defaults to the intravenous
  # bolus, which is what every drug in the library assumed before oral-only
  # drugs arrived, so no existing model changes.
  tPeakRoute <- if (is.null(X$tPeakRoute)) ROUTE_IV else X$tPeakRoute
  if (length(tPeakRoute) != 1 || !tPeakRoute %in% TPEAK_ROUTES) {
    stop("Invalid tPeakRoute for ", drug, ": ", paste(tPeakRoute, collapse = ", "),
         ". Must be one of: ", paste(TPEAK_ROUTES, collapse = ", "))
  }

  events <- names(X$PK)
  # Each event's set, by name.  Built as a list: assign()ed into this frame,
  # which is not hashed, and gathered back with get0(), the sets cost time
  # in the square of their number, and an antiseizure interaction makes one
  # set per segment of its multiplier, hundreds over a year (19.5 of the 84
  # seconds of six interacting drugs over 52 weeks; found checking Carbon's
  # second UI audit, 2026-11-15, F3).  An event named like a local variable
  # (v1) also overwrote it.
  sets <- list()
  for (event in events)
  {
    v1  <- X$PK[[event]]$v1
    v2  <- X$PK[[event]]$v2
    v3  <- X$PK[[event]]$v3
    cl1 <- X$PK[[event]]$cl1
    cl2 <- X$PK[[event]]$cl2
    cl3 <- X$PK[[event]]$cl3
    checkDispositionFinite(drug, event,
                           list(v1 = v1, v2 = v2, v3 = v3, cl1 = cl1, cl2 = cl2, cl3 = cl3))

    # Note on Oral, IM, and IN route PK #
    # Oral is (for now) state 4 for plasma and state 5 for effect site #
    # IM is state 5 for plasma and state 6 for effect site #
    # IN is state 6 for plasma and state 7 for effect site #
    # Plan to change these to make the code clearer:       #
    # For IV, states 1-3 for plasma, states 1-4 for effect site #
    # PO will add state_PO, associated with ka_PO #
    # IM will add state_IM, associated with ka_IM #
    # IN will add state_IN, associated with ka_IN #
    # RA will add state_RA, associated with ka_RA #

    # Set up PK for oral delivery
    if (is.null(X$PK[[event]]$ka_PO))
    {
      ka_PO <- 0
      bioavailability_PO <- 0
      tlag_PO <- 0
    } else {
      ka_PO <- X$PK[[event]]$ka_PO
      if (is.null(X$PK[[event]]$bioavailability_PO))
      {
        bioavailability_PO <- 1
      } else {
        bioavailability_PO <- X$PK[[event]]$bioavailability_PO
      }
      if (is.null(X$PK[[event]]$tlag_PO))
      {
        tlag_PO <- 0
      } else {
        tlag_PO <- X$PK[[event]]$tlag_PO
      }
    }

    # Set up PK for IM delivery
    if (is.null(X$PK[[event]]$ka_IM))
    {
      ka_IM <- 0
      bioavailability_IM <- 0
      tlag_IM <- 0
    } else {
      ka_IM <- X$PK[[event]]$ka_IM
      if (is.null(X$PK[[event]]$bioavailability_IM))
      {
        bioavailability_IM <- 1
      } else {
        bioavailability_IM <- X$PK[[event]]$bioavailability_IM
      }
      if (is.null(X$PK[[event]]$tlag_IM))
      {
        tlag_IM <- 0
      } else {
        tlag_IM <- X$PK[[event]]$tlag_IM
      }
    }

    # Set up PK for IN delivery
    if (is.null(X$PK[[event]]$ka_IN))
    {
      ka_IN <- 0
      bioavailability_IN <- 0
      tlag_IN <- 0
    } else {
      ka_IN <- X$PK[[event]]$ka_IN
      if (is.null(X$PK[[event]]$bioavailability_IN))
      {
        bioavailability_IN <- 1
      } else {
        bioavailability_IN <- X$PK[[event]]$bioavailability_IN
      }
      if (is.null(X$PK[[event]]$tlag_IN))
      {
        tlag_IN <- 0
      } else {
        tlag_IN <- X$PK[[event]]$tlag_IN
      }
    }

    # Set up PK for sublingual delivery, exactly as the routes above
    if (is.null(X$PK[[event]]$ka_SL))
    {
      ka_SL <- 0
      bioavailability_SL <- 0
      tlag_SL <- 0
    } else {
      ka_SL <- X$PK[[event]]$ka_SL
      bioavailability_SL <- if (is.null(X$PK[[event]]$bioavailability_SL)) 1 else X$PK[[event]]$bioavailability_SL
      tlag_SL <- if (is.null(X$PK[[event]]$tlag_SL)) 0 else X$PK[[event]]$tlag_SL
    }

    # Set up PK for regional anesthesia (RA): a local anesthetic injected into
    # tissue and absorbed first-order into the systemic circulation.
    if (is.null(X$PK[[event]]$ka_RA))
    {
      ka_RA <- 0
      bioavailability_RA <- 0
      tlag_RA <- 0
    } else {
      ka_RA <- X$PK[[event]]$ka_RA
      if (is.null(X$PK[[event]]$bioavailability_RA))
      {
        bioavailability_RA <- 1
      } else {
        bioavailability_RA <- X$PK[[event]]$bioavailability_RA
      }
      if (is.null(X$PK[[event]]$tlag_RA))
      {
        tlag_RA <- 0
      } else {
        tlag_RA <- X$PK[[event]]$tlag_RA
      }
    }

    # An optional slow second tissue depot for RA (parallel first-order
    # absorption).  The drug declares ka_RA_slow (1/min) and
    # fraction_RA_slow, the share of the ABSORBED dose that goes through the
    # slow depot.  Internally that is a second route, "RAslow", fed by the
    # same RA dose rows (simCpCe() duplicates them), with the bioavailability
    # split between the two depots and the same lag:
    #     bioavailability_RA     = F x (1 - fraction_RA_slow)
    #     bioavailability_RAslow = F x fraction_RA_slow
    ka_RAslow <- 0
    bioavailability_RAslow <- 0
    tlag_RAslow <- 0
    if (ka_RA > 0 && !is.null(X$PK[[event]]$ka_RA_slow))
    {
      slow <- X$PK[[event]]$fraction_RA_slow
      if (!is_valid_number(X$PK[[event]]$ka_RA_slow) || X$PK[[event]]$ka_RA_slow <= 0 ||
          !is_valid_number(slow, 0, 1))
        stop("Invalid slow RA depot for ", drug, ": needs ka_RA_slow > 0 and ",
             "fraction_RA_slow between 0 and 1.")
      ka_RAslow <- X$PK[[event]]$ka_RA_slow
      bioavailability_RAslow <- bioavailability_RA * slow
      bioavailability_RA <- bioavailability_RA * (1 - slow)
      # The slow depot's own lag, when it has one (a premixed insulin whose
      # two components are absorbed with different lags); otherwise the fast
      # depot's.
      tlag_RAslow <- if (is.null(X$PK[[event]]$tlag_RA_slow)) tlag_RA else
        X$PK[[event]]$tlag_RA_slow
      if (!is_valid_number(tlag_RAslow, 0, Inf))
        stop("Invalid slow tissue depot lag for ", drug, ".")
    }

    # A zero-order share of each subcutaneous dose that enters the
    # circulation directly (R/subcutaneous.R): the depots get the rest of the
    # dose, and simCpCe() adds the share as a rate into the central
    # compartment.
    if (!is.null(zeroOrderSC) && zeroOrderSC$into == "central")
    {
      zeroOrderSC$share <- bioavailability_RA + bioavailability_RAslow
      bioavailability_RA     <- bioavailability_RA     * (1 - zeroOrderSC$fraction)
      bioavailability_RAslow <- bioavailability_RAslow * (1 - zeroOrderSC$fraction)
      zeroOrderSC$share <- zeroOrderSC$share * zeroOrderSC$fraction
    }

    # An optional second oral depot (parallel first-order absorption with a
    # lag of its own).  The drug declares ka_PO2 (1/min), fraction_PO2, the
    # share of the ABSORBED oral dose that goes through it, and optionally
    # tlag_PO2 (min; the oral lag if absent).  Internally that is a second
    # route, "PO2", fed by the same oral dose rows (simCpCe() duplicates
    # them), with the bioavailability split between the two depots:
    #     bioavailability_PO  = F x (1 - fraction_PO2)
    #     bioavailability_PO2 = F x fraction_PO2
    # Diclofenac (two lagged absorption paths, Standing 2011) is the example.
    ka_PO2 <- 0
    bioavailability_PO2 <- 0
    tlag_PO2 <- 0
    if (ka_PO > 0 && !is.null(X$PK[[event]]$ka_PO2))
    {
      share <- X$PK[[event]]$fraction_PO2
      lag2 <- X$PK[[event]]$tlag_PO2
      if (is.null(lag2)) lag2 <- tlag_PO
      if (!is_valid_number(X$PK[[event]]$ka_PO2) || X$PK[[event]]$ka_PO2 <= 0 ||
          !is_valid_number(share, 0, 1) || !is_valid_number(lag2, 0, Inf))
        stop("Invalid second oral depot for ", drug, ": needs ka_PO2 > 0, ",
             "fraction_PO2 between 0 and 1 and tlag_PO2 >= 0.")
      ka_PO2 <- X$PK[[event]]$ka_PO2
      bioavailability_PO2 <- bioavailability_PO * share
      bioavailability_PO <- bioavailability_PO * (1 - share)
      tlag_PO2 <- lag2
    }

    if (is.null(X$PK[[event]]$customFunction))
    {
      customFunction <- ""
    } else {
      customFunction <- X$PK[[event]]$customFunction
    }


    k10 <- cl1 / v1
    k12 <- cl2 / v1
    k13 <- cl3 / v1
    k21 <- cl2 / v2
    k31 <- cl3 / v3

    roots <- cube(k10, k12, k13, k21, k31)
    lambda_1 <- roots[1]
    lambda_2 <- roots[2]
    lambda_3 <- roots[3]

    # Bolus Delivery
    p_coef_bolus_l1  <- 0
    p_coef_bolus_l2  <- 0
    p_coef_bolus_l3  <- 0

    e_coef_bolus_l1  <- 0
    e_coef_bolus_l2  <- 0
    e_coef_bolus_l3  <- 0
    e_coef_bolus_ke0 <- 0

    # Infusion delivery
    p_coef_infusion_l1  <- 0
    p_coef_infusion_l2  <- 0
    p_coef_infusion_l3  <- 0

    e_coef_infusion_l1  <- 0
    e_coef_infusion_l2  <- 0
    e_coef_infusion_l3  <- 0
    e_coef_infusion_ke0 <- 0

    # PO Delivery
    p_coef_PO_l1  <- 0
    p_coef_PO_l2  <- 0
    p_coef_PO_l3  <- 0
    p_coef_PO_ka <- 0

    e_coef_PO_l1  <- 0
    e_coef_PO_l2  <- 0
    e_coef_PO_l3  <- 0
    e_coef_PO_ke0 <- 0
    e_coef_PO_ka  <- 0

    # IM Delivery
    p_coef_IM_l1  <- 0
    p_coef_IM_l2  <- 0
    p_coef_IM_l3  <- 0
    p_coef_IM_ka  <- 0

    e_coef_IM_l1  <- 0
    e_coef_IM_l2  <- 0
    e_coef_IM_l3  <- 0
    e_coef_IM_ke0 <- 0
    e_coef_IM_ka  <- 0

    # IN Delivery
    p_coef_IN_l1  <- 0
    p_coef_IN_l2  <- 0
    p_coef_IN_l3  <- 0
    p_coef_IN_ka  <- 0

    e_coef_IN_l1  <- 0
    e_coef_IN_l2  <- 0
    e_coef_IN_l3  <- 0
    e_coef_IN_ke0 <- 0
    e_coef_IN_ka  <- 0

    # SL Delivery
    p_coef_SL_l1  <- 0
    p_coef_SL_l2  <- 0
    p_coef_SL_l3  <- 0
    p_coef_SL_ka  <- 0

    e_coef_SL_l1  <- 0
    e_coef_SL_l2  <- 0
    e_coef_SL_l3  <- 0
    e_coef_SL_ke0 <- 0
    e_coef_SL_ka  <- 0

    # RA Delivery
    p_coef_RA_l1  <- 0
    p_coef_RA_l2  <- 0
    p_coef_RA_l3  <- 0
    p_coef_RA_ka  <- 0

    e_coef_RA_l1  <- 0
    e_coef_RA_l2  <- 0
    e_coef_RA_l3  <- 0
    e_coef_RA_ke0 <- 0
    e_coef_RA_ka  <- 0

    # RA slow depot Delivery
    p_coef_RAslow_l1  <- 0
    p_coef_RAslow_l2  <- 0
    p_coef_RAslow_l3  <- 0
    p_coef_RAslow_ka  <- 0

    e_coef_RAslow_l1  <- 0
    e_coef_RAslow_l2  <- 0
    e_coef_RAslow_l3  <- 0
    e_coef_RAslow_ke0 <- 0
    e_coef_RAslow_ka  <- 0

    # Second oral depot Delivery
    p_coef_PO2_l1  <- 0
    p_coef_PO2_l2  <- 0
    p_coef_PO2_l3  <- 0
    p_coef_PO2_ka  <- 0

    e_coef_PO2_l1  <- 0
    e_coef_PO2_l2  <- 0
    e_coef_PO2_l3  <- 0
    e_coef_PO2_ke0 <- 0
    e_coef_PO2_ka  <- 0

    if (k31 > 0)
    {
      p_coef_bolus_l1 <- (k21 - lambda_1) * (k31 - lambda_1) /
        (lambda_1 - lambda_2) /
        (lambda_1 - lambda_3) / v1
      p_coef_bolus_l2 <- (k21 - lambda_2) * (k31 - lambda_2) /
        (lambda_2 - lambda_1) /
        (lambda_2 - lambda_3) /
        v1
      p_coef_bolus_l3 <- (k21 - lambda_3) * (k31 - lambda_3) /
        (lambda_3 - lambda_2) /
        (lambda_3 - lambda_1) /
        v1
    } else {
      if (lambda_2 > 0)
      {
        p_coef_bolus_l1 <- (k21 - lambda_1) / (lambda_2 - lambda_1) / v1
        p_coef_bolus_l2 <- (k21 - lambda_2) / (lambda_1 - lambda_2) / v1
      } else {
        # One compartment.  Cp(0) = dose / v1, so the coefficient is 1/v1.
        # This branch previously divided by lambda_1 as well, which inflated
        # every concentration by 1/k10.  No drug in the library reached it
        # until codeine, whose disposition is identified only as CL and Vss.
        p_coef_bolus_l1 <- 1 / v1
      }
    }

    p_coef_infusion_l1 <- p_coef_bolus_l1 / lambda_1
    if (lambda_2 > 0) p_coef_infusion_l2 <- p_coef_bolus_l2 / lambda_2
    if (lambda_3 > 0) p_coef_infusion_l3 <- p_coef_bolus_l3 / lambda_3

    # Every closed-form coefficient below divides by a difference of two rate
    # constants (ka - lambda_i, ke0 - lambda_i, ka - ke0): an exact tie is a
    # division by zero, and the t exp(-lambda t) form it would need is not
    # carried.  So each absorption and effect-site rate constant is nudged off
    # any rate it ties with (separateEigenvalues(), a relative 1e-8, far below
    # the precision of any published parameter) HERE, once, and the nudged
    # values go into the returned PK set, so that every engine, the recovery
    # search, the TCI schedule and the metabolite fold all see rates that are
    # already separate.  (Steven L. Shafer, 2026-10-12: "exponents cannot be
    # identical or you get a divide by zero"; generalised from the ka guard in
    # advanceClosedForm1() and the metabolite convolution.)  ke0 gets the same
    # treatment once it is known, below.
    lambdas <- c(lambda_1, lambda_2, lambda_3)
    ka_PO     <- separateEigenvalues(ka_PO,     lambdas)
    ka_PO2    <- separateEigenvalues(ka_PO2,    lambdas)
    ka_IM     <- separateEigenvalues(ka_IM,     lambdas)
    ka_IN     <- separateEigenvalues(ka_IN,     lambdas)
    ka_SL     <- separateEigenvalues(ka_SL,     lambdas)
    ka_RA     <- separateEigenvalues(ka_RA,     lambdas)
    ka_RAslow <- separateEigenvalues(ka_RAslow, lambdas)

    # find ke0 from tPeak
    #
    # ke0 is whatever makes the peak EFFECT SITE concentration fall at tPeak.
    # Which plasma curve that peak is measured against matters: a tPeak
    # observed after an intravenous bolus has to be solved against the bolus
    # response, and one observed after an oral dose against the ORAL response.
    #
    # Solving an oral tPeak against the bolus curve counts the absorption
    # delay twice, because the oral curve already peaks late.  For hydrocodone
    # that error is about 24 minutes.  An oral tPeak is counted from the
    # dose, so the solve carries the drug's absorption lag (pregabalin's is
    # 19 min); without it the effect site would peak one lag late.
    if (isTRUE(X$PK[[event]]$ke0Physiology > 0))
    {
      ke0 <- X$PK[[event]]$ke0Physiology
    } else if (!is.null(X$ke0) && X$ke0 > 0)
    {
      # A drug may supply ke0 directly, which is the escape hatch for a time
      # to peak effect defined against a curve this function cannot build.
      # Desmetramadol is the case: it is never dosed, and its peak effect is
      # observed after an oral dose of its PARENT, so the driving curve is
      # the metabolite profile formed from tramadol.  That profile depends on
      # tramadol's absorption and formation, neither of which is in scope
      # here, because the metabolite's own PK is resolved before the parent's
      # coefficients are built.  The drug file records the tPeak it was
      # solved for and how.
      ke0 <- X$ke0
    } else if (tPeak > 0)
    {
      if (identical(tPeakRoute, ROUTE_PO))
      {
        ke0 <- ke0FromTPeak(
          tPeak = tPeak,
          coef = c(p_coef_bolus_l1, p_coef_bolus_l2, p_coef_bolus_l3) *
                 ka_PO / (ka_PO - c(lambda_1, lambda_2, lambda_3)) *
                 bioavailability_PO,
          lambda = c(lambda_1, lambda_2, lambda_3),
          ka = ka_PO,
          drug = drug,
          lag = tlag_PO
        )
      } else {
        ke0 <- ke0FromTPeakBolus(
          tPeak = tPeak,
          coef = c(p_coef_bolus_l1, p_coef_bolus_l2, p_coef_bolus_l3),
          lambda = c(lambda_1, lambda_2, lambda_3)
        )
      }
    } else {
      ke0 <- 0
    }

    if (ke0 > 0)
    {
      # See the note above: ke0 off the eigenvalues, and the absorption rates
      # off ke0 as well (a ka that ties with ke0 divides e_coef_*_ke0 by zero).
      ke0       <- separateEigenvalues(ke0, lambdas)
      ka_PO     <- separateEigenvalues(ka_PO,     ke0)
      ka_PO2    <- separateEigenvalues(ka_PO2,    ke0)
      ka_IM     <- separateEigenvalues(ka_IM,     ke0)
      ka_IN     <- separateEigenvalues(ka_IN,     ke0)
      ka_SL     <- separateEigenvalues(ka_SL,     ke0)
      ka_RA     <- separateEigenvalues(ka_RA,     ke0)
      ka_RAslow <- separateEigenvalues(ka_RAslow, ke0)

      e_coef_bolus_l1 <- p_coef_bolus_l1 / (ke0 - lambda_1) * ke0
      e_coef_infusion_l1 <- e_coef_bolus_l1 / lambda_1

      if (lambda_2 > 0)
      {
        e_coef_bolus_l2 <-  p_coef_bolus_l2 / (ke0 - lambda_2) * ke0
        e_coef_infusion_l2 <- e_coef_bolus_l2 / lambda_2
      }
      if (lambda_3 > 0)
      {
        e_coef_bolus_l3 <- p_coef_bolus_l3 / (ke0 - lambda_3) * ke0
        e_coef_infusion_l3 <- if (lambda_3 > 0) e_coef_bolus_l3 / lambda_3
      }
      e_coef_bolus_ke0 <- - e_coef_bolus_l1 - e_coef_bolus_l2 - e_coef_bolus_l3
      e_coef_infusion_ke0 <- e_coef_bolus_ke0 / ke0
    }

    # The time to peak effect of a model that gave ke0 and no tPeak (above)
    if (solveTPeak && ke0 > 0)
    {
      tPeak <- if (identical(tPeakRoute, ROUTE_PO) && (ka_PO > 0 || ka_PO2 > 0)) {
        # An oral tPeak (the physiology sliders moving ke0 of such a model)
        # is the peak of the effect site after an oral dose, counted from the
        # dose: every depot that carries drug, each with its own lag
        # (CodeRabbit on #727).
        oralEffectSitePeakTime(
          c(p_coef_bolus_l1, p_coef_bolus_l2, p_coef_bolus_l3),
          c(lambda_1, lambda_2, lambda_3), ke0,
          depots = list(list(ka = ka_PO, F = bioavailability_PO, lag = tlag_PO),
                        list(ka = ka_PO2, F = bioavailability_PO2, lag = tlag_PO2)))
      } else {
        effectSitePeakTime(
          c(p_coef_bolus_l1, p_coef_bolus_l2, p_coef_bolus_l3),
          c(lambda_1, lambda_2, lambda_3),
          ke0
        )
      }
      tPeakSolved[[event]] <- tPeak
    }

    if (ka_PO > 0)
    {
      p_coef_PO_l1   <- p_coef_bolus_l1 / (ka_PO - lambda_1) * ka_PO * bioavailability_PO
      p_coef_PO_l2   <- p_coef_bolus_l2 / (ka_PO - lambda_2) * ka_PO * bioavailability_PO
      p_coef_PO_l3   <- p_coef_bolus_l3 / (ka_PO - lambda_3) * ka_PO * bioavailability_PO
      p_coef_PO_ka   <- - p_coef_PO_l1 - p_coef_PO_l2 - p_coef_PO_l3

      e_coef_PO_l1   <- e_coef_bolus_l1 / (ka_PO - lambda_1) * ka_PO * bioavailability_PO
      e_coef_PO_l2   <- e_coef_bolus_l2 / (ka_PO - lambda_2) * ka_PO * bioavailability_PO
      e_coef_PO_l3   <- e_coef_bolus_l3 / (ka_PO - lambda_3) * ka_PO * bioavailability_PO
      e_coef_PO_ke0  <- e_coef_bolus_ke0 / (ka_PO - ke0)     * ka_PO * bioavailability_PO
      e_coef_PO_ka   <- - e_coef_PO_l1 - e_coef_PO_l2 - e_coef_PO_l3 - e_coef_PO_ke0
    }

    if (ka_IM > 0)
    {
      p_coef_IM_l1  <- p_coef_bolus_l1 / (ka_IM - lambda_1) * ka_IM * bioavailability_IM
      p_coef_IM_l2  <- p_coef_bolus_l2 / (ka_IM - lambda_2) * ka_IM * bioavailability_IM
      p_coef_IM_l3  <- p_coef_bolus_l3 / (ka_IM - lambda_3) * ka_IM * bioavailability_IM
      p_coef_IM_ka  <- - p_coef_IM_l1 - p_coef_IM_l2 - p_coef_IM_l3

      e_coef_IM_l1  <- e_coef_bolus_l1 / (ka_IM - lambda_1) * ka_IM * bioavailability_IM
      e_coef_IM_l2  <- e_coef_bolus_l2 / (ka_IM - lambda_2) * ka_IM * bioavailability_IM
      e_coef_IM_l3  <- e_coef_bolus_l3 / (ka_IM - lambda_3) * ka_IM * bioavailability_IM
      e_coef_IM_ke0 <- e_coef_bolus_ke0 / (ka_IM - ke0)    * ka_IM * bioavailability_IM
      e_coef_IM_ka  <- - e_coef_IM_l1 - e_coef_IM_l2 - e_coef_IM_l3 - e_coef_IM_ke0
    }

    if (ka_IN > 0)
    {
      p_coef_IN_l1  <- p_coef_bolus_l1 / (ka_IN - lambda_1) * ka_IN * bioavailability_IN
      p_coef_IN_l2  <- p_coef_bolus_l2 / (ka_IN - lambda_2) * ka_IN * bioavailability_IN
      p_coef_IN_l3  <- p_coef_bolus_l3 / (ka_IN - lambda_3) * ka_IN * bioavailability_IN
      p_coef_IN_ka  <- - p_coef_IN_l1 - p_coef_IN_l2 - p_coef_IN_l3

      e_coef_IN_l1  <- e_coef_bolus_l1 / (ka_IN - lambda_1) * ka_IN * bioavailability_IN
      e_coef_IN_l2  <- e_coef_bolus_l2 / (ka_IN - lambda_2) * ka_IN * bioavailability_IN
      e_coef_IN_l3  <- e_coef_bolus_l3 / (ka_IN - lambda_3) * ka_IN * bioavailability_IN
      e_coef_IN_ke0 <- e_coef_bolus_ke0 / (ka_IN - ke0) *     ka_IN * bioavailability_IN
      e_coef_IN_ka  <- - e_coef_IN_l1 - e_coef_IN_l2 - e_coef_IN_l3 - e_coef_IN_ke0
    }

    if (ka_SL > 0)
    {
      p_coef_SL_l1  <- p_coef_bolus_l1 / (ka_SL - lambda_1) * ka_SL * bioavailability_SL
      p_coef_SL_l2  <- p_coef_bolus_l2 / (ka_SL - lambda_2) * ka_SL * bioavailability_SL
      p_coef_SL_l3  <- p_coef_bolus_l3 / (ka_SL - lambda_3) * ka_SL * bioavailability_SL
      p_coef_SL_ka  <- - p_coef_SL_l1 - p_coef_SL_l2 - p_coef_SL_l3

      e_coef_SL_l1  <- e_coef_bolus_l1 / (ka_SL - lambda_1) * ka_SL * bioavailability_SL
      e_coef_SL_l2  <- e_coef_bolus_l2 / (ka_SL - lambda_2) * ka_SL * bioavailability_SL
      e_coef_SL_l3  <- e_coef_bolus_l3 / (ka_SL - lambda_3) * ka_SL * bioavailability_SL
      e_coef_SL_ke0 <- e_coef_bolus_ke0 / (ka_SL - ke0) *     ka_SL * bioavailability_SL
      e_coef_SL_ka  <- - e_coef_SL_l1 - e_coef_SL_l2 - e_coef_SL_l3 - e_coef_SL_ke0
    }

    if (ka_RA > 0)
    {
      p_coef_RA_l1  <- p_coef_bolus_l1 / (ka_RA - lambda_1) * ka_RA * bioavailability_RA
      p_coef_RA_l2  <- p_coef_bolus_l2 / (ka_RA - lambda_2) * ka_RA * bioavailability_RA
      p_coef_RA_l3  <- p_coef_bolus_l3 / (ka_RA - lambda_3) * ka_RA * bioavailability_RA
      p_coef_RA_ka  <- - p_coef_RA_l1 - p_coef_RA_l2 - p_coef_RA_l3

      e_coef_RA_l1  <- e_coef_bolus_l1 / (ka_RA - lambda_1) * ka_RA * bioavailability_RA
      e_coef_RA_l2  <- e_coef_bolus_l2 / (ka_RA - lambda_2) * ka_RA * bioavailability_RA
      e_coef_RA_l3  <- e_coef_bolus_l3 / (ka_RA - lambda_3) * ka_RA * bioavailability_RA
      e_coef_RA_ke0 <- e_coef_bolus_ke0 / (ka_RA - ke0) *     ka_RA * bioavailability_RA
      e_coef_RA_ka  <- - e_coef_RA_l1 - e_coef_RA_l2 - e_coef_RA_l3 - e_coef_RA_ke0
    }

    if (ka_RAslow > 0)
    {
      p_coef_RAslow_l1  <- p_coef_bolus_l1 / (ka_RAslow - lambda_1) * ka_RAslow * bioavailability_RAslow
      p_coef_RAslow_l2  <- p_coef_bolus_l2 / (ka_RAslow - lambda_2) * ka_RAslow * bioavailability_RAslow
      p_coef_RAslow_l3  <- p_coef_bolus_l3 / (ka_RAslow - lambda_3) * ka_RAslow * bioavailability_RAslow
      p_coef_RAslow_ka  <- - p_coef_RAslow_l1 - p_coef_RAslow_l2 - p_coef_RAslow_l3

      e_coef_RAslow_l1  <- e_coef_bolus_l1 / (ka_RAslow - lambda_1) * ka_RAslow * bioavailability_RAslow
      e_coef_RAslow_l2  <- e_coef_bolus_l2 / (ka_RAslow - lambda_2) * ka_RAslow * bioavailability_RAslow
      e_coef_RAslow_l3  <- e_coef_bolus_l3 / (ka_RAslow - lambda_3) * ka_RAslow * bioavailability_RAslow
      e_coef_RAslow_ke0 <- e_coef_bolus_ke0 / (ka_RAslow - ke0) *     ka_RAslow * bioavailability_RAslow
      e_coef_RAslow_ka  <- - e_coef_RAslow_l1 - e_coef_RAslow_l2 - e_coef_RAslow_l3 - e_coef_RAslow_ke0
    }

    if (ka_PO2 > 0)
    {
      p_coef_PO2_l1  <- p_coef_bolus_l1 / (ka_PO2 - lambda_1) * ka_PO2 * bioavailability_PO2
      p_coef_PO2_l2  <- p_coef_bolus_l2 / (ka_PO2 - lambda_2) * ka_PO2 * bioavailability_PO2
      p_coef_PO2_l3  <- p_coef_bolus_l3 / (ka_PO2 - lambda_3) * ka_PO2 * bioavailability_PO2
      p_coef_PO2_ka  <- - p_coef_PO2_l1 - p_coef_PO2_l2 - p_coef_PO2_l3

      e_coef_PO2_l1  <- e_coef_bolus_l1 / (ka_PO2 - lambda_1) * ka_PO2 * bioavailability_PO2
      e_coef_PO2_l2  <- e_coef_bolus_l2 / (ka_PO2 - lambda_2) * ka_PO2 * bioavailability_PO2
      e_coef_PO2_l3  <- e_coef_bolus_l3 / (ka_PO2 - lambda_3) * ka_PO2 * bioavailability_PO2
      e_coef_PO2_ke0 <- e_coef_bolus_ke0 / (ka_PO2 - ke0) *     ka_PO2 * bioavailability_PO2
      e_coef_PO2_ka  <- - e_coef_PO2_l1 - e_coef_PO2_l2 - e_coef_PO2_l3 - e_coef_PO2_ke0
    }

    # Vd Peak Effect
    if (tPeak == 0)
    {
      vdPeakEffect <- 0
    } else {
      vdPeakEffect <-
        1 /
        (
          e_coef_bolus_l1 * exp(-lambda_1 * tPeak) +
            e_coef_bolus_l2 * exp(-lambda_2 * tPeak) +
            e_coef_bolus_l3 * exp(-lambda_3 * tPeak) +
            e_coef_bolus_ke0 * exp(-ke0 * tPeak)
        )
    }
    sets[[event]] <-
      list(
        v1 = v1,
        v2 = v2,
        v3 = v3,
        cl1 = cl1,
        cl2 = cl2,
        cl3 = cl3,
        k10 = k10,
        k12 = k12,
        k13 = k13,
        k21 = k21,
        k31 = k31,

        ka_PO = ka_PO,
        bioavailability_PO = bioavailability_PO,
        tlag_PO = tlag_PO,

        ka_IM = ka_IM,
        bioavailability_IM = bioavailability_IM,
        tlag_IM = tlag_IM,

        ka_IN = ka_IN,
        bioavailability_IN = bioavailability_IN,
        tlag_IN = tlag_IN,

        ka_SL = ka_SL,
        bioavailability_SL = bioavailability_SL,
        tlag_SL = tlag_SL,

        ka_RA = ka_RA,
        bioavailability_RA = bioavailability_RA,
        tlag_RA = tlag_RA,

        ka_RAslow = ka_RAslow,
        bioavailability_RAslow = bioavailability_RAslow,
        tlag_RAslow = tlag_RAslow,

        ka_PO2 = ka_PO2,
        bioavailability_PO2 = bioavailability_PO2,
        tlag_PO2 = tlag_PO2,

        customFunction = customFunction,

        lambda_1 = lambda_1,
        lambda_2 = lambda_2,
        lambda_3 = lambda_3,
        ke0 = ke0,

        # Bolus Coefficients
        p_coef_bolus_l1 = p_coef_bolus_l1,
        p_coef_bolus_l2 = p_coef_bolus_l2,
        p_coef_bolus_l3 = p_coef_bolus_l3,

        e_coef_bolus_l1 = e_coef_bolus_l1,
        e_coef_bolus_l2 = e_coef_bolus_l2,
        e_coef_bolus_l3 = e_coef_bolus_l3,
        e_coef_bolus_ke0 = e_coef_bolus_ke0,


        # Infusion Coefficients
        p_coef_infusion_l1 = p_coef_infusion_l1,
        p_coef_infusion_l2 = p_coef_infusion_l2,
        p_coef_infusion_l3 = p_coef_infusion_l3,

        e_coef_infusion_l1 = e_coef_infusion_l1,
        e_coef_infusion_l2 = e_coef_infusion_l2,
        e_coef_infusion_l3 = e_coef_infusion_l3,
        e_coef_infusion_ke0 = e_coef_infusion_ke0,

        # PO Coefficients
        p_coef_PO_l1 = p_coef_PO_l1,
        p_coef_PO_l2 = p_coef_PO_l2,
        p_coef_PO_l3 = p_coef_PO_l3,
        p_coef_PO_ka = p_coef_PO_ka,

        e_coef_PO_l1 = e_coef_PO_l1,
        e_coef_PO_l2 = e_coef_PO_l2,
        e_coef_PO_l3 = e_coef_PO_l3,
        e_coef_PO_ke0 = e_coef_PO_ke0,
        e_coef_PO_ka = e_coef_PO_ka,

        # IM Coefficients
        p_coef_IM_l1 = p_coef_IM_l1,
        p_coef_IM_l2 = p_coef_IM_l2,
        p_coef_IM_l3 = p_coef_IM_l3,
        p_coef_IM_ka = p_coef_IM_ka,

        e_coef_IM_l1 = e_coef_IM_l1,
        e_coef_IM_l2 = e_coef_IM_l2,
        e_coef_IM_l3 = e_coef_IM_l3,
        e_coef_IM_ke0 = e_coef_IM_ke0,
        e_coef_IM_ka = e_coef_IM_ka,

        # IN Coefficients
        p_coef_IN_l1 = p_coef_IN_l1,
        p_coef_IN_l2 = p_coef_IN_l2,
        p_coef_IN_l3 = p_coef_IN_l3,
        p_coef_IN_ka = p_coef_IN_ka,

        e_coef_IN_l1 = e_coef_IN_l1,
        e_coef_IN_l2 = e_coef_IN_l2,
        e_coef_IN_l3 = e_coef_IN_l3,
        e_coef_IN_ke0 = e_coef_IN_ke0,
        e_coef_IN_ka = e_coef_IN_ka,

        # SL Coefficients
        p_coef_SL_l1 = p_coef_SL_l1,
        p_coef_SL_l2 = p_coef_SL_l2,
        p_coef_SL_l3 = p_coef_SL_l3,
        p_coef_SL_ka = p_coef_SL_ka,

        e_coef_SL_l1 = e_coef_SL_l1,
        e_coef_SL_l2 = e_coef_SL_l2,
        e_coef_SL_l3 = e_coef_SL_l3,
        e_coef_SL_ke0 = e_coef_SL_ke0,
        e_coef_SL_ka = e_coef_SL_ka,

        # RA Coefficients
        p_coef_RA_l1 = p_coef_RA_l1,
        p_coef_RA_l2 = p_coef_RA_l2,
        p_coef_RA_l3 = p_coef_RA_l3,
        p_coef_RA_ka = p_coef_RA_ka,

        e_coef_RA_l1 = e_coef_RA_l1,
        e_coef_RA_l2 = e_coef_RA_l2,
        e_coef_RA_l3 = e_coef_RA_l3,
        e_coef_RA_ke0 = e_coef_RA_ke0,
        e_coef_RA_ka = e_coef_RA_ka,

        # RA slow depot Coefficients
        p_coef_RAslow_l1 = p_coef_RAslow_l1,
        p_coef_RAslow_l2 = p_coef_RAslow_l2,
        p_coef_RAslow_l3 = p_coef_RAslow_l3,
        p_coef_RAslow_ka = p_coef_RAslow_ka,

        e_coef_RAslow_l1 = e_coef_RAslow_l1,
        e_coef_RAslow_l2 = e_coef_RAslow_l2,
        e_coef_RAslow_l3 = e_coef_RAslow_l3,
        e_coef_RAslow_ke0 = e_coef_RAslow_ke0,
        e_coef_RAslow_ka = e_coef_RAslow_ka,

        # Second oral depot Coefficients
        p_coef_PO2_l1 = p_coef_PO2_l1,
        p_coef_PO2_l2 = p_coef_PO2_l2,
        p_coef_PO2_l3 = p_coef_PO2_l3,
        p_coef_PO2_ka = p_coef_PO2_ka,

        e_coef_PO2_l1 = e_coef_PO2_l1,
        e_coef_PO2_l2 = e_coef_PO2_l2,
        e_coef_PO2_l3 = e_coef_PO2_l3,
        e_coef_PO2_ke0 = e_coef_PO2_ke0,
        e_coef_PO2_ka = e_coef_PO2_ka
      )
  }

  PK <- sets[events]

  # The reported tPeak of a model that gave ke0 and no tPeak is the default
  # PK set's (each set solved its own above, for its vdPeakEffect).
  if (solveTPeak && length(tPeakSolved) > 0)
  {
    tPeak <- if (!is.null(tPeakSolved[[PK_EVENT_DEFAULT]])) tPeakSolved[[PK_EVENT_DEFAULT]] else tPeakSolved[[1]]
  }

  # The second oral depot is carried by advanceClosedFormPO_IM_IN(),
  # advanceClosedForm1() and advanceClosedFormMetabolite() (aspirin), not by
  # the per-formulation runs, and an oral tPeak is solved against the first
  # depot alone.
  if (any(vapply(PK, function(s) isTRUE(s$ka_PO2 > 0), logical(1))))
  {
    if (!is.null(X$oralFormulations))
      stop("Invalid second oral depot for ", drug, ": a drug with more than ",
           "one oral formulation cannot have one.")
    if (identical(tPeakRoute, ROUTE_PO) && tPeak > 0 && is.null(X$ke0))
      stop("Invalid second oral depot for ", drug, ": an oral tPeak is solved ",
           "against a single depot; supply ke0 directly.")
  }

  # Further oral formulations.  The model's ka_PO, bioavailability_PO and
  # tlag_PO describe its default oral form (morphine: the immediate-release
  # tablet); each entry of X$oralFormulations, named by a word of
  # ORAL_FORMULATIONS, is another form with absorption of its own.  Each gets
  # a full copy of every PK set with only the oral terms replaced, so that
  # simCpCe() can run that formulation's doses through the same engines and
  # add the result: the disposition is linear and shared.
  oralFormulations <- NULL
  if (!is.null(X$oralFormulations))
  {
    if (resolveMetabolite && !is.null(X$metabolite))
      stop("Invalid oralFormulations for ", drug, ": a drug that forms an ",
           "active metabolite cannot yet have more than one oral formulation, ",
           "because the metabolite's coefficients are built from the default ",
           "oral absorption.")
    oralFormulations <- lapply(
      stats::setNames(names(X$oralFormulations), names(X$oralFormulations)),
      function(f) lapply(PK, oralFormulationSet, X$oralFormulations[[f]], drug, f)
    )
  }

  # An active metabolite is resolved by simulating the metabolite's own
  # disposition and convolving the parent's plasma profile through it.  The
  # coefficients ride along inside each PK set, so simCpCe() can hand them
  # straight to advanceClosedFormMetabolite().
  metaboliteName <- NULL
  metaboliteRows <- NULL
  if (resolveMetabolite && !is.null(X$metabolite))
  {
    metaboliteName <- X$metabolite$name
    # The session's row, with its Drug Library units: the package's was read
    # here, so a metabolite shown in ng/mL was still formed in mcg/mL,
    # 1000-fold low (Carbon's UI audit, 2026-11-14, F4)
    metaboliteDefaults <- libraryDefaultsRow(metaboliteName, libraryDefaults)
    metaboliteRows <- metaboliteDefaults

    # resolveMetabolite = FALSE: one level only.  A cascade such as codeine to
    # morphine to morphine-6-glucuronide would need a two-stage convolution,
    # which this does not attempt, and the guard keeps a metabolite that names
    # a metabolite of its own from recursing.
    metabolitePK <- getDrugPK(
      drug = metaboliteName,
      weight = weight, height = height, age = age, sex = sex,
      drugDefaults = metaboliteDefaults,
      cyp2d6 = cyp2d6,
      cyp2c19 = cyp2c19,
      cyp2c9 = cyp2c9,
      cyp2b6 = cyp2b6,
      osmolality = osmolality,
      creatinine = creatinine,
      pregnant = pregnant,
      adjustToFFM = adjustToFFM,
      resolveMetabolite = FALSE,
      gestationalAge = gestationalAge,
      albumin = albumin,
      ast = ast,
      physiology = physiology,
      pulmonaryHypertension = pulmonaryHypertension,
      heartFailure = heartFailure,
      offsetScale = offsetScale,
      infection = infection,
      factorBaselines = factorBaselines,
      race = race,
      ethnicity = ethnicity,
      # The individual's metabolite, where the Bayesian update estimated it
      # from the metabolite's own levels: the parent forms the metabolite the
      # patient has.  Built from the model's, a morphine level after codeine
      # could not move its estimate, every candidate forming the same
      # morphine (Carbon's third UI audit, 2026-11-15, H7)
      individual = metaboliteIndividual
    )
    metaboliteSet <- metabolitePK$PK[[PK_EVENT_DEFAULT]]

    # A parent and its metabolite need not report in the same units, and the
    # internal dose unit follows the reported one.  Without this the curve
    # would be wrong by a thousandfold.
    unitScale <- metaboliteUnitScale(
      drugDefaults$Concentration.Units,
      metaboliteDefaults$Concentration.Units
    )

    firstPass <- X$metabolite$firstPassFraction
    if (is.null(firstPass)) firstPass <- 0
    direct <- X$metabolite[["directFraction"]]
    if (is.null(direct)) direct <- 0
    # The molar mass ratio has no safe default: a link that omits it would
    # silently hand over the parent's mass unchanged.  Every link states it,
    # 1 included where the source's amounts are already on the metabolite's
    # scale (opioid potency audit, 2026-10-27).
    mwRatio <- X$metabolite$mwRatio
    if (!is.numeric(mwRatio) || length(mwRatio) != 1 || !is.finite(mwRatio) ||
        mwRatio <= 0)
      stop(drug, ": metabolite '", metaboliteName, "' needs mwRatio, the ",
           "metabolite's molar mass over the parent's (1 if the source's ",
           "amounts are already on the metabolite's scale)")

    for (event in events)
    {
      PK[[event]]$metabolite <- list(
        name  = metaboliteName,
        ke0   = metaboliteSet$ke0,
        # The metabolite's own return rate constants, for its peripheral
        # concentrations (R/compartments.R); zero where it has no such
        # compartment.
        k21   = if (compartmentCount(metaboliteSet) >= 2) metaboliteSet$k21 else 0,
        k31   = if (compartmentCount(metaboliteSet) >= 3) metaboliteSet$k31 else 0,
        coefs = metaboliteCoefficients(
          parent            = PK[[event]],
          metabolite        = metaboliteSet,
          kFormation        = X$metabolite$kFormation,
          mwRatio           = mwRatio,
          unitScale         = unitScale,
          firstPassFraction = firstPass,
          directFraction    = direct,
          # A transit compartment between formation and the metabolite's
          # central compartment (lidocaine to MEGX, Foong 2025); 0 for none.
          transitRate       = if (is.null(X$metabolite$kTransit)) 0 else
            X$metabolite$kTransit
        )
      )
    }
  }

  # The band the model supplies for THIS patient, in the units the library row
  # is showing, or NULL where the row's own band governs; see the long comment
  # on `upperTypical` below.
  modelBand <- modelBandForRow(X$band, drugDefaults)

  #  thisDrug <- which(drugDefaults$Drug == drug)
  out <-
    list(
      drug = drug,
      PK = PK,
      tPeakRoute = tPeakRoute,
      tPeak = tPeak,
      # A dose-phase drug (dabigatranHip) names its second PK set internally
      # (e.g. "day2"); the split is by dose time, not a user-entered clinical
      # event, so do not expose the phase name as a pkEvent (it would otherwise
      # appear on the help page as an "event" the user can enter).
      pkEvents = if (is.null(X$dosePhase) && is.null(X$courseSteps)) events else PK_EVENT_DEFAULT,
      reference = if (is.null(X$reference)) "Not Available" else X$reference,
      weight = weight,
      height = height,
      age = age,
      sex = sex,
      # The band is the library row's, unless the model sets `band` for this
      # patient: a band belongs to an analyte, a matrix and a USE, and one
      # drug can span populations whose use differs.  caffeine is the case it
      # was added for (2026-12-27, Shafer's "Band below term PMA"): below term
      # postmenstrual age it draws the 5-20 mg/L window of apnea of
      # prematurity, which caffeineNeonatal drew until it was retired, and
      # above it nothing, no range being established for caffeine otherwise.
      #
      # It is a field of its own, and deliberately NOT the `lowerTypical`,
      # `upperTypical` and `typical` that most models already return: those
      # have never been read here, so they are dead values, and four of them
      # have gone stale against the library row they shadow -- measured
      # 2026-12-27 over all 396 dosable drugs, hydromorphone returns
      # 0.0012/0.003/0.0018 against a row of 1.2/3/1.8, a thousandfold in the
      # units, oxycodone 9.6/24/14.4 against 10/20/14, and oliceridine and
      # remimazolam return NA where their rows carry a band.  Reading them
      # would have drawn hydromorphone's band a thousandfold low and wiped two
      # others.  Do not make them live; set `band` instead.  (linezolid and
      # teicoplaninKim's returned band does equal their row, by construction
      # in antibioticMbcBand() and held by test-antibiotic-mbc.R, but that is
      # a consistency device and not a reason to trust the other 392.)
      #
      # Two rules hold it to the row, both from Devin's review of PR #1470,
      # which landed two minutes AFTER that pull request was merged and so
      # reached master unread (R/drugs_caffeine.R, THE BAND BELOW TERM):
      # modelBandForRow() converts the band from the basis the model states to
      # the units the row is SHOWING, and it yields to a row the user has
      # edited.  Without the first, switching caffeine to ng/mL left the band
      # at 5-20 while simCpCe() scaled the curve by 1,000 -- the same
      # thousandfold error this field was written to avoid, reintroduced
      # through the field itself.  Without the second, a band typed into the
      # Drug Library was silently ignored for the patients the model's band
      # covers.
      upperTypical        = if (is.null(modelBand)) drugDefaults$Upper   else modelBand$upper,
      lowerTypical        = if (is.null(modelBand)) drugDefaults$Lower   else modelBand$lower,
      typical             = if (is.null(modelBand)) drugDefaults$Typical else modelBand$typical,
      MEAC                = drugDefaults$MEAC,
      Concentration.Units = drugDefaults$Concentration.Units,
      Bolus.Units         = drugDefaults$Bolus.Units,
      Infusion.Units      = drugDefaults$Infusion.Units,
      Units               = drugDefaults$Units,
      Default.Units       = drugDefaults$Default.Units,
      # The time-until-threshold concentration, which simCpCe() reads when
      # asked for recovery.  Until October 2026 this was `emerge`, read from an
      # Emerge column the library does not have, so a direct getDrugPK() +
      # simCpCe() call computed every time until threshold as zero; the app
      # and simulateDrugsWithCovariates() set endCe by hand (audit F03).
      endCe               = drugDefaults$endCe
    )

  # Appended rather than declared, because assigning NULL to a list element
  # does not create it: a drug with no metabolite returns exactly the shape it
  # always has.
  out$metaboliteName <- metaboliteName
  # What the physiology sliders did to this drug (R/physiology.R), for the
  # help and the notification; NULL at normal physiology or without a row.
  out$physiology <- X[["physiology"]]
  out$slidersSkipped <- if (slidersSkipped) TRUE else NULL
  # Adult clearance scaled to a child under 5 (R/pediatricScaling.R), for the
  # notice above the plot
  out$adultScalingInChild <- if (adultScalingInChild) TRUE else NULL
  out$adultScalingRoutes <- if (adultScalingInChild) adultScalingRoutes else NULL
  # The library rows the PK was built with, so that a rebuild from the model
  # (pkRebuildArgs(): doseSizePK(), asmSegmentPK()) builds it with them again
  out$drugDefaults <- drugDefaults
  out$libraryDefaults <- metaboliteRows
  # An osmotic agent reports serum osmolality rather than its own
  # concentration: simCpCe() reads the baseline, the fraction and the molecular
  # weight from here.  See R/drugs_mannitol.R.
  out$osmotic <- X$osmotic
  # A factor concentrate is plotted as the patient's own activity plus the
  # infused activity: simCpCe() adds this baseline to the plasma column after
  # the engines have run.  See R/factorBaselines.R.
  out$endogenousActivity <- validateEndogenousActivity(X[["endogenousActivity", exact = TRUE]], drug)
  # A VWF concentrate draws the factor VIII it protects as a drug of its own
  # (R/vwfFactorVIII.R): simCpCe() integrates the response on the VWF:RCo
  # curve and hands it on as the metabolite series of the drug it names.
  out$factorVIIIResponse <- validateFactorVIIIResponse(X$factorVIIIResponse, drug)
  if (!is.null(out$factorVIIIResponse))
  {
    if (!is.null(out$metaboliteName))
      stop(drug, ": a factorVIIIResponse cannot sit beside a metabolite")
    if (is.null(out$endogenousActivity))
      stop(drug, ": a factorVIIIResponse needs the drug's endogenousActivity")
    out$metaboliteName <- out$factorVIIIResponse$name
  }
  # A drug reported in millimoles per litre (Concentration.Units "mmol":
  # intravenous calcium, plotted as the change in ionized calcium) carries
  # the grams of the product as dosed per mole of what is plotted, which
  # simCpCe() uses to turn a dose in grams into millimoles.  See
  # R/drugs_calcium.R, whose two salts carry one weight each.
  out$molar <- validateMolar(X$molar, drug, drugDefaults$Concentration.Units)
  # A drug also given as a product the plot does not show (aminophylline for
  # theophylline): the mass of the plotted drug per mass of each product,
  # which simCpCe() applies to every dose whose unit names that product.
  out$doseProducts <- validateDoseProducts(X$doseProducts, drug)
  # A potency-defined peptide plotted by mass (oxytocin): micrograms per unit,
  # so that its doses in units are read as mass (potencyToMass()).
  out$unitPotency <- validateUnitPotency(X$unitPotency, drug)
  # A drug whose oral absorption saturates scales each oral dose by its own
  # fraction absorbed: simCpCe() applies it.  See oralSaturationFraction().
  out$oralSaturation <- validateOralSaturation(X$oralSaturation, drug)
  # The same for sublingual doses (buprenorphine).
  out$sublingualSaturation <- validateOralSaturation(
    X$sublingualSaturation, drug, "sublingualSaturation")
  # A drug with more than one oral formulation: the PK sets of each further
  # one, which simCpCe() uses for that formulation's doses.
  out$oralFormulations <- oralFormulations
  # A drug with saturable (Michaelis-Menten) elimination: simCpCe() runs it
  # through the numerical engine, R/advanceMichaelisMenten.R.  The linear PK
  # set above carries the low-concentration limit, CL = Vmax / Km, for the
  # parts of the app that need one (the help tables).
  out$michaelisMenten <- validateMichaelisMenten(X$michaelisMenten, drug)
  # A metabolite the saturable engine advances with the parent (suzetrigine's
  # M6-SUZ, whose clearance the induced enzyme multiplies as it does the
  # parent's): declared inside the block, as a transit chain declares
  # enalaprilat, because the standard resolution convolves exponential
  # amplitudes a nonlinear system does not have.  The engine returns both
  # moieties' concentrations, so no coefficients ride along.
  mmMet <- out$michaelisMenten$metabolite
  if (!is.null(mmMet))
  {
    if (!is.null(X$metabolite) || !is.null(X$transitChain))
      stop("Invalid michaelisMenten for ", drug, ": a metabolite in the block ",
           "and an X$metabolite or a transit chain.")
    if (!is.null(validateIndividual(metaboliteIndividual, mmMet$name)))
      stop("An individual estimate of ", mmMet$name, ", formed in ", drug,
           "'s saturable engine, is not available.")
    formedDefaults <- libraryDefaultsRow(mmMet$name, libraryDefaults)
    out$libraryDefaults <- formedDefaults
    out$michaelisMenten$metabolite$unitScale <- metaboliteUnitScale(
      drugDefaults$Concentration.Units, formedDefaults$Concentration.Units)
    metaboliteName <- mmMet$name
    out$metaboliteName <- mmMet$name
    q <- if (is.null(mmMet$q)) 0 else mmMet$q
    for (event in names(out$PK))
      out$PK[[event]]$metabolite <- list(
        name = mmMet$name,
        ke0  = 0,
        k21  = if (q > 0) q / mmMet$v2 else 0,
        k31  = 0
      )
  }
  # A drug plotted as the sum of independent linear systems that share its
  # doses: ketorolac, whose S and R enantiomers have dispositions of their own
  # (R/drugs_ketorolac.R).  The model's own PK is the first system; each entry
  # of X$parallelSystems is another, with PK sets of the same shape.  Each
  # system receives doseFraction of every dose (the drug's own share is
  # X$doseFraction), and simCpCe() runs them on the same time line and adds
  # the results, which is exact because each is linear.
  out$doseFraction <- parallelDoseFraction(X$doseFraction, drug)
  # A system may also be limited to some routes (meloxicam: the oral fit takes
  # the oral doses, the intravenous fit the intravenous ones); the drug's own
  # system declares X$routes, each parallel system its own routes.
  out$routes <- parallelRoutes(X$routes, drug)
  if (!is.null(X$parallelSystems))
    out$parallelSystems <- parallelSystemSets(X, PK, events, tPeakRoute, drug,
                                              covariates)
  # Warfarin: the S- and R-enantiomer systems drive the INR through the
  # turnover of the clotting factors rather than being added; simCpCe()
  # combines them (R/inr.R).
  # A supplied model carries its own inr block only when it is a companion of
  # an INR drug (Hamberg beside warfarin, R/alternativeModels.R); that block is
  # validated and kept.  The internal build of a parallel system also supplies
  # a model, but one with no inr block: its PK is all that is read from it, so
  # the validation (which would see the parent's "INR" units with no block) is
  # skipped there.
  out$inr <- if (is.null(model) || !is.null(model$inr))
    validateINR(X$inr, drug, drugDefaults$Concentration.Units, X$parallelSystems)
    else NULL
  # The activated clotting time (heparin on bypass, R/act.R): a direct Emax
  # link on the anti-factor Xa activity, turned into the plotted ACT after the
  # engine has run.  Validated like the INR block, with the same model skip.
  out$act <- if (is.null(model) || !is.null(model$act))
    validateACT(X$act, drug, drugDefaults$Concentration.Units)
    else NULL
  # A pulsed extended-release formulation (Adderall XR): the fractions and
  # delays simCpCe() splits each of its doses into; see R/oral-pulses.R.
  out$oralPulses <- validateOralPulses(X$oralPulses, drug)
  # Which route the tissue depot carries, subcutaneous or regional
  # anesthesia, for the help; and the zero-order share of each SC dose, with
  # the fraction of the dose it delivers (`share`: F x fraction into the
  # circulation, the whole dose into the depot), which simCpCe() adds as a
  # rate.  See R/subcutaneous.R.
  out$tissueRoute <- tissueRoute
  if (!is.null(zeroOrderSC) && zeroOrderSC$into == "depot") zeroOrderSC$share <- 1
  out$zeroOrderSC <- zeroOrderSC
  # TRUE when that release takes the oral doses (simCpCe() moves them onto
  # the tissue depot); absent otherwise, so every other drug's PK is as it was.
  if (!is.null(zeroOrderPO)) out$zeroOrderPO <- TRUE
  # TRUE for a drug infused into the gut (R/enteral.R): simCpCe() moves its
  # oral rows and its enteral rate rows onto the tissue depot, unless it is
  # absorbed through a transit chain, whose engine takes the rate itself.
  if (enteralInfusion) out$enteralInfusion <- TRUE
  # Dose covariates, a property of each injection (the Tham insulins,
  # R/insulinTham.R): a bioavailability that scales each SC dose by its own
  # size, and, for a model whose disposition or ka depends on the dose, the
  # covariates simCpCe() needs to rebuild the PK for each dose size
  # (doseSizePK()).
  out$scDoseBioavailability <- validateDoseBioavailability(X$scDoseBioavailability, drug)
  # A drug whose clearance an antiseizure interaction can change keeps its
  # covariates too, so that applyAntiseizureInteractions() can rebuild its PK
  # sets segment by segment (asmSegmentPK(), R/antiseizureInteractions.R).
  if (drug %in% asmInteractionVictims()) out$covariates <- covariates
  if (isTRUE(X$doseDependent))
  {
    if (!"dose" %in% names(formals(get(drug, mode = "function"))))
      stop("Invalid model for ", drug, ": doseDependent needs a dose argument.")
    out$doseDependent <- TRUE
    out$covariates <- covariates
  }

  # Zero-order oral release (carvedilol): the dose enters at a constant rate
  # over a fitted duration after a lag, which simCpCe() turns into the rate
  # rows of that release; see R/oral-zero-order.R.  It is refused alongside
  # anything that reads or rewrites the oral dose rows itself, because a
  # zero-order release leaves no row flagged PO for those paths to act on.
  out$oralZeroOrder <- zeroOrder

  # Transit-chain absorption, with an optional active metabolite formed behind
  # a second chain (enalapril, Faisal 2019).  A chain of N identical
  # compartments has one eigenvalue repeated N times, which no closed-form
  # coefficient in this library can carry, so simCpCe() dispatches such a drug
  # to the exact matrix-exponential engine; see R/advanceTransitChain.R.
  #
  # The metabolite is declared INSIDE the block rather than as X$metabolite,
  # and that is the point rather than a shortcut: the standard resolution above
  # convolves the parent's exponential coefficients through the metabolite's
  # disposition, and a defective system has no such coefficients.  The engine
  # advances both moieties together instead, so it needs the metabolite's own
  # parameters rather than a set of amplitudes.
  if (!is.null(X$transitChain))
  {
    # A dose-dependent oral bioavailability is allowed: simCpCe() scales each
    # oral dose before it dispatches, so the chain sees an ordinary dose
    # (opicapone, PR #548).
    if (!is.null(X$metabolite) || !is.null(X$oralFormulations) ||
        !is.null(X$sublingualSaturation) ||
        !is.null(X$parallelSystems) || !is.null(X$michaelisMenten) ||
        !is.null(X$osmotic) || !is.null(X$molar) || !is.null(X$oralPulses) ||
        !is.null(X$oralZeroOrder) || !is.null(X$dosePhase) ||
        isTRUE(X$doseDependent) || !is.null(X$inr) ||
        !is.null(X$zeroOrderSC) || !is.null(X$zeroOrderPO))
      stop("Invalid transitChain for ", drug, ": not available with an ",
           "X$metabolite block, several oral formulations, saturable ",
           "sublingual absorption, parallel systems, Michaelis-Menten ",
           "elimination, an osmotic or molar dose basis, pulsed or zero-order ",
           "oral or subcutaneous release, a dose-phase split, dose-dependent ",
           "parameters or an INR.")
    tc <- validateTransitChain(X$transitChain, out$PK[[PK_EVENT_DEFAULT]], drug)
    if (!is.null(tc$metabolite))
    {
      formed <- tc$metabolite
      # Its parameters are the parent's model's (enalaprilatSet()), and the
      # metabolite is never dosed, so no level of it is ever fitted
      if (!is.null(validateIndividual(metaboliteIndividual, formed$name)))
        stop("An individual estimate of ", formed$name, ", formed in ", drug,
             "'s transit chain, is not available.")
      # A parent and its metabolite need not report in the same units, and the
      # amounts the engine carries are the parent's; see
      # metaboliteUnitScale() in R/metaboliteCoefficients.R for why its
      # absence would be wrong by a thousandfold.
      formedDefaults <- libraryDefaultsRow(formed$name, libraryDefaults)
      out$libraryDefaults <- formedDefaults
      tc$metabolite$unitScale <- metaboliteUnitScale(
        drugDefaults$Concentration.Units,
        formedDefaults$Concentration.Units
      )
      out$metaboliteName <- formed$name
      # What simCpCe() reads to lift the metabolite into a series of its own,
      # and R/compartments.R to label its peripheral panel.  The engine
      # returns both moieties' concentrations itself, so no coefficients ride
      # along, and there is no effect site to carry.
      for (event in names(out$PK))
        out$PK[[event]]$metabolite <- list(
          name = formed$name,
          ke0  = 0,
          # No peripheral panel for a metabolite drawn from its peripheral
          # compartment: that compartment is the curve, and the first
          # moiety (OR-1855) is not drawn.
          k21  = if (isTRUE(formed$k21 > 0) &&
                     !identical(formed$plotted, "peripheral")) formed$k21 else 0,
          k31  = 0
        )
    }
    out$transitChain <- tc
  }

  # A biliary store that fills from the central compartment and empties once,
  # as a bolus, a fixed time after each course starts (oxaliplatin, Bastian
  # 2003).  Linear but switched on each course's own clock, so simCpCe()
  # dispatches such a drug to its own exact engine; see
  # R/advanceBiliaryStore.R.  Refused beside anything that is a second system,
  # rewrites the dose rows or switches the kinetics in another way.
  if (!is.null(X$biliaryStore))
  {
    if (!is.null(out$PK[[PK_EVENT_DEFAULT]]$metabolite) ||
        !is.null(X$metabolite) || !is.null(out$transitChain) ||
        !is.null(X$oralFormulations) || !is.null(X$parallelSystems) ||
        !is.null(X$michaelisMenten) || !is.null(X$osmotic) ||
        !is.null(X$molar) || !is.null(X$oralPulses) ||
        !is.null(X$oralZeroOrder) || !is.null(X$zeroOrderSC) ||
        !is.null(X$dosePhase) || !is.null(X$courseSteps) ||
        isTRUE(X$doseDependent) || !is.null(X$inr) || !is.null(X$act) ||
        isTRUE(X$enteralInfusion) || length(out$PK) > 1)
      stop("Invalid biliaryStore for ", drug, ": not available with a ",
           "metabolite, a transit chain, several oral formulations, parallel ",
           "systems, Michaelis-Menten elimination, an osmotic or molar dose ",
           "basis, pulsed or zero-order release, a dose-phase split, course ",
           "steps, dose-dependent parameters, an INR or ACT, an enteral ",
           "infusion, or clinical-event PK sets.")
    d <- out$PK[[PK_EVENT_DEFAULT]]
    if (any(vapply(c("ka_PO", "ka_IM", "ka_IN", "ka_SL", "ka_RA"), function(f)
      isTRUE(d[[f]] > 0), logical(1))))
      stop("Invalid biliaryStore for ", drug, ": the engine takes intravenous ",
           "doses only, so the model may declare no absorption route.")
    out$biliaryStore <- validateBiliaryStore(X$biliaryStore, drug)
  }

  # Dose-time phase split (dabigatran after hip replacement): doses given before
  # dosePhase$at minutes use the default PK set, doses at or after it the set
  # named by dosePhase$late.  simCpCe() runs the two as independent linear
  # systems and sums them; see R/drugs_dabigatranHip.R.  It is refused alongside
  # anything that is itself a second system or rewrites the oral dose rows.
  if (!is.null(X$dosePhase))
  {
    dp <- X$dosePhase
    if (!is.list(dp) || !is_valid_number(dp$at) || dp$at <= 0 ||
        is.null(dp$late) || length(dp$late) != 1 ||
        !dp$late %in% names(out$PK) || identical(dp$late, PK_EVENT_DEFAULT))
      stop("Invalid dosePhase for ", drug, ": needs a positive 'at' (minutes) ",
           "and a 'late' naming a second PK set.")
    if (!is.null(out$PK[[PK_EVENT_DEFAULT]]$metabolite) ||
        !is.null(out$parallelSystems) || !is.null(out$michaelisMenten) ||
        !is.null(out$oralFormulations) || !is.null(out$inr) ||
        !is.null(out$oralZeroOrder))
      stop("Invalid dosePhase for ", drug, ": not available with a metabolite, ",
           "parallel systems, Michaelis-Menten elimination, several oral ",
           "formulations, an INR or a zero-order oral release.")
    out$dosePhase <- dp
  }

  # Clearance that steps at fixed times after the course's first dose
  # (busulfan, McCune 2014): one PK set per step, named in courseSteps$event,
  # taking over courseSteps$after minutes after the drug's first dose.
  # simCpCe() builds the switching events from the dose table, in place of
  # any clinical event, and the event engine advances the steps exactly.  The
  # sets are internal, so they are not offered as pkEvents.
  if (!is.null(X$courseSteps))
  {
    cs <- X$courseSteps
    if (!is.list(cs) || length(cs$after) == 0 ||
        length(cs$after) != length(cs$event) ||
        !all(vapply(cs$after, is_valid_number, logical(1))) ||
        any(cs$after <= 0) || is.unsorted(cs$after, strictly = TRUE) ||
        !all(cs$event %in% names(out$PK)) || PK_EVENT_DEFAULT %in% cs$event)
      stop("Invalid courseSteps for ", drug, ": needs increasing positive 'after' ",
           "times (minutes) and an 'event' naming a further PK set for each.")
    if (!is.null(out$PK[[PK_EVENT_DEFAULT]]$metabolite) ||
        !is.null(out$parallelSystems) || !is.null(out$michaelisMenten) ||
        !is.null(out$dosePhase) || !is.null(out$transitChain) || !is.null(out$inr))
      stop("Invalid courseSteps for ", drug, ": not available with a metabolite, ",
           "parallel systems, Michaelis-Menten elimination, a dose phase, a ",
           "transit chain or an INR.")
    out$courseSteps <- cs
  }

  # Neutralisation of the central compartment at a clinical event (protamine
  # after cardiopulmonary bypass; unfractionated heparin, Jia 2015).  A drug
  # declares `neutralization = list(event = "<PK set>")`, whose set is the one
  # in force from the event on -- for heparin the default set again, protamine
  # changing no kinetic parameter -- and advanceClosedForm1() empties the
  # central compartment at that event's time while the peripheral amounts
  # carry over (neutralizeState()).
  #
  # IT IS DECLARED, NOT GENERIC.  Emptying the central compartment is a
  # mechanism only a source that modelled it can justify, and a drug that
  # offers it to every dose table would invite the event to be used on drugs
  # whose sources model nothing of the kind.  The event itself is in
  # eventDefaults.csv and so can be entered beside any drug, as "CPB Start"
  # can; it acts only on a drug that names it, exactly as the bypass events
  # act only on dexmedetomidine (drug-pipeline.R filters the event table to
  # each drug's own pkEvents).
  #
  # Refused beside anything simCpCe() does not route through the event engine
  # -- the numerical and biliary engines, parallel systems, a metabolite, the
  # dose-phase and course-step splits, and a per-dose-size rebuild, which
  # would run the reset once in every size's own system and sum them.  An
  # INR, an ACT, an osmolality or a molar basis are read off the
  # concentration the event engine produces and are not refused.
  # Read with [[, never $, which partially matches: the rule the physiology
  # events had to learn (PK[["physiologyEvents"]] in AGENTS.md).
  if (!is.null(X[["neutralization"]]))
  {
    nz <- X[["neutralization"]]
    # Extracted only once it is known to be a list: nz[["event"]] on anything
    # else is an error, not a NULL.
    event <- if (is.list(nz)) nz[["event"]] else NULL
    if (length(event) != 1 || !is.character(event) ||
        is.na(event) || !event %in% names(out$PK) ||
        identical(event, PK_EVENT_DEFAULT))
      stop("Invalid neutralization for ", drug, ": needs an 'event' naming one ",
           "of the drug's own PK sets, other than \"", PK_EVENT_DEFAULT, "\".")
    if (!is.null(out$PK[[PK_EVENT_DEFAULT]]$metabolite) || !is.null(X$metabolite) ||
        !is.null(out$parallelSystems) || !is.null(out$michaelisMenten) ||
        !is.null(out$transitChain) || !is.null(out$biliaryStore) ||
        !is.null(out$dosePhase) || !is.null(out$courseSteps) ||
        isTRUE(X$doseDependent) || !is.null(X$oralFormulations))
      stop("Invalid neutralization for ", drug, ": not available with a ",
           "metabolite, parallel systems, Michaelis-Menten elimination, a ",
           "transit chain, a biliary store, a dose-phase or course-step ",
           "split, dose-dependent parameters or several oral formulations.")
    out$neutralization <- nz
  }

  # Kept for the paths that rebuild the PK from the model (doseSizePK(),
  # asmSegmentPK()), which must rebuild the individual's drug, and for the
  # simulation key, so that a new estimate re-simulates the drug.
  if (!is.null(individual)) out$individual <- individual
  if (!is.null(metaboliteName) && !is.null(metaboliteIndividual))
    out$metaboliteIndividual <- validateIndividual(metaboliteIndividual, metaboliteName)
  return(out)
}

#' Check a model's dose-dependent SC bioavailability block
#'
#' Each SC dose is scaled by (amount / reference)^power, the amount in the
#' drug's dose unit (U for an insulin) held within `range` when given.
#'
#' @param x the block, or NULL
#' @param drug the drug's name, for the error message
#' @returns `x`, if valid
#' @keywords internal
validateDoseBioavailability <- function(x, drug)
{
  if (is.null(x)) return(NULL)
  ok <- is.list(x) && is_valid_number(x$reference) && x$reference > 0 &&
    is_valid_number(x$power) &&
    (is.null(x$range) || (is.numeric(x$range) && length(x$range) == 2 &&
                            all(x$range > 0) && x$range[1] <= x$range[2]))
  if (!ok)
    stop("Invalid scDoseBioavailability for ", drug, ": needs a positive ",
         "reference, a power, and optionally a positive range.")
  x
}

#' The PK of a dose-dependent drug for one dose size
#'
#' Re-evaluates the drug's model with `dose` and processes it as
#' getDrugPK() does, with the patient's covariates as recorded on `PK`.
#'
#' @param PK the drug's PK from getDrugPK(), with `doseDependent`
#' @param dose units of one injection
#' @returns the PK for that dose
#' @keywords internal
doseSizePK <- function(PK, dose)
{
  drug <- pkModelDrug(PK)
  X <- do.call(drug, c(PK$covariates, list(dose = dose)))
  do.call(getDrugPK, c(list(drug = drug), covariatesForGetDrugPK(PK$covariates),
                       list(model = X), pkRebuildArgs(PK)))
}

#' A model's covariates as getDrugPK() takes them
#'
#' The covariates a model was called with (`PK$covariates`) name a clotting-
#' factor baseline by its field (`factorVIIIBaseline`), which getDrugPK()
#' takes inside its `factorBaselines` list (R/factorBaselines.R).
#'
#' @param covariates the list the model was called with
#' @returns the same list, any baseline fields moved into `factorBaselines`
#' @keywords internal
covariatesForGetDrugPK <- function(covariates)
{
  fields <- intersect(names(covariates), names(FACTOR_BASELINE_FIELDS))
  if (length(fields) == 0) return(covariates)
  baselines <- covariates[fields]
  covariates[fields] <- NULL
  c(covariates, list(factorBaselines = Filter(Negate(is.null), baselines)))
}

#' The drug whose model function a PK is rebuilt from
#'
#' A drug's own PK is rebuilt from its own function.  A companion entry is
#' named for its panel ("insulinRegular (population)") and is a copy of its
#' drug's PK, so it is rebuilt from that drug's function: the Bayesian
#' update's population curve and the antiseizure interactions' reference
#' curve.  Called by its own name, a dose-dependent drug's population curve
#' failed ("could not find function") and the plot with it (Carbon's second
#' UI audit, 2026-11-15, F1).  A companion with a model of its own (Minto,
#' Schnider) is neither dose-dependent nor an interaction victim and is
#' never rebuilt.
#'
#' @param PK a drug's PK from getDrugPK(), or a companion entry
#' @returns the name of the model function
#' @keywords internal
pkModelDrug <- function(PK)
{
  if (is.null(PK$companionOf)) return(PK$drug)
  if (!identical(PK$companionGroup, "bayesian") &&
      !identical(PK$companionGroup, ASM_INTERACTIONS_INPUT))
    stop("Internal error: ", PK$drug, " has a model of its own and cannot be rebuilt.")
  PK$companionOf
}

#' What a rebuild of a drug's PK from its model passes getDrugPK()
#'
#' Besides the covariates and the model (doseSizePK(), asmSegmentPK()): the
#' individual of the Bayesian update, and the library rows the PK was first
#' built with, so that a session's Drug Library units reach the rebuilt sets
#' as they reached the first.  Built from the package's rows, a rebuilt
#' metabolite was formed in the package's units (Carbon's UI audit,
#' 2026-11-14, F4).
#'
#' @param PK the drug's PK from getDrugPK()
#' @returns a list of getDrugPK() arguments
#' @keywords internal
pkRebuildArgs <- function(PK)
{
  list(individual = PK$individual,
       metaboliteIndividual = PK$metaboliteIndividual,
       drugDefaults = if (is.null(PK$drugDefaults)) getDrugDefaults(pkModelDrug(PK)) else PK$drugDefaults,
       libraryDefaults = PK$libraryDefaults,
       # The physiology sliders the PK was built at (R/physiology.R).  By its
       # whole name: at normal physiology a PK has no `physiology`, and with a
       # physiology event "$physiology" then reached `physiologyStepsSkipped`,
       # a sentence, whose "$factors" stopped the simulation of every drug
       # rebuilt per dose size (the human insulins, lixisenatide, maraviroc,
       # maribavir) and with it the whole plot (2026-12-03)
       physiology = PK[["physiology"]]$factors)
}

#' A drug's row of the drug library
#'
#' @param drug the drug
#' @param libraryDefaults the session's drug library, or NULL
#' @returns its row of `libraryDefaults` where it has one, else the
#'   package's (getDrugDefaults())
#' @keywords internal
libraryDefaultsRow <- function(drug, libraryDefaults = NULL)
{
  if (is.data.frame(libraryDefaults)) {
    row <- libraryDefaults[libraryDefaults$Drug %in% drug, , drop = FALSE]
    if (nrow(row) > 0) return(row[1, , drop = FALSE])
  }
  getDrugDefaults(drug)
}

#' Check the share of each dose a parallel system receives
#'
#' @param x the declared fraction, or NULL for the whole dose
#' @param drug the drug's name, for the error message
#' @returns the fraction, or NULL when none was declared
#' @keywords internal
parallelDoseFraction <- function(x, drug)
{
  if (is.null(x)) return(NULL)
  if (!is_valid_number(x, 0, Inf) || x <= 0)
    stop("Invalid doseFraction for ", drug, ": must be a positive number.")
  x
}

#' Check the routes a parallel system receives
#'
#' @param x the declared routes (values of \code{DOSE_ROUTES}), or NULL for
#'   every route
#' @param drug the drug's name, for the error message
#' @returns the routes, or NULL when none were declared
#' @keywords internal
parallelRoutes <- function(x, drug)
{
  if (is.null(x)) return(NULL)
  if (!is.character(x) || length(x) == 0 || anyNA(x) || !all(x %in% DOSE_ROUTES))
    stop("Invalid routes for ", drug, ": must be some of ",
         paste(DOSE_ROUTES, collapse = ", "), ".")
  unique(x)
}

#' PK sets of a drug's parallel systems
#'
#' Builds each system's PK sets through \code{getDrugPK()} itself, on the
#' drug's own effect site (the systems add in plasma, so they must share ke0).
#'
#' @param X the drug model's output
#' @param PK the drug's own finished PK sets
#' @param events their names
#' @param tPeakRoute,drug as in \code{getDrugPK()}
#' @param covariates the patient covariates passed to the drug model
#' @returns a list, one entry per system: \code{name}, \code{doseFraction},
#'   \code{routes} and \code{PK}
#' @keywords internal
parallelSystemSets <- function(X, PK, events, tPeakRoute, drug, covariates)
{
  if (!is.null(X$metabolite) || !is.null(X$oralFormulations) ||
      !is.null(X$oralSaturation) || !is.null(X$sublingualSaturation) ||
      !is.null(X$osmotic))
    stop("Invalid parallelSystems for ", drug, ": not available with an ",
         "active metabolite, several oral formulations, saturable absorption ",
         "or an osmotic agent.")
  ke0 <- PK[[1]]$ke0
  lapply(X$parallelSystems, function(sys) {
    if (!identical(names(sys$PK), events))
      stop("Invalid parallelSystems for ", drug, ": each system needs the ",
           "same PK events as the drug (", paste(events, collapse = ", "), ").")
    sets <- getDrugPK(
      drug = drug,
      weight = covariates$weight, height = covariates$height,
      age = covariates$age, sex = covariates$sex,
      model = list(PK = sys$PK, tPeak = X[["tPeak", exact = TRUE]], tPeakRoute = tPeakRoute,
                   ke0 = if (ke0 > 0) ke0)
    )$PK
    list(
      name = sys$name,
      doseFraction = parallelDoseFraction(
        if (is.null(sys$doseFraction)) 1 else sys$doseFraction, drug),
      routes = parallelRoutes(sys$routes, drug),
      PK = sets
    )
  })
}

#' Oral coefficients for a given absorption
#'
#' The same arithmetic as the "PO Coefficients" block of \code{getDrugPK()},
#' from a finished PK set, so that a further oral formulation can be given
#' its own absorption on the drug's own disposition and effect site.
#'
#' @param pkSet a PK set from \code{getDrugPK()}
#' @param ka absorption rate constant, per minute
#' @param bioavailability fraction of the dose absorbed
#'
#' @returns a list of the nine \code{p_coef_PO_*} and \code{e_coef_PO_*}
#'   coefficients
#' @keywords internal
oralCoefficients <- function(pkSet, ka, bioavailability)
{
  lambda <- c(pkSet$lambda_1, pkSet$lambda_2, pkSet$lambda_3)
  ka     <- separateEigenvalues(ka, c(lambda, pkSet$ke0))   # no division by zero
  scale  <- ka / (ka - lambda) * bioavailability
  p <- c(pkSet$p_coef_bolus_l1, pkSet$p_coef_bolus_l2, pkSet$p_coef_bolus_l3) * scale
  e <- c(pkSet$e_coef_bolus_l1, pkSet$e_coef_bolus_l2, pkSet$e_coef_bolus_l3) * scale
  eKe0 <- pkSet$e_coef_bolus_ke0 / (ka - pkSet$ke0) * ka * bioavailability
  list(
    p_coef_PO_l1  = p[1],
    p_coef_PO_l2  = p[2],
    p_coef_PO_l3  = p[3],
    p_coef_PO_ka  = -sum(p),
    e_coef_PO_l1  = e[1],
    e_coef_PO_l2  = e[2],
    e_coef_PO_l3  = e[3],
    e_coef_PO_ke0 = eKe0,
    e_coef_PO_ka  = -sum(e) - eKe0
  )
}

#' A PK set with the oral absorption of another formulation
#'
#' @param pkSet a PK set from \code{getDrugPK()}, for the default formulation
#' @param absorption the formulation's \code{ka_PO}, \code{bioavailability_PO}
#'   and \code{tlag_PO}
#' @param drug,formulation names, for the error messages
#'
#' @returns \code{pkSet} with its oral terms replaced
#' @keywords internal
oralFormulationSet <- function(pkSet, absorption, drug, formulation)
{
  if (!formulation %in% ORAL_FORMULATIONS)
    stop("Invalid oralFormulations for ", drug, ": '", formulation, "' is not ",
         "one of ", paste(ORAL_FORMULATIONS, collapse = ", "))
  ka <- absorption$ka_PO
  bioavailability <- absorption$bioavailability_PO
  if (is.null(bioavailability)) bioavailability <- 1
  tlag <- absorption$tlag_PO
  if (is.null(tlag)) tlag <- 0
  if (!is_valid_number(ka, 0, Inf) || ka <= 0 ||
      !is_valid_number(bioavailability, 0, 1) || bioavailability <= 0)
    stop("Invalid oralFormulations for ", drug, ": the ", formulation,
         " needs ka_PO > 0 and bioavailability_PO in (0, 1]")
  if (pkSet$ka_PO <= 0)
    stop("Invalid oralFormulations for ", drug, ": the drug has no default ",
         "oral absorption for the ", formulation, " to be an alternative to")
  # simCpCe() adds the formulations' series point by point, which needs every
  # run on the same time line, and the engines put a point where each oral
  # dose starts to be absorbed.  A different lag would put those points in
  # different places.
  if (!isTRUE(all.equal(tlag, pkSet$tlag_PO)))
    stop("Invalid oralFormulations for ", drug, ": the ", formulation,
         " must share the default oral lag (", pkSet$tlag_PO, " min)")
  pkSet$ka_PO <- ka
  pkSet$bioavailability_PO <- bioavailability
  utils::modifyList(pkSet, oralCoefficients(pkSet, ka, bioavailability))
}

#' Time of the peak effect site concentration for a given plasma curve
#'
#' The plasma curve is supplied as a sum of exponentials.  Convolving it with
#' the effect site's own response, ke0 exp(-ke0 t), is again a sum of
#' exponentials over the same eigenvalues plus ke0, so the peak is found by
#' maximising that sum directly.
#'
#' @param coef coefficients of the plasma curve
#' @param lambda its eigenvalues, same length
#' @param ke0 effect site rate constant, per minute
#' The search is held to 20 time constants of the slowest rate involved
#' (and to \code{upper}): a curve with no slow phase, such as a fast
#' one-compartment drug in an infant, is exactly zero long before 4000
#' minutes, and a golden-section search whose first probes all read zero
#' wanders into that flat tail instead of finding the early peak.  The peak
#' always comes well inside that window.
#'
#' @param upper longest time to search, in minutes
#' @returns the time of the maximum, in minutes
#' @keywords internal
effectSitePeakTime <- function(coef, lambda, ke0, upper = 4000)
{
  use <- lambda > 0
  coef <- coef[use]
  lambda <- lambda[use]
  ke0 <- separateEigenvalues(ke0, lambda)   # no division by zero
  e <- coef * ke0 / (ke0 - lambda)
  upper <- min(upper, 20 / min(c(lambda, ke0)))
  stats::optimize(
    function(t) sum(e * exp(-lambda * t)) - sum(e) * exp(-ke0 * t),
    c(0, upper), maximum = TRUE
  )$maximum
}


#' Time of the effect-site peak after an oral dose
#'
#' The effect site after one oral dose given as several first-order depots,
#' each with its rate, its share of the dose (its bioavailability) and its
#' lag, counted from the dose.  A depot with no rate or no share is left out.
#' The peak is found on a grid over the whole curve and refined between the
#' grid's neighbours of its highest point.
#'
#' @param coef,lambda the plasma bolus coefficients and exponents
#' @param ke0 the effect-site rate constant
#' @param depots list of lists with \code{ka}, \code{F}, \code{lag}
#' @returns minutes from the dose
#' @keywords internal
oralEffectSitePeakTime <- function(coef, lambda, ke0, depots)
{
  use <- lambda > 0
  coef <- coef[use]; lambda <- lambda[use]
  parts <- list()
  for (d in depots) {
    if (!isTRUE(d$ka > 0) || !isTRUE(d$F > 0)) next
    ka <- separateEigenvalues(d$ka, lambda)
    plasma <- coef * ka / (ka - lambda) * d$F
    rates <- c(lambda, ka)
    k <- separateEigenvalues(ke0, rates)
    e <- c(plasma, -sum(plasma)) * k / (k - rates)
    parts[[length(parts) + 1]] <- list(e = e, rates = rates, k = k, lag = d$lag)
  }
  if (length(parts) == 0) return(0)
  ce <- function(t) {
    total <- numeric(length(t))
    for (p in parts) {
      s <- pmax(t - p$lag, 0)
      total <- total + (t > p$lag) *
        (colSums(p$e * exp(-outer(p$rates, s))) - sum(p$e) * exp(-p$k * s))
    }
    total
  }
  slowest <- min(unlist(lapply(parts, function(p) c(p$rates, p$k))))
  upper <- max(vapply(parts, `[[`, numeric(1), "lag")) + min(4000, 20 / slowest)
  grid <- seq(0, upper, length.out = 4001)
  i <- which.max(ce(grid))
  lo <- grid[max(1, i - 1)]; hi <- grid[min(length(grid), i + 1)]
  stats::optimize(ce, c(lo, hi), maximum = TRUE, tol = 1e-8)$maximum
}


#' Back-solve ke0 from a time to peak effect observed after an oral dose
#'
#' The effect site always peaks LATER than the plasma curve driving it, because
#' dCe/dt = ke0 (Cp - Ce) is still positive at the moment Cp turns over.  The
#' peak time falls monotonically towards the plasma peak as ke0 rises, so there
#' is exactly one ke0 for any target later than the plasma peak, and none at
#' all for a target at or before it.
#'
#' That second case is not an error in the patient.  The library's tPeak is a
#' property of the drug, measured in typical patients, and ke0 is solved from
#' it for each patient; a patient whose own plasma curve peaks at or after
#' that time (hydrocodone's 90 min in a 90-year-old with a creatinine of 15,
#' whose oral plasma peak is 93 min; a Bayesian candidate with a twentieth of
#' the model's clearance) is a legal input for which no ke0 exists.  Until
#' 2026-11-15 the function stopped there, and the stop took every drug off the
#' plot (Carbon's third UI audit, 2026-11-15, H3).  It now returns the ke0
#' whose effect-site peak is the NEAREST reachable one, as described below.
#'
#' The fallback is the nearest reachable peak, at both ends of the bracket.
#' \itemize{
#'   \item A target at or before the plasma peak, or nearer to it than
#'     \code{KE0_FOLLOWS_PLASMA_FACTOR} times the curve's fastest rate can
#'     bring the effect site, gets that ke0: the effect site follows the
#'     plasma curve with a lag of 1% of its fastest time constant and peaks
#'     as early as any effect site can.  It is the limit the solved ke0 tends
#'     to as a patient's plasma peak approaches tPeak from below (the solved
#'     ke0 grows without bound there), so the effect-site curve is continuous
#'     across the boundary, and finite.
#'   \item A target later than even \code{KE0_SOLVE_MIN} can reach (a plasma
#'     curve so brief that only an absurdly slow effect site peaks that late)
#'     gets that smallest ke0, whose effect site is then close to zero, as the
#'     exact ke0 below it would also give.
#' }
#' Every patient for whom a ke0 exists inside the bracket gets exactly the ke0
#' it got before, bit for bit.
#'
#' What the stop used to guard, a library tPeak entered earlier than the
#' library's own plasma peak (two numbers from different sources, or an onset
#' read as a peak), is a property of the drug and not of a patient, so it is
#' checked where the drug is: test-ui-audit-carbon3-models.R solves every
#' oral tPeak at the reference patient and requires the effect site to peak
#' at it.
#'
#' The time is counted from the dose.  An absorption lag delays the plasma and
#' the effect site alike, so the curves are built from the start of absorption
#' and the lag is added to both peaks.
#'
#' @param tPeak observed time to peak effect after an oral dose, in minutes
#' @param coef coefficients of the oral plasma curve on the drug's own
#'   eigenvalues, already carrying absorption and bioavailability
#' @param lambda those eigenvalues
#' @param ka absorption rate constant, per minute
#' @param drug the drug's name, used only in the error message
#' @param lag oral absorption lag, in minutes
#' @returns ke0, per minute
#' @keywords internal
ke0FromTPeak <- function(tPeak, coef, lambda, ka, drug = "this drug", lag = 0)
{
  if (is.null(ka) || ka <= 0)
    stop("An oral tPeak needs an oral absorption constant, but ", drug,
         " has none.")

  use <- lambda > 0
  # The oral plasma curve: the drug's own exponentials plus the absorption one,
  # whose coefficient is minus the sum of the others so the curve starts at zero.
  oralCoef   <- c(coef[use], -sum(coef[use]))
  oralLambda <- c(lambda[use], ka)

  # The ke0 at which the effect site follows the plasma curve (see above):
  # the upper end of the bracket, and the answer when tPeak cannot be reached
  # from above.  Never below 10 /min, the upper end the bracket always had, so
  # that every ke0 solved before is solved the same way now.
  follows <- max(10, KE0_FOLLOWS_PLASMA_FACTOR * max(oralLambda))

  # Searched over a window scaled to the rates, as effectSitePeakTime()
  # does: over 0-4000 min a fast curve (ka 10 /min, lambda 1 /min, its peak at
  # 0.26 min) had underflowed to 0 where the search began, which then settled
  # near 4000 and took any tPeak as unreachable (CodeRabbit on PR #730)
  plasmaPeak <- lag + stats::optimize(
    function(t) sum(oralCoef * exp(-oralLambda * t)),
    c(0, min(4000, 20 / min(oralLambda))), maximum = TRUE
  )$maximum

  # No ke0 puts the peak at or before the plasma's own (see above): the
  # nearest reachable peak is the plasma peak itself, approached as ke0 grows
  # (Carbon's third UI audit, 2026-11-15, H3).
  if (tPeak <= plasmaPeak) return(follows)

  peakAt <- function(ke0) lag + effectSitePeakTime(oralCoef, oralLambda, ke0)

  # Bracket: peakAt() falls towards plasmaPeak as ke0 grows.  Widen downwards
  # until the peak is later than the target, which must happen as ke0 -> 0,
  # and upwards to `follows` until it is earlier (a tPeak just after the
  # plasma peak needs a ke0 above 10 /min, which made uniroot() stop).
  lo <- 1e-6
  hi <- 10
  while (peakAt(lo) < tPeak && lo > KE0_SOLVE_MIN) lo <- lo / 10
  while (peakAt(hi) > tPeak && hi < follows) hi <- min(hi * 10, follows)
  # Outside the bracket, the end nearest the target (see above)
  if (peakAt(lo) < tPeak) return(lo)
  if (peakAt(hi) > tPeak) return(hi)
  stats::uniroot(function(ke0) peakAt(ke0) - tPeak, c(lo, hi),
                 tol = .Machine$double.eps^0.5)$root
}


#' Back-solve ke0 from a time to peak effect observed after an IV bolus
#'
#' The intravenous counterpart of ke0FromTPeak(): the plasma curve peaks at
#' the moment of the bolus, so every positive time to peak effect is
#' reachable, and the peak time falls monotonically as ke0 rises.  The root is
#' bracketed and found with uniroot().
#'
#' This replaced a nested optimize(), ke0 searched over 0-200 per minute by
#' the squared error of a peak searched over 0-100 minutes.  The inner range
#' meant that a time to peak effect of 100 minutes or more could not be
#' reached and returned a wrong ke0 without an error, and the squared error
#' left morphine's 93.8 min solved to 93.83 min.  (Claude Code, 2026-10-17, from
#' an external review.)
#'
#' Reachable in principle is not reachable in floating point.  A plasma curve
#' that is gone within seconds (a Bayesian candidate at twenty times the
#' model's clearance and a twentieth of its volume: oxymorphone, pregabalin,
#' epinephrine and vasopressin) needs a ke0 below 1e-100 per minute to peak at
#' a tPeak of minutes, which no bracket reaches, and uniroot() stopped, which
#' failed the Bayesian update of that drug (Carbon's third UI audit,
#' 2026-11-15, H3).  A target outside the bracket now gets the end of the
#' bracket nearest to it, as ke0FromTPeak() does: \code{KE0_SOLVE_MIN}, whose
#' effect site is close to zero, as the exact ke0 would give, for a target
#' later than it can reach, and \code{KE0_SOLVE_MAX} for one earlier.  Every
#' tPeak solved before is solved exactly as before.
#'
#' @param tPeak observed time to peak effect after a bolus, in minutes
#' @param coef plasma bolus coefficients on the drug's eigenvalues
#' @param lambda those eigenvalues; zeros mark absent compartments
#' @returns ke0, per minute
#' @keywords internal
ke0FromTPeakBolus <- function(tPeak, coef, lambda)
{
  peakAt <- function(ke0) effectSitePeakTime(coef, lambda, ke0)

  # Bracket: widen downwards until the peak is later than the target, and
  # upwards until it is earlier.
  lo <- 1e-3
  hi <- 1
  while (peakAt(lo) < tPeak && lo > KE0_SOLVE_MIN) lo <- lo / 10
  while (peakAt(hi) > tPeak && hi < KE0_SOLVE_MAX) hi <- hi * 10
  # Outside the bracket, the end nearest the target (see above)
  if (peakAt(lo) < tPeak) return(lo)
  if (peakAt(hi) > tPeak) return(hi)
  stats::uniroot(function(ke0) peakAt(ke0) - tPeak, c(lo, hi),
                 tol = .Machine$double.eps^0.5)$root
}

# The ends of the ke0 brackets, per minute (ke0FromTPeak(),
# ke0FromTPeakBolus()): the values the two searches always widened to, now
# also the answers they give for a tPeak no ke0 inside them can reach
# (Carbon's third UI audit, 2026-11-15, H3).  KE0_FOLLOWS_PLASMA_FACTOR sets
# the ke0 of an effect site that follows an oral plasma curve, as a multiple
# of the curve's fastest rate: 100 puts the effect site's lag at 1% of the
# plasma curve's fastest time constant.
KE0_SOLVE_MIN <- 1e-12
KE0_SOLVE_MAX <- 1e6
KE0_FOLLOWS_PLASMA_FACTOR <- 100


# calculate c3 based on 4 coefficients, 4 exponents, and time
CE <- function(t, e_coef_bolus_1, e_coef_bolus_2, e_coef_bolus_3, e_coef_bolus_4, lambda_1, lambda_2, lambda_3, lambda_4)
{
  e_coef_bolus_1 * exp(-lambda_1 * t) +
    e_coef_bolus_2 * exp(-lambda_2 * t) +
    e_coef_bolus_3 * exp(-lambda_3 * t) +
    e_coef_bolus_4 * exp(-lambda_4 * t)
}


#' Validate a drug's `molar` block
#'
#' A drug whose CSV `Concentration.Units` is `mmol` is plotted in millimoles
#' per litre, and its model must return `molar = list(molecularWeight = g)`,
#' the grams of the product as dosed per mole of what is plotted, so that
#' `simCpCe()` can turn a dose in grams into millimoles.  A drug given as
#' more than one product, each with its own weight, returns a named vector,
#' one weight per product, named by the word the product's units carry
#' (intravenous calcium, `R/drugs_calcium.R`: `chloride` and `gluconate`);
#' every dose of such a drug must then name its product, which
#' `molarWeightOfDoses()` enforces.  The block is refused for any other
#' concentration unit, where it would be ignored silently.
#'
#' @param molar the model's `molar` field, or NULL
#' @param drug the drug name, for the message
#' @param concentrationUnits the CSV's `Concentration.Units`
#' @returns the block, or NULL when the drug has none
#' @keywords internal
validateMolar <- function(molar, drug, concentrationUnits)
{
  molarUnits <- identical(as.character(concentrationUnits), "mmol")
  if (is.null(molar)) {
    if (molarUnits)
      stop("Invalid molar block for ", drug, ": a drug with Concentration.Units ",
           "\"mmol\" must return molar = list(molecularWeight = ...).")
    return(NULL)
  }
  if (!molarUnits)
    stop("Invalid molar block for ", drug, ": only a drug with ",
         "Concentration.Units \"mmol\" may return one.")
  mw <- if (is.list(molar)) molar$molecularWeight else NULL
  if (is.null(mw) || !is.numeric(mw) || length(mw) < 1 || any(!is.finite(mw)) || any(mw <= 0))
    stop("Invalid molar block for ", drug, ": molecularWeight must be a positive ",
         "number (grams per mole), or a vector of them named by product.")
  if (length(mw) > 1 || !is.null(names(mw))) {
    products <- names(mw)
    if (is.null(products) || any(is.na(products) | !nzchar(products)) ||
        any(duplicated(products)) || any(grepl(" ", products)))
      stop("Invalid molar block for ", drug, ": a molecularWeight for more than one ",
           "product must be named by the product words the units carry, each a ",
           "single word, no two alike.")
  }
  list(molecularWeight = mw)
}

#' Grams per mole for each dose of a molar drug
#'
#' One weight per dose row: the block's single weight, or for a drug given
#' as several products the weight of the product each unit names (see
#' `validateMolar()`).  A dose of such a drug whose unit names no product
#' is refused rather than guessed: for intravenous calcium a bare "g" would
#' be either 6.8 or 2.2 mmol, and the difference is the dosing error the
#' source study was prompted by.
#'
#' @param molar a validated `molar` block
#' @param units the dose rows' units
#' @param drug the drug name, for the message
#' @returns numeric vector the length of `units`
#' @keywords internal
molarWeightOfDoses <- function(molar, units, drug = "")
{
  mw <- molar$molecularWeight
  if (length(mw) == 1 && is.null(names(mw))) return(rep(mw, length(units)))
  product <- doseProduct(units, names(mw))
  missing <- is.na(product)
  if (any(missing))
    stop("Dose unit for ", drug, " must name the product, one of ",
         paste(names(mw), collapse = ", "), ": ",
         paste(unique(as.character(units)[missing]), collapse = ", "))
  unname(mw[product])
}

#' Validate a drug's `doseProducts` block
#'
#' A named numeric vector: for each product word a dose unit may carry
#' (`doseProduct()`), the mass of the plotted drug in one unit mass of the
#' product, a finite number above 0 and at most 1 (a salt or prodrug carries
#' no more of the drug than its own mass).  NULL when the drug declares none.
#'
#' @param products the model's `doseProducts` field, or NULL
#' @param drug the drug name, for the message
#' @returns the block, or NULL
#' @keywords internal
validateDoseProducts <- function(products, drug)
{
  if (is.null(products)) return(NULL)
  ok <- is.numeric(products) && length(products) > 0 &&
    !is.null(names(products)) && all(nzchar(names(products))) &&
    !anyDuplicated(names(products)) &&
    all(is.finite(products)) && all(products > 0 & products <= 1)
  if (!ok)
    stop("Invalid doseProducts block for ", drug, ": a named numeric vector of ",
         "factors above 0 and at most 1 is required.")
  products
}

#' Validate a drug's `unitPotency`
#'
#' Micrograms of the plotted drug in one unit of potency, a finite number
#' above 0, for a drug dosed in units and plotted by mass (oxytocin).  NULL
#' when the drug declares none.
#'
#' @param potency the model's `unitPotency` field, or NULL
#' @param drug the drug name, for the message
#' @returns the value, or NULL
#' @keywords internal
validateUnitPotency <- function(potency, drug)
{
  if (is.null(potency)) return(NULL)
  if (!is.numeric(potency) || length(potency) != 1 || !is.finite(potency) || potency <= 0)
    stop("Invalid unitPotency for ", drug, ": one finite number of micrograms per unit above 0 is required.")
  potency
}

#' Stop on a disposition the engines cannot use
#'
#' Every rate constant is a clearance over a volume, so a volume of zero
#' divides by zero, and an infinite or NaN covariate term (a negative power of
#' an age of 0, say) would otherwise run on into the eigenvalue solver and the
#' plot as NaN.  stanpumpR cannot anticipate every patient it is given, so the
#' guard sits here, once, for every model: volumes must be finite and
#' positive, clearances finite and not negative (a missing compartment is
#' v = 1, cl = 0).  It names the drug, the parameter and its value.
#'
#' @param drug the drug name
#' @param event the PK event
#' @param pk a named list of v1, v2, v3, cl1, cl2, cl3
#' @return invisibly NULL; stops if any value is unusable
#' @keywords internal
checkDispositionFinite <- function(drug, event, pk)
{
  for (name in names(pk)) {
    value <- pk[[name]]
    isVolume <- startsWith(name, "v")
    ok <- is.numeric(value) && length(value) == 1 && is.finite(value) &&
      (if (isVolume) value > 0 else value >= 0)
    if (!ok)
      stop("Unusable pharmacokinetic parameter for ", drug,
           if (!identical(event, PK_EVENT_DEFAULT)) paste0(" (", event, ")"), ": ",
           name, " = ", paste(format(value), collapse = ", "),
           if (isVolume) " (a volume must be finite and positive)"
           else " (a clearance must be finite and not negative)",
           call. = FALSE)
  }
  invisible(NULL)
}


# Why a drug's model cannot take per-parameter PK multipliers (V1 to CL3 on
# their own), or NULL: only a plain mammillary model, whose PK sets are all
# its disposition, can (the Simulation API's pkMultipliers)
pkParameterProblem <- function(X)
{
  if (!is.null(X$michaelisMenten)) return("its elimination is saturable")
  if (!is.null(X$transitChain)) return("it has a transit chain")
  if (!is.null(X$parallelSystems)) return("it is the sum of parallel systems")
  if (!is.null(X$biliaryStore)) return("it has a biliary store")
  if (!is.null(X$metabolite)) return("it forms a metabolite")
  if (!is.null(X$doseDependent)) return("its parameters depend on the dose")
  if (!is.null(X$dosePhase)) return("its parameters change with the dose phase")
  if (!is.null(X$courseSteps)) return("its clearance steps during the course")
  if (!is.null(X$inr) || !is.null(X$act)) return("it is plotted as a clotting time")
  NULL
}
