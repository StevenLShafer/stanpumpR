# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Opus 5), 2026-09-02, at the request of
# Steven L. Shafer, as the parameter layer for the inhaled-gas engine.
#
# Structure and parameter values follow the GasMan(R) model of James H. Philip
# as described in the peer-reviewed literature (Philip is a co-author of the
# first reference below).  GasMan's source is published under the GPL-3.0 at
# github.com/rasman/gasmanonline (its API, and its desktop and web
# application; commit d3a2dd3 was the one compared).  The values here are the
# literature's; they agree with that source's gasman.ini
# (inst/validation/VALIDATION.md), and the cardiac output and ventilation
# scaling are read from its GasDoc.cpp, as noted in getGasBody().  Until
# 2026-11-23 this said GasMan was closed source (ChatGPT's gas-engine audit of
# 2026-11-23).
#
#   Weber J, Schmidt J, Wirth S, Schumann S, Philip JH, Eberhart LHJ.
#   Context-sensitive decrement times for inhaled anesthetics in obese patients
#   explored with GasMan(R).  J Clin Monit Comput.  PMC7943506.
#     -> "a flow-limited four-compartment mammillary model (alveolar gas, the
#        vessel-rich group, muscle group and fat group)"; tissue volumes for the
#        70 kg standard (VRG 6 L, muscle 33 L, fat 14.5 L); cardiac output
#        5.0-6.03 L/min; partition coefficients for blood, brain, muscle, fat.
#
#   Hendrickx JFA, Lemmens HJM, Shafer SL.  Do distribution volumes and
#   clearances relate to tissue volumes and blood flows?  A computer simulation.
#   PMC1508141.  -> same four patient compartments.
#
# STATUS: the ODE structure has been verified numerically (see
# tests/testthat/test-gas-engine.R -- closed form vs. RK4, mass balance, and
# analytic single-compartment limits).  The partition coefficients below for
# sevoflurane, isoflurane and desflurane equal GasMan's own (Weber et al.
# 2021, J Clin Monit Comput 35:343-354, Table 1).  Their MAC at 40 is not
# GasMan's since 2026-11-23: it is Mapleson 1996's (MAC40 and GASMAN_MAC40
# below; ChatGPT's round-2 gas audit, A-01, found this sentence saying both
# were GasMan's).  Nitrous oxide and nitrogen are not in that table.  The circuit volume is marked
# TODO(fixture) in getGasBody().
# -----------------------------------------------------------------------------


#' Physical properties of the inhaled gases
#'
#' One row per gas.  All partition coefficients are dimensionless ratios at
#' 37 degrees C.
#'
#' Columns:
#' \describe{
#'   \item{gas}{name, matching the dose-table drug name}
#'   \item{soluble}{TRUE for gases carried by blood into the tissue
#'     compartments (nitrous oxide, the volatiles, nitrogen); FALSE for oxygen,
#'     which is modelled in the gas phase only with a metabolic sink -- it binds
#'     haemoglobin nonlinearly and has no meaningful partition coefficient.}
#'   \item{lambda_blood}{blood:gas partition coefficient: Esper 2015's for the
#'     volatile agents, GasMan's with \code{gasMans = TRUE}}
#'   \item{tg_brain, tg_muscle, tg_fat}{tissue:GAS partition coefficients, as
#'     gasman.ini gives them (VRG, MUS, FAT).  These are what the equations
#'     need; they are NOT tissue:blood and must not be multiplied by
#'     \code{lambda_blood} again -- see \code{gasPartitionTissueGas()}.}
#'   \item{MAC40}{minimum alveolar concentration at age 40, in % of 1 atm.
#'     NA for gases with no anaesthetic potency in this context.}
#'   \item{potent}{TRUE if the gas contributes to the MAC sum}
#'   \item{flagged, flagNote}{provenance: TRUE, with a note, for a value used
#'     as GasMan states it although known to be wrong; see
#'     \code{flaggedGasParameters()}}
#' }
#'
#' The vessel-rich group is parameterised with the BRAIN partition coefficient,
#' which is how Weber et al. tabulate GasMan's parameters, and is why the VRG
#' tension is reported to the user as "brain".
#'
#' @param gasMans TRUE for GasMan's blood:gas coefficients of the volatile
#'   agents (\code{GASMAN_BLOOD_GAS}), which the comparisons with GasMan use
#' @returns a data frame of gas properties
#' @export
getGasProperties <- function(gasMans = FALSE)
{
  bloodGas <- if (isTRUE(gasMans)) GASMAN_BLOOD_GAS else GAS_BLOOD_GAS

  data.frame(
    gas     = c("nitrousOxide", "sevoflurane", "isoflurane", "desflurane",
                "nitrogen", "oxygen"),
    soluble = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),

    # Blood:gas: Esper 2015's for the volatile agents (GAS_BLOOD_GAS), or
    # GasMan's ("Lambda" in gasman.ini) for the comparison with GasMan;
    # nitrous oxide's and nitrogen's are GasMan's either way
    lambda_blood = c(0.47, bloodGas[["sevoflurane"]], bloodGas[["isoflurane"]],
                     bloodGas[["desflurane"]], 0.014, NA),

    # Tissue:GAS ("VRG" / "MUS" / "FAT" in gasman.ini).  Note these are
    # tissue:gas, NOT tissue:blood: desflurane's VRG of 0.54 is GasMan's
    # blood:gas 0.42 times a brain:blood of about 1.3.  They are properties
    # of the tissues and did not move when the blood:gas coefficients became
    # Esper's, so each tissue:blood ratio fell (GAS_BLOOD_GAS).  An earlier version of this file
    # stored tissue:blood and multiplied, which was one conversion too many.
    tg_brain  = c(0.42, 1.1, 2.1, 0.54, 0.010, NA),
    tg_muscle = c(0.54, 2.4, 4.5, 0.97, 0.014, NA),
    tg_fat    = c(1.08, 34,  70,  13,   0.070, NA),

    # MAC, % of 1 atm, at the reference age of 40: Mapleson 1996's global
    # values (Br J Anaesth 76:179-185, abstract and Table 2;
    # papers/digests/PMID_8777094.md), the same meta-analysis whose age slope
    # macForAge() applies, so slope and intercepts are one fit.  Shafer's
    # decision of 2026-11-23, from ChatGPT's gas-engine audit (B-02): "We
    # validated against GasMan initially, but are now moving to more recent
    # research."  Until then these were GasMan's (GASMAN_MAC40 below), which
    # are also the US labels' (Ultane 2.1% at 40, Forane 1.15% at 31-55,
    # Suprane 6.0% at 45); at a given tension Mapleson's raise sevoflurane's
    # MAC-equivalents by 16.7% and nitrous oxide's by 5.8%, and lower
    # isoflurane's by 6.0% and desflurane's by 9.1%.  MAC enters no uptake,
    # so the GasMan validation, which compares tensions, is untouched.
    # Nitrogen's 200 is GasMan's own figure, recorded as it stands and
    # flagged below rather than corrected or omitted; it is inert because
    # nitrogen is not summed into MAC.
    MAC40 = c(104, 1.80, 1.17, 6.6, 200, NA),

    # Whether the agent contributes to the summed MAC.  gasman.ini gives
    # nitrogen a MAC of 200, presumably for hyperbaric completeness, but
    # including it would post 0.4 MAC on room air, so it is excluded here.
    # Flagged rather than assumed -- see the note in the header.
    potent = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),

    # Provenance flags.  A value is used as GasMan states it, so that
    # validation compares like with like, but is marked when its provenance is
    # known to be wrong.  FALSE means "not yet checked", not "verified".
    flagged = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
    flagNote = c(NA, NA, NA, NA,
                 paste("MAC 200 (2 atm) contradicts Eger's estimate of 110 atm",
                       "(Koblin, Eger et al., Anesth Analg 1998;87:419-424, rats),",
                       "i.e. 11000% of one atmosphere: low by about 55-fold.",
                       "Room air is 0.79 atm nitrogen, so the true contribution",
                       "is about 0.007 MAC, not the 0.4 MAC this figure implies."),
                 NA),

    stringsAsFactors = FALSE
  )
}


#' Blood:gas partition coefficients of the volatile agents at 37 C
#'
#' Esper T, Wehner M, Meinecke CD, Rueffert H.  Blood/gas partition
#' coefficients for isoflurane, sevoflurane, and desflurane in a clinically
#' relevant patient population.  Anesth Analg 2015;120:45-50 (PMID 25393590),
#' read in full 2026-11-27: 120 adult patients, haematocrit 0.41 (SD 0.04),
#' isoflurane 1.45 (0.12), sevoflurane 0.74 (0.06), desflurane 0.57 (0.04).
#' Steven L. Shafer, 2026-11-28: "Baseline blood:gas - Use esper.  We will
#' document that as a change in the letter to Jim Philip."  Until then they
#' were GasMan's (\code{GASMAN_BLOOD_GAS}).  Esper measured no nitrous oxide,
#' which keeps GasMan's 0.47.  The tissue:gas coefficients are properties of
#' the tissues and are unchanged, so each tissue:blood ratio falls by the
#' ratio of the old to the new blood:gas coefficient (isoflurane's
#' brain:blood from 1.62 to 1.45); the other reading, holding tissue:blood,
#' would raise every tissue's capacity by 10 to 36%
#' (docs/gas-engine-expansion.md).
#' @keywords internal
GAS_BLOOD_GAS <- c(sevoflurane = 0.74, isoflurane = 1.45, desflurane = 0.57)

#' GasMan's blood:gas partition coefficients, superseded
#'
#' "Lambda" in gasman.ini, the engine's until 2026-11-28.  Kept for the
#' comparison with GasMan: a run with \code{volumeConversion = FALSE} or the
#' semi-closed circuit takes them (\code{gasPropertiesOf()}).
#' @keywords internal
GASMAN_BLOOD_GAS <- c(sevoflurane = 0.65, isoflurane = 1.3, desflurane = 0.42)

#' Slope of ln(blood:gas) on haematocrit, per percentage point
#'
#' Zhou JX, Liu Y, Liu J.  Chin Med J 2002;115:1014-9 (PMID 12150733),
#' abstract and Table 1, read on the page images: blood diluted with saline
#' to haematocrits of 20 to 40%.  Steven L. Shafer, 2026-11-27: "Hematocrit
#' changes solubility.  Use Zhou's 2002 coefficients."  Applied about
#' \code{GAS_HAEMATOCRIT_REFERENCE} across the whole Haemoglobin slider (12 to
#' 60%), so both ends are extrapolated.  Tissue:gas coefficients, nitrous
#' oxide and nitrogen are unchanged.  Between people haematocrit does not
#' predict solubility (Esper 2015; Hu 2001), and replacing red cells with the
#' person's own plasma moved isoflurane's the other way (Lerman 1984): this
#' is one person's blood diluted with saline.
#' @keywords internal
GAS_HAEMATOCRIT_SOLUBILITY_SLOPE <- c(desflurane = 0.0094, sevoflurane = 0.0092,
                                      isoflurane = 0.0154)

#' The haematocrit, per cent, at which the blood:gas coefficients are stated:
#' the default haemoglobin of 15 g/dL times 3
#' @keywords internal
GAS_HAEMATOCRIT_REFERENCE <- 45

#' Haematocrit, per cent, from haemoglobin, g/dL: three times it, the one
#' slider moving both (Shafer, 2026-11-26)
#' @param haemoglobin g/dL, or NULL for the default
#' @keywords internal
gasHaematocrit <- function(haemoglobin = NULL)
{
  if (is.null(haemoglobin)) return(GAS_HAEMATOCRIT_REFERENCE)
  3 * haemoglobin
}

#' GasMan's MAC at 40, superseded
#'
#' The MAC of each potent agent in GasMan's gasman.ini, which stanpumpR used
#' until 2026-11-23, when Shafer moved to Mapleson 1996's (getGasProperties()
#' MAC40).  Kept as the record of what the engine was validated with, and for
#' a comparison with GasMan's own MAC output.
#' @noRd
GASMAN_MAC40 <- c(nitrousOxide = 110, sevoflurane = 2.1, isoflurane = 1.1,
                  desflurane = 6.0)


#' Parameters whose provenance is known to be wrong
#'
#' GasMan's values are used as they stand so that validation compares like with
#' like, but the ones known to be wrong are flagged rather than silently
#' corrected.  An empty result does not mean the table has been verified; it
#' means nothing further has been checked yet.
#'
#' @returns a data frame of the flagged gases and the reason
#' @export
flaggedGasParameters <- function()
{
  props <- getGasProperties()
  props[props$flagged, c("gas", "MAC40", "flagNote")]
}


#' The agents that contribute to summed MAC
#'
#' @returns character vector of gas names
#' @export
potentAgents <- function()
{
  props <- getGasProperties()
  props$gas[props$potent]
}


#' Tissue:gas partition coefficients for one gas
#'
#' The differential equations are written in gas tensions, so the capacity of a
#' tissue is its volume times its tissue:GAS partition coefficient.  That is
#' what \code{getGasProperties()} stores, so this is a selection, not a
#' conversion: no factor of \code{lambda_blood} is applied.
#'
#' @param props one row of \code{getGasProperties()}
#' @returns named numeric vector: brain, muscle, fat (tissue:gas)
#' @export
gasPartitionTissueGas <- function(props)
{
  c(
    brain  = props$tg_brain,
    muscle = props$tg_muscle,
    fat    = props$tg_fat
  )
}


#' Body and breathing-circuit geometry for the inhaled-gas model
#'
#' Tissue volumes and cardiac output scale with body size from the 70 kg
#' standard, by body composition when the patient's height, age and sex are
#' given and \code{adjustToFFM} is TRUE (below), otherwise linearly with
#' weight as GasMan does.  Circuit volume is a property of the anaesthesia
#' machine, not the patient, so it does not scale.
#'
#' BODY COMPOSITION (Shafer, 2026-11-25, built the same day).  With the
#' library's fat-free mass (\code{ffmAlSallami()}), FFM, and the fat mass
#' FM = weight - FFM, each over the reference man's (70 kg, 170 cm, 35
#' years: FFM 54.48 kg, FM 15.52 kg; \code{FFM_REFERENCE}):
#' \itemize{
#'   \item the vessel-rich group, the muscle group and the alveolar volume
#'     (functional residual capacity) scale with FFM;
#'   \item the fat group's volume scales with FM;
#'   \item the vessel-rich and muscle groups' blood flows scale with FFM to the
#'     0.75 (the clearance exponent of \code{pkSizeFactors()}), and the fat
#'     group's flow with its volume to the 0.75, Weber 2021's Equation 1
#'     (excess fat perfused at the standard fat's flow scaled allometrically);
#'   \item cardiac output is the sum of the three flows, and each group's
#'     share of it follows.
#' }
#' At the reference man this is GasMan's standard exactly (6.0, 33.0 and 14.5
#' L; 76, 18 and 6\% of 5 L/min).  The lean groups follow the patient's
#' fat-free mass, which rises a little with weight at a given height (Al-Sallami),
#' so a heavier patient's lean volumes and flows are larger too, not as they
#' were; the fat group's flow is its volume^0.75 (Weber 2021, Equation 1:
#' at 100 kg, 44.87 L of fat, 0.70 L/min where its Table 2, with its shares
#' rounded to whole per cent, prints 0.77).  Weber 2021 kept the lean volumes
#' of its obese GasMan models unchanged and did not scale a child; the lean
#' terms here are stanpumpR's (Devin's audit for Charles Minto, 2026-12-09,
#' found this paragraph still described Weber's model).  Oxygen consumption is in proportion to the
#' cardiac output, and the default ventilation to the oxygen consumption
#' (\code{defaultGasVentilation()}): see OXYGEN CONSUMPTION below.  With
#' \code{adjustToFFM} FALSE (the Patient Profile's fat-free-mass switch off),
#' or without height, age or sex, the scaling is GasMan's, which the
#' validation against GasMan at other weights uses.
#'
#' Cardiac output is GasMan's default: 5 L/min at 70 kg (gasman.ini
#' \code{[Defaults] CO=5}), scaled allometrically by \code{(weight / 70)^0.75},
#' as the desktop GasMan does when the user changes the weight.  GasMan's API
#' does not: \code{InitDocument} computes the factor at 70 kg and
#' \code{SetWeight} leaves the defaults alone, so the validation scenarios
#' give GasMan both flows (ChatGPT's round-2 gas audit, A-02).  Adopted 2026-10-05 at Shafer's direction ("for
#' now I want to be identical with GasMan; later on we will update with more
#' current data"), replacing the linear 75 mL/kg (5.25 L/min at 70 kg) he chose
#' on 2026-09-02.  Tissue and alveolar volumes still scale linearly with weight,
#' which is also what GasMan does (\code{fWtFactor = fWeight / STD_WEIGHT}).
#' DECIDED (Shafer, 2026-11-25; Gemini's gas-engine audit, B-01 and F-01):
#' the compartments are to scale by body composition, with the library's own
#' fat-free mass (Al-Sallami): the vessel-rich group and muscle by fat-free
#' mass, the fat group by fat mass, its blood flow following its volume as
#' Weber 2021 scaled it, anchored so that the 70 kg, 170 cm, 35-year-old man
#' is GasMan's standard exactly, with a GasMan-scaling option kept for the
#' validation cases at other weights.  Shafer: "Ted Eger would have approved."
#' Built 2026-11-25, as above.
#' OXYGEN CONSUMPTION (Steven L. Shafer, 2026-12-07, after Richard Epstein's
#' review of the gas engine: "Scale oxygen consumption allometrically").
#' \code{VO2} is \code{GAS_VO2_70KG} (245 mL/min STPD, 3.5 mL/kg/min at 70 kg)
#' times the cardiac output over the reference man's 5 L/min: with GasMan's
#' scaling \code{(weight / 70)^0.75}, 10.0 W^0.75 mL/min, Brody's and
#' Kleiber's allometric metabolic rate; by body composition, following the
#' lean and fat flows, so the fat adds little.  The share of the delivered
#' oxygen the body consumes is then the same at every size.  Until then it
#' was 3.5 mL/kg/min of total weight while the cardiac output was
#' allometric, so a 3.5 kg neonate consumed 12 mL/min (measured: about 6 to
#' 7 mL/kg/min) and took 11\% of the oxygen delivered, and a 200 kg patient
#' took 44\%, which desaturated the venous blood and, through the shunt, the
#' arterial.  GasMan has no oxygen, so the validation against it is
#' unchanged.
#'
#' Cardiac output is returned here as a single covariate-derived constant, but
#' \code{advanceClosedFormGas()} accepts it per segment, so making it
#' time-varying later requires no change to the engine.
#'
#' @param weight patient weight, kg
#' @param circuitVolume breathing-circuit volume in litres (bag + tubing +
#'   absorber).  This sets the time constant of the lag between the vaporiser
#'   dial and the inspired concentration, and is what makes low-flow anaesthesia
#'   behave differently from high-flow.
#'   TODO(fixture): confirm the value GasMan 4.2 uses.
#' @param height,age,sex the patient's height (cm), age (years) and sex, for
#'   the body-composition scaling; any NULL gives GasMan's linear scaling
#' @param adjustToFFM FALSE for GasMan's linear scaling whatever is given
#'
#' @returns a list of geometry and flow parameters
#' @export
getGasBody <- function(weight = 70, circuitVolume = 8, height = NULL, age = NULL,
                       sex = NULL, adjustToFFM = TRUE)
{
  scale <- weight / 70
  composition <- gasBodyComposition(weight, height, age, sex, adjustToFFM)

  body <- list(
    # Gas-phase volumes, litres
    V_circuit  = circuitVolume,   # machine, not weight-scaled
    V_alveolar = 2.5 * scale,     # functional residual capacity

    # Tissue volumes, litres (Weber et al., 70 kg standard)
    V_brain    = 6.0  * scale,    # vessel-rich group, parameterised as brain
    V_muscle   = 33.0 * scale,
    V_fat      = 14.5 * scale,

    # Cardiac output, L/min
    Q_cardiac  = GAS_DEFAULT_CO_70KG * scale^GAS_DEFAULT_VA_WEIGHT_EXPO,  # GasMan: 5 L/min, allometric

    # Fraction of cardiac output to each tissue group.  Must sum to 1.
    #
    # These are GasMan's [Ratio] values from gasman.ini, adopted deliberately.
    # An earlier version of this file used 0.75 / 0.20 / 0.05, which carried no
    # citation and was not GasMan's.  That difference was small but structural:
    # it was the entire residual disagreement between this engine and the
    # GasMan baseline once every other difference had been controlled -- about
    # 0.45% on alveolar sevoflurane at 30 minutes, and it did NOT shrink as the
    # step size shrank, which is how it was found.  See
    # tests/testthat/test-gas-convergence.R.
    #
    # PROVENANCE.  Weber et al. 2021 (Table 2) publish exactly these fractions,
    # 76 / 18 / 6%, for GasMan's 70 kg standard patient, but give no primary
    # physiological source for them.  They are carried unchanged so that this
    # engine can be checked against GasMan; replacing them with values
    # supported by the physiological literature is a later, separate,
    # documented step.  Do not change them casually -- doing so breaks the
    # validation chain.
    f_brain    = 0.76,
    f_muscle   = 0.18,
    f_fat      = 0.06,

    # Oxygen consumption, L/min STPD: 245 mL/min at 70 kg (3.5 mL/kg/min),
    # and elsewhere in proportion to the cardiac output (below).
    # This is a constant volume sink in the gas phase and exists whether or not
    # nitrous oxide is present.  It is an STPD volume, as oxygen consumption
    # is by convention; the gas balance takes gasOxygenUptake(body), the same
    # oxygen at body temperature in the engine's unit of pressure, and the
    # arterial oxygen content (mL O2/dL, also STPD) takes this value.
    VO2        = GAS_VO2_70KG * scale^GAS_DEFAULT_VA_WEIGHT_EXPO
  )
  if (is.null(composition)) return(body)

  # By body composition (the documentation above): lean volumes and the lungs
  # by FFM, fat by FM, flows allometric in each, cardiac output their sum
  lean <- composition[["lean"]]
  fat <- composition[["fat"]]
  body$V_alveolar <- 2.5 * lean
  body$V_brain <- 6.0 * lean
  body$V_muscle <- 33.0 * lean
  body$V_fat <- 14.5 * fat
  flow <- GAS_DEFAULT_CO_70KG * c(brain = 0.76 * lean^GAS_DEFAULT_VA_WEIGHT_EXPO,
                                  muscle = 0.18 * lean^GAS_DEFAULT_VA_WEIGHT_EXPO,
                                  fat = 0.06 * fat^GAS_DEFAULT_VA_WEIGHT_EXPO)
  body$Q_cardiac <- sum(flow)
  # Oxygen consumption follows the cardiac output, so the share of the
  # delivered oxygen the body takes is the reference man's at any size
  body$VO2 <- GAS_VO2_70KG * body$Q_cardiac / GAS_DEFAULT_CO_70KG
  body$f_brain <- unname(flow[["brain"]] / body$Q_cardiac)
  body$f_muscle <- unname(flow[["muscle"]] / body$Q_cardiac)
  body$f_fat <- unname(flow[["fat"]] / body$Q_cardiac)
  body$composition <- composition
  body
}

#' The patient's fat-free and fat mass over the reference man's
#'
#' For \code{getGasBody()}'s body-composition scaling.  The fat mass is held
#' at a hundredth of the weight at least, so no fat group is empty.
#' @inheritParams getGasBody
#' @returns c(lean, fat), the two ratios, or NULL for GasMan's linear scaling
#'   (\code{adjustToFFM} FALSE, or any of height, age and sex missing)
#' @keywords internal
gasBodyComposition <- function(weight, height = NULL, age = NULL, sex = NULL,
                               adjustToFFM = TRUE)
{
  if (!isTRUE(adjustToFFM) || is.null(height) || is.null(age) || is.null(sex) ||
      length(height) != 1 || length(age) != 1 || length(sex) != 1 ||
      !is.finite(height) || !is.finite(age) || is.na(sex))
    return(NULL)
  ffm <- ffmAlSallami(weight, height, age, sex)
  ffm <- min(ffm, 0.99 * weight)
  fmReference <- FFM_REFERENCE_WEIGHT - FFM_REFERENCE
  # unname(): a named weight (c(patient = 70)) would give "lean.patient"
  c(lean = unname(ffm / FFM_REFERENCE), fat = unname((weight - ffm) / fmReference))
}


#' Age-adjusted MAC
#'
#' Mapleson's relation: MAC declines about 6% per decade of age.
#' \deqn{MAC(age) = MAC_{40} \times 10^{-0.00269 (age - 40)}}
#'
#' Mapleson (Br J Anaesth 1996;76:179-185) fitted ages from 1 year up.  Below
#' 1 year the relation is extrapolated, and changes MAC by under 1% from its
#' value at 1 year.  It does not model the MAC measured in infants: higher
#' than this relation gives in term neonates and infants (sevoflurane 3.3% in
#' neonates and 3.2% at 1-6 months, Lerman 1994, against 2.31% here at
#' birth), peaking within the first year for isoflurane and desflurane
#' (isoflurane 1.87% at 1-6 months, Cameron 1984; desflurane 9.92% at 6-12
#' months, Taylor and Lerman 1991), and lower in preterm neonates (isoflurane
#' 1.28% under 32 weeks' gestation and 1.41% at 32-37 weeks, LeDez and Lerman
#' 1987, against 1.50% here at birth): each figure checked against the
#' paper's digest card on 2026-12-07, the four papers being in the archive.
#' Whether measured infant MAC replaces this relation below 1 year was put to
#' Shafer on 2026-11-25 (Gemini's gas-engine audit, B-03 and F-03) and
#' DEFERRED until the papers were read; they are, and the decision is his
#' (PMIDs 8024136, 1741518 and 6703367; \code{papers/pending-work.csv}). He
#' decided on 2026-12-02 against a preterm term (3631603).
#'
#' @param MAC40 MAC at age 40, % of 1 atm
#' @param age patient age in years
#' @returns age-adjusted MAC, % of 1 atm
#' @export
macForAge <- function(MAC40, age)
{
  MAC40 * 10^(-0.00269 * (age - 40))
}


# Dead space, as a fraction of minute ventilation (Shafer, 2026-10-05).  The
# "ventilation" row of the dose table is MINUTE ventilation; alveolar
# ventilation, which is what exchanges gas, is the rest.  GasMan has no dead
# space: what it calls ventilation is alveolar ventilation.
GAS_DEAD_SPACE_FRACTION <- 0.3

# The dead space a physiology event may set (Steven L. Shafer, 2026-12-07,
# taking Claude's recommendation on Richard Epstein's review: "make dead space
# adjustable; it rises in Trendelenburg and reverse Trendelenburg"): the
# Physiology panel's **Dead space** slider, in per cent of each breath, 20 to
# 70, 30 by default.  Above 30% the excess is ALVEOLAR dead space, ventilated
# and not perfused, which is what a change of position, a pulmonary embolism
# or a fall in cardiac output adds: it takes alveolar ventilation away and,
# breathed out with the perfused alveoli's gas, dilutes the end-tidal sample
# (gasAlveolarDeadSpace()), so the arterial carbon dioxide rises while the
# end-tidal falls behind it.  Below 30% the anatomical dead space is less
# (a short circuit), and the end-tidal dilution keeps its 10%.
GAS_DEAD_SPACE_MIN <- 0.2
GAS_DEAD_SPACE_MAX <- 0.7
GAS_DEAD_SPACE_STEP <- 0.05

#' A body's dead space, a fraction of the ventilation delivered
#' @param body a gas body
#' @param fallback the run's own (simulateGases()'s argument)
#' @keywords internal
gasDeadSpace <- function(body, fallback = GAS_DEAD_SPACE_FRACTION)
  if (!is.null(body) && !is.null(body$deadSpace)) body$deadSpace else fallback

#' The alveolar dead space's share of the gas the end-tidal sample is
#'
#' 10\% (\code{GAS_CO2_ALVEOLAR_DEAD_SPACE}) at the normal dead space and
#' below; above it the excess dead space is alveolar, its gas the inspired
#' gas, so of the gas leaving the alveoli the share from perfused alveoli
#' falls from 0.9 in proportion to the alveolar ventilation, 0.9 (1 - d)/0.7:
#' 36\% of the sample at a dead space of 50\%.
#' @param d the dead space, a fraction (a vector)
#' @returns the fraction of the end-tidal sample that is inspired gas
#' @keywords internal
gasAlveolarDeadSpace <- function(d)
{
  normal <- GAS_DEAD_SPACE_FRACTION
  ifelse(d <= normal, GAS_CO2_ALVEOLAR_DEAD_SPACE,
         1 - (1 - GAS_CO2_ALVEOLAR_DEAD_SPACE) * (1 - d) / (1 - normal))
}

#' The dead space each row of a gas run had (its body's)
#' @param sim simulateGases()'s value
#' @returns one fraction per row of the run
#' @keywords internal
gasDeadSpaceRows <- function(sim)
{
  n <- length(sim$timeLine)
  fallback <- if (is.null(sim$deadSpace)) GAS_DEAD_SPACE_FRACTION else sim$deadSpace
  if (!is.null(sim$bodySteps) && !is.null(sim$bodyRow))
    return(vapply(sim$bodySteps$body, gasDeadSpace, numeric(1), fallback = fallback)[sim$bodyRow])
  rep(gasDeadSpace(sim$body, fallback), n)
}

#' Check a dead space setting
#' @param x a fraction
#' @returns x; an error if it is not one number in range
#' @keywords internal
checkDeadSpace <- function(x)
{
  if (!(is.numeric(x) && length(x) == 1 && is.finite(x) &&
        x >= GAS_DEAD_SPACE_MIN - 1e-9 && x <= GAS_DEAD_SPACE_MAX + 1e-9))
    stop("Invalid dead space: ", format(x), " (", GAS_DEAD_SPACE_MIN, " to ",
         GAS_DEAD_SPACE_MAX, " of each breath)", call. = FALSE)
  x
}

#' The dead space from the Physiology panel's slider (per cent), untrusted
#' @param value the slider's value, per cent
#' @returns a fraction, the default for anything unreadable, held to range
#' @keywords internal
deadSpaceFromInput <- function(value)
{
  x <- suppressWarnings(as.numeric(value))
  if (length(x) != 1 || !is.finite(x)) return(GAS_DEAD_SPACE_FRACTION)
  min(max(x / 100, GAS_DEAD_SPACE_MIN), GAS_DEAD_SPACE_MAX)
}


# Respiratory quotient: litres of carbon dioxide produced per litre of oxygen
# consumed.  0.8 is the usual figure for a mixed diet.
#
# Why it is here.  Oxygen consumed leaves the gas phase, and the gas volume
# shrinks by that much (Shafer, 2026-10-05: "as oxygen is consumed, the gas
# volume shrinks.  CO2 is added as oxygen is consumed, but is removed by the CO2
# absorber").  The two halves of that happen in different places.  In the
# ALVEOLI carbon dioxide replaces most of the oxygen taken up, so alveolar gas
# shrinks only by VO2 - VCO2.  In the CIRCUIT the absorber removes the carbon
# dioxide from whatever exhaled gas is rebreathed, which is where the rest of
# the volume goes.  Getting the split right needs VCO2, hence this number.
#
# Since 2026-11-28 it is the default of the Respiratory quotient slider
# (gasRespiratoryQuotient(), below), as Shafer asked on 2026-11-26.
GAS_RESPIRATORY_QUOTIENT <- 0.8


#' One litre STPD in the gas engine's unit of volume
#'
#' Oxygen consumption and carbon dioxide production are STPD volumes by
#' convention (0 C, 760 mmHg, dry).  The engine counts gas in the alveoli at
#' body temperature, and its unit of tension, 1\% of a standard atmosphere (760 mmHg), is
#' \code{GAS_ALVEOLAR_TORR / 100} = 7.13 mmHg, the dry share of that
#' atmosphere.  One litre STPD is therefore
#' \code{(760 / 713) (273.15 + T) / 273.15} litres there: 1.2103 at 37 C.  Its
#' counterpart in mmHg and mL is the textbooks' 0.863 in
#' \code{PACO2 = 0.863 VCO2 / VA}: 760 x 310.15 / 273.15 / 1000.
#'
#' Until 2026-11-28 the engine subtracted \code{body$VO2} from the alveolar
#' gas unconverted, so its oxygen sink was 1/1.21 of the oxygen consumed: on
#' room air at 70 kg and 4 L/min of alveolar ventilation the alveolar oxygen
#' read 107 mmHg where the alveolar gas equation gives 99.  Found
#' while the mathematics of the gas engine expansion was drafted
#' (docs/gas-engine-expansion-mathematics.md, section 1); Steven L. Shafer,
#' 2026-11-28: "Yes to all eight."  GasMan carries no oxygen, so no comparison
#' with it moves.
#'
#' @param temperature body temperature, C; NULL is 37
#' @returns litres in the engine's unit per litre STPD
#' @keywords internal
gasStpdFactor <- function(temperature = NULL)
{
  if (is.null(temperature)) temperature <- 37
  (SEA_LEVEL_PRESSURE / GAS_ALVEOLAR_TORR) * (273.15 + temperature) / 273.15
}

#' Temperature of the gas at the flowmeters, C
#'
#' Steven L. Shafer, 2026-11-28: "Convert both, assuming 20 degrees C at the
#' flowmeter."  Room temperature, at which flowmeters are calibrated; the
#' vapour's molar volume in R/gasGreenhouse.R is taken at the same 20 C.
#' @keywords internal
GAS_FLOWMETER_TEMPERATURE <- 20

#' Litres in the lungs per litre of fresh gas at the flowmeters
#'
#' The three volumes of the gas engine arrive in three conditions.  The
#' ventilation is a volume at body temperature, saturated (BTPS).  The fresh
#' gas is read at the flowmeters dry and at room temperature
#' (\code{GAS_FLOWMETER_TEMPERATURE}): on its way to the alveoli it warms to
#' body temperature, (273.15 + T) / 293.15, 5.8\% at 37 C, and takes up water
#' vapour, P_B / (P_B - 47), 6.6\% at sea level, so a litre on the flowmeter
#' is 1.128 litres in the lungs.  Oxygen consumption is an STPD volume
#' (\code{gasStpdFactor()}, 1.210).  Until 2026-11-28 all three were taken
#' litre for litre, which kept the closed circuit's arithmetic (0.25 L/min of
#' oxygen against 0.245 L/min consumed) and put the alveolar oxygen about 9
#' mmHg high.  Found while piece 1 of the gas engine expansion was built:
#' converting the oxygen consumption alone left 0.25 L/min of oxygen 18\%
#' short of 0.245 L/min STPD.  Shafer, 2026-11-28: "Convert both, assuming 20
#' degrees C at the flowmeter.  That is correct.  Interestingly, I've never
#' even thought about it before."  With both, 0.25 L/min of oxygen at 20 C is
#' 0.233 L/min STPD, 5\% short of 0.245: the physics.
#'
#' The partial pressures of the humidified fresh gas are
#' \code{gasHumidityRatio()}'s business; this is the volume.  A body with
#' \code{volumesAsStated} TRUE takes every volume litre for litre, as GasMan
#' does (\code{advanceClosedFormGas(volumeConversion = FALSE)}, and always
#' with the semi-closed circuit).
#'
#' @param body the gas body
#' @returns the factor on every fresh gas flow; 1.1277 at 37 C and sea level
#' @keywords internal
gasFreshGasExpansion <- function(body)
{
  if (isTRUE(body$volumesAsStated)) return(1)
  temperature <- if (is.null(body$temperature)) 37 else body$temperature
  (SEA_LEVEL_PRESSURE / GAS_ALVEOLAR_TORR) / gasHumidityRatio(body) *
    (273.15 + temperature) / (273.15 + GAS_FLOWMETER_TEMPERATURE)
}

#' Litres at the anaesthesia machine per litre in the lungs
#'
#' What the Visualizer counts vapour in.  A clinician reads the agent
#' delivered as fresh gas flow times the vaporiser's setting, a volume at the
#' machine (dry, \code{GAS_FLOWMETER_TEMPERATURE}, one atmosphere), so the
#' Visualizer shows every amount of vapour in that volume: the engine's
#' amounts, counted in the lungs' litres, times this (Steven L. Shafer,
#' 2026-11-28: "show the flowmeter settings, and keep the actual delivered
#' concentrations what the user set.  Otherwise clinicians will be confused
#' and think it is a program bug").  It is the reciprocal of
#' \code{gasFreshGasExpansion()} at sea level, 0.8867 at 37 C, and does not
#' depend on the altitude: an amount is a number of molecules, and the
#' humidity's share of the pressure cancels between the fresh gas's volume and
#' its partial pressure.
#'
#' @param body the gas body
#' @returns the factor; 1 for a body whose volumes are taken as stated
#' @keywords internal
gasMachineLitres <- function(body)
{
  if (isTRUE(body$volumesAsStated)) return(1)
  temperature <- if (is.null(body$temperature)) 37 else body$temperature
  (GAS_ALVEOLAR_TORR / SEA_LEVEL_PRESSURE) *
    (273.15 + GAS_FLOWMETER_TEMPERATURE) / (273.15 + temperature)
}

#' Oxygen consumption as the gas engine's balance takes it
#'
#' \code{body$VO2} (L/min STPD) at body temperature, in the engine's unit of
#' volume (\code{gasStpdFactor()}).  A sea-level volume: at altitude the
#' ambient volume is this over \code{gasPressureRatio(body)}.
#'
#' @param body the gas body (\code{getGasBody()}, \code{simulateGases()}'s)
#' @returns L/min
#' @keywords internal
gasOxygenUptake <- function(body)
{
  if (isTRUE(body$volumesAsStated)) return(body$VO2)
  gasOxygenConsumption(body) * gasStpdFactor(body$temperature)
}

# ---- Metabolism and the respiratory quotient ---------------------------------
#
# The fifth piece of the gas engine expansion (docs/gas-engine-expansion.md).
# Steven L. Shafer, 2026-11-26: "a slider for respiratory quotient ... The
# engine should also include the slider on changes in metabolism."
#
# OXYGEN CONSUMPTION is the body's own (body$VO2, STPD; 245 mL/min at 70 kg,
# in proportion to the cardiac output, getGasBody()) times two
# factors:
#
#   the Metabolism slider, GAS_METABOLISM_MIN to GAS_METABOLISM_MAX times
#   normal (0.5 to 2; the range in the brief's entry of 2026-11-28); and
#
#   body temperature, a Q10 of GAS_METABOLIC_Q10 (2.0):
#   VO2(T) = VO2(37) x 2.0^((T - 37)/10), 6.9% per degree C: 71% of normal at
#   32 C, 54% at 28 C, 107% at 38 C.  Shafer, 2026-11-27: "Oxygen consumption
#   absolutely follows the temperature slider.  That is why patients are
#   cooled during cardiovascular and brain surgery", and of the value: "Let's
#   go with 2.0, citing Tveita and Sieck 2022.  The number splits the
#   difference between Harris and Kirlin [Kirklin].  The note can explain that more
#   detailed data seem lacking."  The source is Tveita and Sieck 2022,
#   Physiology 37:69 (PMID 34632808), a review: "2.0 in the whole body in
#   therapeutic hypothermia during anesthesia", for which it cites
#   Michenfelder, a paper on the brain that has not been read.  What was
#   measured: Harris, Seelye and Squire 1971 (Br J Anaesth 43:1113), adults on
#   bypass between 37 and 30 C, 1.63 where consumption met requirement;
#   Kirklin's textbook 2.4, a line from animals at 37 C to Fox 1982's adults
#   at 20 C; Sharabiani 2025, children, about 1.3 near 37 C rising to 3.8 at
#   16 C.  A direct measurement in adults over the slider's range, other than
#   Harris's, was not found.  Do not change the value without his decision.
#
# CARBON DIOXIDE PRODUCTION is the oxygen consumption times the RESPIRATORY
# QUOTIENT, the Respiratory quotient slider, GAS_RQ_MIN to GAS_RQ_MAX (0.7 to
# 1.0), GAS_RESPIRATORY_QUOTIENT (0.8) by default.  It is the tissues'
# quotient, set by the fuel oxidised and not by body habitus (Shafer,
# 2026-11-27: "I think RQ is only dependent on what you eat, not body
# habitus").
#
# The sliders drive carbon dioxide, not the reverse (Shafer, 2026-11-27):
# nothing the engine computes for carbon dioxide feeds back on metabolism,
# cardiac output or a drug's clearance.
#
# CARDIAC OUTPUT FOLLOWS THE METABOLISM SLIDER (Steven L. Shafer, 2026-12-04:
# "Let cardiac output follow oxygen consumption, so that a raised metabolism
# raises the output", Claude's recommendation, accepted).  Until then the
# output was fixed whatever the consumption, so at twice normal metabolism,
# 7 g/dL of haemoglobin and a 10% shunt the blood pumped carried less oxygen
# than the tissues were set to take, the venous pool emptied at once, and
# the run stopped for hypoxia at time 0 with the lungs full of oxygen.  Now
#   Q = cardiac x (Q0 + k (VO2 - VO2_normal)),
# Q0 the body's normal output, VO2 - VO2_normal = (metabolism - 1) body$VO2
# (STPD L/min) the oxygen consumption the SLIDER adds, k =
# GAS_CARDIAC_OUTPUT_PER_VO2 (5.5 L/min of output per L/min of oxygen), and
# `cardiac` the Cardiac output slider, which multiplies (gasBodyMetabolism()).
# At 70 kg twice normal metabolism adds 1.35 L/min to 5 (27%), half removes
# 0.67.  Every tissue's flow is scaled by the same ratio (the flows are
# shares of Q_cardiac), so the compartments and their shares are unchanged;
# the cardiac slider's redistribution to the brain and heart is not used,
# being a model of a failing circulation, not of a raised demand.
# The temperature's Q10 is NOT applied to the output: temperature and cardiac
# output are deliberately not coupled (Shafer, 2026-11-16: fever and cold
# have different mechanisms; the clinician sets each).  GasMan's mode takes
# no metabolism and so no change.
#
# [decision] k = 5.5 is Claude's choice of the classic exercise relation,
# that cardiac output rises about 5 to 6 L/min for each L/min of added oxygen
# uptake (the textbook statement, e.g. Rowell, Human Circulation: Regulation
# During Physical Stress, 1986, and Astrand, Cuddy, Saltin and Stenberg 1964,
# J Appl Physiol 19:268, cardiac output during submaximal work); neither has
# been read for this, and the value is for Shafer to confirm.  Exercise is
# the measured case; whether a raised metabolism under anaesthesia (sepsis,
# hyperthermia, thyroid storm) raises the output in the same proportion is
# an assumption.

#' Cardiac output per added oxygen consumption, L/min per L/min STPD
#'
#' The slope of cardiac output on oxygen uptake in submaximal exercise, a
#' decision for Shafer to confirm (see the header above).
#' @keywords internal
GAS_CARDIAC_OUTPUT_PER_VO2 <- 5.5
#
# GasMan has neither: a body in GasMan's mode (body$volumesAsStated) takes
# body$VO2 and 0.8 as they are.

#' The Q10 of whole-body oxygen consumption (Tveita and Sieck 2022)
#' @keywords internal
GAS_METABOLIC_Q10 <- 2.0

#' The Metabolism slider: multiples of normal oxygen consumption
#' @keywords internal
GAS_METABOLISM_MIN <- 0.5
#' @rdname GAS_METABOLISM_MIN
#' @keywords internal
GAS_METABOLISM_MAX <- 2
#' @rdname GAS_METABOLISM_MIN
#' @keywords internal
GAS_METABOLISM_DEFAULT <- 1
#' @rdname GAS_METABOLISM_MIN
#' @keywords internal
GAS_METABOLISM_STEP <- 0.05

#' The Respiratory quotient slider
#' @keywords internal
GAS_RQ_MIN <- 0.7
#' @rdname GAS_RQ_MIN
#' @keywords internal
GAS_RQ_MAX <- 1.0
#' @rdname GAS_RQ_MIN
#' @keywords internal
GAS_RQ_STEP <- 0.01

#' Check a metabolism (a multiple of normal oxygen consumption)
#' @param x the multiple, or NULL for normal
#' @returns the multiple; an error out of range
#' @keywords internal
checkMetabolism <- function(x)
{
  if (is.null(x)) return(GAS_METABOLISM_DEFAULT)
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < GAS_METABOLISM_MIN ||
      x > GAS_METABOLISM_MAX)
    stop("Invalid metabolism: ", format(x), " (", GAS_METABOLISM_MIN, " to ",
         GAS_METABOLISM_MAX, " times normal)")
  unname(x)
}

#' The Metabolism slider, read: normal unless a readable value in range
#' @keywords internal
metabolismFromInput <- function(value)
{
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value))
    return(GAS_METABOLISM_DEFAULT)
  max(GAS_METABOLISM_MIN, min(GAS_METABOLISM_MAX, value))
}

#' Check a respiratory quotient
#' @param x the quotient, or NULL for the default
#' @returns the quotient; an error out of range
#' @keywords internal
checkRespiratoryQuotient <- function(x)
{
  if (is.null(x)) return(GAS_RESPIRATORY_QUOTIENT)
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < GAS_RQ_MIN || x > GAS_RQ_MAX)
    stop("Invalid respiratory quotient: ", format(x), " (", GAS_RQ_MIN, " to ", GAS_RQ_MAX, ")")
  unname(x)
}

#' The Respiratory quotient slider, read: the default unless readable and in range
#' @keywords internal
respiratoryQuotientFromInput <- function(value)
{
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value))
    return(GAS_RESPIRATORY_QUOTIENT)
  max(GAS_RQ_MIN, min(GAS_RQ_MAX, value))
}

#' Oxygen consumption as a multiple of the body's normal
#'
#' The Metabolism slider times the effect of body temperature, a Q10 of
#' \code{GAS_METABOLIC_Q10}.  1 in GasMan's mode.
#'
#' @param body the gas body
#' @returns the multiple
#' @keywords internal
gasMetabolicFactor <- function(body)
{
  if (is.null(body) || isTRUE(body$volumesAsStated)) return(1)
  metabolism <- if (is.null(body$metabolism)) GAS_METABOLISM_DEFAULT else body$metabolism
  temperature <- if (is.null(body$temperature)) 37 else body$temperature
  metabolism * GAS_METABOLIC_Q10^((temperature - 37) / 10)
}

#' Cardiac output's multiple for the Metabolism slider
#'
#' \code{1 + k (metabolism - 1) VO2 / Q0}, with \code{k}
#' \code{GAS_CARDIAC_OUTPUT_PER_VO2}, \code{VO2} the body's normal oxygen
#' consumption (STPD) and \code{Q0} its normal cardiac output, before the
#' Cardiac output slider.  The slider's part of the metabolism only, never
#' the temperature's Q10.  Held at 0.1 or more, which no legal patient
#' approaches (at half normal metabolism the 70 kg man keeps 0.87).
#' @param body a gas body (getGasBody(), and gasBodyPhysiology())
#' @param metabolism the Metabolism slider, a multiple of normal
#' @returns the multiple
#' @keywords internal
gasMetabolicCardiacFactor <- function(body, metabolism)
{
  if (is.null(metabolism) || metabolism == GAS_METABOLISM_DEFAULT) return(1)
  cardiac <- if (is.null(body$cardiac)) 1 else body$cardiac
  normal <- body$Q_cardiac / cardiac
  max(1 + GAS_CARDIAC_OUTPUT_PER_VO2 * (metabolism - 1) * body$VO2 / normal, 0.1)
}

#' A gas body at a Metabolism slider setting
#'
#' Records the metabolism on the body and scales its cardiac output by
#' \code{gasMetabolicCardiacFactor()}, every tissue's flow with it (the flows
#' are shares of \code{Q_cardiac}), so composing with the Cardiac output
#' slider by multiplication.  Not applied twice: the factor is kept as
#' \code{body$metabolicCardiac}.
#' @param body a gas body
#' @param metabolism the multiple of normal oxygen consumption
#' @param output whether the cardiac output follows (FALSE in GasMan's mode,
#'   which takes no metabolism)
#' @returns the body
#' @keywords internal
gasBodyMetabolism <- function(body, metabolism, output = TRUE)
{
  if (is.null(metabolism) || metabolism == GAS_METABOLISM_DEFAULT) return(body)
  body$metabolism <- unname(metabolism)
  if (isTRUE(output) && is.null(body$metabolicCardiac)) {
    factor <- gasMetabolicCardiacFactor(body, metabolism)
    body$Q_cardiac <- body$Q_cardiac * factor
    body$metabolicCardiac <- factor
  }
  body
}

#' Oxygen consumption in force, L/min STPD
#'
#' \code{body$VO2} times \code{gasMetabolicFactor()}: what the arterial
#' oxygen content is computed from, and, in the lungs' litres
#' (\code{gasOxygenUptake()}), what the gas balance takes.
#'
#' @param body the gas body
#' @returns L/min STPD
#' @keywords internal
gasOxygenConsumption <- function(body) body$VO2 * gasMetabolicFactor(body)

#' The respiratory quotient in force
#' @param body the gas body
#' @returns the body's own, or \code{GAS_RESPIRATORY_QUOTIENT}; always the
#'   latter in GasMan's mode
#' @keywords internal
gasRespiratoryQuotient <- function(body)
{
  if (is.null(body) || isTRUE(body$volumesAsStated) || is.null(body$respiratoryQuotient))
    return(GAS_RESPIRATORY_QUOTIENT)
  body$respiratoryQuotient
}

# The most of the exhaled gas that is taken to be carbon dioxide.  The carbon
# dioxide fraction is VCO2 / MV, which is a few percent at any ventilation a
# patient could live with, but at a minute ventilation of a fraction of a litre
# it would exceed one and the circuit blend would go negative.  Capped here;
# such a patient is dead of hypercapnia whatever the gas model says.
GAS_MAX_EXHALED_CO2 <- 0.5


# Default ventilation, used when a gas is in the dose table but no usable
# ventilation setting has been entered.  It is a MINUTE ventilation, chosen so
# that the ALVEOLAR ventilation it implies is GasMan's default.
#
# These are GasMan's own defaults, adopted at Shafer's direction (2026-10-05:
# "for now I want to be identical with GasMan; later on we will update with
# more current data"): gasman.ini [Defaults] VA=4 (L/min at the 70 kg
# standard), scaled to the patient allometrically as (weight / 70)^0.75 --
# GasDoc.cpp computes
#     factor = sqrt(sqrt(factor * factor * factor))
# and sets m_fVA = m_fDfltVA * factor.  Source read from
# github.com/rasman/gasmanonline, gasman_api/gasmanAPI (GPL-3.0), 2026-10-05.
# (Corrected 2026-11-24: in the API that scaling has no effect, InitDocument
# computing the factor while the weight is still the default 70, and
# SetWeight changing only the tick; the (weight / 70)^0.75 scaling is the
# desktop GasMan's, applied when the user changes the weight,
# src/gasman_main/gasdoc.cpp.  A gasman_run built from d3a2dd3 at 10 kg
# with no VA or CO reports 4 and 5 L/min.  The values here are the desktop
# program's, so nothing changes (Gemini's gas-engine audit of 2026-11-23,
# A-02).)
#
# (Claude Code, Claude Fable 5.1, 2026-10-05.  An earlier draft the same day
# used 8 mL/kg x an assumed 10 breaths/min; this replaces it.)
GAS_DEFAULT_VA_70KG        <- 4     # ALVEOLAR, as in GasMan
GAS_DEFAULT_CO_70KG        <- 5     # gasman.ini [Defaults] CO=5, same scaling
GAS_DEFAULT_VA_WEIGHT_EXPO <- 0.75
# Oxygen consumption of the 70 kg reference man, L/min STPD (3.5 mL/kg/min);
# elsewhere in proportion to the cardiac output (getGasBody())
GAS_VO2_70KG <- 0.245


#' Default minute ventilation for a patient, L/min
#'
#' The ventilation to SET at which a patient ventilated with a
#' fresh gas flow of the same rate holds an arterial carbon dioxide of 40
#' mmHg, the tension every run starts at (\code{gasCO2Start()}): 4.5 L/min at
#' 70 kg.  Steven L. Shafer, 2026-11-29: "the plot should open
#' with CO2 of 40. The ventilator and fresh gas flow should be set to give a
#' CO2 of 40, which is where the patient starts".
#'
#' It is in proportion to the patient's oxygen consumption, and so to the
#' carbon dioxide production, which is what holds the arterial 40 at every
#' size (Shafer, 2026-12-07, with the oxygen consumption made allometric
#' after Richard Epstein's review, \code{getGasBody()}): with \code{body},
#' the patient's own (by body composition), otherwise \code{(weight /
#' 70)^0.75}.  From 2026-11-29 to 2026-12-07 it was per kilogram, as the
#' oxygen consumption then was (Shafer, 2026-11-29: "Physicians set up
#' default ventilation per kg"); the default is still read from the weight
#' the clinician enters, never from a fat-free mass they would have to know.
#' With fresh gas compensation the default is 0.65 L/min at 3.5 kg (it was
#' 0.31) and 8.8 L/min for a man of 150 kg, 170 cm and 35 years (it was
#' 13.3, which at his new oxygen consumption would settle his arterial
#' carbon dioxide at 28 mmHg).
#'
#' With \code{compensated = TRUE}, the ventilation row's default unit since
#' 2026-12-03 (\code{GAS_VENTILATION_FGC_UNITS}; Shafer, 2026-12-02), the
#' setting is the ventilation delivered, 6.2 L/min at 70 kg:
#' the same ventilation delivered and the same arterial 40 mmHg, which is
#' what the dose table's rules give a ventilation row they add
#' (\code{ensureGasVentilation()}).
#'
#' Worked from the engine's own relations at the 70 kg standard, 37 C, sea
#' level, a shunt of 10%, an I:E ratio of 1:2 and normal metabolism: the
#' alveolar ventilation that excretes the production at the alveolar tension
#' in step with an arterial 40 (\code{gasCO2Production()},
#' \code{gasCO2GasCapacity()}), 4.3 L/min; over the dead space; and less what
#' the fresh gas adds to the delivered ventilation when it flows at the
#' ventilator's rate (\code{gasInspiratoryFraction()},
#' \code{gasFreshGasExpansion()}), which is the air the dose table's rules
#' start with (\code{ensureGasAir()}).  Then in proportion to the oxygen
#' consumption and the carbon dioxide production.  At another
#' fresh gas flow the carbon dioxide differs: less flow, more carbon dioxide.
#'
#' Until 2026-11-29 it was GasMan's alveolar 4 L/min at 70 kg, scaled by
#' \code{(weight / 70)^0.75}, 5.7 L/min at 70 kg, which with the air at the
#' same rate opened at an arterial 31 mmHg.  Total weight, not fat-free mass,
#' has been his decision since 2026-11-25 ("That is how clinicians think
#' about it").
#'
#' @param weight patient weight, kg.  Falls back to 70 kg if missing or invalid.
#' @param deadSpace dead space as a fraction of minute ventilation
#' @param compensated TRUE for a ventilation row in \code{GAS_VENTILATION_FGC_UNITS}:
#'   the fresh gas adds nothing, so the same ventilation delivered needs a
#'   higher setting
#' @param body the patient's \code{getGasBody()}, whose oxygen consumption
#'   the ventilation follows; NULL for \code{getGasBody(weight)}
#' @returns minute ventilation in L/min, rounded so it reads cleanly in the
#'   dose table: to 0.1 L/min from 1 L/min up, and to two significant figures
#'   below.  Rounded to 0.1 L/min throughout, the smallest patients were given
#'   0 L/min, the apnoea the default exists to prevent
#'   (\code{ensureGasVentilation()}; found by the session that addressed
#'   Carbon's third UI audit, 2026-11-15).
#' @export
defaultGasVentilation <- function(weight = 70, deadSpace = GAS_DEAD_SPACE_FRACTION,
                                  compensated = FALSE, body = NULL)
{
  if (length(weight) != 1 || !is.finite(weight) || weight <= 0) weight <- 70
  size <- gasMetabolicSize(weight, body)
  body <- getGasBody(70)
  body$shunt <- GAS_SHUNT_ANESTHESIA
  body$ieRatio <- GAS_IE_DEFAULT
  alveolar <- gasCO2Start(body, body$Q_cardiac, 70)[["alveolar"]]
  VA <- gasCO2Production(body) / (gasCO2GasCapacity(body) * alveolar)
  # what a fresh gas flow of the same rate adds to the ventilation delivered:
  # nothing with fresh gas compensation
  added <- if (isTRUE(compensated)) 0 else gasInspiratoryFraction(body) * gasFreshGasExpansion(body)
  ventilation <- VA / (1 - deadSpace) / (1 + added) * size
  if (ventilation >= 1) round(ventilation, 1) else signif(ventilation, 2)
}

#' The patient's oxygen consumption over the reference man's
#'
#' What the default and the least ventilation, and the oxygen the dose
#' table's rules supply, scale with: \code{body$VO2 / GAS_VO2_70KG}, with
#' \code{getGasBody(weight)} when \code{body} is NULL, \code{(weight /
#' 70)^0.75}.
#' @param weight kg
#' @param body a \code{getGasBody()}, or NULL
#' @returns a multiple, 1 at 70 kg
#' @keywords internal
gasMetabolicSize <- function(weight = 70, body = NULL)
{
  vo2 <- if (is.list(body)) suppressWarnings(as.numeric(body$VO2)) else NA_real_
  if (length(vo2) != 1 || !is.finite(vo2) || vo2 <= 0) {
    if (length(weight) != 1 || !is.finite(weight) || weight <= 0) weight <- 70
    vo2 <- getGasBody(weight)$VO2
  }
  vo2 / GAS_VO2_70KG
}


#' The least ventilation a ventilator may start at
#'
#' Steven L. Shafer, 2026-12-01: "There should also be a minimum ventilator
#' setting that assures oxygenation on room air.  The ventilator can start
#' faster than that setting, but not slower."  \code{GAS_VENTILATION_MIN_70KG}
#' (3.5 L/min at 70 kg, 50 mL/kg/min, and in proportion to the oxygen
#' consumption, \code{gasMetabolicSize()}, since 2026-12-07; it was 50
#' mL/kg/min at every weight) is the least at which the engine's
#' patient, on air at the same rate, at sea level and 37 C with the 10% shunt,
#' settles at an arterial saturation above 90% (91.2% at 70 kg, with an
#' arterial carbon dioxide of 51 mmHg; 85.7% at 43 mL/kg/min).  The 90% and
#' the round figure are Claude's choice, a \code{[decision]} for him.
#' Rounded as \code{defaultGasVentilation()} is, and never above it.
#' @param weight kg
#' @param compensated TRUE for a ventilation row in \code{GAS_VENTILATION_FGC_UNITS}
#' @param body the patient's \code{getGasBody()}, or NULL
#' @returns L/min
#' @keywords internal
minimumGasVentilation <- function(weight = 70, compensated = FALSE, body = NULL)
{
  if (length(weight) != 1 || !is.finite(weight) || weight <= 0) weight <- 70
  ventilation <- GAS_VENTILATION_MIN_70KG * gasMetabolicSize(weight, body)
  # With fresh gas compensation the same ventilation delivered needs a higher
  # setting, in the ratio of the two defaults
  if (isTRUE(compensated))
    ventilation <- ventilation * defaultGasVentilation(70, compensated = TRUE) / defaultGasVentilation(70)
  ventilation <- if (ventilation >= 1) round(ventilation, 1) else signif(ventilation, 2)
  min(ventilation, defaultGasVentilation(weight, compensated = compensated, body = body))
}
GAS_VENTILATION_MIN_70KG <- 3.5


# Fresh-gas oxygen fraction the oxygen row starts at when it is added
# automatically alongside nitrous oxide (Shafer, 2026-10-05: 21%, room air).
GAS_INITIAL_O2_FRACTION <- 0.21


# Composition of dry air.  Used to split an air flow into its oxygen and
# nitrogen contributions.
AIR_FRACTION_O2 <- 0.2093
AIR_FRACTION_N2 <- 0.7807


#' Names of the dose-table entries handled by the inhaled-gas engine
#'
#' Read from the \code{Class} column of \code{drugDefaults_global.csv}.  These
#' rows are routed to \code{advanceClosedFormGas()} as a group and never reach
#' \code{getDrugPK()} or \code{simCpCe()}, which assume a three-compartment
#' mammillary model and mass units that the gases do not have.
#'
#' @returns character vector of gas/setting names
#' @export
gasDrugNames <- function()
{
  d <- getDrugDefaultsGlobal()
  if (!"Class" %in% names(d)) return(character(0))
  d$Drug[!is.na(d$Class) & d$Class == "gas"]
}


#' Is this dose-table entry handled by the inhaled-gas engine?
#'
#' @param drug one or more drug names
#' @returns logical vector
#' @export
isGasDrug <- function(drug)
{
  drug %in% gasDrugNames()
}


#' The I:E ratios the Physiology panel offers, as the expiratory part to one
#' of inspiration (1:1, 1:1.5, 1:2, 1:3, 1:4), and the default, 1:2
#'
#' Steven L. Shafer, 2026-11-27: "I:E ratio should be a user input, default
#' 1:2"; 2026-11-28: one setting for the whole run, in the Physiology
#' settings.
#' @keywords internal
GAS_IE_RATIOS <- c("1:1" = 1, "1:1.5" = 1.5, "1:2" = 2, "1:3" = 3, "1:4" = 4)

#' @rdname GAS_IE_RATIOS
#' @keywords internal
GAS_IE_DEFAULT <- 2

#' An I:E ratio, checked
#' @param x the expiratory part to one of inspiration, or NULL for the default
#' @returns one of \code{GAS_IE_RATIOS}
#' @keywords internal
checkIERatio <- function(x)
{
  if (is.null(x)) return(GAS_IE_DEFAULT)
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) ||
      !any(abs(x - GAS_IE_RATIOS) < 1e-9))
    stop("Invalid I:E ratio: ", format(x), " (the expiratory part to one of inspiration: ",
         paste(unname(GAS_IE_RATIOS), collapse = ", "), ")")
  unname(GAS_IE_RATIOS[which.min(abs(x - GAS_IE_RATIOS))])
}

#' The I:E choice of the Physiology panel, read: the default when unreadable
#' (a link is untrusted)
#' @param value \code{input$physiology_ie}
#' @keywords internal
ieRatioFromInput <- function(value)
{
  # the coercion inside the handler: a link's value may be a list holding a
  # vector, which as.numeric() refuses (CodeRabbit on PR 1210)
  tryCatch({
    x <- suppressWarnings(as.numeric(if (length(value) == 1) value else NA))
    if (length(x) != 1) stop("not one value")
    checkIERatio(if (is.na(x)) NULL else x)
  }, error = function(e) GAS_IE_DEFAULT)
}

#' The share of the breath that is inspiration, I / (I + E)
#'
#' The fresh gas that enters the circuit during inspiration goes to the
#' patient with the ventilator's tidal volume, so this share of the fresh gas
#' flow adds to the delivered ventilation (\code{gasSettingsAt()}; Shafer,
#' 2026-11-27: "Fresh gas adds to delivered ventilation").  Zero for a body
#' that carries no I:E ratio (one handed to the engine directly) and in
#' GasMan's mode, GasMan's ventilation being what is set.
#'
#' @param body a gas body
#' @returns a fraction: a third at the default 1:2
#' @keywords internal
gasInspiratoryFraction <- function(body)
{
  if (is.null(body) || is.null(body$ieRatio) || isTRUE(body$volumesAsStated)) return(0)
  1 / (1 + body$ieRatio)
}

#' The alveolar ventilation the time until threshold runs at
#'
#' The time until threshold turns the fresh gas up until nothing is rebreathed
#' (Shafer, 2026-10-05).  With the fresh gas adding to the delivered
#' ventilation, the least flow that does so is
#' \code{Q* = (MVset + u+) / (1 - phi)}, at which the ventilation delivered is
#' \code{(MVset + phi u+) / (1 - phi)}, 1.5 times the ventilator's setting at
#' 1:2 (Shafer, 2026-11-27: "It should use the higher ventilation as well";
#' the flow confirmed 2026-11-28).  The uptake's share, \code{phi u+}, is left
#' out: during a washout the tissues give agent back, so the uptake is
#' negative but for the oxygen consumed net of carbon dioxide, about 0.06
#' L/min in 8.
#'
#' @param MVset the ventilator's setting, L/min
#' @param deadSpace dead space as a fraction of the ventilation
#' @param body a gas body
#' @param compensated TRUE with fresh gas compensation
#'   (\code{gasSplitSettings()})
#' @param current the alveolar ventilation being delivered at the settings in
#'   force, L/min: the washout runs at it where the fresh gas already running
#'   delivers more than the least flow that stops rebreathing would (Gemini's
#'   round-4 audit, A-02), and never above
#'   \code{gasWashoutVentilationLimit()}
#' @returns alveolar ventilation, L/min
#' @keywords internal
gasWashoutVentilation <- function(MVset, deadSpace, body, compensated = FALSE,
                                  current = NULL)
{
  # with fresh gas compensation the ventilation delivered is the setting
  VA <- if (isTRUE(compensated)) MVset * (1 - deadSpace)
        else MVset / (1 - gasInspiratoryFraction(body)) * (1 - deadSpace)
  if (!is.null(current) && is.finite(current) && current > VA) VA <- current
  min(VA, gasWashoutVentilationLimit(body))
}

#' The end-tidal carbon dioxide the time until threshold does not go below
#'
#' Steven L. Shafer, 2026-12-02: "High CO2 is OK during anesthesia. It speeds
#' recovery through increased cerebral blood flow. It also speeds the onset
#' of spontaneous ventilation. Low CO2 is a problem ... at the end of the case
#' if the ventilator is below the rebreathing rate, turn it up so that there
#' is no rebreathing. If the ventilator is hyperventilating the patient to an
#' End-tidal CO2 < 35, turn it down so that the end-tidal CO2 asymptotically
#' goes to 35. Obviously it won't happen instantly, but it should approach
#' that. Otherwise, the increased exhalation of the anesthetic is offset by
#' cerebral blood flow."  The engine has no cerebral blood flow that follows
#' carbon dioxide, so the rule is how the washout respects it.
#' @keywords internal
GAS_WASHOUT_END_TIDAL_CO2 <- 35

#' The most alveolar ventilation the time until threshold washes out at
#'
#' The alveolar ventilation at which the end-tidal carbon dioxide settles at
#' \code{GAS_WASHOUT_END_TIDAL_CO2}: the production over the alveolar tension
#' that end-tidal value goes with (the alveolar dead space's dilution undone;
#' Fenn, Rahn and Otis's alveolar ventilation equation,
#' R/gasCarbonDioxide.R).  None in GasMan's mode, which has no carbon
#' dioxide.
#' @param body a gas body
#' @returns alveolar ventilation, L/min; Inf with no limit
#' @keywords internal
gasWashoutVentilationLimit <- function(body)
{
  if (is.null(body) || isTRUE(body$volumesAsStated)) return(Inf)
  alveolar <- GAS_WASHOUT_END_TIDAL_CO2 / (1 - gasAlveolarDeadSpace(gasDeadSpace(body)))
  gasCO2Production(body) / (gasCO2GasCapacity(body) * alveolar)
}


#' Whether a body's vaporizers add their vapour to the carrier gas
#'
#' A vaporizer is downstream of the flowmeters: the carrier they meter passes
#' through it and leaves with the vapour added, so the fresh gas is the
#' flowmeters' total over the carrier's share, 2% more at 2% sevoflurane, 6%
#' at 6% desflurane and 22% at 18% (Steven L. Shafer, 2026-12-02: "Do both:
#' the FGC limit and the physical vaporizer"; from ChatGPT's audit of the
#' APSF low-flow simulator, which adds its vapour so).  Until then the
#' flowmeters' total was the fresh gas and the vapour displaced carrier
#' within it, as in GasMan, which a body in GasMan's mode
#' (\code{body$volumesAsStated}) keeps.
#' @param body the gas body
#' @returns TRUE or FALSE
#' @keywords internal
gasVapourAdds <- function(body) !is.null(body) && !isTRUE(body$volumesAsStated)


#' The volume of the circle's reservoir of exhaled gas, L
#'
#' A circle system holds 3 to 5 L (bag or bellows, absorber and tubing).  It
#' is the machine's, so it does not scale with the patient.  The fresh gas
#' goes to the patient first; the volume holds the exhaled gas waiting to be
#' rebreathed (\code{gasCircleRows()}; Steven L. Shafer, 2026-12-01), and
#' the dead space's gas is exhaled into it with the alveolar gas.  Both the
#' 4 L and the dead space's mixing were confirmed by him on 2026-12-02 ("The
#' circuit volume is 4 L volume and dead-space gas mixes into the
#' reservoir"); do not change either without his decision.
#' @keywords internal
GAS_CIRCLE_VOLUME <- 4

#' The largest reservoir \code{simulateGases()} takes, L
#' @keywords internal
GAS_CIRCLE_VOLUME_MAX <- 20

#' Check a circle reservoir volume
#' @param x L; NULL or NA is none
#' @returns the volume, 0 for none
#' @keywords internal
checkCircleVolume <- function(x)
{
  if (is.null(x) || length(x) != 1 || is.na(x)) return(0)
  if (!is.numeric(x) || !is.finite(x) || x < 0 || x > GAS_CIRCLE_VOLUME_MAX)
    stop("The circle's volume must be between 0 and ", GAS_CIRCLE_VOLUME_MAX, " L.", call. = FALSE)
  x
}
