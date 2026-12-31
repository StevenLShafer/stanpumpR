# -----------------------------------------------------------------------------
# Esketamine (S(+)-ketamine), intravenous and nasal: Perez-Ruixo 2021
# -----------------------------------------------------------------------------
# Perez-Ruixo C, Rossenu S, Zannikos P, Nandy P, Singh J, Drevets WC,
# Perez-Ruixo JJ.  Population pharmacokinetics of esketamine nasal spray and
# its metabolite noresketamine in healthy subjects and patients with
# treatment-resistant depression.  Clin Pharmacokinet 2021;60:501-516.
# doi:10.1007/s40262-020-00953-4, PMID 33128208.  Every number below was read
# on the PDF (stanpumpRPapers PMID_33128208.pdf; card
# papers/digests/PMID_33128208.md), Table 3 on the rendered page (PDF p9,
# printed 509), whose text layer misaligns the values against their rows.
#
# WHY THIS SOURCE (Steven L. Shafer, 2026-11-29: "Yes, Perez-Ruixo", on the
# question of which source's clearance best represents the patients who
# receive esketamine).  820 people, 564 of them with treatment-resistant
# depression from the Spravato trials, 18-86 years, 39-170 kg; the other
# sources are 5 to 25 young volunteers or anaesthetised surgical patients.
# Its intravenous data are one crossover of 18 subjects (28 mg IV, 84 mg
# nasal, 84 mg oral), the rest nasal.
#
# THE ENGINE (Shafer, 2026-11-30: "Use the transit-chain engine for
# Perez-Ruixo").  The disposition is not mammillary: three compartments whose
# central one exchanges with a hepato-portal compartment at the hepatic flow,
# the drug eliminated only there, so a bolus gives four exponentials (at the
# reference, half-lives 7.4, 28.9, 131 and 662 min, the fastest carrying 6%
# of the initial amplitude) where the closed forms stop at three.  It runs
# on R/advanceTransitChain.R, which carries the hepatic compartment, the
# nasal spray and noresketamine exactly (its header, "A hepatic compartment,
# and a nasal spray that is partly swallowed").
#
# MODEL.  Table 3, typical values (rate constants printed "L/h" and Dpo "L/h";
# read as 1/h and h, as the text's mean absorption times confirm):
#   Vc 192, Vp1 143, Vp2 417 L; Q1 84.3, Q2 37.6 L/h
#   Qh 151 L/h, Vh 101 L; kel 1.11 /h, kmet 2.77 /h (to noresketamine)
#   CLint = Vh (kel + kmet) = 392 L/h; E = CLint / (Qh + CLint) = 0.722;
#   plasma clearance Qh E = 109 L/h (derived).  The text prints E 0.71 and
#   114 L/h; 392 x (1 - 0.71) is 114, so those are E rounded and the
#   clearance taken from the rounded E (and 0.71 is also Fmet, kmet / (kel +
#   kmet)).  Table 3's values are the model, so 109 is used, and the PK set's
#   cl1 is that well-stirred clearance, for what reads a PK set outside the
#   engine (the help tables).
#   The text's mean absorption time of the oral solution, Dpo + 1/ka,po +
#   Vh/Qh = 0.32 + 1.031 + 0.669 = 2.02 h, reproduces its 2.02 exactly, which
#   confirms the reading of Table 3's misaligned text layer.
#
# THE NASAL SPRAY.  Each 28 mg device (Spravato: one device, two sprays, 28
# mg) puts FRn into a nasal depot that empties into the central compartment
# at ka,n 2.93 /h; the rest is swallowed, released at a constant rate over
# Dsw 0.53 h into the gut, of which Fgut 0.64 is absorbed at ka,sw 1.45 /h
# INTO THE HEPATIC COMPARTMENT, so first pass is the structure's.  FRn is
# 0.54 for the first device and 0.54 x 0.62 for each one after it (Table 3
# footnote, "reduced to 62% of the initial dose ... for the subsequent 28-mg
# dose"): that reproduces the text's nasal bioavailabilities, 63, 54, 51 and
# 50% at 28, 56, 84 and 112 mg (derived with the text's E of 0.71: 62.5,
# 54.2, 51.4 and 50.0; with Table 3's 0.722, 62.2, 53.8, 50.9, 49.5).  The
# Spravato label has the patient wait 5 minutes between devices, so a dose
# entered as "mg IN" is given as devices 5 minutes apart from the time
# entered (ESKETAMINE_DEVICE_INTERVAL); the paper does not say how its
# dosing records were timed (Claude's choice, 2026-11-30).  A dose not a
# multiple of 28 mg ends with a partial device.  The oral solution (Dpo,
# ka,po) is not offered: there is no oral product.
#
# NORESKETAMINE.  Formed at kmet from the hepatic compartment; two
# compartments, apparent (/F, the fraction formed is not identifiable):
# Vcn/F 70.0, Vpn/F 115 L, CLn/F 38.0, Q3/F 26.1 L/h.  Drawn as
# R/drugs_noresketamine.R.  No molecular-weight ratio: the apparent volumes
# were fitted to measured noresketamine with this formation, which already
# holds it (R/advanceTransitChain.R, "The parent's elimination splits").
#
# CHECKS (tests/testthat/test-drugs-esketamine.R).  The engine agrees with
# an independent eigen-decomposition of the paper's equations (PDF p5) to
# 1e-10.  Table 4's model-predicted esketamine Cmax and AUC0-24 after 28, 56
# and 84 mg nasally, for Caucasian, Asian non-Japanese and Japanese adults
# and at 70 years, are reproduced within 0.5% with the devices 5 minutes
# apart (given at once, the 84 mg Cmax is 1.2% high), and noresketamine's
# Cmax within 0.4%.  Table 4's noresketamine AUC0-24 is 29 to 36% below what
# Table 3 gives, though its Cmax agrees; no ordering of the four
# noresketamine values reproduces both (all 24 were tried), so the
# inconsistency is the paper's.  So is the text's noresketamine terminal
# half-life, 7.5 h, against 5.8 h on Table 3's values.
# The Spravato label (papers/labels/NJ_label-spravato_211243_2026-09-24.pdf,
# section 12.3) gives a peak 20 to 40 minutes after the last spray (here 34
# to 36 minutes after the last device at 28, 56 and 84 mg), a mean absolute
# bioavailability of about 48% (here 62, 54 and 51%), a mean intravenous
# clearance of about 89 L/h and a steady-state volume of 709 L (here 109 L/h
# and 752 L): means of individual values, against the population model's
# typical ones.  Its section 2.4 is the 5-minute rest between devices.
#
# COVARIATES.  Retained by the source and applied, through the Patient
# Profile's Race field:
#   Asian on kel, x 0.36 (any Asian choice).  Clearance is flow-limited, so
#     at the reference it falls only from 109 to 103 L/h.
#   Asian on CLn/F, x 0.81.
#   Japanese on FRn, x 1.34 (the Asian: Japanese choice only).
#   Age on Qh, -2.19 L/h per year from 60 years ("decreased at a rate of
#     21.9 L/h/10 years from 60 years of age onwards").  Held at the oldest
#     age studied, 86 years (Table 2), beyond which the line is not the
#     source's (Claude's choice, 2026-11-30).
# Tested and not retained: sex, body weight, the liver tests, eGFR, health
# status.
#
# BODY SIZE (docs/weight-adjustment.md).  No size covariate was retained, so
# by the standing rule the values belong to the cohort's typical patient.
# The cohort (Table 2: median 74 kg, 45 years, 341 men and 479 women) prints
# no height, BMI or body-surface area and is multinational (the US, Europe,
# Japan and others), so it is not given a guessed height (the opicapone case;
# as dapagliflozin, imipenem, ceftolozane): the values are anchored at the
# 70 kg, 170 cm reference man.  With the switch on, volumes take the
# fat-free-mass factor and flows and clearances its 0.75 power, Qh among
# them; kel and kmet take the clearance factor over the volume factor, so
# that the intrinsic clearance Vh (kel + kmet) scales as a clearance and the
# extraction ratio does not move with size.  With it off, the published
# values.
#
# EFFECT SITE: tPeak 3 MINUTES (Shafer, 2026-11-25, "The peak effect of
# esketamine will be the same as for ketamine if it is given IV"; kept
# 2026-11-30, "Keep 3 min").  Perez-Ruixo has no pharmacodynamics, and
# Sigtermans 2009 estimated no ke0 (its Discussion, PDF p10, printed 901:
# the study was not designed to; its pharmacodynamic models are driven by
# plasma concentration).  ke0 is solved
# on the exact four-exponential system by linearKe0FromTPeak(), so the
# effect site peaks 3 minutes after an intravenous bolus on the curve that is
# drawn, and supplied to getDrugPK() directly with the tPeak.
#
# WHY A DRUG OF ITS OWN (Shafer, 2026-11-25, then 2026-11-30: "Keep racemic
# ketamine separate from esketamine").  The library's ketamine is racemic:
# Ihmsen 2001's racemic model from 2026-11-30 (Shafer's decision of that
# day, replacing Domino 1984; R/drugs_ketamine.R), cleared at 14.8
# mL/kg/min, 62.2 L/h at 70 kg, against 109 here (1.75-fold).  Ihmsen
# measured the difference within subject, in a crossover of the same
# volunteers: S(+)-ketamine given alone cleared at 26.3 mL/kg/min, and the
# S(+)-enantiomer within the racemate at 18.5, because R(-)-ketamine
# inhibits its elimination (PMID 11719729: abstract, printed 431, and Table
# II, printed 435).  The racemic model is neither scaled to stand in for
# esketamine nor changed by it.
#
# HISTORY.  From 2026-11-25 (#916) to 2026-11-30 esketamine was intravenous
# only, from Sigtermans 2009 (Anesthesiology 111:892-903, PMID 19741495; 20
# volunteers, arterial; V1 15.4, V2 26.6, V3 121 L and CL1 75.1 (men) or
# 97.3 (women), CL2 80.6, CL3 146 L/h, all per 70 kg).  Perez-Ruixo replaced
# it on the two decisions above.  At 74 kg Sigtermans' clearance is 79 L/h
# in men and 103 in women, against Perez-Ruixo's 109 for both.
#
# DOSE BASIS.  Doses as esketamine base, as labelled: each Spravato device
# "delivers two sprays with a total of 32.3 mg of esketamine hydrochloride
# (equivalent to 28 mg of esketamine)" (label section 11), and the paper's
# nasal doses are those devices ("a 28-mg intranasal dose").  The paper
# does not name the basis of its intravenous 28 mg; it is read the same
# way.  Entered with no conversion.
#
# NO BAND.  No therapeutic concentration range is established; the paper is
# pharmacokinetic only.
#
# PREGNANCY.  No pharmacokinetic study of esketamine in pregnancy (PubMed,
# 2026-11-25); Perez-Ruixo excluded pregnancy.  Recorded unknown.
# -----------------------------------------------------------------------------

#' Perez-Ruixo 2021 esketamine and noresketamine parameters (Table 3)
#'
#' Volumes in L, flows and clearances in L/h, rate constants per hour, Dsw in
#' hours; the covariate terms are factors except `ageQh`, L/h per year.
#' @keywords internal
ESKETAMINE_PEREZ_RUIXO <- c(
  FRn = 0.54, doseOnFRn = 0.62, japaneseFRn = 1.34,
  kaN = 2.93, Dsw = 0.53, kaSw = 1.45, Fgut = 0.64,
  Vc = 192, Q1 = 84.3, Vp1 = 143, Q2 = 37.6, Vp2 = 417,
  Qh = 151, ageQh = -2.19, Vh = 101,
  kel = 1.11, asianKel = 0.36, kmet = 2.77,
  Vcn = 70.0, CLn = 38.0, asianCLn = 0.81, Vpn = 115, Q3 = 26.1
)

#' The age from which esketamine's hepatic flow falls, and the oldest age it
#' is applied at (Perez-Ruixo 2021: from 60 years; Table 2's oldest, 86)
#' @keywords internal
ESKETAMINE_QH_AGE <- c(start = 60, max = 86)

#' One Spravato device, mg, and the minutes between devices (the label)
#' @keywords internal
ESKETAMINE_DEVICE_MG <- 28
#' @rdname ESKETAMINE_DEVICE_MG
#' @keywords internal
ESKETAMINE_DEVICE_INTERVAL <- 5

#' Time to peak effect of esketamine after a bolus, minutes: the library's
#' racemic ketamine's (Shafer, 2026-11-25; kept 2026-11-30)
#' @keywords internal
ESKETAMINE_TPEAK <- 3

#' Esketamine's disposition, nasal input and noresketamine for one patient
#'
#' Shared by [esketamine()] and [noresketamine()], so the parent and the
#' metabolite it forms are always the same patient's.  See the header of
#' R/drugs_esketamine.R.
#'
#' @inheritParams esketamine
#' @returns a list: `pk` (v1, v2, v3 in L; cl1, the well-stirred plasma
#'   clearance, cl2, cl3 in L/min), `hepatic`, `nasal` and `metabolite`, the
#'   transitChain block's parts, per minute
#' @keywords internal
esketamineParameters <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                 race = RACE_DEFAULT)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  fV  <- size$volume
  fCL <- size$clearance
  p   <- ESKETAMINE_PEREZ_RUIXO
  asian    <- raceIsAsian(race)
  japanese <- identical(race, RACE_ASIAN_JAPANESE)

  ageQh <- min(max(age, ESKETAMINE_QH_AGE[["start"]]), ESKETAMINE_QH_AGE[["max"]])
  qh  <- (p[["Qh"]] + p[["ageQh"]] * (ageQh - ESKETAMINE_QH_AGE[["start"]])) *
    fCL / 60
  vh  <- p[["Vh"]] * fV
  kel <- p[["kel"]] * (if (asian) p[["asianKel"]] else 1) * fCL / fV / 60
  kmet <- p[["kmet"]] * fCL / fV / 60
  clint <- vh * (kel + kmet)

  frn <- p[["FRn"]] * (if (japanese) p[["japaneseFRn"]] else 1)
  vcn <- p[["Vcn"]] * fV
  q3  <- p[["Q3"]] * fCL / 60

  list(
    pk = list(
      v1  = p[["Vc"]] * fV,
      v2  = p[["Vp1"]] * fV,
      v3  = p[["Vp2"]] * fV,
      cl1 = qh * clint / (qh + clint),     # well-stirred: Qh E
      cl2 = p[["Q1"]] * fCL / 60,
      cl3 = p[["Q2"]] * fCL / 60
    ),
    hepatic = list(v = vh, q = qh, kel = kel, kMetabolic = kmet),
    nasal = list(
      fraction = frn,
      fractionLater = frn * p[["doseOnFRn"]],
      device = ESKETAMINE_DEVICE_MG,       # mg: esketamine is reported in mcg/mL
      interval = ESKETAMINE_DEVICE_INTERVAL,
      ka = p[["kaN"]] / 60,
      swallowed = list(duration = p[["Dsw"]] * 60, ka = p[["kaSw"]] / 60,
                       bioavailability = p[["Fgut"]])
    ),
    metabolite = list(
      name = "noresketamine",
      n = 0,
      v = vcn,
      kel = p[["CLn"]] * (if (asian) p[["asianCLn"]] else 1) * fCL / 60 / vcn,
      k12 = q3 / vcn,
      k21 = q3 / (p[["Vpn"]] * fV)
    )
  )
}

#' Esketamine (S(+)-ketamine), intravenous and nasal, Perez-Ruixo 2021
#'
#' Three compartments and a hepatic compartment, with the Spravato nasal
#' spray and noresketamine, on the transit-chain engine.  See the file
#' header.
#' @inheritParams cefazolin
#' @param race the Patient Profile's Race category (`RACE_VALUES`): any Asian
#'   choice slows kel and noresketamine's clearance, and Asian: Japanese
#'   raises the nasal fraction
#' @export
esketamine <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       race = RACE_DEFAULT)
{
  ep <- esketamineParameters(weight, height, age, sex, adjustToFFM, race)
  default <- ep$pk

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  # ke0 on the exact system, so the drawn effect site peaks at tPeak
  A <- hepaticDispositionMatrix(default$v1, default$cl2 / default$v1,
                                default$cl2 / default$v2,
                                default$cl3 / default$v1,
                                default$cl3 / default$v3, ep$hepatic)
  ke0 <- linearKe0FromTPeak(A, 1L, default$v1, ESKETAMINE_TPEAK)

  list(
    PK = PK,
    tPeak = ESKETAMINE_TPEAK,  # the same as racemic ketamine; see the header
    ke0 = ke0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    transitChain = list(n = 0, hepatic = ep$hepatic, nasal = ep$nasal,
                        metabolite = ep$metabolite),
    reference = paste0(
      "Perez-Ruixo C et al., Clin Pharmacokinet 2021;60:501-516 (esketamine ",
      "and noresketamine; 820 healthy subjects and patients with ",
      "treatment-resistant depression; intravenous, and Spravato nasal spray as ",
      "28 mg devices 5 minutes apart; doses as esketamine base). ",
      "Time to peak effect 3 min, as for racemic ketamine. ",
      "https://doi.org/10.1007/s40262-020-00953-4")
  )
}
