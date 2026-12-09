# THE ELDERLY (Vellinga 2021, recorded, not applied)
# ===================================================
# Vellinga R, Hannivoort LN, Introna M, et al., Br J Anaesth 2021;126:386-394
# (PMID 33317804; papers/digests/PMID_33317804.md): a prospective validation
# of this model in 100 patients, 25 in each of four groups, given propofol by
# Eleveld TCI with concomitant opioid selected for every patient, the setting
# this code fixes, and sampled from the radial artery.  Table 2 (PDF p4)
# gives each group the mean, across its patients, of each patient's median
# prediction error (MdPE), with the range of those medians.  The mean MdPE
# was negative in every group, the measured concentration below the
# predicted, and most negative in patients aged 70 and over: -27.0% (range
# -53.9 to 7.75%), with a mean MdAPE of 29.5%.  It was -14.1% in adults
# under 70 and in the obese, and -4.42% in children.  Schnider's model, in the
# same older patients, was -5.13%, though no comparator was better than
# Eleveld at the paper's own P < 0.01 (Schnider against Eleveld in the older
# group, P = 0.043).  The paper does not say whether its predictions used the
# arterial form this code runs (an open [source] question on the card).
# Recorded here and on the help page, not applied to the model, on Steven L.
# Shafer's decision of 2026-12-08 ("Yes to the propofol documentation update").
#
# RENAL IMPAIRMENT (Rohilla 2026, recorded, not applied)
# ======================================================
# Rohilla R et al., J Clin Pharmacol 2026;66:e70268 (PMID 42968396, read in
# full, 2026-11-02): 35 Indian adults at CKD stages 1-4 (Cockcroft-Gault
# 19.7-124 mL/min, BMI 18-25), urological surgery, propofol 1.5-2 mg/kg then
# 200 then 100-150 mcg/kg/min with fentanyl; antecubital VENOUS plasma by
# HPLC-fluorescence, samples from LOC to eye opening only.  Pumas FOCE-I,
# three compartments (Table 4): CL 4.46 L/min x (CrCL/75)^0.19 (the exponent
# is printed on the page and dropped from the PDF text layer; RSE 47%, 95% CI
# 0.003-0.41), Vc 6.21, Vp1 23.86, Vp2 84.57 L, Q1 2.79, Q2 2.66 L/min; BIS
# ke0 0.11 /min (Table 5).  Not implemented: Vc matches this model (6.03 L at
# 62 kg, 32 y) but CL is 3.0x Eleveld's (1.49 L/min) at the same patient and
# the slowest half-life is 37 min, the signature of venous sampling that
# stops before washout; the authors' statement that it is "marginally
# higher" than Schnider's is wrong (Schnider ~1.9 L/min).  Only the RATIO is
# usable: (20/75)^0.19 = 0.78, a 22% fall at CrCL 20, within the kidney's
# share of propofol clearance (<= 30%, Takizawa 2005, Hiraoka 2005).  Whether
# to apply that ratio to Eleveld's CL (it would need the creatinine argument
# and a new Patient Profile reader) is an open [decision] for Shafer, recorded
# in papers/digests/PMID_42968396.md.  Its PD (Table 5) does not reproduce its
# own Figure 7: at EC50 4.8 mcg/mL a plateau of 1.3 mcg/mL gives BIS ~83, not
# the ~52 drawn.
#
# PREGNANCY
# =========
# Gin and colleagues, read in full (2026-10-19):
#   Gin T, Gregory MA, Chan K, Buckley T, Oh TE.  Br J Anaesth 1990;64:148-153:
#     10 women at elective caesarean section (65.3 kg) against 6 nonpregnant
#     women at laparoscopic sterilisation (52.8 kg), 2 mg/kg, whole blood to
#     480 min, non-compartmental: clearance 2.55 (0.49) against 1.57 (0.56)
#     L/min (P < 0.01), 39.3 against 29.4 mL/kg/min; Vss 2.66 against 3.36
#     L/kg (not significant).
#   Gin T, Yau G, Jong W, Tan P, Leung RKW, Chan K.  Br J Anaesth
#     1991;67:49-53: 8 women at caesarean section (72.5 kg) against 8 women
#     2-3 days postpartum (62.0 kg), whole blood to 600 min: clearance 31.5
#     against 33.8 mL/kg/min (medians).  The postpartum women were chosen
#     because they keep the physiology of pregnancy without the blood loss
#     and the loss of the fetus and placenta, and the two groups were alike:
#     the rise at caesarean is not from the operation.
# This model reproduces the 1990 nonpregnant group: 1.55 L/min for a woman of
# 33.3 years and 52.8 kg against 1.57 measured, so it is the reference.
# Against it, at each group's age and weight, clearance was 1.391 times the
# model's at caesarean in 1990, 1.145 times at caesarean in 1991 (whose longer
# sampling lowers the estimate, as the authors say) and 1.193 times 2-3 days
# postpartum.  The two caesarean groups, weighted by their size (10 and 8),
# give a geometric mean of 1.276, which is PROPOFOL_PREGNANCY_CL_FACTOR = 1.28
# on the elimination clearance with the Patient Profile's Pregnant field on.
# The volumes and distribution clearances are unchanged (Vss did not differ);
# the time to peak effect (1.6 min) is kept, so ke0 is solved again for the
# faster disposition, as for morphine.  The ratio is height-independent.  Whole blood
# was assayed and this model is of plasma; a ratio carries across.  The
# Schnider companion (R/alternativeModels.R) applies the same factor.  See
# R/pregnancy.R.  (Claude Code, 2026-10-19.)
#
# References: Gin 1990 https://doi.org/10.1093/bja/64.2.148 ; Gin 1991
# https://doi.org/10.1093/bja/67.1.49

# Propofol clearance in late pregnancy relative to the published value
# (Gin 1990 and 1991 against this model; see above).
PROPOFOL_PREGNANCY_CL_FACTOR <- 1.28

# The citation the pregnancy factor is appended with (both models)
PROPOFOL_PREGNANCY_SOURCE <- paste0(
  "Gin T et al., Br J Anaesth 1990;64:148-153 and 1991;67:49-53. ",
  "https://doi.org/10.1093/bja/64.2.148"
)

propofol <- function(weight, height, age, sex, adjustToFFM = TRUE,
                     pregnant = FALSE)
{
  # Units **************
  # Time: Minutes
  # Volume: Liters

  # adjustToFFM is accepted for a uniform signature but not used: the Eleveld
  # model below carries its own Al-Sallami fat-free-mass covariate.

  # Schnider (1998), the model STANPUMP ran, is propofolSchnider() in
  # R/alternativeModels.R, behind the Minto / Schnider box under Graph Options.

  # Eleveld
  # Pharmacokinetic / pharmacodynamic model for propofol for broad application
  # in anaesthesia and sedation
  # BJA 2018;120:942-959

  # NONMEM Control file from digital supplement

  # ; Al-sallami FFM
  # HT2=(HGT/100.)*(HGT/100.) # Height (in meters) squared
  # MATM=0.88+((1-0.88)/(1+(AGE/13.4)**(-12.7))) # Males
  # MATF=1.11+((1-1.11)/(1+(AGE/7.1)**(-1.1)))   # Females
  # MATR=0.88+((1-0.88)/(1+(35./13.4)**(-12.7))) Reference male
  # FFMM=MATM*42.92*(HT2)*WGT/(30.93*(HT2)+WGT)  # Male equation normalized to 216, page 946, math is OK
  # FFMF=MATF*37.99*(HT2)*WGT/(35.98*(HT2)+WGT)  # Female equation normalized to
  # FFMR=MATR*42.92*(1.7*1.7)*70./(30.93*(1.7*1.7)+70.) # Reference male
  # FFM=FFMM*(2-M1F2) + FFMF*(M1F2-1)
  # NFFM=FFM/FFMR
  # ; maturation
  # DV1=1
  # DV2=1
  # DV3=1
  # ; sigmoidal maturation of CL
  # PMW=PMA*52.
  # PMR=(35.+40./52.)*52.
  # ME50=EXP(THETA(8))
  # MGAM=EXP(THETA(9))
  # MCL=(PMW**MGAM)/(PMW**MGAM+ME50**MGAM)
  # RCL=(PMR**MGAM)/(PMR**MGAM+ME50**MGAM)
  # DCL=MCL/RCL
  # DQ2=1
  # ; sigmoidal maturation of Q3 based on 40 weeks gestation
  # PMEW=AGE*52.+40.
  # PMER=35.*52.+40.
  # QE50=EXP(THETA(14))
  # MQ3=PMEW/(PMEW+QE50)
  # RQ3=PMER/(PMER+QE50)
  # DQ3=MQ3/RQ3
  # ; aging
  # KV1=1
  # KV2=EXP(THETA(10)*(AGE-35.))
  # KV3=EXP(THETA(13)*(AGE)*(TECH-1))
  # KCL=EXP(THETA(11)*(AGE)*(TECH-1))
  # KQ2=1
  # KQ3=1
  # ; covariate structure
  # ; V1 scales sigmoid with weight
  # VV50=EXP(THETA(12))
  # CV1=WGT/(WGT+VV50)
  # RV1=70./(70.+VV50)
  # M1 =(CV1/RV1) * KV1 * DV1
  # VCV1=(A1V2-1)*(1-CV1)
  # V1 =EXP(THETA(1)+ETA(1)) * M1 * (1+VCV1*EXP(THETA(17)))
  # M2 =(WGT/70.)**1 * KV2 * DV2
  # V2 =EXP(THETA(2)+ETA(2)) * M2
  # M3 =(NFFM)**1 * KV3 * DV3
  # V3 =EXP(THETA(3)+ETA(3)) * M3
  # M4 =(WGT/70.)**0.75 * KCL * DCL
  # CL =EXP((2-M1F2)*THETA(4)+(M1F2-1)*THETA(15)+ETA(4)) * M4
  # RV2=EXP(THETA(2))
  # M5 =(V2/RV2)**0.75 * KQ2 * DQ2
  # KM5=1+EXP(THETA(16))*(1-MQ3)
  # Q2 =EXP(THETA(5)+ETA(5)+(A1V2-1)*THETA(18)) * M5 * KM5
  # RV3=EXP(THETA(3))
  # M6 =(V3/RV3)**0.75 * KQ3 * DQ3
  # Q3 =EXP(THETA(6)+ETA(6)) * M6
  # S1 =V1
  # ; error model
  # RESV=THETA(7)
  # $THETA
  # (1, 1.837860e+00, 3) ; v1ref(adult)=6.283 l
  # (2, 3.238730e+00, 5) ; v2ref=25.501 l
  # (4, 5.608800e+00, 7) ; v3ref=272.817 l
  # (0, 5.819830e-01, 1) ; clref(male)=1.790 l/min
  # (0, 5.596720e-01, 2) ; q2ref(adult)=1.750 l/min
  # (-1, 1.030460e-01, 1) ; q3ref=1.109 l/min
  # (0.15, 1.913070e-01, 0.5) ; log-error
  # (1, 3.744220e+00, 6) ; maturation CL E50=42.3 weeks
  # (0.1, 2.203300e+00, 4) ; maturation CL slope=9.05
  # (-0.1, -1.563300e-02, 0.1) ; V2 declines with age
  # (-0.01, -2.857090e-03, 0.01) ; CL declines with age with opiates
  # (2, 3.513130e+00, 5) ; V1 sigmoid E50=33.6 kg
  # (-0.1, -1.381660e-02, 0.1) ; V3 declines with age with opiates
  # (2, 4.223570e+00, 5) ; maturation Q3 E50=68.3 weeks
  # (0, 7.420430e-01, 1.5) ; clref(female)=2.100 l/min
  # (-8, 2.656420e-01, 3) ; q2ref(child) factor=1.304
  # (-3, 3.498850e-01, 2) ; v1 extra(max,venous)=1.419 l
  # (-3, -3.849270e-01, 2) ; q2 less for venous=0.681 l/min

  A1V2 <- 1 # (Interested in prediction arterial concentrations)

  #Implementation
  THETA <- c(
    1.837860e+00,    # 1 v1ref(adult)=6.283 l
    3.238730e+00,    # 2 v2ref=25.501 l
    5.608800e+00,    # 3 v3ref=272.817 l
    5.819830e-01,    # 4 clref(male)=1.790 l/min
    5.596720e-01,    # 5 q2ref(adult)=1.750 l/min
    1.030460e-01,    # 6 q3ref=1.109 l/min
    1.913070e-01,    # 7 log-error
    3.744220e+00,    # 8 maturation CL E50=42.3 weeks
    2.203300e+00,    # 9 maturation CL slope=9.05
   -1.563300e-02,    # 10 V2 declines with age
   -2.857090e-03,    # 11 CL declines with age with opiates
    3.513130e+00,    # 12 V1 sigmoid E50=33.6 kg
   -1.381660e-02,    # 13 V3 declines with age with opiates
    4.223570e+00,    # 14 maturation Q3 E50=68.3 weeks
    7.420430e-01,    # 15 clref(female)=2.100 l/min
    2.656420e-01,    # 16 q2ref(child) factor=1.304
    3.498850e-01,    # 17 v1 extra(max,venous)=1.419 l
   -3.849270e-01     # 18 q2 less for venous=0.681 l/min
  )


  # Al-sallami FFM
  BMI <-  weight / (height / 100)^2
  if (sex == SEX_MALE)
  {
    FFM <- (0.88 + ((1 - 0.88) / (1 + (age / 13.4)^(-12.7)))) *
      42.92 * weight / (30.93 + BMI)
    M1F2 <- 1
  } else {
    FFM <- (1.11 + ((1 - 1.11) / (1 + (age/7.1)^(-1.1)))) *
      37.99 * weight / (35.98 + BMI)
    M1F2 <- 2
  }
  FFMReference <- (0.88 + ((1 - 0.88) / (1 + (35 / 13.4)^(-12.7)))) *
    42.92 *70 / (30.93 + 70 / 1.7^2)
  NFFM <- FFM/FFMReference

  # maturation
  DV1 <- 1
  DV2 <- 1
  DV3 <- 1

  # sigmoidal maturation of CL
  #PMW  <- PMA * 52 # PMA = post menstural age. if age is 0, PMA is 40 weeks
  PMW   <- 40 + age * 52  # Age is always in units of years
  PMR  <- (35 + 40/52) * 52
  ME50 <- exp(THETA[8])
  MGAM <- exp(THETA[9])
  MCL  <- (PMW^MGAM) / (PMW^MGAM + ME50^MGAM)
  RCL  <- (PMR^MGAM) / (PMR^MGAM + ME50^MGAM)
  DCL  <- MCL / RCL
  DQ2  <- 1
  # sigmoidal maturation of Q3 based on 40 weeks gestation
  PMEW <- age * 52 + 40
  PMER <- 35 *  52 + 40
  QE50 <- exp(THETA[14])
  MQ3  <- PMEW / (PMEW + QE50)
  RQ3  <- PMER / (PMER + QE50)
  DQ3  <- MQ3 / RQ3
  # aging
  KV1  <- 1
  KV2  <- exp(THETA[10] * (age - 35))
  KV3  <- exp(THETA[13] * age) # * (TECH - 1)) TECH == 2 if opioids
  KCL  <- exp(THETA[11] * age) # * (TECH - 1))
  KQ2  <- 1
  KQ3  <- 1
  # covariate structure
  # V1 scales sigmoid with weight
  VV50 <- exp(THETA[12])
  CV1  <- weight / (weight + VV50)
  RV1  <- 70 /(70 + VV50)
  M1   <- (CV1 / RV1) * KV1 * DV1
  VCV1 <- (A1V2 - 1) * (1 - CV1)
  V1   <- exp(THETA[1]) * M1 * (1 + VCV1*exp(THETA[17]))
  M2   <- (weight / 70) * KV2 * DV2
  V2   <- exp(THETA[2]) * M2
  M3   <- (NFFM)^1 * KV3 * DV3
  V3   <- exp(THETA[3]) * M3
  M4   <- (weight / 70)^0.75 * KCL * DCL
  CL1   <- exp((2 - M1F2) * THETA[4]+(M1F2 - 1)*THETA[15]) * M4
  RV2  <- exp(THETA[2])
  M5   <- (V2 / RV2)^0.75 * KQ2 * DQ2
  KM5  <- 1 + exp(THETA[16]) * (1 - MQ3)
  CL2   <- exp(THETA[5] + (A1V2 - 1) * THETA[18]) * M5 * KM5
  RV3  <- exp(THETA[3])
  M6   <- (V3 / RV3)^0.75 * KQ3 * DQ3
  CL3   <- exp(THETA[6]) * M6

  # Pregnancy (see the header): the elimination clearance only.
  if (isTRUE(pregnant)) CL1 <- CL1 * PROPOFOL_PREGNANCY_CL_FACTOR

  default <- list(
    v1 = V1,
    v2 = V2,
    v3 = V3,
    cl1 = CL1,
    cl2 = CL2,
    cl3 = CL3
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  # Time to peak effect, 1.6 min.  Schnider TW, Minto CF, Shafer SL, et al., Anesthesiology
  # 1999;90(6):1502-1516 (PMID 10360845) gives the range: 1.7 min predicted from the
  # parametric ke0 of 0.456 /min, and 1.6 min assessed visually from the EEG (range 1-2.4).
  #
  # SETTLED, and not to be reopened without Steven L. Shafer's decision (2026-11-26).  Seven
  # papers digested on 2026-11-25/26 circle this number, several arguing from BIS-derived ke0
  # values as slow as 0.114 and 0.17 /min that 0.456 is too fast (PMID 28872658, 19690246).
  # It is not.  Schnider's own conclusion is that equilibration is FASTER than previously
  # reported, and the 1.6 min is the VISUALLY assessed time of peak EEG effect, independent of
  # the model fit.  What the BIS-derived values measure is not the same quantity: Schnider
  # fitted the canonical univariate parameter, derived from the EEG power spectrum to
  # correlate with the effect site, whereas BIS is a proprietary index whose own calculation
  # delay (14-155 s in the literature its authors cite) is absorbed into any ke0 fitted to it.
  # PMID 32925339 is consistent with that and does not independently confirm 0.456: its 49 s
  # is a lag FITTED to collapse the hysteresis between BIS and a Schnider effect site that
  # already assumed ke0 0.456, so it explains why a BIS-fitted ke0 reads slow rather than
  # proving the faster value.  1.6 min applies to the Eleveld kinetics this model runs and to
  # the Schnider companion (R/alternativeModels.R).
  #
  # Propofol carries NO EEG-index pharmacodynamic endpoint, and is not to be given one
  # without Shafer's decision (2026-11-26).  The EEG is not solely a measure of drug
  # effect: on emergence it can be nearly unchanged for minutes after the drug stops and
  # then change at once as the patient opens their eyes, so the index moves while the
  # concentration does not -- and the drugs of an anaesthetic do not move it in one
  # direction.  The full reasoning is in R/pdEffect.R.
  tPeak <- 1.600 # tPeak per Schnider TW et al., Anesthesiology 1999;90(6):1502-1516. https://pubmed.ncbi.nlm.nih.gov/10360845/
  reference <- "Eleveld DJ et al., Br J Anaesth 2018;120(5):942-959. https://pubmed.ncbi.nlm.nih.gov/29661412/"
  if (isTRUE(pregnant)) {
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("clearance x ", PROPOFOL_PREGNANCY_CL_FACTOR), PROPOFOL_PREGNANCY_SOURCE))
  }

  return(
    list(
      PK = PK,
      tPeak = tPeak,
      reference = reference
    )
  )
}

