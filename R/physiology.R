# Physiology sliders: "what if" changes to organ function
#
# Four factors, each a multiple of normal function on a log scale from 0.1
# (a tenth of normal) to 10 (ten times normal), all 1 by default:
#
#   liver    hepatic metabolic capacity (Vm, and so intrinsic clearance)
#   renal    renal function: excretion of unchanged drug, and renal
#            metabolism where a drug has it (propofol)
#   cardiac  cardiac output; liver and kidney blood flow are fixed shares of it
#   gi       gastrointestinal absorption rate (ka of the oral routes)
#
# They change a drug's PARAMETERS, once, before the engines see them
# (applyPhysiology(), called by getDrugPK()).  The engines are unchanged: the
# PK is fixed throughout the simulation, as it is for any covariate.
#
# THE LIVER: the well-stirred model (Wilkinson and Shand 1975; Shafer,
# "Basic pharmacokinetics and pharmacodynamics", chapter 2, Figures 10-12).
# Hepatic clearance is CL_H = Q E, with E = CL_int / (Q + CL_int).  With a
# flow factor q and a capacity factor l (CL_int scales with Vm), the ratio of
# the new hepatic clearance to the old one needs only the drug's extraction
# ratio E at normal flow:
#
#   CL_H' / CL_H = q l / (q (1 - E) + l E)
#
# so a flow-limited drug (E near 1) follows hepatic blood flow (q) and is
# nearly indifferent to metabolic capacity, and a capacity-limited drug (E
# near 0) follows metabolic capacity (l) and is nearly indifferent to flow,
# which is Figures 10 and 11 of the chapter.  The new extraction ratio is
# E' = l E / (q (1 - E) + l E), which sets the oral first-pass loss.
#
# Each drug's clearance is split three ways in
# inst/extdata/physiologyParameters.csv: the renal fraction, the hepatic
# fraction, and the rest (extrahepatic, non-renal: plasma esterases, Hofmann
# elimination), which no slider changes.
#
# THE KIDNEY: a renal share that is filtration of unchanged drug scales in
# proportion to renal function.  A drug the kidney METABOLISES with a
# measured renal extraction ratio (propofol: 0.58, Takizawa 2005, renal
# blood flow by para-aminohippurate; its renal metabolism is 27% of total
# clearance, the likely source of the clearance above hepatic blood flow --
# Shafer, 2026-11-13) takes the same well-stirred form as the liver, with
# renal blood flow a fixed share of cardiac output:
#
#   CL_R' / CL_R = q r / (q (1 - E_R) + r E_R)
#
# (column renal_extraction_ratio; blank means filtration, linear in r).  Only a
# drug with a row whose values were read in a published source is changed;
# every other drug ignores the sliders, and the app says which.
#
# AN EXTRACTION RATIO MAY BE COMPUTED, not only measured (Shafer,
# 2026-11-17).  Where a drug's renal fraction (the fraction of its systemic
# clearance excreted unchanged) and its systemic clearance are read in a
# source, the hepatic share follows (after any extrahepatic route the source
# names: esterases, Hofmann elimination), and so does the extraction ratio:
#
#   E = fraction_hepatic x CL / (Q_H x B:P)
#
# with CL the systemic PLASMA clearance (from intravenous data: an oral
# CL/F carries the bioavailability), B:P the blood-to-plasma concentration
# ratio, read where the source or another gives it, and Q_H normal hepatic
# blood flow.  The row's source_extraction then says it was computed, and
# from what.  A drug therefore needs its renal fraction read, not a measured
# hepatic extraction ratio, to respond to all four sliders.
#
# THE SLIDERS ARE NOT COVARIATES (Shafer, 2026-11-17).  A feature of the
# patient that a published model includes (weight, age, sex, creatinine, a
# genotype) is a covariate, entered in the Patient Profile.  The sliders
# explore physiology no model describes, through the relationships above,
# and the panel says so before it shows them (physiologyIntro()).
#
# CARDIAC OUTPUT also scales the intercompartmental clearances (Q2, Q3:
# distribution is perfusion-limited in the mammillary model) and the central
# volume, V1, in the SAME direction: a low cardiac output gives higher early
# concentrations after a bolus (less dilution in the first pass), which a
# mammillary model expresses as a smaller V1.  The exponent on V1 is
# PHYSIOLOGY_V1_CARDIAC_EXPONENT, an assumption, not a fitted value.
#
# ke0 falls slightly with cardiac output (Shafer, 2026-11-14).  ke0 is an
# equilibration rate, set by the drug's relative solubility in blood and
# brain (and, for a polar drug, by the blood-brain barrier), not by brain
# blood flow alone: were it flow, every drug acting in the brain would share
# one ke0.  But with the arterial curve held the same, a drug whose entry is
# flow-limited reaches the brain more slowly when brain flow falls: for one
# well-stirred brain, ke0 = Q (1 - exp(-PS/Q)) / (V lambda), so its ke0 falls
# in proportion to brain blood flow, whatever its solubility (the absolute
# delay, 1/ke0, is longest for the most soluble).  Brain flow follows
# cardiac output with an exponent of about 0.35 while pressure is within
# autoregulation (abstracts read 2026-11-13): Levine 1994, PMID 8026012,
# cardiac output -29.9% and middle cerebral artery velocity -15.5% (b 0.47);
# Ogoh 2005, PMID 16210355, cardiac output lowered and raised at constant
# pressure and CO2 (b about 0.35); Vlastra 2020, PMID 33068017, grey-matter
# flow by MRI +8.2% per L/min of cardiac output from 4.0 (b 0.33).  Against:
# Cook 1997, PMID 9187987, pump flow did not change cerebral flow on
# hypothermic bypass with pressure held; and Castle-Kirszbaum 2021, PMID
# 33782372, found the 41 studies too weak to confirm the coupling.  Below
# the autoregulatory floor brain flow becomes pressure-passive and the
# exponent rises toward 1, which this does not model.  So ke0 is the model's
# own at normal physiology times cardiac^PHYSIOLOGY_KE0_CARDIAC_EXPONENT,
# except a drug whose row marks its equilibration as limited by the
# blood-brain barrier (ke0_permeability_limited; morphine, Shafer,
# 2026-11-14), whose ke0 is left as it is: with PS much smaller than Q,
# ke0 = PS / (V lambda) and brain blood flow drops out.

# The GI factor scales ka only: the drug arrives faster or slower, the
# amount absorbed is unchanged.

#' Names of the physiology factors
#' @noRd
PHYSIOLOGY_FACTORS <- c("liver", "renal", "cardiac", "gi")

#' Labels of the physiology sliders
#' @noRd
PHYSIOLOGY_LABELS <- c(
  liver   = "Liver function",
  renal   = "Renal function",
  cardiac = "Cardiac output",
  gi      = "GI absorption"
)

#' Range of every physiology factor (multiples of normal function)
#' @noRd
PHYSIOLOGY_MIN <- 0.1
PHYSIOLOGY_MAX <- 10

#' Normal physiology
#' @noRd
PHYSIOLOGY_DEFAULT <- c(liver = 1, renal = 1, cardiac = 1, gi = 1, temperature = 37)

# The factors applyPhysiology() applies and records in X$physiology, which
# physiologyMovedDrugs() reads to decide whether these settings move a drug.
# One definition, so the recorder and the reader cannot drift: anything new
# that applyPhysiology() scales belongs here, or the panel will call a drug
# unchanged that it changed.
PHYSIOLOGY_APPLIED_FACTORS <- c("clearance", "v1", "intercompartmental",
                                "ke0", "bioavailability", "ka")

#' Exponent of cardiac output on V1 (V1' = V1 x cardiac^exponent).  An
#' assumption: the direction is physiological (less dilution in the first
#' pass at low output), the size is not fitted.
#' @noRd
PHYSIOLOGY_V1_CARDIAC_EXPONENT <- 1

#' Exponent of cardiac output on ke0 (ke0' = ke0 x cardiac^exponent): the
#' exponent of brain blood flow on cardiac output within autoregulation,
#' about 0.35 (Levine 1994, Ogoh 2005, Vlastra 2020; see the header).
#' Shafer, 2026-11-14.
#' @noRd
PHYSIOLOGY_KE0_CARDIAC_EXPONENT <- 0.35

#' Exponent of cardiac output on the intercompartmental clearances.
#' @noRd
PHYSIOLOGY_Q_CARDIAC_EXPONENT <- 1

# The Bayesian update (R/bayesian.R) fits its clearance and volume factors at
# NORMAL physiology, and the sliders are applied to the individual afterwards
# (bayesianAtPhysiology()): the measured levels describe the patient as they
# found them, so a slider is a what-if on the fitted patient, and moving one
# does not refit (Shafer, 2026-11-16, answering CodeRabbit's question on #727;
# until then the fit was made at the sliders, so a slider acted as a prior the
# levels pulled back against).
#
# Body temperature and the intravenous drugs (DECIDED by Shafer, 2026-11-16):
# one factor, exp(PHYSIOLOGY_TEMPERATURE_CLEARANCE_SLOPE (T - 37)), on the
# liver's intrinsic clearance inside the well-stirred model, on the kidney's
# clearance and on every other route (physiologyTemperatureFactor()); blood
# flow is the Cardiac output slider's.  Papers by Gideon Koren are not used
# (Shafer, 2026-11-16: suspect after findings of research fraud).  The
# evidence, read in full unless said:
# midazolam (CYP3A), CL = 18.5 (T/36.5)^4.24 L/h, 11.6%/C at 36.5 C, fitted
# over 34.8-37.8 C only (Hostler 2010, DMD 38:781); vecuronium (hepatic
# carrier uptake, not CYP), 11.3%/C over 34.3-38.0 C, its renal share
# unchanged so renal clearance fell as much (Caldwell 2000, Anesthesiology
# 92:84); remifentanil (esterases), 6.37%/C over 20-35 C (Michelsen
# 2001, Anesth Analg 93:1100, below).  Cooled
# neonates (read in full; 33.5 C then rewarmed to 36.5 C, so a linear effect
# over 33.5-36.5 C only): morphine CL x (1 + 0.0689 (T - 36.5)), hepatic and
# renal together, and its glucuronides, cleared by the kidney, x (1 + 0.0491
# (T - 36.5)) (Favie 2019, PLoS One 14:e0211910); pooled, 6.83%/C (95% CI
# 5.16-8.34) for morphine, midazolam and 1-hydroxymidazolam together, so
# UGT2B7 and CYP3A drugs shared one factor, and not identifiable for the
# renal drugs and lidocaine, whose recovery after birth was much larger
# (Favie 2020, Clin Pharmacol Ther 108:1098).  Bjelland 2013 (DMD 41:214, read in full), cooled patients after
# cardiac arrest (33.3 C) against other ICU patients (37.6 C), a group
# comparison confounded by illness (creatinine clearance 66 against 137
# mL/min): clearance lower for morphine (1201 against 1687 mL/min, about
# 7.6%/C), fentanyl (726 against 1331, about 13%/C) and propofol (2046
# against 2665, about 6%/C), not significantly for midazolam.  Leslie 1995
# (Anesth Analg 80:1007, read in full), volunteers at 34 and 37 C: propofol
# concentrations 28% higher, total clearance carried by hepatic blood flow
# (0.79 against 0.59 L/min, intervals overlapping), intercompartmental
# clearances lower.  Enzymes and chemistry, read in full: in rat liver
# slices over 7-37 C, Q10 1.76 for ethanol (alcohol dehydrogenase), 1.56
# for diazepam (CYP) and 1.24 for oxazepam (glucuronidation), i.e. 5.5, 4.4
# and 2.2%/C, the authors allowing that uptake into the slice may limit
# oxazepam (Mortensen and Dale 1995, Acta Anaesthesiol Scand 39:199); but
# in native rat liver microsomes over about 26-56 C, glucuronidation's
# activation energy is 78-84 kJ/mol, about 10%/C at 37 C (Norling and
# Hanninen 1974, BBA 350:183); general CYP activity in adult minipig liver
# microsomes 36% lower at 33 than at 38 C, 8.9%/C (Stroe 2024, Basic Clin
# Pharmacol Toxicol 135:620); atracurium in human plasma at pH 7.9 (Hofmann
# elimination and ester hydrolysis), half-life 18 min at 37 C and 49 min at
# 23 C, 7.2%/C (Merrett 1983, Br J Anaesth 55:61); remifentanil in people
# on bypass, CL x exp(theta (T - 37)), 6.37% per degree, fitted over 20-35
# C with 16 of 68 patients below 28 C, the only human fit that spans the
# slider's range (Michelsen 2001, Anesth Analg 93:1100).  Also read in
# full: CYP3A4 (ethylmorphine N-demethylation) in pig liver microsomes 69%
# of its 38 C activity at 32 C and 48% at 26 C, 6%/C on both intervals,
# while cooled piglets' fentanyl rose 25% at 31.6 C with cardiac index 41%
# lower (Fritz 2005, Anesth Analg 100:996); healthy rats cooled to 32.5 C
# against 37.9 C, clearance 83% for midazolam (CYP3A), 90% for diclofenac
# (CYP2C), 107% for dextromethorphan (CYP2D) and 63% for chlorzoxazone
# (CYP2E), i.e. 0-8.5%/C by isoform, cardiac arrest itself lowering CYP3A
# and CYP2E more than cooling did (Zhou 2011, DMD 39:2209; Tortorici 2009,
# Crit Care Med 37:263: cooling attenuated the arrest's IL-6-mediated
# suppression); patients rewarmed from 33 to 37 C, concentrations at the
# same infusion rates 16, 12 and 11% lower for remifentanil, propofol and
# midazolam over the 4 C, fentanyl unchanged (Bjelland 2014, Acta
# Anaesthesiol Scand 58:709); neonatal morphine 292 against 206 ng/mL at
# 33-34 C (Roka 2008, Pediatrics 121:e844).  Theory (Hobbs 2013, ACS Chem
# Biol 8:2388; Arcus 2016, Biochemistry 55:1681; read in full): enzyme rates
# curve on a log scale because the heat capacity of activation is negative,
# -1 to -12 kJ/mol/K across the enzymes measured, so the per-degree fall
# grows as temperature drops.  Held to 6.6%/C at 37 C, that would give 46-29%
# of normal at 28 C for -3 to -12 kJ/mol/K, against an exponential's 55%.  The
# drug-metabolising data show no such curve: pig CYP3A4 6%/C on both 38-32
# and 32-26 C (Fritz 2005), straight Arrhenius plots for rat liver slices
# over 7-37 C and UGT over about 26-56 C, and remifentanil's exponential
# fitted over 20-35 C.  Propofol in adults cooled to 16-20 C on bypass for
# circulatory arrest (Bartosova 2026, Biomed Pharmacother, PMID 42140058, read
# in full): CL = 97.2 L/h x (T/36.5)^3.11 x (1 + 1.31 REWARM), the power
# model fitting best (dOFV -177), so 8.5%/C at 36.5 C and 42% of normal at
# 28 C, with clearance 2.3 times higher while rewarming than while cooling at
# the same temperature; the authors read temperature as a surrogate for flow
# and enzyme activity together, propofol being highly extracted.  A factor
# of exp(-0.066 x 9) on intrinsic clearance alone, inside the well-stirred
# model, leaves propofol at 82% of normal at 28 C; with liver and kidney
# flow at 0.4 of normal it gives 44%, close to Bartosova's 42%.  Renal
# clearance, cooled neonates (33.5 C, rewarmed to 37 C; read in full):
# amoxicillin CL x (T/33.5)^2.43 (Bijleveld 2017, Clin Pharmacol Ther,
# PMID 28555724), 6.9%/C over 33.5-37 C; ceftazidime CL x (T/33.5)^2.93
# (van der Veer 2023, Antimicrob Agents Chemother, PMID 37010414), 8.3%/C;
# both filtered drugs, both fitted beside postnatal age, with which
# temperature is partly confounded (the authors' caveat).  Benzylpenicillin
# reuses amoxicillin's (T/33.5)^2.43 rather than estimating its own
# (Bijleveld 2018, PMID 29378710).  Midazolam in adults cooled to 33 C
# after cardiac arrest: temperature was not a significant covariate on
# clearance, 12.6 against 14.2 L/h in normothermic controls (Bastiaans 2013,
# Int J Clin Pharm 35:210).  Cisatracurium in infants on bypass (Withington
# 2011, Paediatr Anaesth 21:341), clearance as infusion rate over a
# pseudo-steady concentration: 5.47 to 1.10 mL/min/kg at about 25 C, but
# 5.74 to 7.36 at about 34 C, so bypass itself moves it and the deep group's
# fall (about 14%/C) cannot be read as temperature alone.  All read in full.
# Gentamicin, filtered only, in cooled asphyxiated neonates (read in full):
# clearance constant through cooling and rewarming, 29% higher only once
# normothermic, temperature not a covariate, read by the authors as delayed
# renal recovery (Bijleveld 2016, Br J Clin Pharmacol 81:1067); 25.5% lower
# than in asphyxiated neonates not cooled, about 8%/C (Mark 2013, Ther Drug
# Monit 35:217, retrospective, 16 against 7).  Alfentanil (Petros 1995,
# Anesth Analg 81:458, read in full): clearance 3.55 against 3.57 mL/min/kg
# after bypass at 26 against 34 C, but over 8 h of sampling, most of it
# after rewarming, which the authors say would have corrected any fall.
# Doxacurium on bypass at 33-36 against 26-30 C: renal clearance 1.40
# against 0.93 mL/min/kg, about 6.3%/C (Asokumar 1998, Can J Anaesth 45:515).
# Phenobarbital in neonates, 20 cooled against 19 not, retrospective:
# hypothermia did not influence clearance once weight and age were in the
# model (Shellhaas 2013, Pediatr Crit Care Med 14:194); a long half-life
# against 72 h of cooling.  Gentamicin troughs alike in 55 cooled and
# normothermic encephalopathic neonates, creatinine explaining them (Liu
# 2009, Pediatrics 124:310).  All read in full.  Chosen over separate CYP,
# UGT and esterase factors because the classes do not differ beyond the
# scatter, and over a factor on total clearance because the steepest human
# values (midazolam in volunteers, propofol and cisatracurium on bypass)
# carry falls in blood flow that the Cardiac output slider already models.
# Michelsen's exponential is the one fit that spans 28-37 C (the slider
# reaches 38 C since 2026-11-25, one degree extrapolated).
# Read after the decision: remifentanil within patients, 32, 25 and 35
# mL/min/kg before, during (28-30 C) and after hypothermic bypass, about
# 4%/C (Russell 1997, Br J Anaesth 79:456); chlorzoxazone (CYP2E1) in rats
# after cardiac arrest, 0.580 against 1.26 mL/min at 30 against 37 C, and in
# microsomes Km 551 against 255 uM with Vmax unchanged, both about 11%/C
# (Tortorici 2006, Crit Care Med 34:785); a sufentanil TCI model for bypass
# that ASSUMED Q10 2, exp(-0.0693 (37 - T)) on its terminal eigenvalue (Liu
# 1992, IEEE Trans Biomed Eng 39:658), a precedent for the form; atracurium
# offset against rectal temperature in children, an effect, not a clearance
# (Playfor 2000, Paediatr Anaesth 10:83); and the reviews of Holley 1982
# (Clin Pharmacokinet 7:234) and Smits 2020 (Front Pharmacol 11:587).
# Rat liver S-9 at 26 against 37 C (McAllister 1980, Pharmacology 20:95,
# read in full): Vmax unchanged and Km higher, 1.5 against 2.5 uM for
# propranolol and 16.1 against 33.7 uM for verapamil, so Vmax/Km, the
# intrinsic clearance at low concentration, 4.5 and 6.5%/C, from
# double-reciprocal extrapolation; the authors themselves expected the
# in vivo fall of these high-extraction drugs to follow flow and volume.
# Rat liver microsomes over 8-30 C (Puntarulo 1989, Arch Biochem Biophys
# 269:569, read in full): CYP activation energies above a transition near
# 20 C of 14.5-17.4 kcal/mol for ethanol, 11.8-12.9 for dimethylnitrosamine
# and 11.9-14.8 for benzphetamine (13-21 for other substrates, cited), i.e.
# 6.2-10.7%/C near 32 C, at saturating substrate; below the transition
# 37-94 kcal/mol, outside the slider's range.  This factor is equivalent to
# an activation energy of 12.2 kcal/mol at 32 C, the low end of those.
# The hydrogen-abstraction step itself, all read in full.  Measured:
# OleT compound I (a bacterial P450 peroxygenase, so no reductase,
# oxygen binding or substrate entry in the measured step) abstracting
# from bound eicosanoic acid over 4-21 C, Ea 16.5 kJ/mol (3.95 kcal/mol;
# Table 1 heads its kJ/mol column "kcal/mol", its second column being the
# same values in kcal/mol, which the text's "about 6" and "difference of
# about 5" confirm), about 2.1%/C, with the deuterated substrate's 38.9
# kJ/mol (9.3 kcal/mol), A_H/A_D 1.54, and an isotope effect of about 15
# at 4 C, which the authors read as signs of tunnelling (Dutra 2022, J Phys
# Chem B 126:3493).  These are separately reported values, not one
# consistent set: the two barriers and A_H/A_D give, by Arrhenius,
# k_H/k_D of about 25,000 at 4 C, not 15 (CodeRabbit, PR #743); why is
# unknown (a different fit or definition, or a reporting error), and the
# 2%/C is the protium fit's slope only;
# CYP119 compound I oxidising benzyl alcohol over -50 to -25 C, Ea 15.1
# kcal/mol, but for the DIDEUTERATED substrate, the only one slow enough
# to time, so not the protium rate (Wang 2009, J Am Chem Soc 131:10629).
# Computed: QM/MM barriers of 13.2-18.1 kcal/mol for P450cam and BM3,
# no tunnelling at room temperature, the isotope effect rising steeply
# only below 250-260 K (Kalita 2025, J Am Chem Soc 147:35576); CYP3A4
# testosterone 6beta-hydroxylation for compound I and the substrate alone,
# no protein or solvent, adiabatic barrier 5.6-6.8 kcal/mol, tunnelling
# coefficients about 3 (small-curvature 2.7-3.4) at 300 K only, isotope
# effects of 2 and 5 against an experimental 15 (Zhang and Lin 2009, J Phys
# Chem A 113:11501); a tunnelling coefficient of 3 of the Wigner form,
# 1 + (h nu / kT)^2 / 24, changes by -(2/T)(kappa - 1)/kappa, about
# 0.4%/C at 300 K, a rough bound since the authors found the Wigner form
# unconverged here.  Engineered P450 BM3 variants hydroxylating chirally
# deuterated butanes at 30 C: isotope effects of 7.3-7.8 for one C-H and
# 18-25 for the other, the latter above the semiclassical limit, the first
# experimental evidence of tunnelling in a P450, attributed to one spin
# state; one temperature, and the authors cite tunnelling as changing P450
# isotope effects by under 20% (Yang 2017, Chem Eur J 23:2571).
# Rate-limiting steps: C-H cleavage at least partly
# limits many drug oxidations but not all (product release limits
# CYP2E1's ethanol oxidation; amine N-dealkylations show little isotope
# effect; Guengerich 2017, Methods Enzymol 596:217, who knows of no study
# of tunnelling in a mammalian CYP); in five human liver microsome
# preparations 7-ethoxycoumarin O-deethylation (mostly CYP1A2) had
# noncompetitive isotope effects of 7.3-8.1, so C-H cleavage limits that
# rate, while CYP2E1's were attenuated to 2-4 (Kim 2006, FEBS J 273:2223;
# no temperature studied).  So: the one measured protium barrier for the
# abstraction step, in one bacterial enzyme and one substrate, is low
# (about 2%/C), below the 6-9%/C that whole enzymes, microsomes and
# patients show, and the computed barriers differ widely between enzymes.
# That the rest lies in the other steps of the cycle (electron transfer,
# oxygen and substrate binding, product release) or in protein motion is a
# hypothesis these papers do not test.  This factor rests on the measured
# whole-system rates above, not on the chemistry of one step.
# Esterases, read in full.  Butyrylcholinesterase (succinylcholine's and
# mivacurium's enzyme) in serum from 8 volunteers, mivacurium half-lives
# read from Figure 1 without fluoride: cis-trans 0.86, about 1.55 and 3.85
# min at 37, 28 and 18 C, trans-trans 1.07, about 2.35 and 7.3, so 6.3
# and 8.4%/C over 37-28 C and 7.6 and 9.6%/C over 37-18 C, steeper below;
# the authors cite activity halved from 37 to 25 C, 5.6%/C (Gruber 2002,
# Anesth Analg 95:397).  The same enzyme's Vmax for o-nitrophenylbutyrate
# was almost flat above an Arrhenius break at 21 C (3.5 kJ/mol; 18.6 and
# 19.8 at 25 and 35 C), 26 kJ/mol below it, in Tris buffer whose pH fell
# with warming, an artificial substrate at saturation (Masson and Balny
# 1986, BBA 874:90): not the drug, not plasma, so Gruber's numbers stand.
# Esmolol in human whole blood (red-cell arylesterase) at 37, 25, 15 and
# 4 C: half-lives 19.6, 47, 152 and 227 min, fitted as T1/2 = 364 x
# 10^(-0.034 T) (r = 0.98), the same exponential form as this factor at
# 7.5%/C (Melendez 1990, J Cardiothorac Anesth 4:704, read in full; the
# 37-25 C pair alone gives 7.0%/C, the curve steeper below).
# Esmolol on hypothermic bypass, constant infusion: oxygenator inflow
# concentrations rose to 1.8 times the prebypass arterial at a minimum of
# 26 C, inversely with temperature (P < 0.0005) and with time, about
# 5%/C if read crudely, but not at steady state, inflow against arterial,
# hemodiluted, and with arterial concentrations 6.9 times venous, so the
# authors suspect tissue esterases and perfusion as well as red-cell
# esterase (Jacobs 1993, J Clin Pharmacol 33:360).  Suxamethonium on the
# isolated rat diaphragm blocked more at 20 than at 37 C, but cooling
# deepens decamethonium's block as much, which no esterase removes, so the
# effect is partly at the end plate; no clearance (Whittaker 1962, J Pharm
# Pharmacol 14:803).  Remimazolam, 1 mg/kg/h on bypass at a bladder
# temperature of 32.6 C (36.3 C before): total concentration fell at the
# start of bypass and was back at its baseline (about 760 ng/mL) in the
# cold, with the unbound fraction raised about threefold by hemodilution;
# the authors treat it as a high-extraction drug and say its kinetics in
# hypothermia are uncharacterised (Inoue 2026, J Cardiothorac Vasc Anesth
# 40:1138).  Both read in full; neither gives a per-degree factor.
# Goats cooled to 22-23 C: serum cholinesterase, assayed in vitro (so the
# amount of enzyme, not its activity at body temperature), unchanged during
# hypothermia, then about 30% lower from the first to the seventh day
# after rewarming and not normal before the fourteenth, with albumin
# following later; the authors read it as hepatic synthesis suppressed
# (Timet 1977, Cryobiology 14:516, read in full).  An after-effect of this
# kind is not modelled: the factor returns to 1 at 37 C.
#
# Body temperature and cardiac output are NOT coupled: hypothermia does not
# lower cardiac output by itself.  Fever raises cardiac output and cooling
# would by the same logic lower it, but the mechanisms differ (inflammation;
# environmental heat loss), so the clinician sets each slider (Shafer,
# 2026-11-16).

# ---- The inhaled anesthetics -------------------------------------------------
#
# The gas engine (R/advanceClosedFormGas.R) is a physiological model already:
# cardiac output and its split among the vessel-rich group (VRG, the effect
# site), the muscle group and the fat group are its parameters, so the cardiac
# slider acts on them directly and nothing is scaled by assumption.  Eger and
# Shafer's chapter ("The Evolution of Pharmacokinetics", Shafer's decision
# 2026-11-15 that the slider act on the gases) gives the physics:
#
#   * Cardiac output alone.  Less blood passes the lungs, so less agent is
#     removed and FA/FI rises faster, most for a soluble agent.  The tissues
#     each fill on their own flow.
#   * Redistribution.  "In the extreme case of hypovolemic shock, cerebral
#     blood flow is preserved ... at the expense of blood flow to everything
#     else.  In this reduced heart-brain circuit, FA/FI rises extremely fast."
#
# So the flow to the brain and heart is not scaled with cardiac output: it
# follows cardiac^PHYSIOLOGY_KE0_CARDIAC_EXPONENT, the same autoregulated
# relation of brain flow to cardiac output that sets the intravenous drugs'
# ke0 (assumed to hold for the coronary flow too).  The rest of the output is
# shared among the rest of the VRG, muscle and fat in their normal proportions,
# so the total is exactly the slider's multiple of normal and, at a tenth of
# normal, nearly all of it goes to the heart and brain.  At a high output the
# protected share shrinks and the extra flow goes to the other tissues.  The
# brain and heart are split from the rest of the VRG as a compartment of their
# own, which is then the effect site: lumped into the 6 L group, the flow the
# brain keeps would be spread over the kidneys, liver and gut, and at a tenth
# of normal output brain sevoflurane at 2 min came out a fifth of normal
# instead of near it.  The split adds a sixth state only while the slider is
# away from normal, and at normal output the two parts fill exactly as the one
# group did, so the engine's validation against GasMan is untouched.
#
# Liver, renal and GI function do not enter: the engine has no metabolism of
# the agents (their elimination is the lungs) and no gut.

#' Share of resting cardiac output that perfuses the brain and the heart
#'
#' Brain 12% and coronary 4% of resting cardiac output in the reference adult
#' man (Williams and Leggett 1989, Clin Phys Physiol Meas 10:187-217,
#' doi:10.1088/0143-0815/10/3/001, the reference values ICRP 89 adopted).
#' Read in full (2026-11-16): Table 17 gives brain 12% and heart 4% for the
#' 35-year-old reference male (12% and 5% for the female; the reference man is
#' the library's reference patient).  Must stay below the engine's VRG share
#' (\code{getGasBody()$f_brain}, 0.76).
#' @noRd
PHYSIOLOGY_GAS_PROTECTED_SHARE <- 0.12 + 0.04

#' The vessel-rich group's share of resting output in the reference body
#' (getGasBody()'s f_brain, GasMan's 76%), against which the brain and heart's
#' share is held: they are part of the group, lean tissue whose flow scales
#' with the group's (by fat-free mass to the 0.75 under body-composition
#' scaling), so they keep PHYSIOLOGY_GAS_PROTECTED_SHARE / 0.76 of the
#' group's flow.  With the group at its reference share (the reference man,
#' and every body scaled linearly by weight) that is exactly
#' PHYSIOLOGY_GAS_PROTECTED_SHARE of output, so nothing changes there; a
#' composed body whose fat takes more of the output (CodeRabbit on #941: 500
#' kg, 20 cm, age 0 left the group 5.9%, below the fixed 16%, and a cardiac
#' output off normal stopped the simulation) keeps the same split of its
#' smaller group.
#' @noRd
GAS_REFERENCE_VRG_SHARE <- 0.76

#' The gas engine's body at a multiple of normal cardiac output
#'
#' Scales \code{Q_cardiac} by \code{cardiac} and redistributes it: the brain
#' and heart (\code{PHYSIOLOGY_GAS_PROTECTED_SHARE} of normal output, inside
#' the VRG) receive \code{share x cardiac^PHYSIOLOGY_KE0_CARDIAC_EXPONENT} of
#' normal output, never more than the whole output, and the rest of the VRG,
#' muscle and fat share what is left in their normal proportions.  At
#' \code{cardiac = 1} the body is returned unchanged.
#'
#' @param body output of \code{getGasBody()}
#' @param cardiac cardiac output as a multiple of normal, positive
#' @param split split the vessel-rich group at normal output too
#' @returns the body, with \code{Q_cardiac}, \code{V_brain}, \code{f_brain},
#'   \code{f_muscle} and \code{f_fat} changed, the rest of the vessel-rich
#'   group added as \code{V_vrgRest} and \code{f_vrgRest}, and \code{cardiac}
#'   recorded
#' @export
gasBodyPhysiology <- function(body, cardiac = 1, split = FALSE)
{
  if (is.null(cardiac)) cardiac <- 1
  if (!is.numeric(cardiac) || length(cardiac) != 1 || !is.finite(cardiac) ||
      cardiac <= 0)
    stop("Invalid cardiac output multiple: ", format(cardiac))
  # `split`: split the vessel-rich group even at normal output, so that a run
  # whose physiology events change cardiac output has the same states in
  # every body (gasBodySteps()); at normal output the two groups fill exactly
  # as the one did
  if (cardiac == 1 && !isTRUE(split)) return(body)
  # The brain and heart's share of normal output: a fixed fraction of the
  # vessel-rich group's (GAS_REFERENCE_VRG_SHARE), 16% of output when the
  # group has its reference 76%
  share <- PHYSIOLOGY_GAS_PROTECTED_SHARE * body$f_brain / GAS_REFERENCE_VRG_SHARE
  # Normal flows as fractions of normal output.
  rest0 <- c(vrg = body$f_brain - share, muscle = body$f_muscle,
             fat = body$f_fat)
  if (rest0[["vrg"]] < 0)
    stop("The brain and heart cannot take more than the VRG's share of output")
  protected <- min(share * cardiac ^ PHYSIOLOGY_KE0_CARDIAC_EXPONENT, cardiac)
  rest <- rest0 / sum(rest0) * (cardiac - protected)
  # The brain and heart become a compartment of their own (state 3, the effect
  # site) and the rest of the vessel-rich group a sixth state
  # (gasTissueShares()), each with the share of the group's volume that it has
  # of the group's normal flow.  So at normal output the two fill exactly as
  # the one group did, and away from it the flow the brain keeps is not spread
  # over the kidneys, liver and gut.
  vrgVolume <- body$V_brain
  body$V_brain   <- vrgVolume * share / body$f_brain
  body$V_vrgRest <- vrgVolume - body$V_brain
  body$Q_cardiac <- body$Q_cardiac * cardiac
  body$f_brain   <- protected / cardiac
  body$f_vrgRest <- rest[["vrg"]] / cardiac
  body$f_muscle  <- rest[["muscle"]] / cardiac
  body$f_fat     <- rest[["fat"]] / cardiac
  body$cardiac   <- cardiac
  body
}

# ---- Body temperature (the inhaled anesthetics) ------------------------------
#
# Eger and Shafer's chapter: a fall in body temperature raises the solubility
# of the agents in blood and in every tissue, which slows induction, most for
# a soluble agent, and lowers MAC (Shafer's decision 2026-11-16 to model it).
# Two measured relations, both in humans:
#
#   * Solubility.  Zhou, Liu and Liu 2002 (Chin Med J 115:1014-9) measured the
#     blood:gas partition coefficient of desflurane, sevoflurane and isoflurane
#     in human blood from 37 to 17 C: ln(lambda) is linear in temperature, with
#     slopes -0.0302, -0.0295 and -0.0382 per C at a fixed haematocrit.  Zhou
#     and Liu 2001 (Anesth Analg 93:234-8), in human brain, heart, liver,
#     muscle and fat over the same range, found the tissue:gas coefficients
#     rise in proportion, so tissue:blood does not change.  Until
#     2026-11-28 every partition coefficient of an agent (blood:gas and each
#     tissue:gas) was therefore multiplied by exp(-slope (T - 37)) with the
#     blood's slope; since then each tissue:gas coefficient takes its own
#     tissue's slope (GAS_TISSUE_TEMPERATURE_SLOPE, below), so tissue:blood
#     does move a little with temperature.
#   * MAC.  Liu, Hu and Liu 2001 (Anesthesiology 94:429-32, read in full):
#     isoflurane MAC in children at 37, 34 and 31 C, regression
#     MAC = 0.0784 T - 1.203, so MAC(T) / MAC(37) = (T - T0) / (37 - T0) with
#     T0 = 1.203 / 0.0784 = 15.3 C: 4.6% of the normothermic MAC per degree.
#     (The paper's text says "approximately 5.1%" and an extrapolated zero at
#     16.2 C; neither follows from its own regression, which is used here.)
#     Applied to all three volatile agents: the same 4-5% per degree was
#     measured for isoflurane and halothane in rats and goats (Vitez 1974,
#     Antognini 1993) and for desflurane in rats (Eger 1987, 42% over 10 C).
#
# Nitrous oxide: its MAC follows Antognini 1994 (Anesth Analg 79:980-2,
# PMID 7978419, read in full), the only measurement of nitrous oxide MAC
# against temperature found in any species: rats in a hyperbaric chamber,
# 1.9 +/- 0.2 atm at 37.5 C and 1.6 +/- 0.2 atm at 29.7 C, and the regression
# of its Figure 1 over all the rats, MAC = 0.03827 T + 0.3836 atm, which is
# used here as Liu's is for the volatile agents: a factor of
# (T - T0) / (37 - T0) with T0 = -0.3836 / 0.03827 = -10.0 C, so 2.1% per
# degree at 37 C and 19% lower at 28 C (the paper's Table 1: 20% over 38-28
# C), half the volatile agents' fall, as its smaller change of lipid
# solubility predicts.  Applied to people on Shafer's decision of 2026-11-16
# ("look for animal data"); no human measurement exists.  Its solubility
# follows Allott 1973 (Br J Anaesth 45:294-300, PMID 4573001, read in full),
# the review of nearly 200 temperature coefficients that Antognini and White
# and Halsey 1974 both cite: 2.33%/C in water and aqueous media (Table II,
# four coefficients; blood, saline and serum showed no difference from
# water), for blood, the vessel-rich group and muscle; and 1.13%/C in oil
# and fat (Table III, its regression's prediction, none measured), for fat.
# So tissue:blood is unchanged except in fat, which Allott's oil and water
# lines separate for an agent so little more soluble in oil than in water.  Cardiac output and
# ventilation fall with metabolism in hypothermia, but they are set by their
# own controls (the Cardiac output slider, the ventilation row), so as not to
# be counted twice.  The thresholds of the time until threshold are defined at
# 37 C and move with MAC (gasThresholdForTemperature(); Shafer, 2026-11-24,
# reversing his decision of 2026-11-16 that typed thresholds were tensions that
# did not move), as the summed MAC series and its threshold in MAC do.  The
# intravenous drugs are not changed.
#
# FEVER (Gemini's gas-engine audit of 2026-11-23, C-03).  DECIDED (Shafer,
# 2026-11-25): the slider's top becomes 38 C, the relations above extended
# past the human fits, which stop at or below 37 C (Michelsen 2001 20-35 C,
# Zhou 2002 17-37 C, Liu 2001 31-37 C; of the sources applied only
# Antognini 1994's rats reached 38 C).  Shafer: "Thermal stress starts around
# 38 degrees. Let's make 38 the top, which extrapolation probably supports."
# The slider's help tip says that above 38 C enzymatic action starts to fail,
# which cannot be extrapolated.  Built 2026-11-25: PHYSIOLOGY_TEMPERATURE_MAX
# below, which every check of a temperature reads (the slider, a physiology
# event, a link, simulateGases(), getDrugPK(physiology =)).

#' Body temperature range and default, degrees C
#' @noRd
PHYSIOLOGY_TEMPERATURE_MIN <- 28
PHYSIOLOGY_TEMPERATURE_MAX <- 38
PHYSIOLOGY_TEMPERATURE_DEFAULT <- 37
PHYSIOLOGY_TEMPERATURE_STEP <- 0.5

#' Slope of ln(elimination capacity) on body temperature, per degree C: 6.37%
#' per degree, remifentanil's clearance on bypass over 20-35 C (Michelsen 2001,
#' Anesth Analg 93:1100, exp(theta (T - 37))), the one human fit spanning the
#' slider's range.  Chosen by Shafer (2026-11-16) as one factor for every
#' route, from the evidence recorded above: 6-8%/C for CYP (pig CYP3A4
#' microsomes, Fritz 2005; minipig, Stroe 2024), glucuronidation (Norling
#' 1974; morphine and the pooled neonatal group, Favie 2019, 2020), filtration
#' (amoxicillin, ceftazidime, Bijleveld 2017, van der Veer 2023; doxacurium,
#' Asokumar 1998), esterases (remifentanil) and Hofmann elimination
#' (atracurium in plasma, Merrett 1983).
#' @noRd
PHYSIOLOGY_TEMPERATURE_CLEARANCE_SLOPE <- -log(1 - 0.0637)

#' Slope of ln(blood:gas) on temperature, per degree C (Zhou 2002)
#' @noRd
GAS_SOLUBILITY_TEMPERATURE_SLOPE <- c(desflurane = 0.0302,
                                      sevoflurane = 0.0295,
                                      isoflurane = 0.0382)

#' Slopes of ln(tissue:gas) on temperature, per degree C, by tissue group
#'
#' Zhou JX, Liu J.  Anesth Analg 2001;93:234-8 (PMID 11429373), Table 1,
#' human brain, muscle and fat.  Steven L. Shafer, 2026-11-27: "Yes, use
#' tissue specific slopes relative to temperature" and "Use the brain slope
#' for the vessel-rich group."  Until 2026-11-28 every tissue:gas coefficient
#' took its agent's blood:gas slope, on the authors' conclusion that the
#' increases are "approximately the same", which held tissue:blood fixed.
#' @noRd
GAS_TISSUE_TEMPERATURE_SLOPE <- list(
  tg_brain  = c(desflurane = 0.0322, sevoflurane = 0.0307, isoflurane = 0.0303),
  tg_muscle = c(desflurane = 0.0393, sevoflurane = 0.0382, isoflurane = 0.0405),
  tg_fat    = c(desflurane = 0.0325, sevoflurane = 0.0378, isoflurane = 0.0434))

#' Nitrous oxide's temperature coefficients of solubility, per degree C at
#' 37 C (Allott 1973, Br J Anaesth 45:294-300, read in full): water and
#' aqueous media, blood among them, 2.33%/C (Table II, the mean of four
#' measured coefficients, 95% limits 0.63); oil and fat 1.13%/C (Table III,
#' predicted by the paper's own regression on solubility, no coefficient
#' having been measured).  Blood, the vessel-rich group and muscle take the
#' aqueous one, fat the oil one.
#' @noRd
GAS_N2O_SOLUBILITY_TEMPERATURE_SLOPE <- c(aqueous = 0.0233, fat = 0.0113)

#' Temperature at which the regression of Liu 2001 gives zero MAC, C
#' @noRd
GAS_MAC_ZERO_TEMPERATURE <- 1.203 / 0.0784

#' Temperature at which Antognini 1994's regression of nitrous oxide MAC in
#' rats (MAC = 0.03827 T + 0.3836 atm) gives zero MAC, C
#' @noRd
GAS_MAC_N2O_ZERO_TEMPERATURE <- -0.3836 / 0.03827

#' A body temperature, checked
#' @noRd
checkBodyTemperature <- function(temperature)
{
  if (is.null(temperature)) return(PHYSIOLOGY_TEMPERATURE_DEFAULT)
  if (!is.numeric(temperature) || length(temperature) != 1 ||
      !is.finite(temperature) || temperature < PHYSIOLOGY_TEMPERATURE_MIN ||
      temperature > PHYSIOLOGY_TEMPERATURE_MAX)
    stop("Invalid body temperature: ", format(temperature), " (",
         PHYSIOLOGY_TEMPERATURE_MIN, " to ", PHYSIOLOGY_TEMPERATURE_MAX, " C)")
  temperature
}

#' MAC at a body temperature, as a fraction of MAC at 37 C
#'
#' Liu 2001's regression in people for the volatile agents; Antognini 1994's
#' in rats for nitrous oxide.
#' @param temperature body temperature, C
#' @param agent the agent: \code{"nitrousOxide"} for nitrous oxide, anything
#'   else for a volatile agent
#' @export
gasMacTemperatureFactor <- function(temperature = PHYSIOLOGY_TEMPERATURE_DEFAULT,
                                    agent = "volatile")
{
  temperature <- checkBodyTemperature(temperature)
  zero <- if (identical(agent, "nitrousOxide")) GAS_MAC_N2O_ZERO_TEMPERATURE
          else GAS_MAC_ZERO_TEMPERATURE
  (temperature - zero) / (37 - zero)
}

#' The gas properties at a body temperature and haematocrit
#'
#' \code{getGasProperties()} with each volatile agent's blood:gas coefficient
#' multiplied by \code{exp(-slope (T - 37))} (Zhou 2002) and by
#' \code{exp(c (Hct - 45))} (Zhou 2002, \code{GAS_HAEMATOCRIT_SOLUBILITY_SLOPE}),
#' each tissue:gas coefficient by its own tissue's temperature slope (Zhou
#' and Liu 2001, \code{GAS_TISSUE_TEMPERATURE_SLOPE}; the vessel-rich group
#' the brain's), and its MAC by \code{gasMacTemperatureFactor()} (Liu 2001);
#' nitrous oxide's blood:gas, brain and muscle coefficients by Allott 1973's
#' aqueous coefficient, its fat:gas by the oil one, and its MAC by its own
#' factor (Antognini 1994).  Nitrogen and oxygen are unchanged.  At 37 C and
#' the reference haematocrit the table is returned as it is.
#'
#' @param temperature body temperature, C, or NULL for 37
#' @param haemoglobin g/dL, or NULL for the default 15 (haematocrit 45%)
#' @param gasMans TRUE for GasMan's blood:gas coefficients
#' @param overrides a caller's own coefficients, as the gas engine's API
#'   supplies them (\code{body$propertyOverrides}, \code{gasApplyParameters()}),
#'   applied before temperature and hematocrit move them; NULL for the
#'   library's own
#' @returns a data frame as \code{getGasProperties()}
#' @export
gasPropertiesAt <- function(temperature = NULL, haemoglobin = NULL, gasMans = FALSE,
                            overrides = NULL)
{
  props <- getGasProperties(gasMans = gasMans)
  # A caller's own coefficients and MAC at 37 C (simulateGases(parameters =),
  # the gas engine API, R/gasEngineApi.R), which temperature and hematocrit
  # then move as they move the library's
  for (col in names(overrides))
    for (g in names(overrides[[col]]))
      props[[col]][props$gas == g] <- overrides[[col]][[g]]
  temperature <- checkBodyTemperature(temperature)
  hct <- gasHaematocrit(haemoglobin)
  if (hct != GAS_HAEMATOCRIT_REFERENCE) {
    c <- GAS_HAEMATOCRIT_SOLUBILITY_SLOPE[props$gas]
    props$lambda_blood <- props$lambda_blood *
      ifelse(is.na(c), 1, exp(c * (hct - GAS_HAEMATOCRIT_REFERENCE)))
  }
  if (temperature == 37) return(props)
  slope <- GAS_SOLUBILITY_TEMPERATURE_SLOPE[props$gas]
  volatile <- !is.na(slope)
  props$lambda_blood <- props$lambda_blood *
    ifelse(volatile, exp(-slope * (temperature - 37)), 1)
  for (col in names(GAS_TISSUE_TEMPERATURE_SLOPE)) {
    tissue <- GAS_TISSUE_TEMPERATURE_SLOPE[[col]][props$gas]
    props[[col]] <- props[[col]] * ifelse(is.na(tissue), 1, exp(-tissue * (temperature - 37)))
  }
  props$MAC40[volatile] <- props$MAC40[volatile] * gasMacTemperatureFactor(temperature)
  n2o <- props$gas == "nitrousOxide"
  aqueous <- exp(-GAS_N2O_SOLUBILITY_TEMPERATURE_SLOPE[["aqueous"]] * (temperature - 37))
  for (col in c("lambda_blood", "tg_brain", "tg_muscle"))
    props[[col]][n2o] <- props[[col]][n2o] * aqueous
  props$tg_fat[n2o] <- props$tg_fat[n2o] *
    exp(-GAS_N2O_SOLUBILITY_TEMPERATURE_SLOPE[["fat"]] * (temperature - 37))
  props$MAC40[n2o] <- props$MAC40[n2o] * gasMacTemperatureFactor(temperature, "nitrousOxide")
  props
}

#' The gas properties a body runs on
#'
#' \code{gasPropertiesAt()} at the body's temperature and haemoglobin, with
#' GasMan's blood:gas coefficients for a body in GasMan's mode
#' (\code{body$volumesAsStated}: \code{volumeConversion = FALSE} or the
#' semi-closed circuit).  What every reader of the gas properties takes.
#'
#' @param body a gas body, or NULL for the default patient
#' @returns a data frame as \code{getGasProperties()}
#' @keywords internal
gasPropertiesOf <- function(body = NULL)
{
  gasPropertiesAt(body$temperature, body$haemoglobin, gasMans = isTRUE(body$volumesAsStated),
                  overrides = body$propertyOverrides)
}

#' The inhaled agents the cardiac slider moves (every soluble agent a user
#' doses; not the carrier gases or the ventilation)
#' @noRd
physiologyGasAgents <- function()
{
  props <- getGasProperties()
  intersect(props$gas[props$soluble], gasDrugNames())
}

#' Validate a physiology vector
#'
#' @param physiology NULL (normal), or a numeric vector named by
#'   \code{PHYSIOLOGY_FACTORS}; a factor left out is 1
#' @returns a complete named numeric vector
#' @noRd
checkPhysiology <- function(physiology)
{
  if (is.null(physiology)) return(PHYSIOLOGY_DEFAULT)
  if (is.list(physiology)) physiology <- unlist(physiology)
  if (!is.numeric(physiology) || is.null(names(physiology)) ||
      !all(names(physiology) %in% names(PHYSIOLOGY_DEFAULT)) ||
      anyDuplicated(names(physiology)))
    stop("Invalid physiology: a numeric vector named by ",
         paste(names(PHYSIOLOGY_DEFAULT), collapse = ", "))
  if ("temperature" %in% names(physiology))
    physiology[["temperature"]] <- checkBodyTemperature(unname(physiology[["temperature"]]))
  for (f in intersect(names(physiology), PHYSIOLOGY_FACTORS))
    if (!is_valid_number(unname(physiology[[f]]), PHYSIOLOGY_MIN, PHYSIOLOGY_MAX))
      stop("Invalid physiology: ", f, " must be between ", PHYSIOLOGY_MIN,
           " and ", PHYSIOLOGY_MAX, " (multiples of normal function)")
  out <- PHYSIOLOGY_DEFAULT
  out[names(physiology)] <- physiology
  out
}

#' Is this normal physiology?
#' @noRd
physiologyIsNormal <- function(physiology)
{
  p <- checkPhysiology(physiology)
  all(p[PHYSIOLOGY_FACTORS] == 1) && p[["temperature"]] == PHYSIOLOGY_TEMPERATURE_DEFAULT
}

#' Elimination capacity at a body temperature, as a multiple of its value at
#' 37 C: \code{exp(PHYSIOLOGY_TEMPERATURE_CLEARANCE_SLOPE (T - 37))}.  It scales
#' the liver's intrinsic clearance (inside the well-stirred model, so a drug
#' whose clearance is limited by blood flow changes less), the kidney's
#' (filtration in proportion, extraction through the same well-stirred form)
#' and every other route (esterases, Hofmann elimination).  Blood flow is the
#' Cardiac output slider's, which temperature does not move.
#' @noRd
physiologyTemperatureFactor <- function(physiology)
{
  t <- checkPhysiology(physiology)[["temperature"]]
  exp(PHYSIOLOGY_TEMPERATURE_CLEARANCE_SLOPE * (t - PHYSIOLOGY_TEMPERATURE_DEFAULT))
}

#' The physiology table
#'
#' One row per drug: the renal and hepatic fractions of its clearance, its
#' hepatic extraction ratio, whether its oral bioavailability carries a
#' hepatic first pass, and where each value was read.
#' @returns a data frame read from
#'   \code{inst/extdata/physiologyParameters.csv}
#' @noRd
physiologyTable <- function()
{
  if (is.null(.physiologyCache$table))
  {
    path <- system.file("extdata", "physiologyParameters.csv", package = "stanpumpR")
    .physiologyCache$table <- utils::read.csv(path, stringsAsFactors = FALSE,
                                              na.strings = c("", "NA"))
  }
  .physiologyCache$table
}

.physiologyCache <- new.env(parent = emptyenv())

#' One case of a simulated help table, computed once for the process
#'
#' The Physiology page's four tables are a minute of simulation together,
#' three quarters of it the gas engine, and on a host that runs neither
#' deploy workflow there is no shipped file to read them from
#' (helpSearchIndexShipped()), so the first visitor waited for the lot behind
#' the Working cover.  They are built in slices instead
#' (helpPhysiologyTablesSlice()), and a slice can only stop between runs: the
#' gas engine is not interruptible.  So the unit is one case -- one
#' simulateGases() or one patient -- kept here, and a slice that runs out of
#' time leaves behind everything it finished.
#'
#' With no deadline set, which is every ordinary call, a case is simply
#' computed.  Only the slicer sets one.
#'
#' @param key the case's own key, unique within the four tables
#' @param run a function of no arguments returning the case's row
#' @returns the row, or NULL when the slice's time is spent
#' @noRd
# The clock a slice's budget is read from, as its own function so that a
# test can hold it still: how many cases fit a slice otherwise depends on
# how fast they run, which is not something a test can pin.
physiologyNow <- function() proc.time()[["elapsed"]]

physiologyCase <- function(key, run)
{
  if (is.null(.physiologyCache$cases)) .physiologyCache$cases <- list()
  cached <- .physiologyCache$cases[[key]]
  if (!is.null(cached)) return(cached)
  deadline <- .physiologyCache$deadline
  if (is.numeric(deadline) && length(deadline) == 1L && !is.na(deadline) &&
      physiologyNow() >= deadline) return(NULL)
  value <- run()
  .physiologyCache$cases[[key]] <- value
  value
}

#' Verification values whose rows the sliders apply
#' @noRd
PHYSIOLOGY_APPLIED_VERIFICATION <- c("read_full_text", "read_abstract")

#' A drug's physiology row, or NULL when the sliders do not apply to it
#' @noRd
physiologyRow <- function(drug)
{
  tab <- physiologyTable()
  row <- tab[tab$drug == drug & tab$verification %in% PHYSIOLOGY_APPLIED_VERIFICATION, ]
  if (nrow(row) == 0) return(NULL)
  as.list(row[1, ])
}

#' Drugs the physiology sliders change
#' @noRd
physiologyDrugs <- function()
{
  tab <- physiologyTable()
  tab$drug[tab$verification %in% PHYSIOLOGY_APPLIED_VERIFICATION]
}

#' Normal hepatic blood flow of the reference man, L/min
#'
#' Williams and Leggett 1989 (Clin Phys Physiol Meas 10:187-217, read in full
#' 2026-11-16), Table 17: total liver blood flow 25% of resting cardiac output
#' in the 35-year-old reference male (hepatic artery 6.5%, portal 18.5%),
#' whose reference resting cardiac output is 6700 mL/min (section 2.1: supine,
#' 73 kg).  So 0.25 x 6.7 = 1.675 L/min.
#' @noRd
PHYSIOLOGY_HEPATIC_BLOOD_FLOW <- 0.25 * 6.7

#' Hepatic extraction ratio computed from the hepatic share of clearance
#'
#' E = fraction_hepatic x CL / (Q_H x B:P) (Shafer, 2026-11-17): CL the
#' systemic plasma clearance (L/min) at the reference patient, B:P the
#' blood-to-plasma concentration ratio (1 for a model of whole blood).
#' Returns NA where the hepatic blood clearance would exceed hepatic blood
#' flow, which the well-stirred model cannot carry: the "hepatic" share then
#' includes extrahepatic metabolism, and the row must say so instead.
#' @noRd
computedExtractionRatio <- function(fractionHepatic, clearance, bloodPlasma = 1)
{
  E <- fractionHepatic * clearance / (PHYSIOLOGY_HEPATIC_BLOOD_FLOW * bloodPlasma)
  ifelse(E < 1, E, NA_real_)
}

#' Ratio of the new hepatic clearance to the old (well-stirred model)
#'
#' @param E hepatic extraction ratio at normal flow and capacity, from 0 to 1
#' @param flow factor on hepatic blood flow
#' @param liver factor on hepatic metabolic capacity (intrinsic clearance)
#' @noRd
hepaticClearanceFactor <- function(E, flow, liver)
{
  flow * liver / (flow * (1 - E) + liver * E)
}

#' Hepatic extraction ratio at new flow and capacity (well-stirred model)
#' @noRd
hepaticExtractionAt <- function(E, flow, liver)
{
  liver * E / (flow * (1 - E) + liver * E)
}

#' Factor on a drug's total clearance
#'
#' @param row the drug's physiology row
#' @param physiology a validated physiology vector
#' @noRd
physiologyClearanceFactor <- function(row, physiology)
{
  fr <- row$fraction_renal
  fh <- row$fraction_hepatic
  E  <- row$extraction_ratio
  ER <- row$renal_extraction_ratio
  # Body temperature scales every organ's capacity, not its blood flow
  # (physiologyTemperatureFactor())
  cold <- physiologyTemperatureFactor(physiology)
  hepatic <- if (fh > 0) hepaticClearanceFactor(E, physiology[["cardiac"]],
                                                physiology[["liver"]] * cold) else 1
  # The well-stirred form serves the kidney too (organClearanceFactor is the
  # same function); filtration, with no renal extraction ratio, is linear.
  renal <- if (!is.null(ER) && isTRUE(is.finite(ER)))
    hepaticClearanceFactor(ER, physiology[["cardiac"]], physiology[["renal"]] * cold)
  else physiology[["renal"]] * cold
  fr * renal + fh * hepatic + (1 - fr - fh) * cold
}

#' Factor on oral bioavailability from the change in hepatic first pass
#'
#' F = F_abs (1 - E), so F' / F = (1 - E') / (1 - E).  The result is capped
#' so that the bioavailability never exceeds 1.
#' @noRd
physiologyFirstPassFactor <- function(row, physiology)
{
  if (!isTRUE(as.logical(row$oral_first_pass))) return(1)
  E <- row$extraction_ratio
  if (E >= 1) return(1)
  E2 <- hepaticExtractionAt(E, physiology[["cardiac"]],
                            physiology[["liver"]] * physiologyTemperatureFactor(physiology))
  (1 - E2) / (1 - E)
}

#' Apply the physiology to one drug's model output
#'
#' @param X what the drug's model function returns
#' @param row the drug's physiology row
#' @param physiology a validated physiology vector
#' @param ke0 NULL, or a named list of the ke0 of each PK set at normal
#'   physiology, which each set then takes scaled by cardiac output
#' @returns X with its PK sets (and oral formulations, and transit chain)
#'   changed
#' @noRd
applyPhysiology <- function(X, row, physiology, ke0 = NULL)
{
  clFactor <- physiologyClearanceFactor(row, physiology)
  cardiac  <- physiology[["cardiac"]]
  v1Factor <- cardiac ^ PHYSIOLOGY_V1_CARDIAC_EXPONENT
  qFactor  <- cardiac ^ PHYSIOLOGY_Q_CARDIAC_EXPONENT
  fFactor  <- physiologyFirstPassFactor(row, physiology)
  gi       <- physiology[["gi"]]
  # A drug whose entry into the brain is limited by the blood-brain barrier
  # (morphine) keeps its ke0: delivery is not what limits its equilibration.
  ke0Factor <- if (isTRUE(as.logical(row$ke0_permeability_limited))) 1 else
    cardiac ^ PHYSIOLOGY_KE0_CARDIAC_EXPONENT
  scaleF <- function(f) if (is.null(f)) NULL else min(1, f * fFactor)
  scaleKa <- function(ka) if (is.null(ka)) NULL else ka * gi

  for (event in names(X$PK))
  {
    s <- X$PK[[event]]
    s$v1  <- s$v1  * v1Factor
    s$cl1 <- s$cl1 * clFactor
    if (!is.null(s$cl2)) s$cl2 <- s$cl2 * qFactor
    if (!is.null(s$cl3)) s$cl3 <- s$cl3 * qFactor
    s$ka_PO  <- scaleKa(s$ka_PO)
    s$ka_PO2 <- scaleKa(s$ka_PO2)
    # A default oral bioavailability of 1 (none given) carries no first pass
    # to change, by the table's own oral_first_pass column.
    if (!is.null(s$ka_PO) && s$ka_PO > 0 && fFactor != 1)
    {
      f <- if (is.null(s$bioavailability_PO)) 1 else s$bioavailability_PO
      s$bioavailability_PO <- scaleF(f)
    }
    if (!is.null(ke0[[event]]) && ke0[[event]] > 0)
      s$ke0Physiology <- ke0[[event]] * ke0Factor
    X$PK[[event]] <- s
  }
  if (!is.null(X$oralFormulations))
    X$oralFormulations <- lapply(X$oralFormulations, function(a) {
      a$ka_PO <- scaleKa(a$ka_PO)
      if (fFactor != 1)
        a$bioavailability_PO <- scaleF(if (is.null(a$bioavailability_PO)) 1 else a$bioavailability_PO)
      a
    })
  if (!is.null(X$transitChain$ktr)) X$transitChain$ktr <- X$transitChain$ktr * gi
  # A metabolite formed from the parent's WHOLE k10 (amiodarone to
  # desethylamiodarone): kFormation is cl1/v1, so it has to move with the
  # scaled k10 or the formation flux would no longer be what the parent
  # eliminates.  Left alone beside a scaled k10 the steady-state flux becomes
  # the dose rate x v1Factor / clFactor, so halving the liver would form the
  # metabolite at twice the rate the parent is given -- mass made from
  # nothing, which is why metaboliteScalable() admits only this structure.
  # The metabolite's OWN clearance is scaled where it has a row of its own:
  # getDrugPK() passes physiology into the recursive call that resolves it.
  if (!is.null(X[["metabolite", exact = TRUE]]))
    X$metabolite$kFormation <- X$metabolite$kFormation * clFactor / v1Factor
  applied <- list(
    clearance = clFactor,
    v1 = v1Factor,
    intercompartmental = qFactor,
    ke0 = if (length(ke0)) ke0Factor else 1,
    bioavailability = fFactor,
    ka = gi
  )
  # Held to PHYSIOLOGY_APPLIED_FACTORS, which physiologyMovedDrugs() reads: a
  # factor added here and not there would make the panel call a drug unchanged
  # that this function changed.
  stopifnot(identical(sort(names(applied)), sort(PHYSIOLOGY_APPLIED_FACTORS)))
  X$physiology <- c(list(factors = physiology), applied)
  X
}

#' The model structures the sliders do not change
#'
#' Saturable or target-mediated elimination, parallel systems, a dose-size
#' rebuild and an INR or ACT output each carry clearance outside the PK set
#' that applyPhysiology() scales, so a row for such a drug would change only
#' part of its elimination.  So does an active metabolite formed at its own
#' rate constant (\code{X$metabolite$kFormation},
#' R/metaboliteCoefficients.R), UNLESS that rate constant is the parent's
#' whole k10 (metaboliteScalable() below): otherwise the formation would stay
#' where it was while the parent's clearance moved, and a parent cleared less
#' than it forms would make mass (2026-11-17, from the chemotherapy batch:
#' doxorubicin, irinotecan, cisplatin, gemcitabine, capecitabine).  A biliary
#' store (oxaliplatinBastian) is the same, and so
#' is a hepatic compartment (esketamine, R/advanceTransitChain.R), whose flow
#' and intrinsic clearance are the elimination and are not in the PK set.
#' test-physiology.R holds the table to this.
#' @noRd
physiologyUnsupported <- function(X)
{
  !is.null(X$michaelisMenten) || !is.null(X$parallelSystems) ||
    isTRUE(X$doseDependent) || !is.null(X$inr) || !is.null(X$act) ||
    !is.null(X$dosePhase) || !is.null(X$transitChain$metabolite) ||
    !is.null(X$transitChain$hepatic) ||
    (!is.null(X[["metabolite", exact = TRUE]]) && !metaboliteScalable(X)) ||
    !is.null(X$biliaryStore)
}

#' Is this metabolite link one the sliders can carry?
#'
#' Lifted narrowly on Steven L. Shafer's word of 2026-12-17 ("Lift it
#' narrowly"), so that long-term oral amiodarone, whose whole clearance is
#' formation of desethylamiodarone, can take a physiology row.
#'
#' The condition is that formation IS the parent's whole k10: kFormation
#' equals cl1/v1 in every PK set, nothing is formed presystemically
#' (\code{firstPassFraction}) or delivered directly (\code{directFraction}),
#' and no transit compartment stands between formation and the metabolite.
#' Then applyPhysiology() can scale kFormation by clearance / v1 and the
#' formation flux still equals exactly what the parent eliminates, whatever
#' the row's renal and hepatic shares are -- no assumption about WHICH route
#' forms the metabolite is needed, because every route does.
#'
#' A partial fraction metabolised (\code{fm * cl1 / v1}: bupropion,
#' clopidogrel, gemcitabine, the paediatric doxorubicins) stays refused, and
#' deliberately: there the blended clearance factor need not be the factor of
#' the route that forms the metabolite, so scaling formation by it would move
#' formation with renal function the parent's other route carries.  A transit
#' compartment (lidocaine to MEGX, ropivacaine to PPX, losartan) conserves
#' mass and is PROBABLY safe too, but admitting it would change what the
#' local anaesthetics' rows say without any evidence being added, so it waits
#' until a drug needs it.
#'
#' Nothing this admits changes behaviour by itself: a drug is scaled only
#' when it ALSO has a row in inst/extdata/physiologyParameters.csv, and of
#' the models this newly admits (amiodarone, aripiprazole, capecitabine,
#' cisplatin, doxorubicin and its chosen doxorubicinJoerger, fluoxetine,
#' irinotecan, oseltamivir, pethidine, risperidone, tenofovirAlafenamide)
#' only amiodarone has one.
#'
#' CAUTION for whoever gives one of the others a row: the answer is about the
#' model as built for THAT patient, not about the drug.  cisplatin's
#' kFormation is the unbound k10 times a pregnancy term, so it is the whole
#' k10 for everyone except a pregnant patient, where this returns FALSE and
#' getDrugPK() would stop on a row it accepted for everyone else.  A row for
#' such a model needs the term carried in the formation as well, or the row
#' withheld.
#' @param X a drug model's return
#' @returns TRUE when the link is the parent's whole k10
#' @noRd
metaboliteScalable <- function(X)
{
  m <- X[["metabolite", exact = TRUE]]
  if (is.null(m)) return(FALSE)
  kf <- m[["kFormation", exact = TRUE]]
  if (!is_valid_number(kf) || kf <= 0) return(FALSE)
  for (field in c("firstPassFraction", "directFraction", "kTransit"))
  {
    v <- m[[field, exact = TRUE]]
    if (!is.null(v) && !isTRUE(v == 0)) return(FALSE)
  }
  # Every set, because kFormation is one number: a model whose sets differ in
  # k10 cannot have formation equal to all of them
  all(vapply(X$PK, function(s)
    isTRUE(all.equal(kf, s$cl1 / s$v1, tolerance = 1e-10)), logical(1)))
}

#' Which dosed drugs the physiology sliders do not change
#'
#' @param drugs drug names
#' @returns the names, among \code{drugs}, that have no applied row
#' @noRd
physiologyUnaffected <- function(drugs)
{
  setdiff(unique(drugs), physiologyDrugs())
}

# ---- The sidebar panel -------------------------------------------------------

#' Input id of a physiology slider
#' @noRd
physiologyInputId <- function(factor) paste0("physiology_", factor)

#' Slider step, in log10 units (about 2.3% per step)
#'
#' NOT A DEFECT (Shafer's decision of 2026-11-19, after ChatGPT's review of
#' PR #796, finding 8): a step on the log scale lands on 10^(k/100), so the
#' slider shows a rounded multiple (x0.50) while the factor applied is the
#' step's exact value (0.5012 = 10^-0.30), which a physiology event records
#' too; plasma at the propofol benchmark reads 6.535 against exact 0.5's
#' 6.550.  The difference is invisible in use and the slider is left alone:
#' an audit should not report the label and the factor differing slightly.
#' @noRd
PHYSIOLOGY_SLIDER_STEP <- 0.01

#' The Physiology panel of the sidebar
#'
#' Each slider holds log10 of its factor, -1 to 1, so that it moves on a log
#' scale; app.js shows the factor itself (formatPhysiologySlider()).
#' @noRd
physiologyPanel <- function()
{
  tips <- c(
    liver = paste(
      "Hepatic metabolic capacity (intrinsic clearance), as a multiple of",
      "normal. Changes the clearance of capacity-limited drugs (low hepatic",
      "extraction ratio) nearly in proportion, and flow-limited drugs (high",
      "extraction ratio) hardly at all."),
    renal = paste(
      "Renal function, as a multiple of normal. Changes only the renal share",
      "of each drug's clearance: excretion of unchanged drug in proportion,",
      "and renal metabolism (propofol) by the same flow-limited rule as the",
      "liver."),
    cardiac = paste(
      "Cardiac output, as a multiple of normal. Liver and kidney blood flow",
      "are taken as fixed shares of it, so the clearance of flow-limited",
      "drugs follows it.",
      "It also scales the intercompartmental clearances and the central",
      "volume (a low output gives higher early concentrations), and slows",
      "equilibration with the brain (ke0) a little, as brain blood flow",
      "follows cardiac output only partly.",
      "For the inhaled anesthetics it sets the blood flow through the lungs",
      "and the tissues, the brain and heart keeping most of theirs, so a low",
      "output makes the end-tidal and brain concentrations rise faster."),
    gi = paste(
      "Gastrointestinal absorption rate (oral ka), as a multiple of normal.",
      "The drug arrives faster or slower; the amount absorbed is unchanged.")
  )
  sliders <- lapply(PHYSIOLOGY_FACTORS, function(f)
    fieldHelp(
      sliderInput(
        inputId = physiologyInputId(f),
        label = PHYSIOLOGY_LABELS[[f]],
        min = log10(PHYSIOLOGY_MIN),
        max = log10(PHYSIOLOGY_MAX),
        value = 0,
        step = PHYSIOLOGY_SLIDER_STEP,
        ticks = FALSE
      ) |> htmltools::tagAppendAttributes(class = "physiology-slider"),
      tips[[f]],
      placement = "right"
    )
  )
  # The ventilated patient's controls (Steven L. Shafer, 2026-11-30: "the
  # shunt slider should appear as soon as ventilation starts. Ventilation
  # will be a flag that we are talking about a patient undergoing
  # anesthesia"): shown with a ventilation row, an anesthetic or not, and
  # without the statement's button, which stays for the sliders that change
  # the intravenous drugs.  Until then altitude, the tube, the shunt and the
  # haemoglobin needed a potent agent in the table, though they shape the
  # oxygen and carbon dioxide of every ventilated run.
  ventilated <- relevantField(
    "ventilation",
    tags$p(class = "small text-muted",
           "The ventilated patient: these settings act on the oxygen, the",
           "carbon dioxide and the inhaled anesthetics."),
    fieldHelp(
      sliderInput(
        inputId = "physiology_altitude",
        label = "Altitude (m)",
        min = ALTITUDE_MIN,
        max = ALTITUDE_MAX,
        value = ALTITUDE_DEFAULT,
        step = ALTITUDE_STEP,
        ticks = FALSE
      ),
      paste("Height above sea level, which sets the barometric pressure",
            "(West 1996: 760 Torr at sea level, 324 Torr at 7000 m). It acts",
            "on the gases only: the oxygen breathed falls with the pressure.",
            "The anesthetics' potency follows partial",
            "pressure, so MAC and the plotted tensions, in % of a sea-level",
            "atmosphere, mean the same at every altitude. Room air and",
            "nitrous oxide from a flowmeter fall with the pressure; a",
            "sevoflurane or isoflurane vaporizer keeps its dial's partial",
            "pressure, the desflurane vaporizer its volume percent, which is",
            "a lower partial pressure. It does not change cardiac output or",
            "ventilation, which have their own controls."),
      placement = "right"
    ),
    fieldHelp(
      checkboxInput("endobronchialIntubation", "Endobronchial intubation",
                    value = FALSE),
      paste("The tube in one main bronchus: that lung takes all the",
            "ventilation, and the other, unventilated, is still perfused, so",
            "up to half the cardiac output passes it and takes up no agent",
            "(Eger and Shafer's chapter on inhaled anesthetic kinetics).",
            "End-tidal reads higher than arterial, and the brain rises more",
            "slowly, most for the poorly soluble agents (nitrous oxide,",
            "desflurane). Arterial oxygen falls: the shunted blood carries no",
            "oxygen from the lungs, and more inspired oxygen hardly helps.",
            "The Shunt fraction slider sets how much blood passes the",
            "unventilated lung."),
      placement = "right"
    ),
    # The one shunt slider (R/endobronchial.R; Shafer, 2026-11-27): 10% under
    # anesthesia, 50% with the tube, for every gas.  The haemoglobin sets how
    # far a shunt desaturates the arterial blood (R/arterialOxygen.R)
    fieldHelp(
      sliderInput(
        inputId = "physiology_shunt",
        label = "Shunt fraction (%)",
        min = 0,
        max = 100 * ENDOBRONCHIAL_SHUNT_FRACTION,
        value = 100 * GAS_SHUNT_ANESTHESIA,
        step = ENDOBRONCHIAL_SHUNT_STEP_PERCENT,
        ticks = FALSE
      ),
      paste("The share of cardiac output that passes no ventilated alveoli",
            "and reaches the arteries as mixed venous blood, for oxygen and",
            "for every anesthetic. It starts at 10%, the shunt under",
            "anesthesia in a ventilated patient with normal lungs, and moves",
            "to 50% when Endobronchial intubation is ticked, the most it can",
            "be; lowering it from there stands in for hypoxic pulmonary",
            "vasoconstriction. Awake with healthy lungs it is about 3%;",
            "measured on oxygen it was 7.4% in emphysema, 8.3% in diffuse",
            "pulmonary fibrosis and 9.1% in marked obesity (Said and",
            "Banerjee 1963)."),
      placement = "right"
    ),
    fieldHelp(
      sliderInput(
        inputId = "physiology_haemoglobin",
        label = "Haemoglobin (g/dL)",
        min = HAEMOGLOBIN_MIN,
        max = HAEMOGLOBIN_MAX,
        value = ARTERIAL_OXYGEN_HAEMOGLOBIN,
        step = HAEMOGLOBIN_STEP,
        ticks = FALSE
      ),
      paste("With cardiac output shunted, the oxygen the shunt fails to",
            "carry is a larger share of a smaller capacity, so an anaemic",
            "patient desaturates more: with half the output shunted, on pure",
            "oxygen the arterial saturation is about 69% at 7 g/dL and 87%",
            "at 17 g/dL. Oxygen carriage depends on the hemoglobin alone. The",
            "hematocrit enters only the volatile agents' blood solubility,",
            "which Zhou 2002 measured against hematocrit: diluted blood",
            "dissolves less, so in anemia end-tidal and the brain rise a",
            "little faster. The hematocrit is taken as three times the",
            "hemoglobin, which does not hold in microcytic or macrocytic",
            "anemia, thalassemia or spherocytosis; the effect on solubility",
            "is small either way."),
      placement = "right"
    ),
    # Metabolism and the respiratory quotient (R/gasProperties.R; Shafer,
    # 2026-11-26): oxygen consumption and carbon dioxide production
    fieldHelp(
      sliderInput(
        inputId = "physiology_metabolism",
        label = "Metabolism (multiple of normal)",
        min = GAS_METABOLISM_MIN, max = GAS_METABOLISM_MAX,
        value = GAS_METABOLISM_DEFAULT, step = GAS_METABOLISM_STEP
      ),
      paste("Oxygen consumption as a multiple of normal: 245 mL/min at",
            "70 kg, and in proportion to the cardiac output at other sizes.",
            "Body temperature acts on it as well: it falls 6.9% per degree",
            "(a Q10 of 2.0, Tveita and Sieck 2022), to 71% of normal at",
            "32 \u00b0C, which is why patients are cooled for cardiac and",
            "brain surgery. Carbon dioxide production follows through the",
            "respiratory quotient. Lower consumption leaves more oxygen in",
            "the alveoli and the arterial blood."),
      placement = "right"
    ),
    fieldHelp(
      sliderInput(
        inputId = "physiology_rq",
        label = "Respiratory quotient",
        min = GAS_RQ_MIN, max = GAS_RQ_MAX,
        value = GAS_RESPIRATORY_QUOTIENT, step = GAS_RQ_STEP
      ),
      paste("Carbon dioxide produced per oxygen consumed. It follows the",
            "fuel being oxidized: about 0.7 for fat, 0.8 for a mixed diet,",
            "1.0 for carbohydrate. Fasting lowers it, as does a propofol",
            "infusion, whose lipid emulsion is fat; a dextrose infusion",
            "raises it. It does not depend on body habitus."),
      placement = "right"
    ),
    # Plasma bicarbonate (R/gasCarbonDioxide.R; Shafer, 2026-11-27): an input
    # and nothing else
    fieldHelp(
      sliderInput(
        inputId = "physiology_bicarbonate",
        label = "Bicarbonate (mEq/L)",
        min = GAS_BICARBONATE_MIN, max = GAS_BICARBONATE_MAX,
        value = GAS_BICARBONATE_DEFAULT, step = GAS_BICARBONATE_STEP
      ),
      paste("Plasma bicarbonate. The arterial pH is computed from it and the",
            "arterial carbon dioxide (Henderson-Hasselbalch), and the pH",
            "shifts the oxygen dissociation curve. It is an input only: it",
            "does not follow the carbon dioxide, the temperature or any",
            "drug."),
      placement = "right"
    ),
    # Dead space (gasDeadSpace(); Shafer, 2026-12-07, after Richard Epstein's
    # review)
    fieldHelp(
      sliderInput(
        inputId = "physiology_deadspace",
        label = "Dead space (% of each breath)",
        min = 100 * GAS_DEAD_SPACE_MIN, max = 100 * GAS_DEAD_SPACE_MAX,
        value = 100 * GAS_DEAD_SPACE_FRACTION, step = 100 * GAS_DEAD_SPACE_STEP
      ),
      paste("The share of each breath that exchanges no gas, 30% normally.",
            "Above 30% the excess is alveolar dead space, lungs ventilated and",
            "not perfused, as in Trendelenburg or reverse Trendelenburg, a",
            "pulmonary embolism or a low cardiac output: the alveolar",
            "ventilation falls, so the arterial carbon dioxide rises and the",
            "agent washes in and out more slowly, and the end-tidal carbon",
            "dioxide falls further below the arterial. Below 30% the",
            "anatomical dead space is less."),
      placement = "right"
    ),
    fieldHelp(
      selectInput(
        inputId = "physiology_ie",
        label = "I:E ratio",
        choices = stats::setNames(unname(GAS_IE_RATIOS), names(GAS_IE_RATIOS)),
        selected = GAS_IE_DEFAULT
      ),
      paste("Inspiration to expiration, for the whole run. The fresh gas that",
            "enters the circuit during inspiration goes to the patient with",
            "the ventilator's breath, so the ventilation delivered is the",
            "ventilation set plus the inspiratory share of the fresh gas",
            "flow: a third of it at 1:2, half at 1:1, a fifth at 1:4. At high",
            "fresh gas flows that is a good deal more ventilation than was",
            "set."),
      placement = "right"
    )
  )
  bslib::accordion_panel(
    "Physiology",
    value = "physiology",
    icon = icon("heart-pulse"),
    ventilated,
    physiologyIntro(),
    tags$div(
    id = "physiology-controls",
    style = "display: none;",
    tags$p(class = "small text-muted",
           "What if? Each slider is a multiple of normal function, from a",
           "tenth to ten times, on a log scale."),
    sliders,
    fieldHelp(
      sliderInput(
        inputId = "physiology_temperature",
        label = "Body temperature (\u00b0C)",
        min = PHYSIOLOGY_TEMPERATURE_MIN,
        max = PHYSIOLOGY_TEMPERATURE_MAX,
        value = PHYSIOLOGY_TEMPERATURE_DEFAULT,
        step = PHYSIOLOGY_TEMPERATURE_STEP,
        ticks = FALSE
      ),
      paste("Core temperature. It lowers the elimination capacity of the",
            "intravenous drugs the sliders change, about 6.4% a degree, in the",
            "liver, the kidneys and every other route, but not blood flow.",
            "For the inhaled anesthetics, hypothermia",
            "raises their solubility in blood and tissue, which slows the rise",
            "of the end-tidal and brain concentrations, and lowers their MAC,",
            "about 4.6% a degree. It does not change",
            "cardiac output or ventilation, which have their own controls.",
            "Fever up to 38 \u00b0C extrapolates these relations, whose human",
            "measurements stop at or below 37 \u00b0C. The slider stops at 38",
            "\u00b0C because thermal stress starts around there: above it",
            "enzymatic action starts to fail, which cannot be extrapolated."),
      placement = "right"
    )
    ),
    actionLink("physiologyReset", "Reset to normal"),
    # Apply (R/physiologyApply.R; Shafer, 2026-12-04): the controls above
    # only stage a change, and Apply records them as a Physiology event at
    # the time typed here, 0 by default.  Physiology is always events.
    tags$div(
      class = "mt-2 physiology-apply",
      textInput("physiologyTime", label = timeEntryLabel(timeFormat()), value = "0"),
      actionButton("physiologyApply", "Apply", icon = icon("circle-check"),
                   class = "btn-primary"),
      tags$p(class = "small text-muted mt-1",
             "Nothing above changes the plot until Apply, which records these",
             "settings as a Physiology event at this time (0 is from the",
             "start), replacing one already at that time. Physiology is",
             "normal until the first event and steps to each event's",
             "settings at its time. The I:E ratio is applied to the whole",
             "run. Edit or delete events with the other events (double-click",
             "the Events panel).")
    ),
    uiOutput("physiologyEventsNote"),
    uiOutput("physiologyNote")
  )
}

#' What the physiology sliders are for, shown before them
#'
#' The panel opens on this statement; the sliders appear only once the user
#' has clicked through it (inst/www/app.js, `.physiology-continue`), or when
#' the session's physiology is already away from normal (a link or a
#' scenario; `physiology_show` from app_server()).  Shafer, 2026-11-17: a
#' feature of the patient a published model includes is a covariate, entered
#' in the Patient Profile; the sliders explore physiology no model describes.
#' @noRd
physiologyIntro <- function()
{
  tags$div(
    id = "physiology-intro",
    class = "small",
    tags$p(
      "Where a published model includes a feature of the patient (weight,",
      "age, sex, serum creatinine, a genotype), that feature is a covariate",
      "of the model and is entered in the",
      tags$strong("Patient Profile", .noWS = "after"), "."),
    tags$p(
      "These sliders are for something else: exploring how a change in organ",
      "function or body temperature might alter a drug's pharmacokinetics",
      "when no published model describes it. They apply fundamental",
      "relationships between physiology and pharmacokinetics (the",
      "well-stirred model of organ clearance, the renal share of clearance,",
      "the dependence of distribution on blood flow). They are a what-if,",
      "not a model fitted in patients with the condition, and they change",
      "only the drugs for which the data they need have been found."),
    tags$p(
      "Do not enter one change twice: lowering renal function after entering",
      "a raised creatinine for a drug whose model reads it counts the",
      "impairment twice, and so does lowering liver function after entering",
      "a raised Serum AST for a drug whose model reads it (epirubicin)."),
    tags$p(tags$a(href = "#", `data-help-page` = "models/physiology",
                  "More about the sliders")),
    tags$button(type = "button",
                class = "btn btn-sm btn-primary physiology-continue",
                "I understand: show the sliders")
  )
}

#' Factors from the slider inputs (log10 values)
#'
#' @param values a list of the four inputs' values, named by factor; a NULL
#'   (not yet reported) is normal
#' @noRd
physiologyFromInputs <- function(values)
{
  out <- PHYSIOLOGY_DEFAULT
  for (f in PHYSIOLOGY_FACTORS)
  {
    v <- values[[f]]
    if (is.numeric(v) && length(v) == 1 && is.finite(v))
      out[[f]] <- 10 ^ max(log10(PHYSIOLOGY_MIN), min(log10(PHYSIOLOGY_MAX), v))
  }
  # A slider at 0 is exactly normal, not 10^0 rounded.
  f <- PHYSIOLOGY_FACTORS
  out[f][abs(log10(out[f])) < PHYSIOLOGY_SLIDER_STEP / 2] <- 1
  out
}

#' The physiology sliders as rows of the email workbook's Covariates sheet
#'
#' One row per factor, as a multiple of normal; NULL (an export made without
#' them) is normal.
#' @param physiology the factors, or NULL
#' @param temperature the body temperature, C, or NULL (37)
#' @param altitude metres above sea level, or NULL (sea level)
#' @param endobronchial TRUE for an endobronchial tube
#' @param shunt its shunt fraction, or NULL (the default)
#' @returns a data frame of Covariate and Value
#' @noRd
physiologyCovariateRows <- function(physiology, temperature = NULL,
                                    altitude = NULL, endobronchial = FALSE,
                                    events = NULL, haemoglobin = NULL,
                                    shunt = NULL, ieRatio = NULL,
                                    metabolism = NULL, respiratoryQuotient = NULL,
                                    bicarbonate = NULL, deadSpace = NULL)
{
  # With physiology events after time 0 (R/physiologyEvents.R) the
  # simulation ran at normal physiology until the first event and each
  # event's settings from its time; with none, or one at time 0 alone, at the
  # settings given here, those in force from time 0 (R/physiologyApply.R)
  if (is.data.frame(events) && nrow(events) > 0)
    return(data.frame(
      Covariate = c("Physiology events",
                    sprintf("Physiology from %s min", format(events$Time)),
                    # not part of an event: one setting for the whole run
                    "I:E ratio, inhaled anesthetics"),
      Value = c(sprintf("%d; normal physiology until the first",
                        nrow(events)),
                vapply(seq_len(nrow(events)), function(i)
                  physiologyEventSummary(unlist(events[i, PHYSIOLOGY_EVENT_FIELDS])), ""),
                paste0("1:", format(ieRatioFromInput(ieRatio)))),
      stringsAsFactors = FALSE))
  p <- tryCatch(checkPhysiology(physiology), error = function(e) NULL)
  value <- if (is.null(p)) rep("unreadable", length(PHYSIOLOGY_FACTORS)) else
    ifelse(p[PHYSIOLOGY_FACTORS] == 1, "normal",
           paste0("x", trimws(formatC(p[PHYSIOLOGY_FACTORS], digits = 3, format = "fg"))))
  if (is.null(temperature) && !is.null(p)) temperature <- p[["temperature"]]
  t <- tryCatch(checkBodyTemperature(temperature), error = function(e) NULL)
  h <- tryCatch(checkAltitude(altitude), error = function(e) NULL)
  data.frame(Covariate = c(paste(PHYSIOLOGY_LABELS[PHYSIOLOGY_FACTORS],
                                 "(multiple of normal)"),
                           "Body temperature (C)",
                           "Altitude (m), inhaled anesthetics",
                           "Endobronchial intubation, inhaled anesthetics",
                           "Shunt fraction (%), inhaled anesthetics",
                           "Haemoglobin (g/dL), arterial oxygen",
                           "I:E ratio, inhaled anesthetics",
                           "Metabolism (multiple of normal), inhaled anesthetics",
                           "Respiratory quotient, inhaled anesthetics",
                           "Bicarbonate (mEq/L), arterial pH",
                           "Dead space (% of each breath), inhaled anesthetics"),
             Value = c(unname(value), if (is.null(t)) "unreadable" else format(t),
                       if (is.null(h)) "unreadable" else
                         sprintf("%s (%.0f Torr)", format(h), barometricPressure(h)),
                       if (isTRUE(endobronchial)) "yes" else "no",
                       {
                         s <- tryCatch(checkShunt(shunt, isTRUE(endobronchial)), error = function(e) NULL)
                         if (is.null(s)) "unreadable" else format(round(100 * s, 1))
                       },
                       format(haemoglobinFromInput(haemoglobin)),
                       paste0("1:", format(ieRatioFromInput(ieRatio))),
                       format(metabolismFromInput(metabolism)),
                       format(respiratoryQuotientFromInput(respiratoryQuotient)),
                       format(bicarbonateFromInput(bicarbonate)),
                       format(round(100 * (if (is.null(deadSpace)) GAS_DEAD_SPACE_FRACTION
                                           else deadSpace)))),
             stringsAsFactors = FALSE)
}

#' The body temperature from its slider: 37 C unless a readable value in range
#' @noRd
bodyTemperatureFromInput <- function(value)
{
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value))
    return(PHYSIOLOGY_TEMPERATURE_DEFAULT)
  max(PHYSIOLOGY_TEMPERATURE_MIN, min(PHYSIOLOGY_TEMPERATURE_MAX, value))
}

#' A short description of non-normal physiology ("liver x0.5, cardiac x2")
#' @noRd
physiologySummary <- function(physiology)
{
  physiology <- checkPhysiology(physiology)
  factors <- physiology[PHYSIOLOGY_FACTORS]
  changed <- factors[factors != 1]
  out <- sprintf("%s \u00D7%s", tolower(PHYSIOLOGY_LABELS[names(changed)]),
                 formatC(changed, digits = 2, format = "fg"))
  if (physiology[["temperature"]] != PHYSIOLOGY_TEMPERATURE_DEFAULT)
    out <- c(out, sprintf("%s \u00B0C", format(physiology[["temperature"]])))
  paste(out, collapse = ", ")
}

#' The drugs these settings actually move
#'
#' The Physiology panel's "Changed" line was \code{intersect(drugs,
#' physiologyDrugs())} -- row availability alone, with no check that the
#' settings in force reach the drug.  So a liver-only change listed every
#' renally cleared drug as changed while its curve stood still: measured for
#' vancomycin at liver x0.5, clearance 0.086230 -> 0.086230 (x1.0000), and 36
#' dosable drugs have \code{fraction_hepatic = 0} rows.  Devin's review of PR
#' 1382 reported it of the metabolite line, where it is the same fault:
#' oseltamivir carboxylate and tenofovir are renal-only too.
#'
#' There is nothing to estimate, because applyPhysiology() RECORDS what it
#' multiplied by: \code{X$physiology} holds the clearance, v1,
#' intercompartmental, ke0, bioavailability and ka factors it applied.  A drug
#' is moved exactly when one of them is not 1 -- not an approximation of the
#' question but the question itself.  A drug with no row has no block at all,
#' which is what keeps "no physiology data yet" meaning what it says.
#'
#' The factors, not the drawn curve (physiologyRibbons()): a factor that is
#' not 1 changed the model, and a curve can differ by less than the ribbon's
#' tolerance while the parameters did move.  The converse cannot happen -- all
#' factors 1 is the same model -- so the two never disagree about a drug the
#' panel calls changed and the plot draws unmoved.
#'
#' The OTHER direction was not quite exact until 2026-12-24, and the cause was
#' not the settings: nominalDrugs() built its comparison run at normal
#' physiology AND without the physiology events, so with any event after time 0
#' the drawn curve came from the event engine and the nominal one from the
#' closed form, and a drug this function rightly called unmoved still got a
#' hairline ribbon (vancomycin at liver x0.5 with an event at 0 and normal at
#' 60, 0.00045 of the scale against fentanyl's 0.020).  That run now keeps the
#' event structure and normalizes its settings (drugPK(normalEvents = TRUE),
#' physiologyEventsAtNormal()), so the engine path cancels and the gap is 0.
#'
#' WITH PHYSIOLOGY EVENTS the block is on no single build.  physiologyEventPK()
#' builds the drug once per state and \code{base} is the FIRST, which is always
#' normal (physiologyEventStates()), so applyPhysiology() never runs for it and
#' it records nothing: reading \code{base} alone would answer "not moved" for
#' every drug the events do move.  That is why physiologyEventPK() records
#' \code{physiologyEventFactors}, the union over the event states
#' (physiologyFactorsUnion()), and why this reads it where there is no block.
#' Devin's live-preview QA of PR 1392 (2026-12-24) found it: with liver x0.5 at
#' 0 minutes and normal at 60, fentanyl was named under "Not changed by these
#' settings" while its own curve separated from the comparison ribbon -- an
#' affirmative false statement, and worse than the overstatement this function
#' was written to end, so a drug built through the events must never be judged
#' on \code{base} alone.
#'
#' @param entries resolved drug entries (recalculatePK()), or NULL
#' @return the names of the entries these settings move; NULL when `entries`
#'   is NULL, which asks the caller's fallback for row availability
#' @noRd
physiologyMovedDrugs <- function(entries)
{
  if (is.null(entries)) return(NULL)
  moved <- vapply(entries, function(e) {
    f <- physiologyEntryFactors(e)
    # No block: no applied row, so the sliders do not reach this drug at all
    # A factor the block does not carry is 1 (an older entry, or a model with
    # no ke0): absent is "not scaled", never "moved"
    length(f) > 0 && any(is.finite(f) & f != 1)
  }, logical(1))
  names(entries)[moved]
}

#' The factors the physiology settings applied to one built drug
#'
#' @param e a resolved drug entry (recalculatePK())
#' @return the PHYSIOLOGY_APPLIED_FACTORS values as a numeric vector, from the
#'   entry's own block or, for a drug built through the physiology events,
#'   from the union physiologyEventPK() recorded over the event states;
#'   numeric(0) for a drug the settings do not reach at all
#' @noRd
physiologyEntryFactors <- function(e)
{
  # By its whole name, never `e$physiology`: with no block of its own that
  # partially matches physiologyEventFactors, physiologyEvents or
  # physiologyStepsSkipped, the last of which once handed a sentence to
  # "$factors" and stopped the plot (pkRebuildArgs(), 2026-12-03)
  p <- e[["physiology"]]
  if (is.null(p) || !is.list(p)) p <- e[["physiologyEventFactors"]]
  if (is.null(p) || !is.list(p)) return(numeric(0))
  unlist(p[PHYSIOLOGY_APPLIED_FACTORS], use.names = FALSE)
}

#' Merge what two physiology states applied to one drug
#'
#' A drug is moved by a run of physiology events when ANY state's settings move
#' it, which is also when its curve leaves the normal-physiology comparison
#' run, so the union is the answer the panel's note needs.  Per factor it keeps
#' the first value that is not 1, so the merged block reads as the state that
#' moved that parameter and a factor no state moved stays exactly 1.
#'
#' @param applied the merge so far, or NULL for none
#' @param block one build's \code{X$physiology}, or NULL where that build
#'   applied nothing (its state was normal, or the drug has no row)
#' @return the merged factors as a named list, or NULL while neither carries
#'   any
#' @noRd
physiologyFactorsUnion <- function(applied, block)
{
  if (is.null(block) || !is.list(block)) return(applied)
  f <- block[PHYSIOLOGY_APPLIED_FACTORS]
  if (is.null(applied)) return(f)
  for (n in PHYSIOLOGY_APPLIED_FACTORS)
  {
    a <- applied[[n]]
    if (is.null(a) || !is.finite(a) || a == 1) applied[[n]] <- f[[n]]
  }
  applied
}

#' The dosed drugs whose METABOLITE has a physiology row, though they have none
#'
#' A row may be written for a metabolite alone.  PR 1357's invariant runs one
#' way -- a SCALED PARENT needs its metabolite to have a row, not the reverse --
#' so a renally cleared metabolite that carries most of the exposure can take a
#' row while its parent, whose apparent clearance yields no extraction ratio,
#' takes none (docs/physiology-metabolite-rows.md, section 3).  The sliders
#' then move the metabolite's drawn curve while the parent's stands still, and
#' until 2026-12-23 the panel called the dosed drug "not changed (no physiology
#' data yet)", which told the clinician the sliders did nothing for a drug
#' whose drawn metabolite was moving.  Four pairs do this, two of them since
#' long before the metabolite-only rows: codeine's morphine (clearance x0.78 at
#' liver x0.5) and hydrocodone's hydromorphone (x0.71), and since PR 1366
#' oseltamivir's carboxylate and tenofovir alafenamide's tenofovir (each about
#' x0.50 at renal x0.5).  Steven L. Shafer, 2026-12-23, took option (b) of that
#' document's decision ("Fix the panel note"): the panel counts such a drug, on
#' a line of its own that names the metabolite, rather than under "Changed",
#' which would send the clinician to a parent panel that does not move.
#'
#' Read from METABOLITE_FORMATION_BASIS (R/metaboliteCoefficients.R), which
#' holds one row per parent and which test-metabolite-consistency.R holds every
#' declared parent to, so a new parent joins by itself.  It is the parent's own
#' row that is absent here: a parent WITH a row is already under "Changed", and
#' PR 1357's invariant means its metabolite has a row too.
#'
#' `held` is what keeps the line honest with physiology EVENTS.  A metabolite
#' with no dose of its own is drawn as what its parents formed, and with any
#' event after time 0 the event engine cannot switch a metabolite-forming
#' parent (physiologyEventsBlocked()), so recalculatePK() holds that parent at
#' normal physiology throughout and resolves the metabolite without the events
#' (resolve(drugs, target, events = NULL)).  The metabolite's own PK set is
#' then built at the settings in force, so its cl1 moves -- but the curve the
#' plot draws comes from the parent's run, so it does not: measured for a
#' codeine dose with liver x0.5 at time 0 and a return to normal at 60 min,
#' morphine's cl1 reads 1.02134 (x0.78) while its drawn curve is identical to
#' normal physiology to the last digit.  Reading the cl1 would therefore claim
#' a change the panel's own events note denies in the next paragraph (Devin's
#' review of PR 1382, whose example reproduced although its mechanism named
#' physiologyEventPK() rather than the parent's run).  The metabolite entry's
#' `physiologyStepsSkipped` is the exact signal: measured over both pairs, it
#' is set when and only when the drawn curve does not move.
#'
#' @param drugs the dosed drugs, the gases already removed
#' @param held the drugs the event engine holds at normal physiology
#'   (`physiologyStepsSkipped`); a pair whose METABOLITE is held is dropped,
#'   its curve being what a parent held at normal formed
#' @param moved the drugs these settings move (physiologyMovedDrugs()), or
#'   NULL to ask only whether the metabolite has a row: a renal-only
#'   metabolite under a liver-only change has a row its curve never feels,
#'   so the line would name a parent whose metabolite stood still
#' @return the metabolites' names, named by their parents, in the order the
#'   drugs were dosed; empty if none
#' @noRd
physiologyMetaboliteRows <- function(drugs, held = character(0), moved = NULL)
{
  applied <- physiologyDrugs()
  pairs <- METABOLITE_FORMATION_BASIS
  keep <- pairs$parent %in% setdiff(drugs, applied) & pairs$metabolite %in% applied &
    !(pairs$metabolite %in% held) &
    (is.null(moved) | pairs$metabolite %in% moved)
  out <- stats::setNames(pairs$metabolite[keep], pairs$parent[keep])
  # In the dose table's order, as the "Changed" line is, not the map's
  out[order(match(names(out), drugs))]
}

#' What the Physiology panel says under its sliders
#'
#' @param physiology the factors
#' @param drugs the dosed drugs
#' @param altitude,endobronchial the inhaled agents' own two controls
#'   (R/altitude.R, R/endobronchial.R), which the note left out: with only
#'   they moved it said nothing, and otherwise it said the agents respond to
#'   cardiac output and temperature only (Carbon's second repository audit,
#'   2026-11-19, A2-F24)
#' @param gasSettings whether another of the inhaled agents' own settings is
#'   off normal: the shunt, the haemoglobin, the metabolism or the respiratory
#'   quotient, each of which moves their curves.  With only one of those
#'   moved beside liver function the note still said the agents respond to
#'   the four older controls only (Devin's review of PR 1039, 2026-11-28)
#' @param metaboliteHeld the drugs the event engine holds at normal
#'   physiology (`physiologyStepsSkipped`): a pair whose metabolite is
#'   among them is left off the metabolite line, the events note saying
#'   why it did not change (physiologyMetaboliteRows())
#' @noRd
physiologyNote <- function(physiology, drugs,
                           temperature = NULL, skipped = character(0),
                           altitude = ALTITUDE_DEFAULT, endobronchial = FALSE,
                           gasSettings = FALSE,
                           # Appended last, so a positional call keeps its
                           # bindings (the repository's convention)
                           metaboliteHeld = character(0),
                           moved = NULL)
{
  physiology <- checkPhysiology(physiology)
  if (!is.null(temperature)) physiology[["temperature"]] <- checkBodyTemperature(temperature)
  cold <- physiology[["temperature"]] != PHYSIOLOGY_TEMPERATURE_DEFAULT
  gasOnly <- !isTRUE(altitude == ALTITUDE_DEFAULT) || isTRUE(endobronchial) ||
    isTRUE(gasSettings)
  if ((physiologyIsNormal(physiology) && !gasOnly) || length(drugs) == 0) return(NULL)
  drugs <- unique(drugs)
  # The carrier gases and the ventilation are settings, not drugs.  The agents
  # respond to cardiac output (gasBodyPhysiology()) and to body temperature
  # (gasPropertiesAt()); the intravenous drugs with a physiology row to the
  # four sliders and to body temperature (physiologyTemperatureFactor()).
  gasAgents <- intersect(drugs, physiologyGasAgents())
  drugs <- drugs[!isGasDrug(drugs)]
  cardiacMoved <- physiology[["cardiac"]] != 1
  gasMoved <- cardiacMoved || cold || gasOnly
  # A drug with an applied row HAS physiology data, whether or not the
  # settings in force reach it; that is what the no-data warning is about.
  withRow <- if (physiologyIsNormal(physiology)) character(0) else
    intersect(drugs, physiologyDrugs())
  # ...and `moved` is the subset these settings actually change, read off the
  # factors applyPhysiology() recorded (physiologyMovedDrugs()).  Given NULL,
  # the caller is not telling, and row availability stands in for it, which is
  # what every caller before 2026-12-24 got.
  moveable <- if (is.null(moved)) withRow else intersect(withRow, moved)
  changed <- c(moveable, gasAgents[rep(gasMoved, length(gasAgents))])
  # A dosed drug the sliders reach only through its metabolite's row
  # (physiologyMetaboliteRows()) is not "no physiology data yet".  A pair the
  # event engine holds at normal physiology is dropped from the LINE but still
  # kept out of the no-data list: its metabolite's row exists and the sliders
  # do reach it, so what the clinician needs to read is the events note's
  # "not changed by the events", not "no physiology data yet".
  pairs <- if (physiologyIsNormal(physiology)) character(0) else
    physiologyMetaboliteRows(drugs)
  # The metabolite line takes the same test as "Changed": a pair whose
  # metabolite these settings do not move (oseltamivir's carboxylate under a
  # liver-only change) is left off it, and lands beside the parents whose own
  # row the settings do not reach.
  viaMetabolite <- if (physiologyIsNormal(physiology)) character(0) else
    physiologyMetaboliteRows(drugs, held = metaboliteHeld, moved = moved)
  noData <- if (physiologyIsNormal(physiology)) character(0) else
    setdiff(drugs, c(physiologyDrugs(), names(pairs)))
  # A drug whose model, chosen for this patient, the sliders cannot scale
  # (getDrugPK()'s slidersSkipped).  Judged against having a ROW, not against
  # `changed`: such a model is built at every state alike, so it records no
  # factor that differs and would otherwise fall out of both lines.
  skipped <- intersect(skipped, withRow)
  changed <- setdiff(changed, skipped)
  # Has a row, and these settings do not reach it: neither changed nor
  # lacking data.  A pair whose metabolite is unmoved joins it, named for the
  # parent the clinician dosed.
  # `pairs` is keyed by PARENT and metaboliteHeld names METABOLITES, so a held
  # pair is excluded by its parent: subtracting the metabolite's name left the
  # parent here, under a heading that blames the settings for what the events
  # did (the PR 1382 review's own test caught it).
  heldPairs <- names(pairs)[pairs %in% metaboliteHeld]
  unmoved <- setdiff(c(withRow, names(pairs)),
                     c(changed, skipped, names(viaMetabolite), heldPairs))
  tags$div(
    class = "small physiology-note",
    if (length(changed))
      tags$p(tags$strong("Changed: "), paste(changed, collapse = ", ")),
    if (length(viaMetabolite))
      tags$p(tags$strong("Changed through its metabolite: "),
             paste(sprintf("%s (%s)", names(viaMetabolite), viaMetabolite),
                   collapse = ", ")),
    if (length(skipped))
      tags$p(class = "text-warning",
             tags$strong("Not changed for this patient "),
             "(the model chosen for this patient's age or size carries ",
             "elimination the sliders cannot scale): ",
             paste(skipped, collapse = ", ")),
    if (length(unmoved))
      tags$p(class = "text-muted",
             tags$strong("Not changed by these settings: "),
             paste(unmoved, collapse = ", ")),
    if (length(noData))
      tags$p(class = "text-warning",
             tags$strong("Not changed (no physiology data yet): "),
             paste(noData, collapse = ", ")),
    if (length(gasAgents) && !gasMoved)
      tags$p(class = "text-muted",
             tags$strong("Inhaled agents "), "(", paste(gasAgents, collapse = ", "),
             paste(") respond only to cardiac output, body temperature and their",
                   "own settings: altitude, endobronchial intubation, shunt,",
                   "haemoglobin, metabolism, the respiratory quotient and the I:E ratio."))
  )
}

#' The generated help block `physiology-table`: every row of the physiology
#' table, applied first, with its sources.
#' @noRd
helpPhysiologyTableMarkdown <- function()
{
  tab <- physiologyTable()
  applied <- tab$verification %in% PHYSIOLOGY_APPLIED_VERIFICATION
  tab <- tab[order(!applied, tab$drug), ]
  # Two significant figures: Steven L. Shafer, 2026-12-24, "Two significant
  # figures are fine", asked whether the table should carry four so that
  # caffeine's renal and hepatic shares sum to 1 exactly on the page.  They
  # do not, and are not meant to: the stored value is what the sliders use
  # (physiologyClearanceFactor()), and this column is documentation of what
  # a source reported.  Each row shows both shares, so a reader who adds
  # them can see that one has been rounded.  The one cell to know about is
  # alfentanil, whose 0.997 hepatic share prints as a bare 1, the same as
  # the eleven rows whose share is a whole 1: its renal 0.003 is in the
  # next column along, which is what says it was rounded.
  num <- function(x) ifelse(is.na(x), "\u2014", formatC(x, digits = 2, format = "fg"))
  cell <- function(x) gsub("|", "\\|", ifelse(is.na(x), "", x), fixed = TRUE)
  # The rest: Steven L. Shafer, 2026-12-25, "Add the remainder column to the
  # help table".  It is the share no organ slider changes, the third term of
  # physiologyClearanceFactor(): fr * renal + fh * hepatic + (1 - fr - fh) *
  # cold.  COMPUTED from the two stored shares and never stored, so it cannot
  # disagree with them -- a stored fraction_other could, and would then have to
  # be held to 1 - fr - fh by a test, which is the same arithmetic written
  # twice.  Until this column a reader had to subtract to see it, so
  # remifentanil, whose clearance is wholly in it, read as two zeros.
  # The name is the page's own: "split into a renal share, a hepatic share, and
  # the rest".  Deliberately NOT "extrahepatic", which is false for
  # piperacillin (biliary excretion the label does not quantify), and was for
  # mannitol while its row held the label's three-hour urinary recovery, 0.8,
  # the remainder leaving in the urine later (1 since 2026-12-26).
  # Rounded before formatting because the two shares are binary fractions:
  # alfentanil's 1 - 0.003 - 0.997 is -1.1e-16, which would print as a
  # bewildering "-1.1e-16" rather than 0.  A remainder that is genuinely
  # negative cannot reach here -- test-physiology.R holds fr + fh to at most
  # 1 -- so this rounds noise away and hides nothing.
  rest <- round(1 - tab$fraction_renal - tab$fraction_hepatic, 10)
  # A source a row does not have is left out, not printed.  cell() turns NA
  # into "", but it ran on the ALREADY-PASTED string, and paste() stringifies
  # NA first, so 42 of the 103 rows ended their Sources cell with a literal
  # "; NA" -- every row with no extraction ratio, which is every row whose
  # hepatic share is 0.  Found while adding the column above, in this same
  # sprintf (Shafer was not asked about it: it is a defect, not a choice).
  sources <- vapply(seq_len(nrow(tab)), function(i) {
    parts <- c(tab$source_renal[i], tab$source_hepatic[i], tab$source_extraction[i])
    paste(parts[!is.na(parts) & nzchar(parts)], collapse = "; ")
  }, character(1))
  rows <- sprintf(
    "| [%s](help:drugs/%s) | %s | %s | %s | %s | %s | %s | %s |",
    tab$drug, tab$drug, num(tab$fraction_renal), num(tab$fraction_hepatic),
    num(rest), num(tab$extraction_ratio),
    ifelse(tab$verification %in% PHYSIOLOGY_APPLIED_VERIFICATION, "yes", "not yet"),
    cell(sources), cell(tab$notes)
  )
  paste(c(
    paste("| Drug | Renal share | Hepatic share | The rest |",
          "Extraction ratio | Applied | Sources | Notes |"),
    "|---|---|---|---|---|---|---|---|",
    rows
  ), collapse = "\n")
}

# ---- The ke0 rationale: a brain fed by a fixed arterial curve -----------------
#
# For the help page (generated blocks physiology-ke0-figure,
# physiology-ke0-table, physiology-propofol-table).  The brain is one
# well-stirred tissue fed by arterial blood (Renkin-Crone):
#   V dCb/dt = Q E (Ca - Cb/lambda),  E = 1 - exp(-PS/Q),  Ce = Cb/lambda,
# which is the ke0 equation dCe/dt = ke0 (Ca - Ce) with
# ke0 = Q E / (V lambda).  Holding Ca(t) fixed and lowering Q shows how the
# effect site slows when less drug is delivered each minute.

#' Brain volume (L) and normal brain blood flow (L/min) for the illustration
#' @noRd
PHYSIOLOGY_BRAIN_VOLUME <- 1.4
PHYSIOLOGY_BRAIN_FLOW <- 0.75

#' The illustrative drugs: ke0 at normal flow (/min) and PS (L/min)
#' @noRd
physiologyKe0Drugs <- function()
{
  d <- data.frame(
    drug = c("Fast, flow-limited (ke0 0.5/min)",
             "Slow, flow-limited, highly soluble (ke0 0.05/min)",
             "Slow, permeability-limited, polar (ke0 0.05/min)"),
    ke0 = c(0.5, 0.05, 0.05),
    PS  = c(50, 50, 0.05),
    stringsAsFactors = FALSE)
  E0 <- 1 - exp(-d$PS / PHYSIOLOGY_BRAIN_FLOW)
  d$lambda <- PHYSIOLOGY_BRAIN_FLOW * E0 / (PHYSIOLOGY_BRAIN_VOLUME * d$ke0)
  d
}

#' ke0 of a well-stirred brain at a fraction of normal brain blood flow
#'
#' @param PS permeability-surface product (L/min)
#' @param lambda brain:blood partition coefficient
#' @param flow brain blood flow, fraction of normal
#' @noRd
brainKe0 <- function(PS, lambda, flow)
{
  Q <- PHYSIOLOGY_BRAIN_FLOW * flow
  Q * (1 - exp(-PS / Q)) / (PHYSIOLOGY_BRAIN_VOLUME * lambda)
}

#' The fixed arterial curve of the illustration (a bolus-like profile)
#' @noRd
physiologyArterialCurve <- function(t)
{
  s <- pmax(t - 0.5, 0)
  ifelse(t < 0.5, 0,
         10 * (0.85 * exp(-1.2 * s) + 0.15 * exp(-0.05 * s)) * (1 - exp(-6 * s)))
}

#' Effect-site concentration for an arterial curve, exact for a curve linear
#' between the times given
#' @noRd
effectSiteForArterial <- function(times, arterial, ke0)
{
  ce <- numeric(length(times))
  for (j in seq_along(times)[-1])
  {
    dt <- times[j] - times[j - 1]
    e <- exp(-ke0 * dt)
    slope <- (arterial[j] - arterial[j - 1]) / dt
    ce[j] <- ce[j - 1] * e + arterial[j - 1] * (1 - e) + slope * (dt - (1 - e) / ke0)
  }
  ce
}

#' Brain-flow fractions shown in the illustration, with their colours
#' @noRd
PHYSIOLOGY_KE0_FLOWS <- c(1, 0.7, 0.5, 0.3)
PHYSIOLOGY_KE0_COLOURS <- c("#2c3e50", "#2980b9", "#e67e22", "#c0392b")

#' One small SVG line chart for the help page
#' @noRd
physiologySvgChart <- function(x, ys, colours, xr, yr, title, xlab, ylab, dashed = NULL)
{
  W <- 640; H <- 250; left <- 52; right <- 20; top <- 26; bottom <- 40
  sx <- function(v) left + (v - xr[1]) / diff(xr) * (W - left - right)
  sy <- function(v) H - bottom - (pmin(pmax(v, yr[1]), yr[2]) - yr[1]) / diff(yr) * (H - top - bottom)
  f <- function(v) sprintf("%.1f", v)
  path <- function(y) paste0("M", paste(f(sx(x)), f(sy(y)), sep = ",", collapse = " L"))
  xTicks <- pretty(xr); xTicks <- xTicks[xTicks >= xr[1] & xTicks <= xr[2]]
  yTicks <- pretty(yr, n = 4); yTicks <- yTicks[yTicks >= yr[1] & yTicks <= yr[2]]
  c(
    sprintf('<svg viewBox="0 0 %d %d" role="img" aria-label="%s" font-size="12" font-family="inherit" style="width:100%%;max-width:640px;height:auto">',
            W, H, title),
    sprintf('<text x="%s" y="16" font-weight="bold">%s</text>', f(left), title),
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#e3e8ec"/>',
            f(sx(xr[1])), f(sy(yTicks)), f(sx(xr[2])), f(sy(yTicks))),
    sprintf('<text x="%s" y="%s" text-anchor="end" dominant-baseline="middle">%s</text>',
            f(sx(xr[1]) - 6), f(sy(yTicks)), format(yTicks)),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%s</text>',
            f(sx(xTicks)), f(sy(yr[1]) + 16), format(xTicks)),
    if (!is.null(dashed))
      sprintf('<path d="%s" fill="none" stroke="#95a5a6" stroke-width="1.5" stroke-dasharray="5,4"/>', path(dashed)),
    vapply(seq_along(ys), function(i)
      sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="2.2"/>', path(ys[[i]]), colours[i]),
      character(1)),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%s</text>', f((sx(xr[1]) + sx(xr[2])) / 2), f(H - 6), xlab),
    sprintf('<text transform="translate(13,%s) rotate(-90)" text-anchor="middle">%s</text>',
            f((sy(yr[1]) + sy(yr[2])) / 2), ylab),
    "</svg>")
}

#' Generated block physiology-ke0-figure: effect-site curves for one fixed
#' arterial curve at four brain blood flows, for three kinds of drug
#' @noRd
helpPhysiologyKe0Figure <- function()
{
  d <- physiologyKe0Drugs()
  times <- seq(0, 30, by = 0.02)
  ca <- physiologyArterialCurve(times)
  keep <- times <= 20
  panels <- lapply(seq_len(nrow(d)), function(i) {
    ys <- lapply(PHYSIOLOGY_KE0_FLOWS, function(q)
      effectSiteForArterial(times, ca, brainKe0(d$PS[i], d$lambda[i], q))[keep])
    top <- if (i == 1) 6.5 else 1.5
    physiologySvgChart(times[keep], ys, PHYSIOLOGY_KE0_COLOURS, c(0, 20), c(0, top),
                       d$drug[i], "Minutes", "Effect site",
                       dashed = if (i == 1) ca[keep] else NULL)
  })
  legend <- paste(sprintf('<span style="color:%s">&#9644; brain flow &#215;%s</span>',
                          PHYSIOLOGY_KE0_COLOURS, format(PHYSIOLOGY_KE0_FLOWS)),
                  collapse = " &nbsp; ")
  paste(c('<figure class="help-figure">', unlist(panels),
          sprintf('<figcaption>%s<br>The same arterial curve (dashed, top panel; off scale in the lower two) feeds every line. Only brain blood flow changes.</figcaption>', legend),
          "</figure>"), collapse = "\n")
}

#' Generated block physiology-ke0-table: equilibration half-times by brain
#' flow, and ke0 by cardiac output through the exponent
#' @noRd
helpPhysiologyKe0Table <- function()
{
  d <- physiologyKe0Drugs()
  rows <- vapply(seq_len(nrow(d)), function(i) {
    t50 <- vapply(PHYSIOLOGY_KE0_FLOWS, function(q)
      log(2) / brainKe0(d$PS[i], d$lambda[i], q), numeric(1))
    sprintf("| %s | %s |", d$drug[i], paste(helpFormatNumber(t50), collapse = " | "))
  }, character(1))
  co <- c(1, 0.7, 0.5, 0.3, 0.1)
  paste(c(
    "Minutes for the effect site to reach half of a step in arterial concentration:",
    "",
    sprintf("| Drug | %s |", paste(sprintf("Brain flow &#215;%s", format(PHYSIOLOGY_KE0_FLOWS)), collapse = " | ")),
    paste0("|---", strrep("|---", length(PHYSIOLOGY_KE0_FLOWS)), "|"),
    rows,
    "",
    sprintf("ke0 as stanpumpR applies it, ke0 &#215; CO<sup>%s</sup>:", PHYSIOLOGY_KE0_CARDIAC_EXPONENT),
    "",
    sprintf("| Cardiac output | %s |", paste(sprintf("&#215;%s", format(co)), collapse = " | ")),
    paste0("|---", strrep("|---", length(co)), "|"),
    sprintf("| ke0, fraction of normal | %s |",
            paste(helpFormatNumber(co ^ PHYSIOLOGY_KE0_CARDIAC_EXPONENT), collapse = " | "))
  ), collapse = "\n")
}

#' Generated block physiology-propofol-table: a 2 mg/kg propofol bolus at
#' three cardiac outputs, simulated by the app's own code
#' @noRd
helpPhysiologyPropofolTable <- function()
{
  if (!is.null(.physiologyCache$propofolTable)) return(.physiologyCache$propofolTable)
  if (helpPhysiologyTablesDeferred()) return(PHYSIOLOGY_TABLES_PREPARING)
  if (is.null(physiologyRow("propofol"))) return("")
  dose <- data.frame(Drug = "propofol", Time = 0, Dose = 2, Units = "mg/kg",
                     stringsAsFactors = FALSE)
  ev <- data.frame(Time = numeric(0), Event = character(0), stringsAsFactors = FALSE)
  rows <- character(0)
  for (co in c(1, 0.5, 0.3)) {
    row <- physiologyCase(paste0("propofol|", co), function() {
      p <- c(cardiac = co)
      r <- simulateDrugsWithCovariates(dose, ev, 70, 170, 40, "male", 30, FALSE,
                                       physiology = p)$propofol$results
      e <- r[r$Site == "Effect Site", ]
      pl <- r[r$Site == "Plasma", ]
      pk <- getDrugPK("propofol", 70, 170, 40, "male", physiology = p)
      sprintf("| &#215;%s | %s | %s | %s | %s |", format(co),
              helpFormatNumber(pk$PK$default$ke0),
              helpFormatNumber(stats::approx(pl$Time, pl$Y, 1)$y),
              helpFormatNumber(max(e$Y)),
              helpFormatNumber(e$Time[which.max(e$Y)]))
    })
    if (is.null(row)) return(invisible(NULL))
    rows <- c(rows, row)
  }
  .physiologyCache$propofolTable <- paste(c(
    "| Cardiac output | ke0 (/min) | Plasma at 1 min (mcg/mL) | Peak effect site (mcg/mL) | Time of peak (min) |",
    "|---|---|---|---|---|",
    rows
  ), collapse = "\n")
}

#' The simulated tables of the Physiology help page, built once
#'
#' The four tables the page simulates with fixed inputs (about a minute
#' together, three quarters of it the gas engine) are kept for the R process
#' in .physiologyCache.  The deploy workflows build them with the help search
#' index and ship them in the same file (helpSearchIndexWrite()), and
#' helpSearchIndexShipped() puts them back as the worker starts, so the first
#' visitor to the page does not wait for them.
#' @returns the four tables, named by their key in .physiologyCache
#' @noRd
helpPhysiologyTablesBuild <- function()
{
  list(propofolTable = helpPhysiologyPropofolTable(),
       gasTable = helpPhysiologyGasTable(),
       temperatureTable = helpPhysiologyTemperatureTable(),
       altitudeTable = helpPhysiologyAltitudeTable())
}

#' Run `expr` with the Physiology page's tables deferred
#'
#' A RENDER must never build them.  Slicing them in the background only
#' helps the visitor who opened the Help tab and browsed elsewhere first:
#' "More about the sliders" opens that page in the same flush that
#' schedules the build, so the render reached the builders before a single
#' slice had run and did the whole minute itself, holding every session on
#' the worker (Devin's review of PR 1299).  The same is true of the help
#' SEARCH's own index, which renders every page's text to index it.
#'
#' Inside this, a table that is not built yet renders as a note instead,
#' and the page shows the tables when the background build lands and the
#' page is rendered again (helpServer()).  The deploy workflows and the
#' tests call the builders outside it and still build whole.
#' @noRd
withPhysiologyTablesDeferred <- function(expr)
{
  old <- .physiologyCache$defer
  .physiologyCache$defer <- TRUE
  on.exit(.physiologyCache$defer <- old, add = TRUE)
  force(expr)
}

#' Is a table that is not built to be deferred rather than built?
#' @noRd
helpPhysiologyTablesDeferred <- function() isTRUE(.physiologyCache$defer)

#' Are the Physiology page's four tables all in the cache?
#' @noRd
helpPhysiologyTablesBuilt <- function()
  all(vapply(PHYSIOLOGY_TABLE_KEYS,
             function(k) !is.null(.physiologyCache[[k]]), logical(1)))

#' Build the Physiology page's tables in slices, between the server's work
#'
#' The deploy workflows ship them beside config.yml and the worker reads them
#' as it starts (helpSearchIndexShipped()).  A host that publishes from git
#' runs neither workflow and has no such file -- Posit Connect Cloud -- so
#' without this the first visitor to the page waited about a minute behind
#' the Working cover, and so did every other session on that worker, R being
#' single-threaded.  This builds them the way the help search builds its full
#' index: a slice of work, then a gap for everything else, starting when the
#' Help tab is first opened rather than at startup, where it would compete
#' with the first user's first plot (the worker starts when they connect).
#'
#' A slice can only stop BETWEEN cases, the gas engine not being
#' interruptible, so a slice overruns by at most one case (a few seconds)
#' rather than by the 45 s the gas table takes whole.  What each case
#' finished is kept (physiologyCase()), so the next slice resumes rather
#' than starts again.
#'
#' @param onDone called with TRUE once every table is built, or on an error
#'   that stops the build (said on the log); never with FALSE
#' @param slice seconds of work a slice may start new cases within
#' @param gap seconds between slices; above 0, or later::run_now() would run
#'   the whole build in one call
#' @returns TRUE when there was nothing to do, else FALSE, invisibly
#' @noRd
helpPhysiologyTablesSlice <- function(onDone = NULL, slice = HELP_SEARCH_SLICE_SECONDS,
                                      gap = HELP_SEARCH_SLICE_GAP_SECONDS)
{
  g <- .sprglobals
  if (helpPhysiologyTablesBuilt()) {
    if (is.function(onDone)) onDone(TRUE)
    return(invisible(TRUE))
  }
  # Everyone who asked while the build was running is told when it lands,
  # as the search index tells its waiters.  A second session that opened
  # the page mid-build had its callback dropped here and kept the note
  # until something else made it render (CodeRabbit's review of PR 1299).
  if (is.function(onDone))
    g$physiologyTablesWaiting <- c(g$physiologyTablesWaiting, list(onDone))
  if (isTRUE(g$physiologyTablesBuilding)) return(invisible(FALSE))
  g$physiologyTablesBuilding <- TRUE
  finish <- function() {
    g$physiologyTablesBuilding <- FALSE
    waiting <- g$physiologyTablesWaiting
    g$physiologyTablesWaiting <- NULL
    # One session's callback must not stop another's being called
    for (f in waiting) tryCatch(f(TRUE), error = function(e) NULL)
    invisible()
  }
  step <- function() {
    # The deadline belongs to this slice alone: an error must not leave it
    # set, or every later call -- a page being rendered -- would read a
    # spent budget and build nothing.
    on.exit(.physiologyCache$deadline <- NULL, add = TRUE)
    done <- tryCatch({
      .physiologyCache$deadline <- physiologyNow() + slice
      helpPhysiologyTablesBuild()
      helpPhysiologyTablesBuilt()
    }, error = function(e) {
      message("Physiology tables: the background build stopped: ", conditionMessage(e))
      TRUE
    })
    if (isTRUE(done)) finish() else later::later(step, gap)
  }
  later::later(step, gap)
  invisible(FALSE)
}

#' Put shipped Physiology tables into the cache
#' @param tables a list as helpPhysiologyTablesBuild() returns, untrusted in
#'   shape: only its four names, each one string, are taken
#' @returns the names put back, invisibly
#' @noRd
helpPhysiologyTablesRestore <- function(tables)
{
  keys <- PHYSIOLOGY_TABLE_KEYS
  if (!is.list(tables)) return(invisible(character(0)))
  ok <- keys[vapply(keys, function(k) {
    x <- tables[[k]]
    is.character(x) && length(x) == 1 && !is.na(x)
  }, logical(1))]
  for (k in ok) assign(k, tables[[k]], envir = .physiologyCache)
  invisible(ok)
}

#' The generated help block `physiology-gas-table`: sevoflurane and nitrous
#' oxide at several cardiac outputs, end-tidal (FA/FI) and brain, simulated by
#' the gas engine itself.
#' @noRd
helpPhysiologyGasTable <- function()
{
  if (!is.null(.physiologyCache$gasTable)) return(.physiologyCache$gasTable)
  if (helpPhysiologyTablesDeferred()) return(PHYSIOLOGY_TABLES_PREPARING)
  runs <- list(
    sevoflurane = data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"),
                             Time = 0, Dose = c(2, 3, 3, 6)),
    # Nitrous oxide is a flow: 4 L/min of it in 2 L/min of oxygen.
    nitrousOxide = data.frame(Drug = c("nitrousOxide", "oxygen", "ventilation"),
                              Time = 0, Dose = c(4, 2, 6)))
  label <- c(sevoflurane = "Sevoflurane 2%", nitrousOxide = "Nitrous oxide 67%")
  inspired <- c(sevoflurane = 2, nitrousOxide = 100 * 4 / 6)
  rows <- character(0)
  for (g in names(runs)) for (co in c(0.25, 0.5, 1, 2)) {
    row <- physiologyCase(paste0("gas|", g, "|", co), function() {
      sim <- simulateGases(runs[[g]], weight = 70, age = 40, maximum = 10,
                           physiology = c(cardiac = co))
      r <- sim$results[sim$results$Drug == g, ]
      at <- function(site, t)
        stats::approx(r$Time[r$Site == site], r$Y[r$Site == site], t)$y
      sprintf("| %s | &#215;%s | %s | %s | %s | %s |",
              label[[g]], format(co),
              formatC(at("Alveolar", 2) / inspired[[g]], digits = 2, format = "f"),
              formatC(at("Alveolar", 10) / inspired[[g]], digits = 2, format = "f"),
              helpFormatNumber(at("Brain", 2)),
              helpFormatNumber(at("Brain", 10)))
    })
    if (is.null(row)) return(invisible(NULL))
    rows <- c(rows, row)
  }
  .physiologyCache$gasTable <- paste(c(
    "| Agent (inspired) | Cardiac output | FA/FI at 2 min | FA/FI at 10 min | Brain at 2 min (%) | Brain at 10 min (%) |",
    "|---|---|---|---|---|---|",
    rows
  ), collapse = "\n")
}

#' The generated help block `physiology-temperature-table`: the volatile agents
#' at several body temperatures, simulated by the gas engine itself.
#' @noRd
helpPhysiologyTemperatureTable <- function()
{
  if (!is.null(.physiologyCache$temperatureTable)) return(.physiologyCache$temperatureTable)
  if (helpPhysiologyTablesDeferred()) return(PHYSIOLOGY_TABLES_PREPARING)
  # Nitrous oxide is a flow: 4 L/min of it in 2 L/min of oxygen, 67% inspired
  agents <- c(isoflurane = 1.2, sevoflurane = 2, desflurane = 6, nitrousOxide = 100 * 4 / 6)
  label <- c(isoflurane = "Isoflurane 1.2%", sevoflurane = "Sevoflurane 2%",
             desflurane = "Desflurane 6%", nitrousOxide = "Nitrous oxide 67%")
  rows <- character(0)
  for (g in names(agents)) for (T in c(38, 37, 34, 31, 28)) {
    row <- physiologyCase(paste0("temperature|", g, "|", T), function() {
      dt <- if (g == "nitrousOxide")
        data.frame(Drug = c(g, "oxygen", "ventilation"), Time = 0, Dose = c(4, 2, 6))
      else
        data.frame(Drug = c(g, "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(agents[[g]], 3, 3, 6))
      sim <- simulateGases(dt, weight = 70, age = 40, maximum = 10, temperature = T)
      r <- sim$results
      at <- function(site, t) {
        x <- r[r$Drug == g & r$Site == site, ]
        stats::approx(x$Time, x$Y, t)$y
      }
      props <- gasPropertiesAt(T)
      mac <- macForAge(props$MAC40[props$gas == g], 40)
      sprintf("| %s | %s | %s | %s | %s | %s |",
              label[[g]], format(T),
              helpFormatNumber(props$lambda_blood[props$gas == g]),
              helpFormatNumber(mac),
              formatC(at("Alveolar", 2) / agents[[g]], digits = 2, format = "f"),
              formatC(at("Brain", 10) / mac, digits = 2, format = "f"))
    })
    if (is.null(row)) return(invisible(NULL))
    rows <- c(rows, row)
  }
  .physiologyCache$temperatureTable <- paste(c(
    "| Agent (inspired) | Temperature (\u00b0C) | Blood:gas | MAC (%) | FA/FI at 2 min | Brain at 10 min (MAC) |",
    "|---|---|---|---|---|---|",
    rows
  ), collapse = "\n")
}
