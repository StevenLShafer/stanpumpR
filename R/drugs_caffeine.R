# -----------------------------------------------------------------------------
# Caffeine at every age: Lammers 2017's disposition, matured by age
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in liters, clearances in L/min; amounts in
# mg of caffeine base, so the plotted concentration is mg/L (mcg/mL).
#
# Drafted by Claude Code, 2026-12-06, at the request of Steven L. Shafer ("Add
# oral and iv caffeine if not already there").  The library held only
# caffeineNeonatal (Lee 2002: intravenous caffeine citrate in preterm
# neonates).  This file adds caffeine for adults, by vein and by mouth: one
# systemic disposition for both routes, from a joint intravenous and oral
# fit, with the oral absorption rate from a second study.  Every number below
# was read on the PDF of its source.
#
# ONE DISPOSITION FOR EVERY ROUTE
# ===============================
# Steven L. Shafer, 2026-12-06: "the systemic disposition is preserved unless
# it causes large distortion of non intravenous routes" (AGENTS.md).  The
# first version of this file ran each route on its own fit, Csajka 2005 by
# mouth and Lammers 2017 by vein, as meloxicam's oral fit and ANJESO fit run;
# under that rule both routes now take Lammers' disposition, measured with
# intravenous data, and the oral route adds only an absorption rate and the
# bioavailability.  How far that moves the oral curve is measured below
# (THE ORAL ROUTE), and it is not judged large.
#
# THE DISPOSITION AND F (Lammers 2017)
# ====================================
# Lammers LA, Achterbergh R, van Schaik RHN, Romijn JA, Mathot RAA.  Effect
# of short-term fasting on systemic cytochrome P450-mediated drug metabolism
# in healthy subjects: a randomized, controlled, crossover study using a
# cocktail approach.  Clin Pharmacokinet 2017;56:1231-1244
# (doi 10.1007/s40262-017-0515-7; PMID_28229374.pdf in the archive, the
# source of the library's metoprolol; Table 3, printed p. 1237, read on the
# page image, the text layer scrambling it).  Twelve healthy white men
# (Table 1: median 23 years, 19-33; 186 cm; 80 kg, 68-103), nonsmokers, no
# caffeine for a day before, given caffeine 50 mg intravenously and 100 mg by
# mouth as part of a five-drug probe cocktail, after an overnight fast and
# after 36 hours of fasting; LC-MS/MS plasma (limit 50 ng/mL), sampled 2,
# 11.5, 15, 29, 41.5, 60, 90 ... minutes and to 9 hours after the
# intravenous dose, and 1 to 10 hours after the oral.  NONMEM, oral and
# intravenous fitted together; one, two and three compartments were tried
# and caffeine took one, so even with a sample at 2 minutes no distribution
# phase could be told apart.  Table 3, control:
#
#     CL 6.67 L/h (95% CI 5.32-8.02, IIV 34.6%)     V 50.5 L (44.2-56.8)
#     F  0.97 (0.87-1.07)     ka FIXED at 6 /h (not estimable)
#
# The half-life is ln 2 x 50.5 / 6.67 = 5.2 h.  36 hours of fasting raised
# CL x 1.17 and lowered V x 0.91; neither is applied.  The control is an
# overnight fast, which is the state of a patient before surgery.  The rate
# of the intravenous injection is not stated.  Caffeine is a probe of CYP1A2
# in a cocktail validated for no interaction among its drugs (Turpault et
# al., the paper's ref 9).  The doses are read as caffeine itself, as the
# paper writes them ("caffeine 50 mg"); a volume of 0.63 L/kg, total body
# water, says the same.  F is read from this joint fit, the same men as the
# disposition, not fitted to another study's exposure (AGENTS.md).
#
# THE ORAL ROUTE: Csajka 2005's ka
# ================================
# Lammers fixed ka at 6 /h, his first oral sample being at 1 hour, so his fit
# does not describe absorption.  The absorption rate is Csajka's, estimated:
# Csajka C, Haller CA, Benowitz NL, Verotta D.  Mechanistic pharmacokinetic
# modelling of ephedrine, norephedrine and caffeine in healthy subjects.
# Br J Clin Pharmacol 2005;59:335-345 (doi 10.1111/j.1365-2125.2005.02254.x;
# PMID_15752380.pdf in the archive; Table 3, printed p. 344, confirmed on the
# page image).  24 healthy adults (14 women and 10 men, 22-39 years, 52-91.5
# kg) given 175 mg of caffeine in a herbal supplement or 200 mg of
# pharmaceutical caffeine, 417 plasma samples from 30 min to 18 h, LC-MS/MS;
# one compartment, first-order absorption, no lag after the pharmaceutical
# caffeine (22.2 min after the herbal product):
#
#     ka = 0.064 /min (SE 14%, IIV 50%)
#     CL/F = 0.083 L/min (IIV 38%), x (1 - 0.54) with oral contraceptives
#     V/F  = 38.6 L (IIV 20%)
#
# Csajka's CL/F and V/F are recorded and not used.  At the reference man the
# oral curve on Lammers' disposition, with Csajka's ka and F 0.97, has 0.81
# of the area of Csajka's own oral fit (CL/F 6.13 against 4.98 L/h) and 0.86
# of its peak, at the same time (54 against 55 min).  Against Blanchard and
# Sawers' measurements (below) its oral area is 0.85 of theirs where
# Csajka's fit gave 1.14: the same size of difference, the other way, and
# well inside either study's 35-38% between-subject variability in
# clearance.  Its oral peak is 0.70 of theirs (Csajka's 0.92).
#
# WHY THE ORAL PEAK IS LOW.  It is NOT a difference between the studies'
# volumes, which is what this header said until 2026-12-24.  Blanchard and
# Sawers' companion paper of the same year (PMID 6886969, young against
# elderly men, below) prints heights, so this model can be scaled to its
# subjects, and at its young men (20.45 years, 178.0 cm, 74.36 kg) the
# model's volume is 627 mL/kg against their measured apparent Vz of 613 --
# the same volume -- while the oral peak falls just as far short (6.84
# against their 9.08 mcg/mL, 0.75, and 17 minutes late; the elderly 7.04
# against 9.28, 0.76).  A volume difference shared with an intravenous peak
# cannot produce a shortfall that survives the volumes agreeing.  Nor is
# Lammers' volume the outlier the 0.42-0.52 L/kg of the bioavailability
# paper suggested: that figure is a dose-over-mean-area clearance divided
# by a mean beta, where the companion paper averages each subject's own
# CL/lambda_z and gets 0.613 L/kg, within 3% of Lammers' 0.63.
#
# Two things cause it, and the arithmetic separates them.  Blanchard gave
# caffeine in water, absorbed far faster than Csajka's estimate: his
# companion paper fits ka 0.34 /min in the young and 0.12 /min in the
# elderly against Csajka's 0.064, though its authors call their own
# sampling too sparse to characterize it.  But absorption is not the whole
# of it, because no absorption rate reaches their peak: instantaneous
# absorption of the whole bioavailable dose into the volume in force gives
# 7.74 mcg/mL, 0.85 of their 9.08.  So of the 25% shortfall about ten
# points is the slow ka, specific to the oral route, and the rest is not
# absorption at all -- their measured F of 1.088 against this model's 0.97,
# and a comparator that is the mean of ten individually fitted,
# lag-corrected peaks rather than the peak of the mean curve, which Fig. 2
# of the bioavailability paper reads at about 9 where its Table 1 gives
# 10.0.
#
# DECIDED, and not to be reopened without his word: ONE DISPOSITION STAYS.
# Steven L. Shafer, 2026-12-30, shown the trade-off measured that day: "Keep
# it as is".  Csajka's own fit would halve the peak's error (0.92 of
# Blanchard's against 0.70) and trade the area's for one the same size the
# other way (1.14 against 0.85, both inside either study's 35-38% between-
# subject variability).  What decided it is what a route-limited system
# costs.  Csajka's recorded CL/F is 710 times the clearance this model gives
# a 1.1 kg, 28-week neonate at two weeks, and its V/F 46 times that volume,
# so Cafcit's ORAL maintenance in the population the drug is for would run
# on adult apparent parameters -- the error #1477 fixed, by another route;
# applying the maturation to an apparent clearance instead has no source,
# it having been estimated on intravenous data.  Parallel systems are summed
# as disjoint bodies, so an intravenous load and an oral maintenance dose,
# which is the ordinary sequence here, would not share a compartment.  And
# physiologyUnsupported(), physiologyEventsBlocked() and pkParameterProblem()
# each refuse parallelSystems, so the physiology sliders and events would go
# dead for a drug that has a row, and target attainment would be foreclosed.
# The ground for calling the shortfall small is narrower than it was: the
# part the ka causes belongs to the oral route alone and is not shared with
# an intravenous peak, which is what the superseded volume reading claimed.
# Lammers' fixed ka (6 /h) would put the oral peak at 39 min, nearer
# Blanchard's 29.8, at 0.70 of his peak; Csajka's estimate is used because
# it is an estimate.
#
# The dose basis of Csajka's 200 mg, which its Methods call "caffeine
# sulphate" and its Results "caffeine citrate", no longer enters the model:
# a rate constant does not depend on the basis.  Blanchard and Sawers settled
# it anyway: read as citrate, Csajka's own fit would put the oral area at 2.3
# times their measured one; read as caffeine, 1.14.
#
# DOSES
# =====
# By mouth as caffeine, as tablets (NoDoz, Vivarin) and beverages are
# labelled.  By vein as caffeine (mg, mg/kg, mg/hr, mg/kg/hr), as caffeine
# citrate (mg citrate, mg/kg citrate: half caffeine, the Cafcit label,
# CAFFEINE_BASE_PER_CITRATE), or as caffeine and sodium benzoate, the US
# injection for adults (mg caffeine and sodium benzoate: "250 mg/mL (125
# mg/mL Caffeine)", American Regent's label, a product marketed without FDA
# approval); the doseProducts block converts the last two to caffeine.
#
# CHECKED AGAINST A STUDY NEITHER FIT SAW
# =======================================
# Blanchard J, Sawers SJA.  The absolute bioavailability of caffeine in man.
# Eur J Clin Pharmacol 1983;24:93-98 (doi 10.1007/BF00613933; read on the PDF
# Steven L. Shafer supplied on 2026-12-06, Table 1 on the page image).  Ten
# healthy young men (21.8 years, 79.5 kg, 64-106; no height printed), 9
# nonsmokers, caffeine abstinent for 72 h, crossover: 5 mg/kg (assayed,
# 385.5 mg, 4.85 mg/kg) of Caffeine and Sodium Benzoate Injection USP
# diluted in saline and infused over 30 minutes, and 393.3 mg (4.94 mg/kg)
# of caffeine in 200 mL of water by mouth; HPLC plasma, 0.5 mcg/mL limit,
# to 24 h.  Table 1, normalized to exactly 5 mg/kg: AUC 4213.8 mcg.min/mL
# intravenously (clearance 1.19 mL/min/kg, 5.66 L/h at 79.5 kg) and 4188.2
# by mouth; F 108.3 +/- 3.6%; oral Cmax 10.0 mcg/mL at 29.8 min.  At 79.5
# kg and 5 mg/kg, taking 180 cm (no height is printed), this file gives:
#
#     intravenous, over 30 min    AUC 3663, 0.87 of Blanchard's (this model's
#                                 CL 6.51 L/h against their 5.66; these men
#                                 are Lammers' own cohort, so they receive
#                                 within 2.4% of its published 6.67)
#     by mouth                    AUC 3553, 0.85 of Blanchard's; Cmax 6.99
#                                 against 10.0, at 54 min against 29.8
#
# Two limits.  Five of Blanchard's ten intravenous curves, sampled every 5
# minutes during the infusion of about 390 mg, needed two compartments, so a
# distribution phase is there in some people, which Lammers' one compartment
# (a 50 mg dose, 2-minute sampling) could not separate; the first minutes
# after a large fast bolus may be higher than drawn.  And Blanchard's Table 1
# gives the mean intravenous beta as 0.00228 /min (5.1 h), where the Results
# give a harmonic mean half-life of 4.1 h, which needs 0.00282: one of the
# two is misprinted (the oral pair agree, 0.00258 and 4.5 h); the areas do
# not depend on it.
#
# CLEARANCE MATURES WITH POSTMENSTRUAL AGE
# ========================================
# Built 2026-12-27 on Steven L. Shafer's decisions of that day, which answered
# the four questions this header had held open since 2026-12-06: build it;
# carry both ages; no age term on volume; one continuous model for every age.
# So `caffeine` now spans the preterm neonate to the adult, and there is no
# `caffeinePediatric` candidate and no model group: the clearance carries a
# maturation factor that is 1 for an adult to nine figures, so nothing an
# adult is given moved.
#
#     M(PMA) = PMA^hill / (PMA50^hill + PMA^hill)
#
# with PMA the postmenstrual age in weeks (postmenstrualAge(): the Patient
# Profile's Gestational age at birth plus 52 weeks per year of postnatal age;
# a blank field is a term birth), PMA50 CAFFEINE_MATURATION_PMA50 and hill
# CAFFEINE_MATURATION_HILL.  A Hill of a positive age is always in (0, 1), so
# the factor is finite and positive for every legal patient, which is what
# "no infinity, no division by zero" asks of it; at the youngest gestational
# age the Patient Profile accepts, 22 weeks at birth, it is 0.0043.
#
# WHERE THE TWO NUMBERS COME FROM
# ===============================
# Not from one paper.  No published model spans neonates to adults (PubMed,
# searched 2026-12-06), so they are re-estimated across six sources under
# AGENTS.md's rule for combining sources: each study simulated as it was run,
# inside its own studied range, one model fitted to the whole cloud on the log
# scale, each study weighted by its subjects.  Never averaged.  275 infants:
#
#     Charles 2008    n = 110  PMA 28-34 wk  CL = 0.167 (WT/70)^0.75 (PNA/12)^0.358
#     Thomson 1996    n =  80  PMA 31-37 wk  CL = 0.14 WT + 0.0024 PNA L/day
#     Engbers 2021    n =  39  PMA 26-34 wk  CL = 9.99 (PNA/23)^0.505 mL/h
#     Lee 2002        n =  18  PMA 30-32 wk  caffeineNeonatal, this library
#     Pons 1988       n =  21  PMA 41-89 wk  CL/kg = 0.127 - 0.173 exp(-0.0176 PNA)
#     Aranda 1979     n =   7  PMA 48-56 wk  CL/kg by postnatal band
#
# The four preterm sources pin the bottom of the curve and NONE of them reaches
# PMA 40 weeks, so the transition is observed only by Pons and Aranda.  Each
# study's geometric mean of predicted over observed: Charles 1.02, Thomson
# 1.46, Engbers 0.63, Lee 1.10, Pons 0.65, Aranda 0.89; weighted RMS 39%.
# That spread is the disagreement BETWEEN the studies, not the factor's error.
#
# A STUDY IS NEVER EXTRAPOLATED PAST ITS DATA, and getting that wrong is how
# the first draft of this work went astray.  Charles' and Engbers' clearances
# are powers of postnatal age, which rise without bound, and Thomson's title
# says "neonates and young infants" while its cohort is postconceptional age
# 25-41 weeks and 0.6-2.9 kg; a first attempt read Charles out to 10 kg and
# Thomson to 4.5 kg and 120 days, which made the adult model look 9- to
# 13-fold fast and then dragged PMA50 to 76 weeks.  Each source above is
# evaluated only where it was fitted.
#
# TWO SOURCES ARE DELIBERATELY NOT FITTED
# =======================================
# Le Guennec 1985 (n = 23, postconceptional age 28-64 weeks) prints half-lives
# and NO volume, weight or clearance, so it constrains clearance divided by
# volume and never clearance; fitted through this model's own volume it would
# put PMA50 at 86.9 weeks, and the factor at a term six-month-old at 0.28
# against 0.62 here.  It is kept as a check, where it sits a factor of 2 away
# (geometric mean 2.00, ratio 1.22 to 2.79 across its eight bands).  Shafer
# chose the clearance sources over it on 2026-12-27, for the reasons in the
# next paragraph.
# Salem 2014's CYP1A2 ontogeny (PMA50 54.6 weeks, Hill 5.7, Emax 1.6) is
# close to the factor adopted here, but it is NOT independent corroboration:
# its caffeine input is seven published oral-clearance reports it does not
# name, plausibly including these, and it is mostly theophylline-driven; it is
# also unbound intrinsic clearance per mg of microsomal protein, not
# whole-body clearance, and its Emax of 1.6 peaks above the adult at three
# years, which the whole-body sources here do not support (Pons found its
# plateau by six months and nothing higher to 19 months).
#
# WHY THE SOURCES ARE COMPARED ON CLEARANCE
# =========================================
# AGENTS.md: only clearance is real.  Read on HALF-LIFE, Le Guennec and Aranda
# appear to agree and Pons appears about twice as fast as both, which is what
# this work first concluded and put to Shafer.  That comparison does not
# survive: Aranda's table is two-stage means whose mean half-life and mean
# rate constant are not reciprocals -- 26.3 h against 0.039 /h, which implies
# 17.8 h, and 14.2 h against 0.094 /h, which implies 7.4 h -- so the apparent
# agreement was partly that artifact.  Read on CLEARANCE PER KG the alignment
# reverses: at 3-4.5 months Pons gives 103.7 and Aranda 104.6 mL/kg/h, and at
# 1-2.5 months Pons gives 58.9 against Aranda's 31.5.  Pons and Aranda are the
# only sources that report a clearance in the transition region, and they are
# what the factor is fitted to.
#
# WHAT IS WEAK IN IT, AND MUST BE SAID
# ====================================
# Pons 1988 is 21 infants, 5 of them newborns and one ANOVA cell of n = 1;
# 15 of the 21 had Pierre Robin syndrome; its clearances are CL/F with F
# assumed 1 and the maintenance route unstated; it reports NO body weights,
# so the weights used here are a reference infant's growth curve, not its
# patients'; and its elimination rate constant comes from three points over a
# 4-hour window, where a 30-hour half-life falls 8.8% against an inter-assay
# CV of 2.3%.  Aranda 1979 is 7 infants with no gestational age reported (so
# its bands are read as a term birth) and a table that does not cohere; its
# 5-6 month band is excluded because one of the two infants was on phenytoin
# and phenobarbitone, both CYP1A2 inducers.  Together they are 28 infants
# carrying the whole transition, which is why PMA50 moves to 85 weeks when
# Pons is left out.  Engbers 2021 sits 37% below the factor across its whole
# range (ratio 0.55 to 0.82); it is the most preterm source and the only one
# whose clearance uses BIRTH weight with no current-weight term, so its
# clearance does not grow with the infant.  Shafer's decision of 2026-12-27
# was to leave it in the fit and record the shortfall rather than reweight to
# remove it.  The gestational effect's SIZE is not readable from any of these
# papers: Pons' multiple regression finds gestational age significant beside
# postnatal age (p < 0.05) but prints no coefficient, its linear gestational
# regression is unusable as a function (negative below 29.6 weeks), its two
# ANOVA cell ratios are each reproducible by postnatal-age differences inside
# their own stated windows, and for CLEARANCE its postconceptional fit is no
# better than its postnatal one (r 0.728 against 0.726).  Postmenstrual age is
# used because it carries both ages, is bounded, and is the field's standard,
# not because these data measured the split.
#
# VOLUME TAKES NO AGE TERM
# ========================
# Shafer's decision of 2026-12-27, and the sources agree: Pons found volume
# independent of BOTH ages (its panels C and F, both not significant) at
# 0.784 L/kg, Lee's model gives 0.87 L/kg at 1.1 kg, Charles' 0.839 typical
# and 0.851 as an individual median, and Aranda 0.813-1.120.  The fat-free-mass
# scaling alone already raises this model's volume to 0.82 L/kg at 1 kg and
# 0.79 at 1.5 kg, so no age term is needed at the preterm end; from six months
# to two years it gives 0.63-0.66 against Pons' 0.784, about 18% low, which is
# well inside Pons' own scatter (SD 0.299 on a mean of 0.784, range
# 0.441-1.736) and is its V/F with F assumed 1.
#
# WHAT THE FACTOR DOES NOT TOUCH
# ==============================
# Absorption.  ka and F stay the adult's at every age, and a preterm neonate's
# orogastric absorption is slower than that: Charles fitted ka 1.48 /h against
# this model's 3.84 /h, and Engbers fixed 4.0 /h from Falcao 1997.  An oral
# dose in a neonate is a tube feed, not a tablet.  Steven L. Shafer decided on
# 2026-12-27 NOT to add a maturing ka, for the reason the question was put
# with: no source here fitted one against age, so any value would be invented,
# and the intravenous route, which is how the drug is given to neonates, is
# unaffected.  Do not add one without a source that fitted absorption against
# age in this population.
#
# caffeineNeonatal (Lee 2002) IS RETIRED
# ======================================
# Steven L. Shafer retired it on 2026-12-27, `caffeine` now covering its
# population: the two had differed 42-fold at 1.1 kg and 34-fold at 3 months,
# and `caffeine` runs 1.10 times it over Lee's own patients (geometric mean;
# 0.94 to 1.29 across them).  Retired on the piperacillin pattern, not
# deleted: its library row keeps its colour and concentration units with an
# empty Category and Units, so it is no longer offered anywhere, and its
# model, test, help page, pregnancy row, therapeutic-range row and FDA label
# stay.  A link or grid row naming it is read as `caffeine` by
# renamedDoseRow(), its units being a subset of caffeine's, which is why
# caffeine gained `mg/kg citrate qd` and `mg citrate qd` (the Cafcit regimen,
# 20 mg/kg then 5 mg/kg daily; units are inclusive of the label and of
# clinical practice).  Its test stays and is what holds `caffeine` to Lee's
# patients, so the retired model goes on checking the one that replaced it.
#
# THE BAND BELOW TERM IS APNEA OF PREMATURITY'S
# =============================================
# Retiring it would have taken its 5-20 mg/L band with it, and no therapeutic
# range is established for caffeine otherwise, so the population that actually
# takes the drug therapeutically would have lost the window it is titrated to.
# Shafer's decision of 2026-12-27 was "Band below term PMA": this model
# returns CAFFEINE_APNEA_BAND while the patient is below term postmenstrual
# age (GESTATIONAL_AGE_TERM, 40 weeks) and nothing above it, so an adult
# drinking coffee is not shown an apnea-of-prematurity target.  getDrugPK()
# prefers a model's band over the library row for this; it was a no-op for
# every other drug (see its comment).  The window itself is unchanged -- it is
# the library band caffeineNeonatal drew, from Lee 2002 and the Cafcit label,
# and the label's 50 mg/L alert level is recorded in therapeuticRanges.csv.
#
# WHAT IS NOT IN THE MODEL
# ========================
# - Oral contraceptives: CL/F x (1 - 0.54) in Csajka (Table 3; the Results'
#   "46% decrease" is the share kept, 0.038 of 0.083 L/min).  The Patient
#   Profile has no field for them; held at none, CAFFEINE_OC_DECREASE records
#   the factor.
# - Smoking, which induces CYP1A2 and roughly doubles caffeine clearance (Seng
#   2009, PMID 19125908, abstract: CL 114 + 110 x SMOKE mL/min).  No field.
# - The herbal product's 22.2-min lag: the pharmaceutical form had none, and
#   that is the form a dose table describes.
# - Liver disease, pregnancy (below), CYP1A2 inhibitors (fluvoxamine,
#   ciprofloxacin), and the saturation of caffeine's metabolism at large doses
#   (Kaplan 1997, PMID 9378841, abstract: lower clearance at 500 than at 250
#   mg).  The model is linear.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# Lammers' fit has no size covariate, and he printed his cohort's medians
# (80 kg, 186 cm, 23 years, 12 men), so with the switch on the disposition is
# anchored at that man (cohortSizeFactors(), as metoprolol from the same
# paper is): the reference man's volume is the published one divided by
# 1.166, his clearance divided by 1.122 (43.3 L and 5.94 L/h).  ka and F are
# not scaled.
#
# THE FAT-FREE-MASS SWITCH DOES NOTHING FOR THIS DRUG: `adjustToFFM` is not
# read, and the parameters are always scaled by fat-free mass about the
# cohort's man.  The published values are then exactly what Lammers' own cohort
# man receives (80 kg, 186 cm, 23 years: 6.67 L/h and 50.5 L, to every figure),
# which is where they came from, and the reference man takes 5.94 L/h and
# 43.3 L.
#
# Three positions were measured on 2026-12-28 and two were wrong.  The switch
# off used to mean legacyVolume = legacyClearance = 1, the published values for
# EVERY patient, which is faithful to a fit with no size covariate and
# defensible while caffeine was an adult drug.  It became indefensible the
# moment #1470 gave the drug a clearance maturation and made it span the
# preterm neonate: a 1.1 kg neonate was given 50.5 L in place of about 0.95 L,
# so the concentration after a bolus read 53 times too low -- a regression the
# retirement introduced, caffeineNeonatal having scaled by weight with the
# switch off (Devin's review of PR #1470).
#   (1) Scaling legacy mode by weight, pkSizeFactors()'s own default, fixes the
#       neonate and takes the model from 0.85 to 0.75 of Blanchard and Sawers'
#       measured area: it makes the drug agree WORSE with the one source it was
#       never fitted to.  Rejected.
#   (2) Forcing the fat-free-mass path below term postmenstrual age keeps every
#       adult as published, and was shipped for about an hour before Devin's
#       review of PR #1477 found what it costs: a BOUNDARY.  With the switch
#       off a 3 kg newborn took 2.05 L at 39.5 weeks and 50.5 L at 40.0 weeks,
#       a 24.6-fold jump from half a week of gestational age -- and the
#       boundary was the cutoff for DISPLAYING the band, which has nothing to
#       do with how a volume scales.  Rejected: a size rule and a display rule
#       must not share a cutoff.
#   (3) Always scaling by fat-free mass has no boundary at all, so nothing
#       jumps anywhere, and it keeps the Blanchard agreement, because those
#       subjects are Lammers' cohort (79.5 kg against 80) and not the reference
#       man: at their weight the model gives 6.51 L/h against the published
#       6.67, within 2.4%, where (1) and (2) each gave 7.5.  It is also the
#       only self-consistent choice, the maturation having been estimated
#       against caffeine() run with the switch ON
#       (data-raw/caffeineMaturation.R).
# The cost, said here and on the help page, is that the box is inert for
# caffeine: an adult who unticks it no longer receives the published values but
# the cohort-anchored ones.  That is a smaller price than a curve that leaps
# 25-fold at term or disagrees with the drug's only unfitted check.
#
# PREGNANCY
# =========
# Caffeine's half-life rises two- to threefold late in pregnancy (Knutti 1981,
# PMID 7341280, and 1982, abstracts), but no full text with a clearance was
# read, so the change is recorded (registry row, unquantified) and not
# applied; the model does not name `pregnant`.
#
# THE BAND
# ========
# None.  No therapeutic range is established for caffeine in adults (the
# therapeutic-range row), and the conventional neonatal window of 5-20 mg/L
# (caffeineNeonatal) is for apnea of prematurity.  Concentration only: no
# effect site.
# -----------------------------------------------------------------------------

# Lammers 2017, Table 3 (printed p. 1237), caffeine, control (overnight fast)
CAFFEINE_CL <- 6.67    # L/h
CAFFEINE_V  <- 50.5    # L
CAFFEINE_F  <- 0.97
# Lammers 2017, Table 1: the 12 men's medians
CAFFEINE_COHORT <- list(weight = 80, height = 186, age = 23, men = 12, women = 0)
# Csajka 2005, Table 3: the oral absorption rate
CAFFEINE_KA <- 0.064   # /min

# Clearance maturation (header, CLEARANCE MATURES WITH POSTMENSTRUAL AGE):
# re-estimated across six sources, 275 infants, weighted by subjects, on the
# log scale.  The unrounded fit is 60.06 weeks and 5.407; rounding to these
# three figures changes the weighted RMS from 38.82% to 38.83%.
CAFFEINE_MATURATION_PMA50 <- 60.1    # weeks postmenstrual
CAFFEINE_MATURATION_HILL  <- 5.41

# The band below term postmenstrual age: apnea of prematurity's conventional
# 5-20 mg/L window, which caffeineNeonatal drew until it was retired on
# 2026-12-27 (Lee 2002 quotes it and its patients' mean concentrations stayed
# within it; the Cafcit label establishes no range and puts its alert level at
# 50 mg/L).  A library band, not a published reference range, recorded as such
# in therapeuticRanges.csv.  Above term there is no band: no therapeutic range
# is established for caffeine otherwise, and an adult drinking coffee must not
# be shown an apnea-of-prematurity target (Shafer, 2026-12-27).
# `units` is the basis the three values are stated on, which getDrugPK()
# converts to the units the library row is showing (modelBandForRow()): mg/L is
# numerically mcg/mL, and without the declaration a Drug Library switch to
# ng/mL left the band a thousandfold below the curve.
CAFFEINE_APNEA_BAND <- list(lower = 5, typical = 12.5, upper = 20, units = "mcg")

# Recorded and not applied (header): Lammers' 36-hour fast on CL and V;
# Csajka's own apparent CL/F and V/F, the fall in CL/F with oral
# contraceptives, and the lag after the herbal formulation only
CAFFEINE_FASTING_CL  <- 1.17
CAFFEINE_FASTING_V   <- 0.91
CAFFEINE_CSAJKA_CL_F <- 0.083  # L/min
CAFFEINE_CSAJKA_V_F  <- 38.6   # L
CAFFEINE_OC_DECREASE <- 0.54
CAFFEINE_HERBAL_LAG  <- 22.2   # min

# Mass of caffeine in one mass of caffeine and sodium benzoate injection: "250
# mg/mL (125 mg/mL Caffeine)" (American Regent's label)
CAFFEINE_PER_SODIUM_BENZOATE <- 0.5

#' Caffeine clearance maturation with postmenstrual age
#'
#' The factor by which an infant's caffeine clearance falls short of the
#' allometrically scaled adult value, a Hill function of postmenstrual age
#' fitted across six sources; see the header of \code{R/drugs_caffeine.R}.
#' It is 1 for an adult to nine figures, and is in (0, 1) for every legal
#' patient, so it never gives a clearance of zero or an infinite one.
#'
#' @param age postnatal age in years
#' @param gestationalAge gestational age at birth in weeks, or NULL for a term
#'   birth
#' @returns the maturation factor, between 0 and 1
#' @keywords internal
caffeineMaturation <- function(age, gestationalAge = NULL)
{
  pma <- postmenstrualAge(age, gestationalAge)
  pma^CAFFEINE_MATURATION_HILL /
    (CAFFEINE_MATURATION_PMA50^CAFFEINE_MATURATION_HILL +
       pma^CAFFEINE_MATURATION_HILL)
}

#' Caffeine at every age, intravenous and oral (Lammers 2017, Csajka 2005)
#'
#' One compartment: Lammers' systemic disposition and oral bioavailability
#' for every route, with Csajka's oral absorption rate, and a clearance that
#' matures with postmenstrual age so that the model spans the preterm neonate
#' to the adult.  Dosed as caffeine (base), or by vein as caffeine citrate or
#' caffeine and sodium benzoate; see the header of
#' \code{R/drugs_caffeine.R}.
#'
#' @inheritParams cefazolin
#' @param gestationalAge gestational age at birth in weeks, or NULL (the
#'   Patient Profile's blank field) for a term birth
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
caffeine <- function(weight, height, age, sex, adjustToFFM = TRUE,
                     gestationalAge = NULL)
{
  # `adjustToFFM` is deliberately NOT read: this drug always scales by
  # fat-free mass (see the header, THE FAT-FREE-MASS SWITCH DOES NOTHING).
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM = TRUE,
                        cohort = do.call(cohortSizeFactors, CAFFEINE_COHORT))

  default <- list(
    v1  = CAFFEINE_V * size$volume,
    v2  = 1,                          # placeholders: one compartment
    v3  = 1,
    cl1 = CAFFEINE_CL / 60 * size$clearance *
            caffeineMaturation(age, gestationalAge),
    cl2 = 0,
    cl3 = 0,
    ka_PO = CAFFEINE_KA,
    bioavailability_PO = CAFFEINE_F,
    tlag_PO = 0
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Lammers LA et al., Clin Pharmacokinet 2017;56:1231-1244: one compartment in 12 ",
    "healthy men given caffeine intravenously and by mouth, CL 6.67 L/h, V 50.5 L, F 0.97",
    # unconditional: the switch is inert for this drug, so the reference must
    # describe the scaling that actually happened either way (CodeRabbit on
    # PR #1477 -- with the box unticked it printed the published 50.5 L and
    # said nothing of the 43.3 L the reference man receives)
    ", scaled by fat-free mass about the cohort's 80 kg man",
    ". https://doi.org/10.1007/s40262-017-0515-7 ",
    "Oral absorption ka 0.064 /min: Csajka C et al., Br J Clin Pharmacol ",
    "2005;59:335-345. https://doi.org/10.1111/j.1365-2125.2005.02254.x ",
    "Clearance matures with postmenstrual age, PMA50 ", CAFFEINE_MATURATION_PMA50,
    " weeks and Hill ", CAFFEINE_MATURATION_HILL,
    ", re-estimated across 275 infants in six sources (Charles 2008, Thomson 1996, ",
    "Engbers 2021, Lee 2002, Pons 1988, Aranda 1979); the factor is ",
    signif(caffeineMaturation(age, gestationalAge), 3), " for this patient. ",
    "Doses are caffeine (base); caffeine citrate and caffeine and sodium benzoate are half caffeine."
  )

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    # Dead values, as in every other model: getDrugPK() reads the library row,
    # or `band` below.  Kept so this model has the shape the others have.
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    # The band getDrugPK() actually draws: apnea of prematurity's window while
    # the patient is below term postmenstrual age, and the library row's
    # nothing above it.  See THE BAND BELOW TERM IS APNEA OF PREMATURITY'S.
    band = if (postmenstrualAge(age, gestationalAge) < GESTATIONAL_AGE_TERM)
             CAFFEINE_APNEA_BAND else NULL,
    reference = reference,
    doseProducts = c(stats::setNames(CAFFEINE_BASE_PER_CITRATE, CAFFEINE_SALT),
                     stats::setNames(CAFFEINE_PER_SODIUM_BENZOATE,
                                     CAFFEINE_SODIUM_BENZOATE_PRODUCT))
  )
}
