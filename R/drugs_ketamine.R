ketamine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # Units **************
  # Time: Minutes
  # Volume: Liters

  # Ihmsen H, Geisslinger G, Schuttler J, Clin Pharmacol Ther 2001;70:431-438
  # (PMID 11719729), Table II, the RACEMIC KETAMINE column (printed 435, read
  # on the rendered page image: the PDF's text layer scrambles the table, its
  # clearance row collapsing into the volume row).  Replaces Domino 1984 by
  # the decision of Steven L. Shafer, 2026-11-30 ("Use Ihmsen's racemic model
  # for ketamine, replacing Domino").
  #
  # The study: 10 healthy young men, 21-34 years (mean 28 +/- 4), 79 +/- 11 kg,
  # all within 60-100 kg; a double-blind crossover against S(+)-ketamine at
  # least 14 days apart; premedication glycopyrronium 0.2 mg only.  Ketamine
  # was given into a vein by a computer-controlled pump at a linearly
  # increasing target (0.2 mcg/mL/min for the racemate) in two cycles, and
  # ARTERIAL blood was sampled from the contralateral arm every 3 minutes
  # during the infusion.  Stereoselective HPLC, precision better than 12%,
  # limit of quantification 40 ng/mL.  NONMEM, a population analysis for each
  # of four groups; the paper says a three-compartment model could not be
  # estimated for the individual data, only for the populations, so these are
  # population values.
  #
  # Why this source (AGENTS.md, *Arterial pharmacokinetics are preferred*,
  # Shafer 2026-11-26): the brain, liver and kidneys see arterial blood, and
  # Ihmsen makes the same argument himself on printed 437 -- "it is really the
  # arterial rather than venous blood that is cleared of drug.  Therefore the
  # use of arterial blood samples is recommended, particularly if one wants to
  # detect differences in hepatic metabolism."  Domino sampled venous blood,
  # which is the whole of the reason.
  #
  # NOT a reason, though an earlier draft of this header said it was (Devin
  # Review, PR #1093): diazepam.  Domino ran a diazepam arm and a placebo arm,
  # and the library's model was fitted to the PLACEBO arm, so no diazepam ever
  # entered the data it replaced.  What the old header correctly said was that
  # the diazepam arm is not represented, which is a thing that model could not
  # show, not a defect in what it did show.  Ihmsen's volunteers had
  # glycopyrronium 0.2 mg, to reduce hypersalivation.  That is NOT the same as
  # saying the two do not interact (CodeRabbit, PR #1093, rightly): an
  # antimuscarinic blunts ketamine's hypersalivation, which is an interaction,
  # and an earlier draft of this header claimed none.  The claim that matters
  # here is the kinetic one, and it is narrower: nothing is reported of any
  # effect of glycopyrronium on ketamine's DISPOSITION, where Ihmsen cites a
  # study (his reference 22) showing diazepam prolongs ketamine's half-lives.
  #
  # DOSE BASIS (AGENTS.md, *Dose basis: the approved product, unless the paper
  # says otherwise*).  Ihmsen states none: the Methods give only the syringe
  # concentrations, 50 mg/mL racemic and 25 mg/mL S(+).  So the approved
  # product's basis governs, and KETALAR (NDA 016812, the label in
  # papers/labels/) is expressed as the BASE -- "10 mg ketamine base
  # (equivalent to 11.53 mg ketamine hydrochloride)".  Doses are therefore
  # entered as labelled, in mg of ketamine base, with no conversion, exactly
  # as under Domino; nothing about the dose basis changed on 2026-11-30.
  #
  # The published values are PER KILOGRAM, so they are not anchored at the
  # source's cohort: the source normalised them itself (docs/weight-adjustment.md,
  # *Anchoring at the source's cohort*, "Where it does not apply").
  v1Ref <- 0.21 * 70     # Vc 0.21 L/kg at the 70 kg reference
  clRef <- 0.0148 * 70   # CL 14.8 mL/kg/min
  k10 <- clRef / v1Ref   # 0.0704762 /min
  k12 <- 0.095
  k21 <- 0.054
  k13 <- 0.049
  k31 <- 0.0064
  # These six reproduce the quantities Ihmsen prints SEPARATELY and that were
  # not used to derive them: Vss 2.187 L/kg against the printed 2.18, and
  # half-lives 2.85, 24.4 and 196.3 min against the printed 2.9, 24.4 and 196.
  # test-drugs-ketamine.R checks all four, so a mistranscribed constant fails.
  #
  # WHERE THIS MODEL IS WEAK, and it is the opposite end from Domino's.
  # Ihmsen's assay stopped at 40 ng/mL and sampling ended 180 minutes after
  # the second infusion, so the 196-minute terminal half-life rests on barely
  # one half-life of observation; an insensitive assay can only shorten a
  # terminal half-life, never lengthen it (AGENTS.md, *Comparing sources: only
  # clearance is real*).  Domino followed the drug to 24 hours and measured
  # 8.14 ng/mL there.  Simulated against Domino's Table I means, this model is
  # within 20% from 20 to 60 minutes, 1.7-2.3 times high at 3-5 minutes, and
  # 0.19 times the 24-hour mean, for a root-mean-square log error of 0.63
  # where the Domino refit achieved 0.21.  So a ketamine curve run out to many
  # hours -- a chronic-pain infusion rather than an anaesthetic -- is the case
  # where this model is least supported, and the help page says so.
  #
  # The two sources agree on the parameter that is real: clearance 14.8
  # mL/kg/min here, Domino's own measured 14.1, the Domino refit 13.2.  They
  # differ 3.6-fold on V1 (0.21 against 0.0583 L/kg), which is a construct and
  # not a measurement: a slowly rising infusion sampled every 3 minutes cannot
  # resolve an initial mixing volume at all, where a bolus can, and the two
  # designs therefore cannot be reconciled by correcting either one.

  # Band, mcg/mL: "The ketamine analgesic effect persists for steady-state
  # plasma concentrations superior to 100-160 ng/ml" (Mion G, Villevieille T,
  # CNS Neurosci Ther 2013;19:370-380, citing Clements JA et al., J Pharm Sci
  # 1982;71:539-542), an analgesic threshold, not a window.  Not from the
  # pharmacokinetic source, so unchanged by the move to Ihmsen.
  typical <- 0.12
  lowerTypical <- 0.1
  upperTypical <- 0.16
  # Assumed, as it was under Domino.  Ihmsen measured an EEG C50 on PLASMA
  # concentration and fitted no effect compartment, so it supplies no ke0 and
  # no time to peak; see the help page.  ke0 is solved from this tPeak on the
  # disposition above, so it has moved with the model.
  tPeak <- 3
  MEAC <- 0
  reference <- "Ihmsen H et al., Clin Pharmacol Ther 2001;70(5):431-438. https://pubmed.ncbi.nlm.nih.gov/11719729/"

  # Size scaling (see docs/weight-adjustment.md): the published parameters are
  # per kilogram, written here at the 70 kg reference.  Volumes scale with
  # fat-free mass relative to the 70 kg, 170 cm reference male, clearances with
  # that ratio ^ 0.75 (Al-Sallami 2015).  adjustToFFM = FALSE gives every
  # patient the published per-kilogram values exactly: V1 proportional to
  # weight with fixed rate constants, so volumes and clearances both scaled
  # with weight / 70.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  v1 <- v1Ref * size$volume
  v2 <- v1Ref * k12 / k21 * size$volume
  v3 <- v1Ref * k13 / k31 * size$volume
  cl1 <- v1Ref * k10 * size$clearance
  cl2 <- v1Ref * k12 * size$clearance
  cl3 <- v1Ref * k13 * size$clearance

  default <- list(
    v1 = v1,
    v2 = v2,
    v3 = v3,
    cl1 = cl1,
    cl2 = cl2,
    cl3 = cl3
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  return(
    list(
      PK = PK, 
      tPeak = tPeak, 
      MEAC = MEAC, 
      typical = typical, 
      upperTypical = upperTypical, 
      lowerTypical = lowerTypical, 
      reference = reference
    )
  )
}
