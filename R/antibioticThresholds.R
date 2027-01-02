# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code, 2026-10-07, at the request of Steven L. Shafer, who
# set the rule: "For antibiotics, the threshold is the MIC for each drug",
# compared with FREE drug.  The MICs and free fractions were researched and
# independently fact-checked by separate agents against the sources listed
# below; numbers that could only be read from secondary sources say so.
#
# STATUS: verified on R 4.3.3 by tests/testthat/test-antibiotic-thresholds.R,
# which checks this table against drugDefaults_global.csv.
# -----------------------------------------------------------------------------
#
# THE ANTIBIOTICS' TIME UNTIL THRESHOLD: FREE DRUG AT THE MIC
# ===========================================================
# The antibiotics have no effect site, so "time until threshold" times their
# plasma curve (see "Which concentration is timed" in R/recoveryStates.R).  The
# question it answers is: if no more is given now, how long until the FREE
# concentration falls below the MIC?  That is the time left above the MIC
# (fT > MIC), which is when to redose.  Free drug is what reaches the organism,
# and both the susceptibility breakpoints and the PK/PD targets are stated
# against it.
#
# stanpumpR does not simulate protein binding; each model plots one fixed
# quantity.  Cefazolin's source model is written on UNBOUND concentration, so
# its curve is free drug and its threshold is the MIC.  The others plot TOTAL
# drug (what a laboratory reports), so their threshold is the TOTAL
# concentration at which free drug equals the MIC: MIC / fu, with fu the
# unbound fraction AT THAT LOW LEVEL.  Where binding is saturable the free
# fraction rises with concentration, and the value near the threshold is the
# one that matters, so it is the low-concentration value that is used.
#
# The organism is the one the drug is mainly given against in the setting the
# app models (perioperative prophylaxis, or the indication the drug file
# names), and the MIC is the value the PK/PD literature for that drug targets:
# a susceptible breakpoint or the MIC90 of that organism.  It is a default for
# a susceptible isolate.  Against a known isolate the threshold can be edited
# (Settings -> Drug Thresholds), scaling by Threshold / MIC.
#
# The defaults in inst/extdata/drugDefaults_global.csv (endCe) are this
# table's Threshold column; the test keeps them in step, and the drug's help
# page is generated from it (helpDrugPageHTML() in R/help-drugs.R).


#' The antibiotics' MIC thresholds
#'
#' One row per antibiotic: the organism, the MIC (free drug, mg/L), what the
#' model plots, the unbound fraction at MIC-level concentrations, and the
#' resulting threshold on the plotted curve, which is the drug's default
#' \code{endCe}.
#'
#' @returns a data frame of \code{Drug}, \code{Organism}, \code{MIC},
#'   \code{Plotted} ("unbound" or "total"), \code{FreeFraction} (1 when the
#'   curve is unbound), \code{Saturable}, \code{BindingKd} and
#'   \code{BindingCapacity} (mg/L, the one-site fit of a saturable binding,
#'   NA otherwise), \code{Threshold}, \code{MicSource} and
#'   \code{BindingSource}
#' @keywords internal
antibioticMicTable <- function() antibioticMicTableOnce()

# The table is a constant, and it is built once per process, as
# antibioticMbcTable() is (R/antibioticMbc.R).  The values and their sources
# stay written below, the one place they are read and reviewed.  Shipping the
# built table as a data file instead was weighed and not done (Steven L.
# Shafer's question of 2026-12-28, and his agreement): it would be a second
# copy of clinical numbers to regenerate at every edit, one a pull request
# cannot show the changes of, to save the one build a process still makes.
# One build is 0.5 to 0.9 ms (29 rows of 11 columns), and it was made on every
# call: a model that reads its band (antibioticMbcBand(), through
# antibioticPlottedConcentration()) asks once on every getDrugPK(), and a
# sampled patient of the probability of target attainment is one getDrugPK()
# on the app's path and two from a script or the HTTP endpoint.  Measured that
# day in one process, the two by turns, 400 samples of cefazolin went from
# 2.83 s to 2.55 s on the app's path and from 4.44 s to 3.77 s from a script
# (R/targetAttainment.R, WHAT IT COSTS).  test-antibiotic-thresholds.R holds
# the kept table to a fresh build.
antibioticMicTableOnce <- memoise::memoise(function() antibioticMicTableBuild())

antibioticMicTableBuild <- function()
{
  # The sources are written by name, so that each is checked to land on its
  # own drug.
  micSource <- c(
    # Cefazolin's MIC distribution is inoculum-dependent, not a resistance
    # phenotype: Nannini 2009 (Table 2) found every MSSA isolate inhibited at
    # <= 4 mg/L at the standard inoculum (89/5/6% at <= 1/2/4 mg/L), but at a
    # high inoculum (10^7 CFU/mL) the MIC90 rises to 32 mg/L, with 19% of strains
    # showing a pronounced effect (MIC >= 16, the CLSI nonsusceptibility
    # breakpoint), concentrated in blaZ type A beta-lactamase producers.  Every
    # isolate is methicillin-susceptible; the 2 mg/L threshold is the
    # standard-inoculum MIC90, which is right for routine prophylaxis.  Any
    # breakpoint or MIC-distribution work must carry the inoculum rather than
    # read one number (read on the PDF 2026-12-24; papers/digests/PMID_19487449.md).
    cefazolin     = paste(
      "MIC: EUCAST S. aureus cefazolin ECOFF 2 mg/L (EUCAST guidance on cephalosporins for S. aureus",
      "infections, 2026); MSSA MIC90 2 mg/L at standard inoculum (Nannini EC et al., Antimicrob Agents",
      "Chemother 2009;53:3437-3441); CLSI Enterobacterales S <= 2 mg/L. The unbound target of Eley VA et",
      "al., Anesth Analg 2020;131:199-207."),
    cefalexin     = paste(
      "MIC: MSSA MIC90 4 mg/L (Haynes AS et al., Microbiol Spectr 2022;10:e01039-22), the target of",
      "Haynes AS et al., Antimicrob Agents Chemother 2024;68:e00182-24. No CLSI or EUCAST cefalexin",
      "breakpoint exists for staphylococci."),
    ceftriaxone   = paste(
      "MIC: CLSI M100, 36th ed., 2026 (Enterobacterales: S <= 1, I 2, R >= 4 mg/L) and EUCAST Clinical",
      "Breakpoint Tables v16.1, 2026 (S <= 1, R > 2 mg/L)."),
    clindamycin   = paste(
      "MIC: CLSI M100 / FDA STIC, Staphylococcus spp. (S <= 0.5, I 1-2, R >= 4 mg/L); EUCAST streptococci",
      "A, B, C, G (S <= 0.5). Diekema DJ et al., Open Forum Infect Dis 2019;6(Suppl 1):S47-S53 (96% of",
      "MSSA susceptible)."),
    gentamicin    = paste(
      "MIC: CLSI M100 (from 2023; FDA-recognised) and EUCAST, Enterobacterales S <= 2 mg/L; MIC90 2 mg/L",
      "in 9,809 US isolates (Sader HS et al., Open Forum Infect Dis 2023;10:ofad058)."),
    metronidazole = paste(
      "MIC: EUCAST Clinical Breakpoint Tables v16.1, 2026 (Bacteroides spp.: S <= 4, R > 4 mg/L), as used",
      "for target attainment by da Silva Neto MJJ et al., J Antimicrob Chemother 2021;76:3212-3219;",
      "wild-type B. fragilis MIC50/MIC90 about 0.5/1 mg/L (Boiten KE et al., J Antimicrob Chemother",
      "2024;79:868-874)."),
    tobramycin    = paste(
      "MIC: CLSI M100 (from 2023; FDA-recognised), Enterobacterales S <= 2 mg/L (Sader HS et al., Open",
      "Forum Infect Dis 2023;10:ofad058, Table 1), and EUCAST Clinical Breakpoint Tables v16.1, 2026,",
      "Enterobacterales and Pseudomonas (2) mg/L; MIC90 4 mg/L in 9,809 US Enterobacterales (Sader 2023)",
      "and 8 mg/L in 78 P. aeruginosa from blood (Chamberland S et al., Clin Infect Dis 1992;15:615-628)."),
    amikacin      = paste(
      "MIC: CLSI M100 (from 2023; FDA-recognised), Enterobacterales S <= 4 mg/L (Sader HS et al., Open",
      "Forum Infect Dis 2023;10:ofad058, Table 1; the breakpoint fell from 16 that year); MIC50/MIC90",
      "2/4 mg/L in 9,809 US Enterobacterales (Sader 2023)."),
    linezolid     = paste(
      "MIC: Abdul-Aziz MH et al., Intensive Care Med 2020;46:1127-1153 (pathogens with an MIC of 2 mg/L",
      "or more need higher doses; a trough above 2 mg/L reaches AUC/MIC 80 across the epidemiological MIC",
      "distribution); EUCAST Clinical Breakpoint Tables v16.1, 2026, Staphylococcus S <= 4 mg/L; MIC90",
      "1 mg/L in LEADER 2013 (abstract) and 4 mg/L in 39 MRSA (Shah 2024, Table 1). 2 mg/L sits between."),
    meropenem     = paste(
      "MIC: EUCAST Clinical Breakpoint Tables v16.1, 2026, Enterobacterales and Pseudomonas aeruginosa",
      "(indications other than meningitis) S <= 2 mg/L, and the Merrem label's P. aeruginosa S <= 2 mg/L",
      "(Table 7, for 1 g every 8 hours); MIC90 0.06 mg/L in 9,809 US Enterobacterales (Sader HS et al.,",
      "Open Forum Infect Dis 2023;10:ofad058, Table 2) and 8 mg/L in 2,282 P. aeruginosa (Shortridge D et",
      "al., Microbiol Spectr 2022;10:e0271221, Table 3)."),
    piperacillin  = paste(
      "MIC: EUCAST Clinical Breakpoint Tables v16.1, 2026, Enterobacterales, piperacillin-tazobactam",
      "S <= 8, R > 8 mg/L (tazobactam fixed at 4 mg/L); MIC50/MIC90 2/16 mg/L in 9,809 US",
      "Enterobacterales, 88% susceptible (Sader HS et al., Open Forum Infect Dis 2023;10:ofad058, Table 2)."),
    vancomycin    = paste(
      "MIC: Rybak MJ et al., Am J Health Syst Pharm 2020;77:835-864 (the consensus AUC target assumes",
      "an MIC of 1 mg/L); Diekema DJ et al., Open Forum Infect Dis 2019;6(Suppl 1):S47-S53 (SENTRY:",
      "1 mg/L is the modal MIC and MIC90 of MSSA and MRSA)."),
    colistin      = paste(
      "MIC: EUCAST Clinical Breakpoint Tables v16.1, 2026, Enterobacterales and Acinetobacter spp.",
      "(2) mg/L, the brackets meaning use in combination or with caution; the CLSI clinical breakpoints",
      "of 2016, S <= 2 and R >= 4 mg/L (as quoted by Tsuji BT et al., Pharmacotherapy 2019;39:10-39). Drawn on",
      "Shafer's decision of 2026-11-16 although the line sits above the consensus average target of",
      "about 2 mg/L total, which Tsuji 2019 calls 'a maximum tolerable exposure' (R/drugs_colistin.R)."),
    cefepime      = paste(
      "MIC: EUCAST Clinical Breakpoint Tables v16.1, 2026, Pseudomonas spp., cefepime S <= 0.001,",
      "R > 8 mg/L, so every wild-type isolate up to 8 mg/L is 'susceptible, increased exposure' at the",
      "high dose of 2 g x 3; the line is the top of that range. Enterobacterales: S <= 1, R > 4 mg/L."),
    ceftolozane   = paste(
      "MIC: the susceptible breakpoint of ceftolozane-tazobactam for Pseudomonas aeruginosa, <= 4 mg/L",
      "(tazobactam fixed at 4), 'the breakpoint for susceptibility of both EUCAST and CLSI guidelines'",
      "(Ekkelenkamp MB et al., Antimicrob Agents Chemother 2020;64:e01541-19, full text read); the",
      "Zerbaxa label defers to FDA's STIC page, which recognises the CLSI standard for this organism.",
      "Against 1,209 P. aeruginosa from 35 US hospitals the MIC50 was 0.5 and the MIC90 2 mg/L",
      "(Almarzoky Abuhussain SS et al., J Thorac Dis 2019;11:1896-1902, full text read), so the line,",
      "the top of the susceptible range, sits above most isolates as cefepime's does."),
    teicoplanin   = paste(
      "MIC: the top of the EUCAST teicoplanin MIC distribution for MRSA used by Kim 2024 (Pharmaceutics",
      "16:499, read in full): 0.25 mg/L in 5.6%, 0.5 in 40.4%, 1 in 43.1% and 2 mg/L in 11.0% of 555",
      "isolates, so 2 mg/L is the MIC the drug must still cover."),
    ceftazidime   = paste(
      "MIC: the susceptible breakpoint of ceftazidime-avibactam (avibactam fixed at 4 mg/L) for",
      "Enterobacterales and Pseudomonas aeruginosa, S <= 8 and R > 8 mg/L, 'established by the FDA,",
      "CLSI, and EUCAST' for 2,000/500 mg every 8 h by 2-h infusion (Nichols WW et al., Antimicrob",
      "Agents Chemother 2018;62:e02590-17, abstract); the source's own target, 50% fT > 8 mg/L",
      "(Franzese 2022), which it says 'encompasses the majority of target pathogens'."),
    imipenem      = paste(
      "MIC: 2 mg/L, the imipenem/relebactam MIC breakpoint at which the source assessed target",
      "attainment ('an IPM/REL MIC breakpoint of less than or equal to 2 ug/ml'; Patel M et al., Clin",
      "Transl Sci 2022;15:396-408, read in full), with the imipenem target 30% fT > MIC. The PRIMAXIN",
      "and RECARBRIO labels defer to FDA's STIC page."),
    cefuroxime    = paste(
      "MIC: EUCAST S. aureus cefuroxime ECOFF 4 mg/L (EUCAST guidance on cephalosporins for S. aureus",
      "infections, 2025-02-24, p. 11: MSSA susceptibility inferred for cefuroxime iv 1.5 g x 3), the",
      "surgical-prophylaxis organism, as cefazolin's line is; Alqahtani 2018 simulated 8 mg/L for",
      "Enterobacterales (Steven L. Shafer's choice of organism is open, R/drugs_cefuroxime.R)."),
    levofloxacin  = paste(
      "MIC: 2 mg/L, the EUCAST Streptococcus pneumoniae levofloxacin breakpoint (Clinical Breakpoint",
      "Tables v16.1, 2026: S <= 0.001, R > 2 mg/L, so every susceptible isolate is 'susceptible,",
      "increased exposure' up to 2 mg/L, at the high dose of 0.5 g x 2 iv), the respiratory pathogen",
      "levofloxacin is given for (Steven L. Shafer's choice of organism is open, R/drugs_levofloxacinPreston.R)."),
    moxifloxacin  = paste(
      "MIC: 0.5 mg/L, the EUCAST Streptococcus pneumoniae moxifloxacin breakpoint (Clinical Breakpoint",
      "Tables v16.1, 2026: S <= 0.5, R > 0.5 mg/L, for 0.4 g x 1 oral or iv), the respiratory pathogen",
      "moxifloxacin is given for, as levofloxacin's line is (Steven L. Shafer's choice of organism is",
      "open, R/drugs_moxifloxacin.R)."),
    amoxicillin   = paste(
      "MIC: 1 mg/L, the EUCAST Streptococcus pneumoniae oral amoxicillin breakpoint (Clinical",
      "Breakpoint Tables v16.1, 2026: S <= 0.5, R > 1 mg/L, so isolates up to 1 mg/L are 'susceptible,",
      "increased exposure'), the respiratory pathogen oral amoxicillin is given for; Dalla Rosa 2025",
      "simulated MICs of 0.125-8 mg/L (Steven L. Shafer's choice of organism is open,",
      "R/drugs_amoxicillin.R)."),
    doxycycline   = paste(
      "MIC: 1 mg/L, the EUCAST doxycycline breakpoint for Streptococcus pneumoniae (Clinical Breakpoint",
      "Tables v16.1, 2026: S <= 1, R > 1 mg/L, the same for Staphylococcus spp., Haemophilus influenzae",
      "and Moraxella catarrhalis), the respiratory and skin pathogens oral doxycycline is given for",
      "(Steven L. Shafer's decision of 2026-12-12, R/drugs_doxycycline.R)."),
    azithromycin  = paste(
      "MIC: 0.25 mg/L, the EUCAST azithromycin breakpoint for Streptococcus pneumoniae (Clinical",
      "Breakpoint Tables v16.1, 2026: S <= 0.25, R > 0.25 mg/L, for 0.5 g x 1 oral or iv), the",
      "respiratory pathogen azithromycin is given for (Steven L. Shafer's choice of organism is open,",
      "R/drugs_azithromycin.R)."),
    ciprofloxacin = paste(
      "MIC: 0.5 mg/L, the EUCAST Pseudomonas aeruginosa ciprofloxacin breakpoint (Clinical Breakpoint",
      "Tables v16.1, 2026: S <= 0.001, R > 0.5 mg/L, so every susceptible isolate is 'susceptible,",
      "increased exposure' up to 0.5 mg/L, at the high dose of 0.4 g x 3 iv), the ICU pathogen the",
      "source assessed target attainment against (Guo 2022) (Steven L. Shafer's choice of organism is",
      "open, R/drugs_ciprofloxacin.R)."),
    polymyxinB    = paste(
      "MIC: 2 mg/L, the polymyxin breakpoint for Acinetobacter and the Enterobacterales (CLSI 2016,",
      "S <= 2 and R >= 4 mg/L, as quoted by Tsuji BT et al., Pharmacotherapy 2019;39:10-39; Tang 2023",
      "quotes S <= 2 and R > 2 mg/L), the carbapenem-resistant pathogens polymyxin B is given for; most",
      "of Tang's isolates had an MIC of 1 mg/L (Steven L. Shafer's choice of organism is open,",
      "R/drugs_polymyxinB.R)."),
    fosfomycin    = paste(
      "MIC: 8 mg/L, the EUCAST breakpoint for intravenous fosfomycin against Escherichia coli from",
      "infections originating in the urinary tract (Clinical Breakpoint Tables v16.1, 2026: S <= 8,",
      "R > 8 mg/L), CONTEPO's indication, complicated urinary tract infection (Steven L. Shafer's",
      "choice of organism is open, R/drugs_fosfomycin.R)."),
    trimethoprim  = paste(
      "MIC: 2 mg/L of trimethoprim, the CLSI M100 susceptible breakpoint for trimethoprim-",
      "sulfamethoxazole against Enterobacterales, S <= 2/38, R >= 4/76 mg/L, the combination tested at",
      "1:19 and read on its trimethoprim component (Richter SS et al., J Clin Microbiol",
      "2025;63:e0004825, Table 1, CLSI M100-ED32; read in full, PMC12153288). FDA recognizes the CLSI",
      "standard for Enterobacterales and no breakpoint for staphylococci (FDA STIC page for",
      "trimethoprim-sulfamethoxazole, current as of 02/05/2026). E. coli of the urinary tract, Bactrim's",
      "commonest use (Steven L. Shafer's decision, 2026-12-12)."),
    sulfamethoxazole = paste(
      "MIC: 38 mg/L of sulfamethoxazole, the partner of trimethoprim's 2 mg/L in the CLSI M100",
      "susceptible breakpoint for trimethoprim-sulfamethoxazole against Enterobacterales, S <= 2/38",
      "mg/L (Richter SS et al., J Clin Microbiol 2025;63:e0004825, Table 1; read in full,",
      "PMC12153288); the combination is tested at a fixed 1:19, so the line is where free",
      "sulfamethoxazole reaches its share of a just-susceptible isolate's MIC."),
    ampicillin    = paste(
      "MIC: 2 mg/L, the source's own figure (Reeder JA et al., Antimicrob Agents Chemother",
      "2023;67:e01248-22, Discussion: 'It is worth pointing out that the MIC of 2 mg/L covers the",
      "anticipated breakpoint values of most pathogens commonly seen in head and neck surgery (e.g.,",
      "Streptococcus species and Staphylococcus species)'), the MIC its conclusion is stated at:",
      "'redosing ampicillin-sulbactam every <=4 h can reach the breakpoint of 2 mg/L for ampicillin in",
      "all populations'. The same Discussion names what 2 mg/L does NOT cover, 'certain organisms, like",
      "Enterobacterales', for which the source's Table 3 gives the higher breakpoints each regimen",
      "reaches. EUCAST Clinical Breakpoint Tables v16.1, 2026, gives ampicillin S <= 2 mg/L for",
      "Enterococcus and for streptococci groups A, B, C and G.")
  )
  bindingSource <- c(
    cefazolin     = "Free fraction: not needed, the model plots unbound cefazolin (Komatsu T et al., Antimicrob Agents Chemother 2024;68:e00267-24).",
    cefalexin     = paste(
      "Free fraction: 0.85 (10-15% bound, linear): Keflex prescribing information sec. 12.3; Singhvi SM et",
      "al., J Lab Clin Med 1977;89:414-420 (12.4% by ultrafiltration)."),
    ceftriaxone   = paste(
      "Free fraction: Sanz-Codina M et al., J Antimicrob Chemother 2023;78:380-388, the ultrafiltration",
      "binding fit (Kd 23.7 mg/L, capacity back-calculated as 354 mg/L) in the same six men as the plotted",
      "model: free 1 mg/L at 15.3 mg/L total. Saturable; lower with equilibrium dialysis, higher with low",
      "albumin."),
    clindamycin   = paste(
      "Free fraction: Wulkersdorfer B et al., J Antimicrob Chemother 2021;76:2106-2113, a saturable",
      "alpha-1 acid glycoprotein site (Kd 0.85 mg/L in vivo; capacity 12.7 mg/L back-calculated from the",
      "reported AUC ratio): free 0.5 mg/L at 5.2 mg/L total. Son DS et al., J Vet Pharmacol Ther",
      "1998;21:34-40 (human plasma) gives 5.9."),
    gentamicin    = paste(
      "Free fraction: 1 (no serum binding demonstrable by ultrafiltration under physiological",
      "conditions): Gordon RC et al., Antimicrob Agents Chemother 1972;2:214-216."),
    metronidazole = paste(
      "Free fraction: Dorn C et al., J Antimicrob Chemother 2021;76:2114-2120 (0.964 by ultrafiltration",
      "in adults given 0.5 g for abdominal surgical prophylaxis, independent of concentration)."),
    tobramycin    = paste(
      "Free fraction: 1 (binding -2.1% +/- 1.9% by ultrafiltration of pooled human serum at 5 ug/mL):",
      "Gordon RC et al., Antimicrob Agents Chemother 1972;2:214-216, Table 1."),
    amikacin      = paste(
      "Free fraction: 0.82 (17.6-18.0% bound by ultrafiltration, independent of concentration from 1.4",
      "to 74 mg/L; abstract): Brunnemann SR, Segal JL, Life Sci 1991;49:PL1-5."),
    linezolid     = paste(
      "Free fraction: 0.69 (Zyvox label, sec. 12.3: 'The plasma protein binding of linezolid is",
      "approximately 31% and is concentration-independent')."),
    meropenem     = paste(
      "Free fraction: 0.98 (Merrem label, sec. 12.3: 'The plasma protein binding of meropenem is",
      "approximately 2%')."),
    piperacillin  = paste(
      "Free fraction: 0.70 (Zosyn label, sec. 12.3: 'Both piperacillin and tazobactam are approximately",
      "30% bound to plasma proteins'); Kong D et al., Clin Pharmacokinet 2025;64:107-126 estimated 0.645",
      "from paired total and unbound samples, independent of concentration."),
    vancomycin    = paste(
      "Free fraction: Dejaco A et al., Antimicrob Agents Chemother 2026;70:e01593-25",
      "(0.72 in 706 samples from 228 adult in-patients at 37 C and pH 7.4, independent of",
      "concentration and albumin; 0.70 recommended for clinical use); Stove V et al.,",
      "Ther Drug Monit 2015;37:180-187 (0.725 by equilibrium dialysis)."),
    colistin      = paste(
      "Free fraction: 0.49 (SD 0.11) by ultracentrifugation in 66 critically ill patients, plasma",
      "supplemented with colistin at 2 mg/L: Nation RL et al., Clin Infect Dis 2017;64:565-571."),
    cefepime      = paste(
      "Free fraction: 0.80 (cefepime label, Hospira ANDA 065441, 2024, sec. 12.3: 'The serum protein",
      "binding of cefepime is approximately 20% and is independent of its concentration in serum'; the",
      "source, Barreto 2023, gives the same ~20%)."),
    ceftolozane   = paste(
      "Free fraction: 0.80 (Zerbaxa label, NDA 206829, 2026, sec. 12.3: 'The binding of ceftolozane",
      "and tazobactam to human plasma proteins is approximately 16% to 21% and 30%, respectively';",
      "the upper end, 21%, taken as 20%, as the cefepime row's ~20%)."),
    teicoplanin   = paste(
      "Free fraction: 0.10 (Abdul-Aziz MH et al., Intensive Care Med 2020;46:1127-1153, read in full:",
      "'high plasma protein binding (>= 90%)'; Wang 2023 and Zhang 2020: over 90%), the lower bound of",
      "the binding; total drug is plotted."),
    ceftazidime   = paste(
      "Free fraction: 0.90 (Avycaz label, NDA 206494, 2026, sec. 12.3: 'Less than 10% of ceftazidime",
      "was protein bound. The degree of protein binding was independent of concentration'); the",
      "source's target-attainment simulations assumed 0.85 (Franzese 2022, Methods)."),
    imipenem      = paste(
      "Free fraction: 0.80 (PRIMAXIN label, NDA 050587, 2026, sec. 12.3: 'The binding of imipenem to",
      "human serum proteins is approximately 20%'; RECARBRIO label, NDA 212819, the same)."),
    cefuroxime    = paste(
      "Free fraction: 0.50 (cefuroxime for injection label, Sagent ANDA 064125, revised 3/2025:",
      "'Cefuroxime is approximately 50% bound to serum protein'); the source assumed 40% binding",
      "(Alqahtani 2018, Methods)."),
    levofloxacin  = paste(
      "Free fraction: 0.69 (levofloxacin injection label, Hospira ANDA 090343, revised 9/2024, sec.",
      "12.3: 'levofloxacin is approximately 24 to 38% bound to serum proteins ... independent of the",
      "drug concentration'; 0.69 is the middle of that range)."),
    moxifloxacin  = paste(
      "Free fraction: 0.60 (moxifloxacin injection label, Mylan Institutional ANDA 205833, revised",
      "3/2026, sec. 12.3: 'Moxifloxacin is approximately 30-50% bound to serum proteins, independent of",
      "drug concentration'; 0.60 is the middle of that range)."),
    amoxicillin   = paste(
      "Free fraction: 0.80 (amoxicillin label, Sandoz ANDA 064076, revised 11/2026, sec. 12.3: 'In",
      "blood serum, amoxicillin is approximately 20% protein-bound'; the source assumed the same)."),
    doxycycline   = paste(
      "Free fraction: 0.10 (Pal A et al., Br J Clin Pharmacol 2018;84:2625-2633, abstract: 'Correcting",
      "for plasma protein binding (~90%)'; the US labels say only that tetracyclines are bound 'in",
      "varying degree'). At 0.10 the line sits at 10 mg/L of total doxycycline, above the whole curve",
      "at the usual doses; the binding of the tetracyclines rises with the concentration (Portugal FR",
      "et al., J Vet Pharmacol Ther 2023;46:112-118), so the line is uncertain; drawn on Steven L.",
      "Shafer's decision of 2026-12-12, R/drugs_doxycycline.R)."),
    azithromycin  = paste(
      "Free fraction: saturable, falling from 51% bound at 0.02 mcg/mL to 7% at 2 mcg/mL (Zithromax",
      "label, Pfizer, NDA 050711, revised 7/2026, sec. 12.3); one site through those two points (Kd",
      "0.134 mg/L, capacity 0.150 mg/L, Claude's fit) gives free 0.25 mg/L at 0.35 mg/L total."),
    ciprofloxacin = paste(
      "Free fraction: 0.70 (CIPRO label, Bayer, 2026, sec. 12.3: 'The binding of ciprofloxacin to serum",
      "proteins is 20% to 40%'; 0.70 is the middle of that range; the injection labels print none)."),
    polymyxinB    = paste(
      "Free fraction: 0.42, the median unbound fraction in plasma of 24 critically ill patients",
      "(Sandri AM et al., Clin Infect Dis 2013;57:524-531, abstract; the label prints none)."),
    fosfomycin    = paste(
      "Free fraction: 1 (CONTEPO label, Meitheal, NDA 212271, 2025, sec. 12.3: 'Fosfomycin is not",
      "bound to plasma proteins')."),
    trimethoprim  = paste(
      "Free fraction: 0.56 (BACTRIM label, Sun Pharmaceutical, NDA 017377, 2025, Clinical",
      "Pharmacology: 'Approximately 70% of sulfamethoxazole and 44% of trimethoprim are bound to",
      "plasma proteins')."),
    sulfamethoxazole = paste(
      "Free fraction: 0.30 (BACTRIM label, Sun Pharmaceutical, NDA 017377, 2025, Clinical",
      "Pharmacology: 'Approximately 70% of sulfamethoxazole and 44% of trimethoprim are bound to",
      "plasma proteins')."),
    # [decision] for Steven L. Shafer: Reeder's 0.82 against the label's 0.72.
    # The reasoning, and two notes for whoever settles it, are in the header of
    # R/drugs_ampicillin.R under THE FREE FRACTION.
    ampicillin    = paste(
      "Free fraction: 0.82, the value the source's own Monte Carlo used (Reeder JA et al., Antimicrob",
      "Agents Chemother 2023;67:e01248-22, Methods: 'Monte Carlo simulations for free fraction of",
      "ampicillin was set to 0.82', citing Rolinson GN and Sutherland R, 1965, which has not been read",
      "here). The UNASYN label disagrees (Roerig, DailyMed setid 155c7ec0, revised 7/2026: 'Ampicillin",
      "has been found to be approximately 28% reversibly bound to human serum protein', a free fraction",
      "of 0.72, which would put the line at 2.8 mg/L); the source's own value is used because the 2 mg/L",
      "MIC is the source's, computed at that free fraction.")
  )

  x <- data.frame(
    Drug = c("cefazolin", "cefalexin", "ceftriaxone", "clindamycin",
             "gentamicin", "metronidazole", "tobramycin", "amikacin", "linezolid", "meropenem",
             "piperacillin", "vancomycin", "colistin", "cefepime", "ceftolozane", "teicoplanin", "ceftazidime", "imipenem",
             "cefuroxime", "levofloxacin", "moxifloxacin", "amoxicillin", "doxycycline", "azithromycin", "ciprofloxacin", "polymyxinB", "fosfomycin",
             "trimethoprim", "sulfamethoxazole", "ampicillin"),
    Organism = c(
      "Staphylococcus aureus, methicillin-susceptible (MSSA)",
      "Staphylococcus aureus, methicillin-susceptible (MSSA)",
      "Enterobacterales (E. coli, Klebsiella, Proteus)",
      "Staphylococcus aureus and other staphylococci",
      "Enterobacterales (E. coli, Klebsiella)",
      "Bacteroides fragilis group",
      "Enterobacterales and Pseudomonas aeruginosa",
      "Enterobacterales (E. coli, Klebsiella)",
      "Staphylococcus aureus, including MRSA",
      "Enterobacterales and Pseudomonas aeruginosa",
      "Enterobacterales (E. coli, Klebsiella, Enterobacter)",
      "Staphylococcus aureus, including MRSA",
      "Enterobacterales and Acinetobacter baumannii",
      "Pseudomonas aeruginosa",
      "Pseudomonas aeruginosa",
      "Staphylococcus aureus, including MRSA",
      "Enterobacterales and Pseudomonas aeruginosa",
      "Enterobacterales and Pseudomonas aeruginosa",
      "Staphylococcus aureus, methicillin-susceptible (MSSA)",
      "Streptococcus pneumoniae",
      "Streptococcus pneumoniae",
      "Streptococcus pneumoniae",
      "Streptococcus pneumoniae",
      "Streptococcus pneumoniae",
      "Pseudomonas aeruginosa",
      "Acinetobacter baumannii and Enterobacterales, carbapenem-resistant",
      "Escherichia coli (urinary tract)",
      "Enterobacterales (Escherichia coli, urinary tract)",
      "Enterobacterales (Escherichia coli, urinary tract)",
      "Streptococcus and Staphylococcus species (head and neck surgery)"
    ),
    MIC = c(2, 4, 1, 0.5, 2, 4, 2, 4, 2, 2, 8, 1, 2, 8, 4, 2, 8, 2, 4, 2, 0.5, 1, 1, 0.25, 0.5, 2, 8, 2, 38, 2),
    Plotted = c("unbound", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total",
                "total", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total", "total",
                "total", "total", "total"),
    FreeFraction = c(1, 0.85, 0.065, 0.096, 1, 0.96, 1, 0.82, 0.69, 0.98, 0.70, 0.70, 0.49, 0.80, 0.80, 0.10, 0.90, 0.80, 0.50, 0.69, 0.60, 0.80, 0.10, 0.72, 0.70, 0.42, 1, 0.56, 0.30, 0.82),
    Saturable = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
    # The one-site binding fits named in the binding sources, total = free +
    # capacity x free / (Kd + free); FreeFraction is that map's free / total
    # at the MIC, which is what puts the threshold on the curve.
    BindingKd       = c(NA, NA, 23.7, 0.85, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, 0.134, NA, NA, NA, NA, NA, NA),
    BindingCapacity = c(NA, NA, 354, 12.7, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, 0.150, NA, NA, NA, NA, NA, NA),
    Threshold = c(2, 4.7, 15, 5.2, 2, 4.2, 2, 4.9, 2.9, 2, 11.4, 1.4, 4.1, 10, 5, 20, 8.9, 2.5, 8, 2.9, 0.83, 1.25, 10, 0.35, 0.71, 4.8, 8, 3.6, 127, 2.4),
    MicSource = unname(micSource),
    BindingSource = unname(bindingSource),
    stringsAsFactors = FALSE
  )
  stopifnot(identical(names(micSource), x$Drug),
            identical(names(bindingSource), x$Drug))
  x
}


#' One antibiotic's MIC threshold row
#'
#' @param drug a drug name
#' @returns the drug's row of \code{antibioticMicTable()} as a list, or NULL
#'   when the drug is not an antibiotic in the table
#' @keywords internal
antibioticMic <- function(drug)
{
  x <- antibioticMicTable()
  i <- match(drug, x$Drug)
  if (is.na(i)) return(NULL)
  as.list(x[i, ])
}


#' Where a free antibiotic concentration lies on the plotted curve
#'
#' Maps a FREE (unbound) concentration, in mg/L, onto the quantity the drug's
#' model plots: itself when the curve is unbound, free / fu when binding is
#' linear, and through the one-site binding fit, total = free + capacity x
#' free / (Kd + free), when it saturates.  This is how a free-drug MIC or MBC
#' becomes a line or a band on a curve of total drug.
#'
#' @param drug an antibiotic in \code{antibioticMicTable()}
#' @param free free concentrations, mg/L
#' @returns the matching concentrations on the plotted curve, mg/L
#' @keywords internal
antibioticPlottedConcentration <- function(drug, free)
{
  m <- antibioticMic(drug)
  if (is.null(m)) stop("not an antibiotic in antibioticMicTable(): ", drug)
  if (m$Plotted == "unbound") return(free)
  if (isTRUE(m$Saturable)) return(free + m$BindingCapacity * free / (m$BindingKd + free))
  free / m$FreeFraction
}
