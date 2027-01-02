UNIT_YEAR <- 1
UNIT_MONTH <- 0.08333333 # 1/12
UNIT_KG <- 1
UNIT_LB <- 0.453592
UNIT_CM <- 1
UNIT_INCH <- 2.54

SEX_MALE <- "male"
SEX_FEMALE <- "female"
SEX_VALUES <- c(SEX_MALE, SEX_FEMALE)

# Which plasma curve a drug's tPeak was observed against.  getDrugPK() solves
# ke0 so the effect site peaks at tPeak, and the answer depends on whether the
# observation followed an intravenous bolus or an oral dose.
ROUTE_IV <- "IV"
ROUTE_PO <- "PO"
ROUTE_IM <- "IM"
ROUTE_IN <- "IN"
ROUTE_SL <- "SL"
# Regional anesthesia: a local anesthetic injected into tissue (a peripheral
# nerve block or a wound infiltration), absorbed first-order from the tissue
# into the systemic circulation.
ROUTE_RA <- "RA"
# Subcutaneous injection (the incretin peptides, the insulins, the
# low-molecular-weight heparins and fondaparinux): absorbed
# first-order from a tissue depot, as an RA dose is.  The engines carry both
# on the same internal tissue-depot states ("RA" in getDrugPK() and the
# engines), which is why a drug may offer SC or RA but not both; see
# TISSUE_ROUTES.  An SC drug writes its absorption as ka_SC,
# bioavailability_SC and tlag_SC (optionally ka_SC_slow, fraction_SC_slow and
# tlag_SC_slow for a second, slower depot), and getDrugPK() moves them onto
# the tissue-depot fields.  (Claude Code, 2026-10-17, at the request of
# Steven L. Shafer.)
ROUTE_SC <- "SC"
# Transdermal (a patch; scopolamine, R/drugs_scopolamine.R): the patch
# delivers drug into the skin at a constant rate while it is worn, and the
# skin releases it first-order into the circulation, also after the patch is
# removed.  Carried on the same tissue depot: the patch is a rate into it
# ("mg/day TD", tdRateUnits), so applying a patch is a rate row and removing
# it a 0 rate, which the plot's Stop writes.  A TD model writes its release
# from the skin as ka_TD (and bioavailability_TD, tlag_TD), which getDrugPK()
# moves onto the tissue-depot fields.  (Claude Code, 2026-11-13, at the
# request of Steven L. Shafer.)
ROUTE_TD <- "TD"
TISSUE_ROUTES <- c(ROUTE_RA, ROUTE_SC, ROUTE_TD)
TPEAK_ROUTES <- c(ROUTE_IV, ROUTE_PO)

# Every route a dose can take, in the order the units dropdowns list them.  A
# dose's route is carried by its Units string; see doseRoute() in R/routes.R.
DOSE_ROUTES <- c(ROUTE_IV, ROUTE_PO, ROUTE_SL, ROUTE_IM, ROUTE_IN, ROUTE_RA,
                 ROUTE_SC, ROUTE_TD)

# CYP2D6 metaboliser phenotype.  Four categories, using the CPIC terms the
# genotyping laboratories report, rather than the three the UI carried before
# any drug used them.  "normal" is the reference: a drug's formation parameters
# are published relative to it.
CYP2D6_POOR         <- "poor"
CYP2D6_INTERMEDIATE <- "intermediate"
CYP2D6_NORMAL       <- "normal"
CYP2D6_ULTRARAPID   <- "ultrarapid"
CYP2D6_VALUES  <- c(CYP2D6_POOR, CYP2D6_INTERMEDIATE, CYP2D6_NORMAL,
                    CYP2D6_ULTRARAPID)
CYP2D6_DEFAULT <- CYP2D6_NORMAL

# CYP2C19 metaboliser phenotype.  The five CPIC categories the genotyping
# laboratories report (Lima et al., Clin Pharmacol Ther 2021;109:1417-1423),
# read by the antidepressants whose published clearance depends on it
# (escitalopram, citalopram).  "normal" is the reference.  A source that
# pooled several of these (Akil 2016: "EM/RM" and "IM/PM") maps each of the
# five onto its own groups in the drug file, and says so there.
CYP2C19_POOR         <- "poor"
CYP2C19_INTERMEDIATE <- "intermediate"
CYP2C19_NORMAL       <- "normal"
CYP2C19_RAPID        <- "rapid"
CYP2C19_ULTRARAPID   <- "ultrarapid"
CYP2C19_VALUES  <- c(CYP2C19_POOR, CYP2C19_INTERMEDIATE, CYP2C19_NORMAL,
                     CYP2C19_RAPID, CYP2C19_ULTRARAPID)
CYP2C19_DEFAULT <- CYP2C19_NORMAL

# CYP2B6 metaboliser phenotype, the five CPIC categories (Robinson et al.,
# Clin Pharmacol Ther 2024;116:932-938, Table 1), read by the models that name
# it (methadone, whose hepatic clearance of each enantiomer depends on it;
# R/drugs_methadone.R).  "normal" (*1/*1) is the reference: Henthorn and
# Kharasch fitted their typical values in normal metabolisers.  CPIC's rapid
# and ultrarapid categories carry no transportable estimate for methadone, so
# a model may legitimately give them the normal metaboliser's parameters; the
# drug file says so where it does.
CYP2B6_POOR         <- "poor"
CYP2B6_INTERMEDIATE <- "intermediate"
CYP2B6_NORMAL       <- "normal"
CYP2B6_RAPID        <- "rapid"
CYP2B6_ULTRARAPID   <- "ultrarapid"
CYP2B6_VALUES  <- c(CYP2B6_POOR, CYP2B6_INTERMEDIATE, CYP2B6_NORMAL,
                    CYP2B6_RAPID, CYP2B6_ULTRARAPID)
CYP2B6_DEFAULT <- CYP2B6_NORMAL

# OPIOID TOLERANCE, the Patient Profile's Opioid tolerance field: each
# opioid's MEAC is multiplied by the factor (Steven L. Shafer, 2026-10-28), so
# the % MEAC panel and overlay, the MEAC sum, the propofol-opioid interaction
# and the opioid-MAC interaction all see a tolerant patient's opioid as less
# effective, and so are its shaded band and its time-until-threshold value
# (recalculatePK(); an opioid without a MEAC is left alone).
OPIOID_TOLERANCE_FACTORS <- c(none = 1, mild = 1.5, somewhat = 2, high = 3)
OPIOID_TOLERANCE_VALUES  <- names(OPIOID_TOLERANCE_FACTORS)
OPIOID_TOLERANCE_DEFAULT <- "none"

# CYP2C9 DIPLOTYPE, read by the models that name it: meloxicam, whose genotype
# effect on clearance is estimated per allele (Aoyama 2017), and phenytoin,
# which maps the diplotype to a maximal-elimination-rate multiplier through the
# CPIC activity score (Karnes et al., Clin Pharmacol Ther 2021;109:302-309;
# Odani 1997 measured the *1/*3 effect).  The six common *1/*2/*3 diplotypes;
# *1/*1 (two normal-function alleles) is the reference.  Kept apart from CYP2D6
# and CYP2C19, and from any drug interaction: each is its own field.
#
# The default is *1/*1, the most common diplotype (77% of controls and 67% of
# an anticoagulation clinic in Moridani et al., Clin Biochem 2006;39:606-612),
# by Steven L. Shafer's decision (2026-10-31).  The vitamin-K antagonists
# (warfarin, fluindione, acenocoumarol) read this field too, and for them
# *1/*1 predicts the SMALLEST INR rise, the opposite of the most-sensitive rule
# VKORC1_DEFAULT and CYP4F2_DEFAULT follow; the help page (patient-profile.md,
# "The CYP2C9 default") says a warfarin patient should be genotyped, that the
# choice of rule is a subjective judgement, and invites clinicians' feedback.
CYP2C9_VALUES  <- c("*1/*1", "*1/*2", "*1/*3", "*2/*2", "*2/*3", "*3/*3")
CYP2C9_DEFAULT <- "*1/*1"

# VKORC1 -1639G>A GENOTYPE (rs9923231), read by the models that name it: the
# library warfarin model, where AA lowers the S-warfarin C50 x0.725 against GA
# or GG (Xue 2017); the Hamberg 2007 companion, where the genotype sets the
# EC50 outright (GG 4.61, GA 3.02, AA 2.20 mg/L; R/alternativeModels.R); and
# fluindione and acenocoumarol, where AA is the source's sensitive reference
# and a G allele RAISES the C50, x1.30 and x2.29 (R/drugs_fluindione.R).  Three
# genotypes.  Its own Patient Profile field, kept apart from the CYP phenotypes.
#
# The default is AA, which is the most sensitive genotype in all four models,
# by Steven L. Shafer's decision (2026-10-28): the rule CYP4F2_DEFAULT already
# follows, that an unentered genotype should predict the LARGER INR rise, so a
# dose chosen from the curve errs toward underdosing.  An underdose at the
# start of therapy is corrected by raising the dose; an overdose risks
# bleeding, the vitamin-K antagonists' primary toxicity, and may need reversal
# with vitamin K.  Warfarin is uniquely dangerous, which makes the conservative
# choice doubly justified here.  (This differs from CYP2C9_DEFAULT, where one
# field is shared with phenytoin and meloxicam and the default is the most
# likely genotype, *1/*1.  VKORC1 is read by vitamin-K antagonists only.)
#
# ANCESTRY.  The -1639A allele frequency differs greatly between populations,
# from a tenth of alleles to nine tenths in the cohort below, so the genotype
# is worth setting from the patient's ancestry when it has not been measured
# (the measured genotype is always better than either).  In the International
# Warfarin Pharmacogenetics Consortium cohort of 4886 chronic warfarin users
# (Limdi NA, Wadelius M, Cavallari L et al., Blood 2010;115:3827-3834, Table 3,
# doi 10.1182/blood-2009-12-255992) the A allele frequency was 91.0% in 641
# Asian, 37.8% in 681 White and 10.1% in 368 Black patients (the paper's own
# group labels).  The Asian group EXCLUDES South Indians: its 91 Indian
# subjects had substantially different VKORC1 allele frequencies and were left
# out of every analysis, so the Asian figure does not describe them and the
# cohort gives none for a South Indian or other South Asian patient.  Within
# each group the paper found the haplotype distribution consistent across
# geographically separated populations.  Under Hardy-Weinberg those give an
# AA/GA/GG distribution of about 83/16/1% in Asian, 14/47/39% in White and
# 1/18/81% in Black patients.  So the AA default is also the commonest
# genotype in that Asian group -- Xue 2017's own 264 Chinese patients were
# 82.6% AA, 17.0% GA and 0.4% GG, within a point of that expectation -- while
# the most likely single genotype is GG in a Black patient and GA in a White
# one.  These are group frequencies -- population context for an unmeasured
# genotype, never a finding about a patient.
VKORC1_VALUES  <- c("GG", "GA", "AA")
VKORC1_DEFAULT <- "AA"

# CYP4F2 rs2108622 (1297C>T, V433M) GENOTYPE, read only by the library warfarin
# (Xue 2017), where a C allele (CC or CT) lowers the S-warfarin C50 x0.770
# against TT: the T allele's enzyme oxidises less vitamin K1, so a T/T patient
# needs more warfarin.  Its own Patient Profile field.
# The default is CC, the most sensitive genotype, by Steven L. Shafer's
# decision (2026-10-27): when the genotype is not entered, the model should
# predict the LARGER INR rise, so that a dose chosen from the curve errs toward
# underdosing.  An underdose at the start of therapy is corrected by raising
# the dose; an overdose risks bleeding, warfarin's primary toxicity, and may
# need reversal with vitamin K.  (Xue's Table S6 offers x0.783 for an unknown
# CYP4F2, nearly the same C50; CC gives x0.770.)
CYP4F2_VALUES  <- c("CC", "CT", "TT")
CYP4F2_DEFAULT <- "CC"

# Baseline serum osmolality, mOsm/kg, before any osmotic agent is given.  Read
# only by models that declare an `osmolality` argument (mannitol), which add
# their own contribution on top of it.  The default, 280, is within the normal
# adult range (about 275 to 295); the user enters the patient's measured value.
OSMOLALITY_DEFAULT <- 280

# The significant figures the hover gives the concentration on a drug's panel:
# two, as it always has, and four on a panel that plots the serum osmolality
# (an osmotic agent: mannitol).  An osmolality is the patient's own 290 or so
# plus the drug's 5 to 30, so two figures round it to the nearest 10 mOsm/kg:
# the peak of a 5-minute dose, 316, read "320", the top of the band, where
# its scenario's page says 316, and 296 and 304 both read "300" (Devin's
# browser check of PR 1485, 2026-12-30).  Four give a tenth of a mOsm/kg,
# which is what the help pages quote.  The four is Claude's choice.
# hoverConcentrationDigits() in R/utils-time-display.R reads both.
HOVER_CONCENTRATION_DIGITS <- 2
HOVER_OSMOLALITY_DIGITS <- 4

# Remifentanil switches from Eleveld's model to Kim's obesity model at BMI 30,
# but only from this age: Kim's subjects were adults (20 to 85 years), while
# Eleveld's model was fitted down to infancy (R/drugs_remifentanil.R).
REMIFENTANIL_KIM_MIN_AGE <- 18
MIN_OSMOLALITY <- 200
MAX_OSMOLALITY <- 400

# Serum creatinine, mg/dL, for the renally cleared models.  Optional: when the
# patient's is not entered (NULL, or NA from an empty field) each model uses
# the assumed normal value for the patient's age and sex (R/renalFunction.R).
MIN_CREATININE <- 0.2
MAX_CREATININE <- 15

# Gestational age at birth, weeks, for the neonatal models whose clearance
# matures with postmenstrual age (dobutamineNeonatal).  Optional: when it is
# not entered (NULL, or NA from an empty field) the birth is taken as at term,
# GESTATIONAL_AGE_TERM.  Postmenstrual age is this plus the postnatal age
# (postmenstrualAge()).  Read only by models that name `gestationalAge`.
GESTATIONAL_AGE_TERM <- 40
MIN_GESTATIONAL_AGE <- 22
MAX_GESTATIONAL_AGE <- 44

# Serum albumin, g/dL, for the models with an albumin covariate (methotrexate,
# Ibarra 2023; methotrexatePediatric, Taylor 2023; Steven L. Shafer,
# 2026-11-06).  Optional: when it is not entered (NULL, or NA from an empty
# field) each model holds its own reference value.  Read only by models that
# name `albumin`.  The bounds take in any albumin a laboratory reports (the
# severest hypoalbuminaemia reaches about 1 g/dL, and few labs report above
# 5.5); the lower bound is also the floor a power of albumin sees, so the
# term stays finite.
MIN_ALBUMIN <- 0.5
MAX_ALBUMIN <- 6

# Serum aspartate aminotransferase (AST), U/L, for the models with an AST
# covariate (epirubicin, Ralph 2003; Steven L. Shafer, 2026-11-10).  Optional:
# when it is not entered each model holds its own reference value.  Read only
# by models that name `ast`.  The bounds take in what a laboratory reports
# (1 U/L to the 5000 U/L of a fulminant hepatitis); a model guards its own
# term within the range its source studied.
MIN_AST <- 1
MAX_AST <- 5000

# Each covariate's units, as its own selector spells them, keyed by the
# factor that selector holds (covariateRangeMessage()).  The first is the
# app's own unit, which a factor outside the list falls back to.
AGE_UNIT_LABELS    <- list("1" = "yr", "0.08333333" = "mo")
WEIGHT_UNIT_LABELS <- list("1" = "kg", "0.453592" = "lb")
HEIGHT_UNIT_LABELS <- list("1" = "cm", "2.54" = "in")

MIN_AGE <- 0
MAX_AGE <- 90
# The youngest age the adult-fitted covariate terms see.  Several models carry
# age as a negative power ((age / 65)^-0.429, say), which is infinite at an age
# of 0 (a legal entry) and steep in infancy, where none of them was fitted; a
# child below this age receives the term's value at this age, as buprenorphine
# already does (BUPRENORPHINE_MIN_AGE).  Read by apixaban, rivaroxaban,
# fondaparinux, paroxetine and citalopram, and by egfrMDRD() in
# R/renalFunction.R.
# The rule (AGENTS.md): every age term floors here unless the PK study
# explicitly permits a lower floor, which is then the youngest age the source
# studied; valproate's, fitted from 0.1 years, is the example
# (VALPROATE_MIN_AGE).
ADULT_AGE_TERM_FLOOR <- 18
MIN_WEIGHT <- 0.1
MAX_WEIGHT <- 500
# Centimetres.  20 cm is below the shortest extremely premature infant and
# 250 cm above the tallest adult recorded, so neither bound refuses a
# patient; they were 10 and 200, which is not a person at one end and
# refuses real adults at the other (Steven L. Shafer, 2026-12-13, of the
# message that named them: "I think I wrote that quite arbitrarily. Let's
# pick reasonable units in centimeters, and give the unit").  A value
# outside them is refused by checkNumericCovariates(), whose message says
# the bounds in the unit the box is showing.
MIN_HEIGHT <- 20
MAX_HEIGHT <- 250

# default variables
defaultAge <- 50
defaultAgeUnit <- UNIT_YEAR
defaultWeight <- 60
defaultWeightUnit <- UNIT_KG
defaultHeight <- 66
defaultHeightUnit <- UNIT_INCH
defaultSex <- SEX_FEMALE

# Resolution for linear interpolation
RESOLUTION <- 100

# Max number of emails a single session can send out, to limit abuse
EMAIL_SESSION_LIMIT <- 25

# What the Export panel says where this deployment cannot send mail
# (emailAvailable()): either no credentials, or email_enabled FALSE.  It says
# that it is the deployment rather than something the user has done, and
# points at the three downloads, which are unaffected.  It replaced "Please
# ask admin to set email username and password in app configuration", which
# sends a clinician to find an administrator who, on a host whose mail ports
# are blocked, could do nothing about it (Steven L. Shafer, 2026-12-14; the
# blocked ports are docs/audits/ui-soak/README.md).  The reason is said on the
# server's log at startup instead, where whoever can act on it will see it.
# The longest `public_url` an email's link is built on (emailLinkBase()), and
# the value of that setting that means the email carries no link.  A word,
# because an environment variable set to the empty string reads as unset.
EMAIL_LINK_BASE_MAX <- 200L
EMAIL_LINK_NONE <- "none"
EMAIL_UNAVAILABLE_MESSAGE <- paste(
  "Email is not available on this deployment.",
  "The three files above can still be downloaded."
)

# What the browser is told when Export's email fails; the exception itself
# (an SMTP diagnostic, a path) goes to the server's log (sendSlide()).
EMAIL_FAILURE_MESSAGE <- paste0(
  "The slide could not be sent. The server's log has the details; ",
  "please try again later, or tell the app's maintainer.")
# And when one of its downloads could not be written (app_server()'s
# exportDownload()); the exception goes to the server's log in the same way.
EXPORT_FAILURE_MESSAGE <- paste0(
  "The file could not be made. The server's log has the details; ",
  "please try again later, or tell the app's maintainer.")
# The email's SMTP send: attempts, and seconds allowed to connect and
# for each attempt as a whole (curl's connecttimeout and timeout).  Measured
# against an address that never answers: emayili's and curl's defaults held
# the R process 80 s here, and up to 25 minutes (5 x 300 s) where a dropped
# packet is never refused, with no limit at all on a server that answers and
# then stalls; these give up within 2 x 15 s on the first and 2 x 60 s on the
# second.
EMAIL_SMTP_ATTEMPTS <- 2L
EMAIL_SMTP_CONNECT_TIMEOUT <- 15L
EMAIL_SMTP_TIMEOUT <- 60L

MAX_DOSE_ROWS <- 500L
MAX_EVENT_ROWS <- 100L
MAX_TARGET_ROWS <- 20L
MAX_DOSE_VALUE <- 1e9
# The longest drug name the Drug Thresholds dialog draws whole
# (drugThresholdsModal()).  Measured in the browser at 1280x712: the Drug
# cell holds 352 px at the dialog's ordinary 500 px, and the library's
# longest name, levodopaEntacaponeIntestinalGel, draws 252 px at 31
# characters, about 8.1 px a character.  A library name past this needs the
# dialog measured again, not this number raised.
THRESHOLD_DIALOG_NAME_CHARS <- 40L
# What a dialog says when it would write the dose table over edits not yet
# applied (commitDoseTable(); Carbon's second repository audit, A2-F18)
DOSE_TABLE_UNAPPLIED_MESSAGE <- paste(
  "The dose table has changes that have not been applied.",
  "Click Apply Changes, or undo them, and then try again.")
# The most units one Drug Library edit may add, each of which is simulated
# once (drugLibraryUnitProblems(); typically 0.01 s each, at most 1.5 s)
DRUG_LIBRARY_MAX_NEW_UNITS <- 40L
# The Help search box's maxlength, which the server holds its value to as
# well: the browser's limit is the page's to keep, not the server's
# (Carbon's third UI audit, 2026-11-15, M5)
HELP_SEARCH_MAX_CHARS <- 100L
# The Help search's full-text index takes about 20 s to build (35 s on
# shinyapps.io), so it is built in slices of about this many seconds between
# the server's other work (helpSearchIndexBuild()), each slice scheduled this
# long after the last.  The gap must be above 0: later::run_now() runs every
# callback due, so slices scheduled at 0 would all run in one call and hold
# the worker for the whole build.
# The Physiology help page's four simulated tables, as they are keyed in
# .physiologyCache (helpPhysiologyTablesBuild(), helpPhysiologyTablesSlice())
PHYSIOLOGY_TABLE_KEYS <- c("propofolTable", "gasTable", "temperatureTable", "altitudeTable")

# What the Physiology page shows in place of a simulated table that the
# background build has not reached yet (withPhysiologyTablesDeferred()).
# The page is rendered again when the build lands.
PHYSIOLOGY_TABLES_PREPARING <- paste(
  "*This table is simulated by the gas engine itself and is being prepared.",
  "It takes about a minute on a server that has just started, and it appears",
  "here when it is ready.*")

# The Physiology help page, whose tables those are
HELP_PHYSIOLOGY_PAGE <- "models/physiology"

HELP_SEARCH_SLICE_SECONDS <- 0.25
HELP_SEARCH_SLICE_GAP_SECONDS <- 0.02
# The full index as the deploy workflows build it, shipped beside config.yml
# (helpSearchIndexWrite(), helpSearchIndexShipped()), and the version of its
# layout: a file of another version is not read
HELP_SEARCH_INDEX_FILE <- "help-search-index.rds"
HELP_SEARCH_INDEX_FORMAT <- 1L
MAX_PLOT_WIDTH <- 4096L
MIN_PLOT_WIDTH <- 100L
MAX_YAXIS_HEIGHT <- 350L
MIN_YAXIS_HEIGHT <- 150L

# simulationPlot()'s layout, measured on its own renders (2026-11-02, ragg at
# 72 dpi, renderPlot()'s default and what the app draws at, so a point is a
# pixel; 18 drugs, Y axis height 150 and 200, plot widths 800 and 1200).
# "<- Threshold" (geom_text size 3, about 8.5 pt) spans about 51 pt past the
# panel edge; THRESHOLD_LABEL_PT clears it.
THRESHOLD_LABEL_PT <- 56
# The panel strips' text: 18 pt as before, made smaller only as far as the
# longest line needs to fit the panel height (stripTextSize()).
#
# THAT SIZE IS AN ESTIMATE, AND THE DRAWING SETTLES IT (2027-01-02): these
# constants were measured in a cloud container, whose default sans font is
# Inter, on plots drawn at the width they were laid out for.  The hosts draw
# in DejaVu Sans, which is wider ("dexmedetomidine" 163 px at 18 pt, 0.61 em),
# what is not panel runs from 205 to 300 px with the legend's widest entry,
# and until that day the app laid every plot out for 32 px more than it drew
# it at (watchPlotWidth() in inst/www/app.js).  So the strips fit their text
# to the panel as they are drawn, on the device's own font (facetFitStrips(),
# R/stripFit.R), and what is chosen here is the size the strips' column is
# laid out for and the most the text is drawn at.
STRIP_TEXT_MAX_SIZE <- 18
STRIP_TEXT_MIN_SIZE <- 10
# Width of one character of the strip font in ems: "remifentanil" is 100 px
# and "dexmedetomidine" 152 px at 18 pt in Inter, 0.46 and 0.56 em; 0.6 is the
# safe side there, and about what DejaVu Sans takes (0.61 for that name).
STRIP_CHAR_EM <- 0.6
# The share of a panel's height a strip's longest line may take, in the
# estimate and in the drawing alike
STRIP_PANEL_SHARE <- 0.95
# The smallest size the drawing shrinks a strip's text to.  Below the
# estimate's own floor (STRIP_TEXT_MIN_SIZE), which breaks a name onto more
# lines rather than go under it: the drawing cannot break a line, and text
# that is small and whole is read where text with its ends cut off is not.
STRIP_FIT_MIN_SIZE <- 6
# How many times the drawing measures and fits: once by proportion, and again
# where a device's text did not scale exactly with its size
STRIP_FIT_PASSES <- 4L
# What is not panel across the plot's width (Y axis strips and labels on the
# left, the legend on the right), without the threshold labels' gap: 233 to
# 240 px at both widths and heights, where simulationPlot() reserves 200 for
# it in the aspect ratio.  And the gap between panels (panel.spacing, 2 lines
# of 11 pt).
PLOT_FURNITURE_PX <- 245
PANEL_SPACING_PX <- 22
# That furniture was measured with strips of two lines, a name and its units.
# Each further line of the widest strip comes out of the panels' width, and
# with the fixed aspect ratio out of their height: 19.5 px for a line of 18 pt
# (1.08 em), measured 2027-01-02 on the sevoflurane wash-in, where the agent's
# strip has three lines when both of its lines are drawn and the panels came
# out 9.5 px shorter, enough to cut the ends off "MAC equivalents".  1.5 em
# is allowed for each, not 1.08: on a plot with the gases' long legend the
# furniture is some 60 px more than the constant above, which the two-line
# strips get away with only because their text stops at 18 pt, and a strip
# with a further line has no such slack (stripExtraLinesPx()).
STRIP_LINES_MEASURED <- 2L
STRIP_EXTRA_LINE_EM <- 1.5
MAX_DRUGNAME_LENGTH <- 128L
MAX_TIME_STRING_LENGTH <- 32L
MAX_UNIT_STRING_LENGTH <- 32L

# The longest string a bookmark link may put into a control
# (restoredInputValues(), R/bookmark-restore.R).  The page's own text boxes
# are the Procedure start (HH:MM), the email recipient and the email comment,
# and the comment is the long one; 4,096 bytes is past any of them and short
# enough that a link cannot load a control with a megabyte of text on a host
# whose page build never saw the query string, and so never refused it.
MAX_BOOKMARK_INPUT_CHARS <- 4096L

# The most doses the scheduled rows of a dose table may expand to over the
# plot (scheduledDoseCount()).  Each repeat is simulated and puts a point on
# the time line: eight q4h drugs over 52 weeks were 17,472 doses and about
# 245,000 points per drug, and with the time until threshold and the
# peripheral compartments on the session needed more memory than a
# shinyapps.io worker has, and disconnected (2026-10-31).  Three such drugs
# (6,552 doses) drew; six were intermittent.
MAX_SCHEDULED_DOSES <- 8000L

# The tallest image the graphics device draws, in device pixels: ragg, which
# renderPlot() uses when it is installed (it is deployed), stops at 50,000 a
# side (its ragg.max_dim), and cairo's png() at 32,767.  renderPlot() asks for
# the plot's height (yAxisHeight * panels + 50, simulationPlot()) times the
# browser's pixel ratio, so on a retina screen 54 drugs with their peripheral
# compartments at 350 px (115 panels, 40,300 px) and 96 drugs with them at
# 200 px (176 panels, 35,250 px) exceeded the device, as a generic error in
# the plot's place, while 96 drugs without them (19,250 px) drew (2026-10-31).
# simulationPlot() refuses such a plot with a message instead
# (maxPlotDevicePixels()).
MAX_PLOT_DEVICE_PIXELS_RAGG <- 50000L
MAX_PLOT_DEVICE_PIXELS_CAIRO <- 32767L

# The longest bookmark the address bar is given.  shinyapps.io's server
# refuses a longer request line with 414 when the link is reopened: a
# 7,218-character bookmark reopened, an 18,340-character one did not
# (2026-10-31).
MAX_BOOKMARK_URL_CHARS <- 8000L

# The case kept in the browser so that a session the server cuts off can be
# brought back (R/session-restore.R; Steven L. Shafer, 2026-12-08).
# How many drugs the restore offer names before "and N more"
SAVED_CASE_LABEL_DRUGS <- 3L
# The idle limit the host enforces, in seconds, when config.yml names none:
# shinyapps.io closes a browser connection after 15 minutes without traffic
# from the browser (Posit's documented default).  config.yml's
# session_idle_seconds replaces it, and 0 turns the warning off.
SESSION_IDLE_SECONDS_DEFAULT <- 900L
# How long before that limit the page offers to keep the case open, and the
# least that warning may be given.  A host whose limit is below
# SESSION_IDLE_SECONDS_MIN gets no warning at all: there would be no room to
# answer it.
SESSION_WARN_SECONDS <- 120L
SESSION_WARN_SECONDS_MIN <- 20L
SESSION_IDLE_SECONDS_MIN <- 60L

# The build stamp every exported figure carries (withBuildStamp() in
# R/sendSlide.R): small and grey, because it is provenance and not a label
# anybody reads while looking at the curves.
BUILD_STAMP_SIZE <- 7
BUILD_STAMP_COLOUR <- "grey40"

# The notice before a deployment (R/session-restore.R).  The address is the
# operator's setting, absent meaning off; these bound what the page does with
# it.  DEPLOY_NOTICE_TAIL_MS is how long after a deployment's stated time the
# notice goes on saying "now", so that an entry left in the file by mistake
# stops warning rather than nagging for ever; DEPLOY_NOTICE_AHEAD_MS is the
# furthest ahead a stated time is believed at all.
DEPLOY_NOTICE_URL_MAX <- 500L
DEPLOY_NOTICE_POLL_MS <- 300000L
DEPLOY_NOTICE_TAIL_MS <- 7200000L
DEPLOY_NOTICE_AHEAD_MS <- 2592000000
DEPLOY_NOTICE_NOTE_MAX <- 200L

# How the plot area introduces the error that stopped the simulation
PLOT_FAILURE_PREFIX <- "The simulation could not be drawn. "

# What the plot area says while the dose table holds no drug (every drug in
# it is drawn, tableDrugs(), R/drug-pipeline.R; Shafer, 2026-11-19)
# Unsustainable hypoxia (Steven L. Shafer, 2026-12-01: "Let's stop the
# simulation at SpO2 = 50.  That isn't immediately lethal, but it is very
# low.  What happens is that it simply stops", "50 is a hard stop on
# proceeding", "everything stops at that time.  It makes the point that
# stanpumpR is not intended to simulate death", and of the wording, "Use the
# words 'unsustainable hypoxia'").  The app simulates nothing, gas or drug,
# past the first time the engine's arterial oxygen saturation reaches this
# value, per cent; a change to the dose table or the physiology before that
# time that keeps the saturation above it lets the simulation proceed
# (gasHypoxiaStop() in R/arterialOxygen.R, hypoxiaStop() in app_server()).
GAS_HYPOXIA_STOP_SATURATION <- 50
# A run that starts at or below it may take this long, minutes, to rise above
# it before it is stopped at 0 (Claude's choice, 2026-12-01, a `[decision]`
# for Shafer): the lungs start on room air, so at altitude a patient on
# oxygen from time 0 starts hypoxic
GAS_HYPOXIA_START_GRACE <- 2
HYPOXIA_STOP_WORDS <- "unsustainable hypoxia"

NOTHING_TO_DRAW_MESSAGE <-
  "Add a drug to the dose table to see the simulation."

# Both curve line types blank, under no normalization, draws no curve for any
# intravenous drug: with a gas in the table its own panels still draw and the
# summed MAC panel is empty.  Which lines are drawn is the user's to choose
# (the round-1 decision of this audit left both blank alone, where a
# normalization forces its own series to be drawn), so this says why the
# panels are empty rather than overriding the choice: the plot must never be
# empty without saying why.  Reported by two of the three round-2 auditors of
# the Connect Cloud soak, 2026-12-12 (Devin finding 3, Gemini R2-07).
BLANK_LINES_MESSAGE <- paste(
  "Both the plasma and the effect site line are blank, so no concentration",
  "curve is drawn. Choose a line type for either under Graph Options."
)

# Be sure there are more items below then potential facets on the simulation plot
#                     1     2     3     4     5     6     7     8     9    10    11    12    13    14   15
# Per square metre of body surface area ("mg/m2", "mg/m2/hr", "mg/m2 PO"):
# most chemotherapy is labelled per m2, so its doses must be enterable as
# the FDA label writes them.  simCpCe() multiplies them by the patient's
# body surface area, bodySizeDoseFactor() in R/bsa-dosing.R (Mosteller), as
# it multiplies a "/kg" dose by the weight.  "mg/kg/day" and "mg/m2/day" are
# continuous infusions written per day (cladribine 0.09 mg/kg/day, cytarabine
# 100 mg/m2/day).  (Claude Code, 2026-11-23, at the request of Steven L.
# Shafer.)
bsaBolusUnits <- c("g/m2", "mg/m2", "mcg/m2")
bsaInfusionUnits <- c("g/m2/hr", "mg/m2/hr", "mg/m2/day", "mcg/m2/hr")
bolusUnits <- c("g","mg","mcg", "ng","g/kg","mg/kg","mcg/kg","ng/kg", bsaBolusUnits)

# A finite intravenous infusion given as one dose over a fixed number of
# minutes ("mg over 30 min", "mg/kg over 30 min").  The aminoglycosides are
# always infused, never pushed, and their peak is drawn after the infusion, so
# a schedule that targets the peak needs the infusion rather than a bolus
# (docs/tdm-dose-schedule.md, [decision 9]).  expandFiniteInfusions()
# (R/finite-infusion.R) rewrites each such row into an "mg/hr" (or "mg/kg/hr")
# rate on at its time and a 0 rate DURATION minutes later, which the engines
# already simulate; the duration is part of the unit so it is explicit.  The
# scheduled forms ("mg over 30 min qd|bid|tid") are added to scheduledUnits
# below, after the frequency names are defined.  (Claude Code, 2026-12-24, at
# the request of Steven L. Shafer.)
FINITE_INFUSION_MINUTES <- 30
finiteInfusionBaseUnits <- as.vector(outer(
  c("mg", "mg/kg"), FINITE_INFUSION_MINUTES,
  function(a, d) paste0(a, " over ", d, " min")))
# The same in grams, for mannitol ("g over 30 min", "g/kg over 30 min"): the
# label's dose for raised intracranial pressure is 0.25 g/kg "as an
# intravenous infusion over 30 minutes which may be repeated every six to
# eight hours", and a dose entered as a rate is two rows, sixteen for eight
# doses.  Rewritten to "g/hr" and "g/kg/hr" rate pairs by the same
# expandFiniteInfusions().  Their scheduled forms, every 8, 6 or 4 hours
# ("tid", "qid", "q4h"), are added to scheduledUnits below.  (Claude Code,
# 2026-12-26, at the request of Steven L. Shafer: "Build both".)
#
# Three lengths since 2026-12-30, after Michael M. Todd's review of the
# mannitol teaching scenarios: 30 minutes, the label's; 15 minutes, the
# infusion of Kaneda 2010, the model's own source; and 5 minutes, a bolus,
# which is given to teach what a fast infusion does and is not a way to give
# the drug (R/finite-infusion.R).  The 30-minute units come first, so the
# order of the two that existed did not change.
FINITE_INFUSION_GRAM_MINUTES <- c(30, 15, 5)
finiteInfusionGramUnits <- as.vector(outer(
  c("g", "g/kg"), FINITE_INFUSION_GRAM_MINUTES,
  function(a, d) paste0(a, " over ", d, " min")))
# How often a finite infusion in grams repeats: every 8, 6 or 4 hours.
FINITE_INFUSION_GRAM_FREQUENCIES <- c("tid", "qid", "q4h")
# Which lengths repeat: the 30- and 15-minute infusions.  A 5-minute bolus is
# one dose and has no repeating form (Claude's choice, 2026-12-30: nobody
# gives a bolus of mannitol every six hours, and a unit list is easier to
# read without six that would never be chosen).
FINITE_INFUSION_GRAM_REPEATED_MINUTES <- c(30, 15)
finiteInfusionGramRepeatedUnits <- as.vector(outer(
  c("g", "g/kg"), FINITE_INFUSION_GRAM_REPEATED_MINUTES,
  function(a, d) paste0(a, " over ", d, " min")))
infusionUnits <- c("g/min","g/hr","g/kg/hr","mg/min","mg/hr","mg/kg/min","mg/kg/hr","mcg/min","mcg/hr","mcg/kg/min","mcg/kg/hr",
                   # nanogram rates: the prostacyclins (treprostinil, epoprostenol) are dosed in ng/kg/min
                   "ng/min","ng/kg/min",
                   "mg/kg/day", bsaInfusionUnits)
poUnits <- c("g PO", "g/kg PO", "mg PO", "mg/kg PO", "mcg PO", "mcg/kg PO", "mg/m2 PO")
inUnits <- c("g IN", "g/kg IN", "mg IN", "mg/kg IN", "mcg IN", "mcg/kg IN")
imUnits <- c("g IM", "g/kg IM", "mg IM", "mg/kg IM", "mcg IM", "mcg/kg IM")
# Sublingual: first-order absorption with its own ka, bioavailability and lag,
# exactly as the oral, intramuscular and intranasal routes.
slUnits <- c("mg SL", "mg/kg SL", "mcg SL", "mcg/kg SL")
# Regional anesthesia (ROUTE_RA): a single injection into tissue, the whole
# dose entering a depot that is absorbed first-order.  No scheduled
# frequencies.
raUnits <- c("g RA", "g/kg RA", "mg RA", "mg/kg RA", "mcg RA", "mcg/kg RA")
# A continuous perineural (catheter) infusion: a constant rate INTO the
# tissue depot, absorbed from it first-order as an RA dose is.  A rate by
# kind (isRateUnit()) and RA by route: simCpCe() flags its rows RArate, and
# advanceClosedFormPO_IM_IN() advances them exactly, as an infusion through
# the depot.  (Claude Code, 2026-10-10, at the request of Steven L. Shafer.)
raRateUnits <- c("mg/hr RA")

# Constant-rate oral input: a daily oral dose spread evenly over the day, as
# Pollak, Bouillon and Shafer modelled long-term oral amiodarone (400 mg/d as
# 16.7 mg/h for 24 h; R/drugs_amiodarone.R).  Oral by route, so doseRoute()
# reads it as PO, but a rate by kind: simCpCe() runs each row as the drug's
# running input rate until the next, like an infusion row, on the drug's
# apparent oral parameters (no ka, no bioavailability).  Kept out of
# infusionUnits, which lists the intravenous rates.  (Claude Code,
# 2026-10-07, at the request of Steven L. Shafer.)
poRateUnits <- c("mg/day PO")

# A continuous enteral infusion: levodopa-carbidopa intestinal gel pumped into
# the jejunum through a PEG-J tube, absorbed from the gut as an oral dose is,
# so through the drug's oral absorption (its transit compartment included)
# rather than straight into the central compartment as "mg/day PO" is.
# Offered only by a drug that declares enteralInfusion (R/enteral.R), whose
# gut absorption carries it (into the head of a transit chain, or on the
# tissue depot); simCpCe() refuses it for any other drug.  (Claude Code, 2026-10-19, at the request of Steven L.
# Shafer.)
enteralRateUnits <- c("mg/hr PO")

# Subcutaneous injection (ROUTE_SC): the whole dose into the SC depot.  The
# peptides are dosed by mass; the insulins in units (U), which are a potency
# unit of each preparation, not a mass, so a drug offering them carries
# concentrations in microunits per mL ("mcU" in drugDefaults_global.csv) and
# no mass unit at all.  "U/hr SC" is continuous subcutaneous insulin
# infusion (an insulin pump): a rate into the SC depot, which the engines
# carry as they carry "mg/hr RA".  Only a product whose label permits pump
# use offers it; a product that must not be used in a pump (Humalog U200,
# the fixed-ratio pens) simply has no such unit, and the dose table refuses
# a unit the drug does not list.  (Claude Code, 2026-10-17, at the request
# of Steven L. Shafer.)
scUnits <- c("mg SC", "mg/kg SC", "mcg SC", "mcg/kg SC", "mg/m2 SC")
insulinUnits <- c("U SC", "U/kg SC")
insulinRateUnits <- c("U/hr SC")

# Oral formulations.  A drug whose tablets and liquid are absorbed at different
# rates offers a unit per formulation, "mg PO tablet" and "mg PO liquid".  The
# formulation word follows the route, so doseRoute() still reads these as PO
# and a frequency may still follow ("mg PO liquid bid").  The drug model's own
# ka_PO, bioavailability_PO and tlag_PO describe its default oral form; each
# other form it lists in `oralFormulations` (getDrugPK()) has absorption of its
# own, which simCpCe() superposes.  First user: morphine.  A drug may also
# offer a formulation unit without listing it, when the forms are
# bioequivalent: its doses then take the default oral absorption, as plain
# "mg PO" does (hydromorphone's liquid).  (Claude Code, 2026-10-10, at the
# request of Steven L. Shafer.)
#
# The antiseizure drugs added "ER" (extended release) and "DR" (delayed
# release, enteric coated): one drug, one systemic disposition, and an input
# of each product's own, so a patient switched from immediate- to extended-
# release is one row each on the same drug rather than two drugs.  (Claude
# Code, 2026-10-10, at the request of Steven L. Shafer.)
#
# "XR" is an extended-release product released in pulses: a drug that lists
# it in `oralPulses` gives each XR dose as fixed fractions at fixed delays,
# each absorbed as its default oral form (R/oral-pulses.R; first user:
# mixedAmphetamineSalts, Adderall XR).
ORAL_FORMULATIONS <- c("tablet", "liquid", "ER", "DR", "XR")
poFormulationUnits <- as.vector(t(outer(c("mg PO", "mg/kg PO"), ORAL_FORMULATIONS, paste)))

# A pulsed release does not have to be a named formulation.  An
# immediate-release tablet has no formulation word in its unit -- it is dosed
# as plain "mg PO" -- and a drug whose published absorption is a shape the
# engine lacks may still be reproduced by pulses of the default oral form.
# `oralPulses` therefore accepts this reserved name alongside
# ORAL_FORMULATIONS, keyed to every plain oral row (hydrochlorothiazide, whose
# source fits a Weibull input; R/oral-pulses.R).  It is not a formulation and
# never appears in a dose unit, so it can never collide with one.
ORAL_PULSE_DEFAULT_FORM <- "default"

# Prodrug equivalents: fosphenytoin is prescribed in phenytoin sodium
# equivalents (PE), and its units say so, so a dose is never read as mg of
# fosphenytoin.  Offered only by a drug with a Michaelis-Menten block that
# carries the conversion (R/drugs_phenytoin.R, R/advanceMichaelisMenten.R).
peUnits <- c("mg PE", "mg/kg PE", "mg PE IM", "mg/kg PE IM", "mg PE/min")

# Intravenous calcium (R/drugs_calcium.R): one drug, two salts, and every
# dose must say which, because 1 g of calcium gluconate carries a third of
# the calcium in 1 g of calcium chloride and the substitution has killed
# patients (Ansari 2025).  The salt is a word after the mass unit, as "PE"
# names the prodrug; it carries no route word, so doseRoute() reads these
# as intravenous, and isRateUnit() still finds "/min" and "/hr".  The
# `molar` block of the drug names the grams of each salt per mole of what is
# plotted, keyed by these words (validateMolar() in R/getDrugPK.R).  All
# of one salt's units, then all of the other's.
CALCIUM_SALTS <- c("chloride", "gluconate")
calciumBaseUnits <- c("g", "mg", "mg/kg", "mg/min", "mg/hr", "mg/kg/hr", "g/hr")
calciumUnits <- as.vector(outer(calciumBaseUnits, CALCIUM_SALTS, paste))

# International units of activity: a drug whose CSV Concentration.Units is
# "IU" (unfractionated heparin, R/drugs_heparin.R) is dosed in IU, and its
# curve is activity in IU/mL.  Heparin's potency is defined by its activity,
# not its mass, so these units have no conversion to mg, and simCpCe() refuses
# a mass unit for such a drug and an IU unit for any other.  No route word:
# they are intravenous.  (Claude Code, 2026-10-17, at the request of Steven L.
# Shafer.)
iuUnits <- c("IU", "IU/kg", "IU/hr", "IU/kg/hr")

# Intravenous doses in units (U) of a potency-defined peptide: vasopressin
# (R/drugs_vasopressin.R), labelled and given in units, a bolus or a rate per
# minute or hour.  The same unit as the insulins (insulinUnits), so the same
# rules hold: the drug's Concentration.Units is "mcU", simCpCe() turns U into
# mU, and refuses a mass unit for it and a U unit for any other drug.  No
# route word: they are intravenous.  (Claude Code, 2026-10-22, at the request
# of Steven L. Shafer.)
ivPotencyUnits <- c("U", "U/min", "U/hr", "U/kg/min", "U/kg/hr", "U/m2/hr")
# Unit doses per kilogram or per square metre (bleomycin, 0.25 to 0.5
# units/kg or 10 to 20 units/m2).  Amounts, not rates, so kept apart from
# ivPotencyUnits, whose entries after "U" are all rates.
ivPotencyBodySizeUnits <- c("U/kg", "U/m2")

# Milliunits per minute of a potency-defined peptide, the rate in which
# oxytocin infusions for labour are written.  For a drug plotted by mass
# (oxytocin, ng/mL) the units are converted to micrograms by the model's
# `unitPotency` (micrograms per unit) before anything else reads them
# (potencyToMass() in R/routes.R), so the U units above serve it too.
# (Claude Code, 2026-11-16, at the request of Steven L. Shafer.)
milliunitRateUnits <- c("mU/min")

# Subcutaneous activity units (ROUTE_SC) for a drug plotted as anti-Xa
# activity (enoxaparin, "IU SC"); the mass units are scUnits, above.  They
# start with "IU" so simCpCe()'s international-unit check reads them, and
# carry no mass.  No scheduled frequencies and no rate.  (Claude Code,
# 2026-10-17, at the request of Steven L. Shafer.)
iuScUnits <- c("IU SC", "IU/kg SC")

# GHB (R/drugs_GHB.R).  The dose is SODIUM OXYBATE and the curve is GHB, the
# free acid, which are 21% apart by mass, and both bases are in common use, so
# the unit names the salt that is swallowed rather than leaving it to prose.
# "oxybate" is not in ORAL_FORMULATIONS, so doseFormulation() reads no
# formulation from it, and doseRoute() still finds the PO; the conversion is
# the michaelisMenten saltFactor of the drug.
GHB_SALT <- "oxybate"
ghbUnits <- paste(c("g PO", "mg PO"), GHB_SALT)

# Aminophylline (R/drugs_theophylline.R): theophylline given intravenously as
# its ethylenediamine salt, which carries 79% theophylline by mass.  The curve
# is theophylline, so the unit names the salt, as calcium's units do, and the
# drug's `doseProducts` block carries the factor (doseProductFactor() in
# R/routes.R, applied by simCpCe()).  No route word: intravenous.
AMINOPHYLLINE_SALT <- "aminophylline"
aminophyllineUnits <- paste(c("mg", "mg/kg", "mg/hr", "mg/kg/hr"), AMINOPHYLLINE_SALT)

# Caffeine citrate (R/drugs_caffeineNeonatal.R): labelled and dosed as the
# citrate, which is half caffeine base ("20 mg of caffeine citrate is
# equivalent to 10 mg of caffeine base", Cafcit label); the curve is caffeine,
# so the unit names the salt and the drug's `doseProducts` block converts it.
# Intravenous; the daily maintenance dose may be scheduled qd.
CAFFEINE_SALT <- "citrate"
# Mass of caffeine base per mass of caffeine citrate (the Cafcit label).  Read
# by caffeine and by the retired caffeineNeonatal, in whose file it used to
# live.
CAFFEINE_BASE_PER_CITRATE <- 0.5
caffeineCitrateUnits <- paste(c("mg", "mg/kg"), CAFFEINE_SALT)
# Caffeine and sodium benzoate injection (R/drugs_caffeine.R), the US
# injection of caffeine for adults: "250 mg/mL (125 mg/mL Caffeine)", ordered
# by the weight of the pair ("500 mg of the drug (about 250 mg of anhydrous
# caffeine)", American Regent's label, a product marketed without FDA
# approval).  The curve is caffeine, so the unit names the product and the
# drug's `doseProducts` block halves it.  Intravenous ("slow intravenous
# injection"); no intramuscular model.
CAFFEINE_SODIUM_BENZOATE_PRODUCT <- "caffeine and sodium benzoate"
caffeineSodiumBenzoateUnits <- paste("mg", CAFFEINE_SODIUM_BENZOATE_PRODUCT)

# Valganciclovir (R/drugs_ganciclovir.R): the oral prodrug of ganciclovir,
# labelled and dosed as valganciclovir (Valcyte: tablets of 450 mg
# valganciclovir, as the hydrochloride; oral solution 50 mg/mL).  The curve is
# ganciclovir, so the unit names the product and the drug's `doseProducts`
# block converts it, 0.720 mg ganciclovir per mg valganciclovir (the ratio of
# molecular weights, as the model's source converted its doses).  Oral, and
# may be scheduled once or twice daily.
VALGANCICLOVIR_PRODUCT <- "valganciclovir"
valganciclovirUnits <- paste("mg PO", VALGANCICLOVIR_PRODUCT)

# Isavuconazonium sulfate (R/drugs_isavuconazole.R): the prodrug, labelled and
# dosed that way in the US (Cresemba: 372 mg isavuconazonium sulfate is 200 mg
# isavuconazole), while the EU label and much of the literature dose
# isavuconazole itself.  Both bases are in common use and they are 1.86-fold
# apart, so the unit names the prodrug (docs/adding-a-drug.md, "Both bases are
# in common use"), the drug's `doseProducts` block converts it, and a plain mg
# unit is isavuconazole.  Oral (may be scheduled once or three times a day,
# the loading regimen being every 8 hours) and intravenous as a rate, the
# label forbidding an intravenous bolus.  Devin's review of PR #1018,
# 2026-11-28.
ISAVUCONAZONIUM_PRODUCT <- "isavuconazonium"
isavuconazoniumUnits <- c(paste("mg PO", ISAVUCONAZONIUM_PRODUCT),
                          paste("mg/hr", ISAVUCONAZONIUM_PRODUCT))

# Quinidine sulfate (R/drugs_quinidine.R): the oral tablet is labelled and
# dosed as the sulfate (200 and 300 mg), 82.9% quinidine base, the factor the
# model's source converted its doses with.  The curve is quinidine, so the
# unit names the salt and the drug's `doseProducts` block converts it.  Oral;
# scheduled every 6 or 8 hours, or 4 for loading.
QUINIDINE_SALT <- "sulfate"
# A transdermal patch's delivery rate into the skin (ROUTE_TD): Transderm
# Scop is labelled "1 mg/3 days", 0.333 mg/day, entered when the patch is
# applied and set to 0 when it is removed.
tdRateUnits <- c("mg/day TD")
quinidineSulfateUnits <- paste("mg PO", QUINIDINE_SALT)
# Mycophenolate mofetil (R/drugs_mycophenolate.R): CellCept and its generics
# are labelled and dosed as the mofetil ester, 73.9% mycophenolic acid by
# mass, the factor the model's source converted its doses with.  The curve is
# mycophenolic acid, so the unit names the product and the drug's
# `doseProducts` block converts it.  Oral; twice daily, or three times.
MYCOPHENOLATE_MOFETIL_PRODUCT <- "mofetil"
mycophenolateMofetilUnits <- paste("mg PO", MYCOPHENOLATE_MOFETIL_PRODUCT)
# A Coartem tablet (artemether 20 mg + lumefantrine 120 mg), the dose unit of a
# combination product whose components are drawn separately
# (R/combination-products.R): no simulation ever sees it, the rows being
# rewritten into mg of each component first.
coartemUnits <- "tablet PO"

allUnits <- c(bolusUnits, infusionUnits, poUnits, poRateUnits, enteralRateUnits, poFormulationUnits,
              slUnits, inUnits, imUnits, raUnits, raRateUnits, peUnits, calciumUnits,
              iuUnits, scUnits, iuScUnits, ghbUnits, insulinUnits, insulinRateUnits,
              ivPotencyUnits, ivPotencyBodySizeUnits, milliunitRateUnits, aminophyllineUnits, caffeineCitrateUnits,
              caffeineSodiumBenzoateUnits,
              valganciclovirUnits, quinidineSulfateUnits, mycophenolateMofetilUnits, tdRateUnits,
              isavuconazoniumUnits, coartemUnits, finiteInfusionBaseUnits,
              finiteInfusionGramUnits)

# Target-controlled infusion (tci.R).  The "dose" of a target row is the target
# concentration, in the drug's concentration units per ml.
TCI_UNIT_PLASMA <- "Plasma target"
TCI_UNIT_EFFECT <- "Effect site target"
tciUnits <- c(TCI_UNIT_PLASMA, TCI_UNIT_EFFECT)
# The dose table's Dose column is headed "Dose/Target": a target row's number
# is a concentration.  The data column is still "Dose" (rColHeaders); the
# grid's hooks match the header's first word (findColByHeader() in
# inst/www/grid-funs.js).
DOSE_COLUMN_HEADER <- "Dose/Target"
TCI_INTERVAL <- 10 / 60        # minutes between rate changes (10 s, as STANPUMP)
TCI_PLASMA_SWITCH <- 0.05      # effect site this close to target: hold the plasma
TCI_MAX_RATE <- Inf            # pump ceiling in base mass units per minute
# A rate the schedule shows as 0: one below this fraction of the schedule's
# largest.  With the effect site targeted the pump is off while the effect
# site rises to the target, and tciRate() computes that 0 as (CT - B)/E at the
# moment the curve just touches the target, where CT - B is a rounding error
# of either sign.  A positive one is a rate of at most about 1e-14 of the
# loading rate (propofol to 4 mcg/mL and then to 2 in the reference man:
# 3.3e-14 and 5.7e-15 mg/kg/min among 32 intervals of exactly 0, beside a
# loading rate of 6.08 and a lowest real rate of 0.041; 28 such rows in ten
# schedules of five drugs, the largest 4.8e-15 of its schedule's largest
# rate).  It delivers nothing, and it was shown:
# the rate panel's hover read "rate: 3.26e-14 mg/kg/min", the exported dose
# table had the row, and the Visualizer drew the pump running, labelled
# "Pump 9.41e-13 mg/min".  The controller's own numbers are not touched
# (tciRate()'s rounding is what the TCI API and FauxTCI's fixtures reproduce,
# and the engine simulates the schedule as computed): tciDisplay() applies
# this to what is shown.  A billionth, as the Visualizer's TINY_FRACTION is
# for a concentration.  (Claude Code, 2026-11-20, at the request of Steven L.
# Shafer.)
TCI_RATE_ROUNDOFF <- 1e-9

# Scheduled (repeating) doses (scheduled.R).  A bolus, PO, SL, IM or IN unit with
# one of these suffixes, e.g. "mg PO bid", gives the dose at the entered time
# and then again every interval (minutes) until the end of the plot.  Every
# drug that offers qid also offers q4h (drugDefaults_global.csv).
SCHEDULE_INTERVALS <- c(qd = 24 * 60, bid = 12 * 60, tid = 8 * 60, qid = 6 * 60,
                        q4h = 4 * 60)
# Separate morning ("qam") and evening ("qpm") once-daily slots, oral and
# sublingual only, offered only on the antiseizure drugs.  Unlike the whole-day
# frequencies above, a qam and a qpm schedule DO NOT replace each other, so a
# split regimen with a different morning and evening dose can be entered (the
# antiseizure drugs are sedating and affect memory, so the morning dose is
# often smaller than the evening one).  See scheduled.R for the rules.
SLOT_SCHEDULE_INTERVALS <- c(qam = 24 * 60, qpm = 24 * 60)
# Once weekly ("qwk"), offered only on the subcutaneous units: semaglutide,
# dulaglutide and tirzepatide are injected once a week.  Every two and every
# four weeks ("q2wk", "q4wk"; Steven L. Shafer, 2026-11-25) for emicizumab's
# maintenance regimens (Hemlibra label 2.1) and the other subcutaneous
# biologics.  Kept out of SCHEDULE_INTERVALS, the daily frequencies every other
# scheduled drug offers; scheduled.R reads ALL_SCHEDULE_INTERVALS.  Like qd,
# each is a whole-route schedule: a later one on the same route replaces it.
WEEKLY_SCHEDULE_INTERVAL <- c(qwk = 7 * 24 * 60, q2wk = 14 * 24 * 60,
                              q4wk = 28 * 24 * 60)
ALL_SCHEDULE_INTERVALS <- c(SCHEDULE_INTERVALS, SLOT_SCHEDULE_INTERVALS,
                            WEEKLY_SCHEDULE_INTERVAL)
# A scheduled repeat this close (minutes) to the row that ends its schedule
# is replaced by that row (scheduled.R): the 0.001-minute snap of a time
# written in hours or days (TIME_SNAP_DIGITS).
SCHEDULE_TIME_TOLERANCE <- 1e-3
scheduledUnits <- c(
  as.vector(t(outer(
    c(bolusUnits, poUnits, poFormulationUnits, slUnits, imUnits, inUnits),
    names(SCHEDULE_INTERVALS), paste
  ))),
  # qam/qpm: the oral and sublingual forms only (the antiseizure drugs).
  as.vector(t(outer(
    c(poUnits, poFormulationUnits, slUnits),
    names(SLOT_SCHEDULE_INTERVALS), paste
  ))),
  # The subcutaneous units take the daily frequencies and qwk, q2wk and q4wk,
  # not qam/qpm.
  as.vector(t(outer(c(scUnits, insulinUnits),
                    names(c(SCHEDULE_INTERVALS, WEEKLY_SCHEDULE_INTERVAL)), paste))),
  # Caffeine citrate's daily maintenance dose (R/drugs_caffeine.R; it was
  # caffeineNeonatal's until that model was retired on 2026-12-27)
  paste(caffeineCitrateUnits, "qd"),
  # Valganciclovir's once- and twice-daily regimens (R/drugs_ganciclovir.R)
  paste(valganciclovirUnits, c("qd", "bid")),
  # Isavuconazonium once a day, or every 8 hours to load (R/drugs_isavuconazole.R)
  paste(isavuconazoniumUnits[1], c("qd", "tid")),
  # Quinidine sulfate's regimens (R/drugs_quinidine.R)
  paste(quinidineSulfateUnits, c("tid", "qid", "q4h")),
  # Mycophenolate mofetil twice or three times a day (R/drugs_mycophenolate.R)
  paste(mycophenolateMofetilUnits, c("bid", "tid")),
  # Coartem twice a day, the label's regimen after the first day, and
  # Biktarvy once a day (R/combination-products.R)
  paste(coartemUnits, c("bid", "qd")),
  # A finite infusion repeated once, twice or three times a day (the
  # aminoglycosides: "mg over 30 min qd").  Its base, "mg over 30 min", is
  # rewritten to a rate pair by expandFiniteInfusions() after this expands the
  # repeats; q8h extended-interval dosing is qd here.
  as.vector(t(outer(finiteInfusionBaseUnits, c("qd", "bid", "tid"), paste))),
  # Mannitol's, in grams, every 8, 6 or 4 hours ("g/kg over 30 min qid"),
  # for the lengths that repeat (not the 5-minute bolus)
  as.vector(t(outer(finiteInfusionGramRepeatedUnits, FINITE_INFUSION_GRAM_FREQUENCIES, paste)))
)

# Units for the inhaled gases (Class "gas" in drugDefaults_global.csv): carrier
# gases are flowmeter settings in L/min, potent agents are vaporizer settings in %.
# Kept out of allUnits, which lists the mass-based units offered for
# IV/PO/SL/IM/IN/RA
# drugs, but they are legitimate entries in the dose table.
# The ventilation row's unit for a ventilator with fresh gas compensation or
# decoupling: the ventilation delivered as set, the fresh gas adding nothing
# to it (Steven L. Shafer, 2026-12-01; R/advanceClosedFormGas.R).  The row's
# DEFAULT unit since 2026-12-03 (Shafer, 2026-12-02: the Stanford Primus has
# a fresh gas decoupling valve): Default.Units in drugDefaults_global.csv,
# and what ensureGasVentilation() gives a row it adds or completes.  "L/min",
# the fresh gas adding to the breath, stays the row's other unit.
GAS_VENTILATION_FGC_UNITS <- "L/min (FGC)"
gasUnits <- c("L/min", GAS_VENTILATION_FGC_UNITS, "%")

# The startup drug menu (R/startup-drugs.R).  The categories, in the order the
# menu lists them; each drug's is the Category column of
# drugDefaults_global.csv, and a drug with no category is not offered.
DRUG_CATEGORIES <- c(
  "Hypnotics and sedatives",
  "Opioids",
  "Oral analgesics",
  "Neuromuscular blockade",
  "Inhaled anesthetics",
  "Antibiotics",
  "Corticosteroids",
  "Antidepressants",
  "Stimulants",
  "Local anesthetics",
  "Antiemetics",
  "Antiseizure",
  "Antipsychotics",
  "Antidiabetic",
  "Anticoagulants",
  "Antihypertensives",
  "Vasoactive and resuscitation",
  "Parkinson disease",
  "Pulmonary hypertension",
  "Chemotherapy",
  "Hemostasis and reversal",
  "Other",
  "Illicit drugs"
)
# The category of the intravenous vasoactive, antiarrhythmic and resuscitation
# drugs of intensive care (inst/app-help/models/vasoactive.md): concentration
# only, every one catalogued in inst/extdata/vasoactiveRegistry.csv.
VASOACTIVE_DRUG_CATEGORY <- "Vasoactive and resuscitation"
# The category of the drugs used to treat Parkinson's disease and its
# complications (inst/app-help/models/parkinsons.md): every candidate catalogued in
# inst/extdata/parkinsonsRegistry.csv, implemented or not.
PARKINSONS_DRUG_CATEGORY <- "Parkinson disease"
# The category of the cytotoxic chemotherapy drugs (inst/app-help/models/
# chemotherapy.md, docs/chemotherapy.md): every candidate model catalogued in
# inst/extdata/chemotherapyRegistry.csv, implemented or not.
CHEMOTHERAPY_DRUG_CATEGORY <- "Chemotherapy"
# The coagulation biologics of the library expansion (docs/library-expansion/
# plan.csv, Biologics (surgery)): emicizumab, the factor concentrates, rFVIIa,
# fibrinogen, prothrombin complex concentrate, idarucizumab and andexanet;
# the thrombolytics go under Anticoagulants (Steven L. Shafer, 2026-11-25).
HEMOSTASIS_DRUG_CATEGORY <- "Hemostasis and reversal"
# The categories whose every drug, and every metabolite of one, must have a
# row in inst/extdata/therapeuticRanges.csv (R/therapeuticRanges.R): the
# range the band draws, or why there is none.  Every category since
# 2026-10-27.  Checked by test-therapeutic-ranges.R.
THERAPEUTIC_RANGE_CATEGORIES <- DRUG_CATEGORIES
# What a therapeutic-range row may say about the band (R/therapeuticRanges.R).
THERAPEUTIC_RANGE_STATUSES <- c(
  "drawn",                # the band is this range, on this drug's row
  "drawn_on_metabolite",  # the range is drawn on band_drug's row instead
  "sum_not_drawn",        # the range is for a parent plus a metabolite whose
                          # shares vary, so it cannot be drawn on either row
  "pending_verification", # a candidate range not yet read in a primary source
  "not_applicable",       # a range exists, but not for the use this model plots
  "band_differs",         # the range is for another use or analyte, and the
                          # band is the library's own for what the row plots
  "library_band",         # no range is established for what the row plots;
                          # the band is the library's own (an effect-site
                          # target, an MBC band, what ordinary doses reach)
  "library_band_in_population",
                          # as library_band, but the band is drawn for only
                          # part of the drug's population, so the library row
                          # carries no band and the MODEL returns one for the
                          # patients it applies to (getDrugPK()'s `band`).
                          # caffeine, 2026-12-27: apnea of prematurity's 5-20
                          # mg/L below term postmenstrual age, nothing above
  "none_established"      # no range has been established
)
# The category of the opt-in research models of drugs of abuse
# (R/illicit-drugs.R).  Hidden unless the user turns on input$showIllicitDrugs,
# and never offered in the startup menu.
ILLICIT_DRUG_CATEGORY <- "Illicit drugs"
# The four drugs the app opened with before it had a menu.  The menu opens
# with nothing ticked; ticking these gives doseTableInit, the dose table the
# tests start from (test-startup-drugs.R holds them equal).
STARTUP_DRUGS_DEFAULT <- c("propofol", "fentanyl", "remifentanil", "rocuronium")
# A chosen drug starts with one zero-dose row in its Default.Units, except
# these, which start with a bolus row and an infusion row, as they always have.
STARTUP_UNITS <- list(
  propofol     = c("mg", "mcg/kg/min"),
  remifentanil = c("mcg", "mcg/kg/min")
)
# Blank rows below the chosen drugs, to type into
STARTUP_BLANK_ROWS <- 6L
# Entries the startup menu offers in a category although they have none in the
# library (Steven L. Shafer, 2026-12-04: "in 'all drugs' please include
# ventilation (yes, I know it's not a drug, but it is available in the drug
# menu), oxygen, air, and nitrous oxide. These should also be added to the
# 'Inhaled anesthetic' drugs").  Menu only: given a Category in
# drugDefaults_global.csv they would need a pregnancy row, a therapeutic range
# and an FDA label, which a carrier gas and the ventilator do not have.
STARTUP_EXTRA_CHOICES <- list(
  "Inhaled anesthetics" = c("air", "oxygen", "ventilation")
)
# The startup menu's alphabetical list of every drug it offers
STARTUP_ALL_DRUGS_INPUT <- "startupDrugs_all"

MINS_PER_HOUR <- 60
MINS_PER_DAY  <- 60 * 24
MINS_PER_WEEK <- 60 * 24 * 7
HOURS_PER_DAY <- 24
MINS_PER_YEAR <- 525600  # more than 52 weeks because of leap years

# Time units (R/utils-time.R).  The unit is a display and entry setting only:
# the engine, the scenarios, the events, the simulation cache and the exported
# Time columns are in minutes whatever it is.  A bare number typed into the
# dose table is in the unit; an entry with a colon is a clock time or an
# elapsed H:MM and is never scaled.  Values are minutes per unit.
TIME_UNITS <- c(minutes = 1, hours = MINS_PER_HOUR, days = MINS_PER_DAY, weeks = MINS_PER_WEEK)
TIME_UNIT_DEFAULT <- "minutes"
# Clock ("Actual time") entry addresses only the 24 hours after the procedure
# start, so it is offered for these units only; days and weeks are elapsed.
CLOCK_TIME_UNITS <- c("minutes", "hours")
TIME_MODES <- c("clock", "relative")
# The plot the app opens with (Shafer, 2026-11-13): minutes, from 0 to 180,
# the length of an intravenous anaesthetic.  A repeating oral dose prescribed
# while the time settings are still these switches them, once per session, to
# REPEATING_ORAL_TIME_UNIT from 0 to REPEATING_ORAL_PLOT_MINUTES
# (repeatingOralSwitch in R/app_server.R).  Defaults only: the user may change
# either at any time, and the switch never comes back.
TIME_MAXIMUM_DEFAULT <- 180
REPEATING_ORAL_TIME_UNIT <- "days"
REPEATING_ORAL_PLOT_MINUTES <- 30 * MINS_PER_DAY
# The Time Display the app opens with: elapsed time, counted from zero.  Actual
# (clock) time is a choice in the Time panel for minutes and hours.
TIME_MODE_DEFAULT <- "relative"
# A time converted to another unit is rounded to TIME_SNAP_DIGITS decimal
# places of a minute (0.001 min) and written with TIME_STRING_DIGITS
# significant digits.  Ten digits make every conversion, and any chain of them,
# return the identical minutes on a 0.001 minute grid up to a year (six digits
# did not: day 5 became 0.714286 weeks, 7200.00288 minutes, which moved a
# scheduled stop past a repeat).
TIME_STRING_DIGITS <- 10
TIME_SNAP_DIGITS <- 3

# TCI target rows and the inhaled agents are simulated only on plots of this
# length or less.  Beyond a week the TCI controller writes ever more rows, and
# the gas engine's uptake coupling is frozen over steps of about maximum/601.
ACUTE_MAX_PLOT_MINUTES <- MINS_PER_WEEK

# Drugs that are only meaningful over weeks to months.  Adding one to a plot
# shorter than a week offers to switch the Time units to days, 365 days.
LONG_TERM_DRUGS <- c("amiodarone", "semaglutide", "semaglutideOral", "dulaglutide",
                     "tirzepatide", "evolocumab", "emicizumab", "tocilizumab",
                     "basiliximab", "vilobelimab", "cabotegravir", "adalimumab")
LONG_TERM_PLOT_MINUTES <- 365 * MINS_PER_DAY

# The Max time choices for each time unit: the durations (minutes) and the
# tick spacing (minutes) of each.  "minutes" and "hours" offer the same
# durations, so switching between them never changes Max time.  365 days is
# not a multiple of its 30-day ticks: the axis runs past the last tick.
MAX_TIMES <- list(
  minutes = data.frame(
    times = MINS_PER_HOUR * c(1, 2, 4, 6, 8, 12, 18, 24),
    steps = c(10, 15, 30, 60, 60, 120, 180, 240)
  ),
  hours = data.frame(
    times = MINS_PER_HOUR * c(1, 2, 4, 6, 8, 12, 18, 24),
    steps = MINS_PER_HOUR * c(0.25, 0.25, 0.5, 1, 1, 2, 3, 4)
  ),
  days = data.frame(
    times = MINS_PER_DAY * c(2, 3, 4, 7, 14, 28, 56, 91, 182, 365),
    steps = MINS_PER_DAY * c(0.5, 0.5, 1, 1, 2, 7, 7, 7, 14, 30)
  ),
  weeks = data.frame(
    times = MINS_PER_WEEK * c(4, 8, 13, 26, 39, 52),
    steps = MINS_PER_WEEK * c(1, 1, 1, 2, 3, 4)
  )
)
# The word each unit's Max time choices are labelled in ("1 hour", "365 days")
MAX_TIME_LABEL_UNITS <- c(minutes = "hour", hours = "hour", days = "day", weeks = "week")
# Every Max time any unit offers.  input$maximum outside this is refused; one
# inside it but not in the current unit's list is a moment when the browser has
# not yet caught up with a change of unit.
MAX_TIME_VALUES <- sort(unique(unlist(lapply(MAX_TIMES, `[[`, "times"))))
# The Max time and Min time sliders (timeSliderRange() in R/utils-time.R):
# minutes from 0 to the unit's longest Max time, in these steps.  The values
# stay in minutes whatever the unit, as input$maximum always has; app.js shows
# them in the unit.
TIME_SLIDER_STEPS <- c(minutes = 5, hours = 15, days = MINS_PER_DAY, weeks = MINS_PER_WEEK)
# Tick spacings (minutes) for a plot that is not one of the MAX_TIMES lengths
# from 0, such as a window from 15 to 16 weeks: the smallest that leaves at
# most AXIS_MAX_TICK_INTERVALS intervals across the window (axisTimeStep()).
AXIS_TICK_STEPS <- list(
  minutes = c(1, 2, 5, 10, 15, 20, 30, 60, 120, 180, 240, 360),
  hours   = MINS_PER_HOUR * c(0.25, 0.5, 1, 2, 3, 4, 6),
  days    = MINS_PER_DAY * c(0.25, 0.5, 1, 2, 7, 14, 30, 60),
  weeks   = MINS_PER_WEEK * c(0.25, 0.5, 1, 2, 4, 8)
)
AXIS_MAX_TICK_INTERVALS <- 8
# How close (minutes) the last dose or event may come to the end of the plot
# before the plot is lengthened to show what follows it.  30 minutes is the
# original rule, kept so that the minute and hour plots are unchanged.
TIME_EXTEND_MARGIN <- c(minutes = 30, hours = 30, days = MINS_PER_DAY / 2, weeks = MINS_PER_WEEK)

REFERENCE_TIME_NONE <- "none"
NORMALIZE_NONE <- "none"
# The choices of the plot's own controls, which a link or a forged input can
# replace with anything (Carbon's third UI audit, 2026-11-15, C1)
PLOT_NORMALIZATIONS <- c(NORMALIZE_NONE, "Peak plasma", "Peak effect site")
PLOT_TYPICAL_CHOICES <- c("none", "Mid", "Range")
PLOT_LINE_TYPES <- c("blank", "solid", "dashed", "dotted", "dotdash")
# Shown under Graph Options while the plasma and effect-site lines share a
# line type, which draws two curves that cannot be told apart (Dennis Fisher,
# 2026-10-08, who suggested the wording)
LINETYPE_SAME_MESSAGE <- paste(
  "Plasma and effect site lines should be displayed with different line",
  "types; with the same one the two curves cannot be told apart."
)
PK_EVENT_DEFAULT <- "default"

PLOT_ID_EVENTS      <- "Events"
PLOT_ID_MEAC        <- "MEAC"
PLOT_ID_INTERACTION <- "Interaction"
PLOT_NAME_EVENTS      <- "Events"
PLOT_NAME_MEAC        <- "% MEAC"
PLOT_NAME_INTERACTION <- "p response"

# Buprenorphine / opioid-receptor interaction panels (R/opioidReceptorInteraction.R)
OPIOID_RECEPTOR_INPUT  <- "opioidReceptorInteraction"
# PROTOTYPE sliders (Shafer, 2026-11-20) exploring the two inter-patient axes
# the source papers' random effects identify (Olofsen 2022; Yassen 2006/2007):
#  * Opioid sensitivity: a continuous theta OFFSET added to the tolerance theta
#    (one physical occupancy, so it moves the transduction and full-agonist
#    potency on the same axis as tolerance).  Negative = more sensitive
#    (potency up); positive = less sensitive / more tolerant.  +/-1 ~ x/divide
#    3 in potency, the span of the naive<->chronic shift and the koff IIV.
#  * Buprenorphine onset/offset: a multiplier on buprenorphine's biophase tPeak
#    (ke0), the rate-limiting step for its slow onset AND offset (biophase, not
#    receptor dissociation).  >1 slower, <1 faster; the ke0 IIV is ~50-85% CV.
OPIOID_SENSITIVITY_INPUT    <- "opioidSensitivity"
OPIOID_SENSITIVITY_MIN      <- -1
OPIOID_SENSITIVITY_MAX      <-  1
OPIOID_SENSITIVITY_DEFAULT  <-  0
BUPRENORPHINE_OFFSET_INPUT   <- "buprenorphineOffset"
BUPRENORPHINE_OFFSET_MIN     <- 0.5
BUPRENORPHINE_OFFSET_MAX     <- 2
BUPRENORPHINE_OFFSET_DEFAULT <- 1
PLOT_NAME_OCCUPANCY    <- "receptor occupancy"
PLOT_NAME_RESP         <- "vent. depression"
PLOT_NAME_ANALGESIA    <- "analgesia (MEAC eq)"
OR_FREE_LABEL          <- "free receptor"

# The time line the closed-form engines simulate on (R/simulationTimeGrid.R).
# PRE_DOSE_OFFSET puts a point just before each dose, where the time until
# threshold jumps.  Up to GRID_LEGACY_MAXIMUM (a day) each gap between knots
# gets the GRID_LOG_POINTS geometric offsets it always had, so those plots are
# unchanged point for point.  Beyond it the fill starts at
# maximum / GRID_FINE_POINTS (or at the drug's own start, if that is later)
# and no step is longer than maximum / GRID_UNIFORM_POINTS.
#
# The two counts were chosen by measurement, the closed form evaluated at 8 to
# 32 points inside every step against the straight line the plot draws across
# it (Claude Code, 2026-10-07):
#
#   GRID_UNIFORM_POINTS = 500.  On a 52-week plot of a two-compartment model
#   with Pollak 2000's amiodarone parameters (half-lives 17.3 h and 55.4 d),
#   given as Pollak's seven-step oral regimen at constant rates or as
#   400 mg/day stopped at day 180, no chord strays from the curve by more than
#   0.4% of the peak.  1000 does no better -- the largest error sits where the
#   geometric steps hand over to uniform ones, and that point moves with the
#   step -- and doubles the points on a plot with few doses.  The uniform
#   steps there are 17.5 h, two to four pixels on a full-width plot.
#
#   GRID_FINE_POINTS = 20000.  What decides it is the peak after an oral dose,
#   which nothing else puts a point near.  The earliest in the library is
#   oxycodone's plasma peak, 30 min after the dose.  Starting the fill at
#   maximum / 20000 (26 min on a 52-week plot) draws every oral drug's plasma
#   and effect-site peak, under daily dosing for 52 weeks, to within 0.4% of
#   its height; starting it at maximum / 2000 (4.4 h) drew oxycodone's at 42%,
#   and maximum / 10000 at 94%.  On a plot shorter than 20000 x start (about
#   two weeks) the fill starts exactly where it always did.
#
#   Cost, 10 mg of oxycodone four times a day for 52 weeks with the time until
#   threshold: 24,752 points and 1.7 s, against 52,416 points and 10.2 s on the
#   line before this change (5,824 points and 0.4 s at 2000).  Once a day:
#   9,100 points and 0.5 s, against 15,652 and 2.7 s.
PRE_DOSE_OFFSET     <- 0.01
GRID_LOG_POINTS     <- 41
GRID_LEGACY_MAXIMUM <- MINS_PER_DAY
GRID_UNIFORM_POINTS <- 500
GRID_FINE_POINTS    <- 20000

DEBUG_LEVEL_OFF <- 0
DEBUG_LEVEL_NORMAL <- 1
DEBUG_LEVEL_VERBOSE <- 2
# The session's debug log (?debug=1) keeps its first line, the build, and its
# newest lines up to about this many characters (appendDebugLog() in
# R/app_globals.R): the whole log is copied at every line written and sent to
# the browser at every flush, so a long session made each write slower.
DEBUG_LOG_MAX_CHARS <- 200000

# Every https URL on one of these websites in a drug reference, wherever it
# stands in the citation, is shown in the UI as a link labelled with the
# site's name (citationLinks() in R/utils-shiny-ui.R).
CITATION_WEBSITES <- c(
  "PubMed" = "pubmed.ncbi.nlm.nih.gov",
  "DOI"    = "doi.org",
  "PAGE"   = "www.page-meeting.org"
)

DEFAULT_CONFIG <- list(
  title = "stanpumpR",
  source_link = "https://github.com/StevenLShafer/stanpumpR",
  debug = DEBUG_LEVEL_OFF,
  long_title = FALSE,
  # Whether this deployment offers Export's email and Single Paper Review's
  # counting at all (emailAvailable()).  TRUE here, so a deployment with
  # working credentials behaves as it always has; set it FALSE to withdraw
  # mail without removing the credentials, which is what a host that blocks
  # the mail ports needs.
  email_enabled = TRUE,
  # The audit's button that ends the session on purpose (R/self-test.R).
  # FALSE here, so it exists only where a deployment asks for it.
  self_test = FALSE,
  # The address this deployment is reached at, which is where the link in
  # an Export email opens the case (emailLinkBase(), R/email-link.R).  A
  # setting and never the address a session's browser reports, which a page
  # can make anything.  The public app's by default, as the email's own text
  # and signature are its author's; a deployment at another address names
  # its own (https, or http on the machine itself), and "none" sends the
  # email without a link (EMAIL_LINK_NONE).
  public_url = "https://stanpumpr.io/"
)

# Which of the package's apps a deployment runs (R/standalone-apps.R).  A host
# that runs the repository's root app.R whatever entry point it is pointed at
# -- Posit Connect Cloud does -- selects among them with this content
# environment variable; one that runs the file it is pointed at, as
# shinyapps.io does, needs none and sets none.
#
# It is deliberately not a config.yml setting: it is read before any config
# is, and configFromEnvironment() reads only the names CONFIG_ENV_SETTINGS
# lists, so it passes that by untouched.
STANPUMPR_APP_ENV <- "STANPUMPR_APP"
STANPUMPR_APPS <- c(stanpumpr = "run_app",
                    gasengine = "run_gas_app",
                    tdmengine = "run_tdm_app",
                    amiodarone = "run_amiodarone_app")
STANPUMPR_APP_DEFAULT <- "stanpumpr"

# The button that ends the session on purpose, for the black-box UI audit
# (R/self-test.R; Steven L. Shafer, 2026-12-10).  The label says what it does
# in the two words a user would need, and names the audit, so that nobody who
# meets it on a deployment that has it on can take it for a clinical control.
SELF_TEST_LABEL <- "Break this session"
SELF_TEST_TOOLTIP <- paste(
  "For the audit: ends this session on purpose, the way a lost connection",
  "would, so that the offer of the case back can be tested."
)
SELF_TEST_MESSAGE <- paste(
  "This session was ended on purpose by the audit's \"Break this session\"",
  "button.  Nothing is wrong with the program."
)

# TCI API (tci-api.R).  The stateless HTTP API that hands a pump controller its
# next infusion rate; docs/tci-api.md is the specification (version 1.0), and
# GET /tci/v1/drugs publishes these values under `limits`.  Within version 1
# nothing here changes meaning: a token, a drug or a bound may only be added.
TCI_API_VERSION <- "1.0"
TCI_API_MIN_INTERVAL <- 1              # s: the controller's update interval, the time a rate is held
TCI_API_MAX_INTERVAL <- 60             # s; above tPeak / 3 for the drug the response warns INTERVAL_LONG
TCI_API_MAX_HISTORY <- 20000L          # events in one request; longer is 413 HISTORY_TOO_LONG
TCI_API_LOOKAHEAD_MAX <- 30000         # s: how far the predictions look, STANPUMP's look_ahead() horizon
TCI_API_LOOKAHEAD_EXACT_STEPS <- 300L  # plans targetReachedAt runs at the controller's own interval before ...
TCI_API_LOOKAHEAD_MAX_STEP <- 60       # ... its step grows by a tenth per plan, up to this many seconds
TCI_API_CLOCK_SKEW <- 2                # s a history event may lie after `now` and be clamped to it
TCI_API_SERVER_SKEW <- 30              # s between the controller's clock and the server's before CLOCK_SKEW
# The ceiling on pump.maxRate, by the pump's rate units (Steven L. Shafer,
# 2026-12-27, after the second security audit: the bounds "are OK, but pretty
# extreme. Should we narrow them so they don't look ridiculous?").  One
# number, 1e5, served every unit until then: 100 litres an hour in mL/hr,
# and LESS than propofol at an ordinary pump's 1200 mL/hr in mcg/min
# (200,000).  Now 10 L/hr by volume and one mass rate, 10 g/min, written in
# each mass unit (per kilogram, a hundredth of it); Claude's figures, far
# above any pump and still numbers a person can read.
TCI_API_MAX_RATE_BY_UNITS <- c(
  "mL/hr" = 1e4,
  "mg/hr" = 6e5, "mg/min" = 1e4, "mcg/hr" = 6e8, "mcg/min" = 1e7,
  "mg/kg/hr" = 6e3, "mg/kg/min" = 100, "mcg/kg/hr" = 6e6, "mcg/kg/min" = 1e5)
TCI_API_MAX_RATE <- max(TCI_API_MAX_RATE_BY_UNITS)   # the largest of them, for /limits' older field
# pump.rateResolution is at least this share of pump.maxRate: 1e-320 was a
# finite number the rounding could not carry, answered 500 (the same audit).
# A billionth, not a millionth: a pump of 1200 mL/hr that steps by 0.001 is a
# plausible one, and a millionth refused it (CodeRabbit on PR 1472).
TCI_API_MIN_RESOLUTION_SHARE <- 1e-9
# A JSON number at or past 2^53 is no longer read exactly (9007199254740993
# arrives as ...992), so none is taken: no field here has a use for one.
TCI_API_MAX_EXACT <- 2^53
TCI_API_TARGET_CEILING <- 5            # x the library's Upper: a higher target is refused
TCI_API_ON_TARGET <- 0.01              # within this fraction of the target counts as on target
TCI_API_DELIVERY_TOLERANCE <- 0.02     # the pump's totaliser may differ from the history by this fraction ...
TCI_API_DELIVERY_TOLERANCE_ML <- 0.5   # ... or by this many mL of the syringe, whichever is larger
TCI_API_MIN_INFUSATE <- 1e-3           # least syringe concentration, in its own units (0.001 mg/mL or 0.001 mcg/mL)
TCI_API_PK_CACHE_SIZE <- 256L          # distinct covariate sets whose PK the server keeps (tciApiPK())
# The unit tokens: one closed, case-sensitive list in the library's spellings.
TCI_API_RATE_UNITS <- c("mL/hr", "mg/hr", "mg/min", "mcg/hr", "mcg/min",
                        "mg/kg/hr", "mg/kg/min", "mcg/kg/hr", "mcg/kg/min")
TCI_API_AMOUNT_UNITS <- c("mL", "mg", "mcg")
TCI_API_BOLUS_UNITS <- c(TCI_API_AMOUNT_UNITS, "mg/kg", "mcg/kg")
TCI_API_INFUSATE_UNITS <- c("mg/mL", "mcg/mL")
TCI_API_CONCENTRATION_UNITS <- c("mcg/mL", "ng/mL")   # the drug decides which
TCI_API_VOLUME_UNITS <- "mL"
TCI_API_PUMP_STATES <- c("running", "paused", "alarm", "occlusion",
                         "syringeEmpty", "purging", "standby")
# An RFC 3339 time as the API accepts it: date and clock fields within their
# ranges (the 60th second for a leap second), optional fractional seconds, and
# a mandatory Z or numeric offset.  Mirrored in inst/api/openapi.json.
TCI_API_TIME_PATTERN <- paste0(
  "^[0-9]{4}-(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])",
  "[Tt ]([01][0-9]|2[0-3]):[0-5][0-9]:([0-5][0-9]|60)(\\.[0-9]+)?",
  "([Zz]|[+-]([01][0-9]|2[0-3]):[0-5][0-9])$")

# PREGNANCY.  The Patient Profile's Pregnant field, read only by the models
# that name `pregnant` in their signature (R/pregnancy.R lists them, and the
# help's Cautions page says which).  The field is offered for a woman from
# PREGNANCY_MIN_AGE up to but not including PREGNANCY_MAX_AGE years; outside
# that, or for a man, the flag is FALSE whatever the control last said.
# The factors each model applies are from that drug's own pregnancy sources
# (inst/extdata/pregnancyRegistry.csv; the first eight from the review of
# Ansari, Carvalho, Shafer and Flood, Anesth Analg 2016;122:786-804,
# PREGNANCY_REFERENCE in R/pregnancy.R), and describe late pregnancy, the
# third trimester and term, where most of the data were collected.
PREGNANCY_MIN_AGE <- 12
PREGNANCY_MAX_AGE <- 60
# Renal blood flow and the glomerular filtration rate "are increased 50% by
# the second trimester and remain increased until 3 months postpartum"
# (Ansari 2016, Clearance).  The models of drugs cleared mostly by filtration
# apply it to the renal function their published clearance terms read, and
# only when the serum creatinine is blank (pregnancyGfrFactor()): a measured
# pregnant creatinine already carries the rise.
PREGNANCY_GFR_FACTOR <- 1.5

# Toxic metabolites (Steven L. Shafer, 2026-11-13): metabolites that add to a
# drug's toxicity and not to its therapeutic effect -- lidocaine's MEGX
# (R/drugs_MEGX.R), pethidine's norpethidine (R/drugs_norpethidine.R) and
# ropivacaine's PPX (R/drugs_PPX.R, 2026-11-17).
# Their panels' labels are drawn in TOXIC_LABEL_COLOUR (R/toxicMetabolites.R).
TOXIC_METABOLITES <- c("MEGX", "norpethidine", "PPX")
TOXIC_LABEL_COLOUR <- "red"

# The summed toxicity threshold drawn on a toxic metabolite's panel
# (R/toxicMetabolites.R): the parent plus the metabolite against one
# concentration.  Lidocaine + MEGX against 5 mcg/mL is the convention of
# Crouch 2023 (Anesthesiology 138:71-81, read in full: "[lidocaine] + [MEGX]
# + 0.25*[GX] ... with the reference of toxicity threshold at 5.0 ug/ml"),
# drawn on Steven L. Shafer's instruction (2026-11-13).  GX is not modelled,
# so the line drawn is lidocaine + MEGX.
TOXIC_SUM_THRESHOLDS <- data.frame(
  metabolite = "MEGX",
  parent     = "lidocaine",
  threshold  = 5,          # in the panel's units
  units      = "mcg/mL",
  stringsAsFactors = FALSE
)

# BAYESIAN UPDATE (R/bayesian.R, help page models/bayesian).  The sidebar's
# Bayesian Updating panel: measured concentrations, and the variabilities of
# the maximum a posteriori estimate, each a coefficient of variation in
# percent.  The between-patient variabilities are the spread of the
# individual's clearance and of the individual's volume about the model's
# (the prior, omega; one slider for each since 2026-12-13, Steven L. Shafer's
# request, one slider having served both until then); residual variability the
# spread of a measurement about the individual's predicted concentration
# (sigma), which takes in the assay and also errors in the recorded dose and
# sample times and in the model itself.  Named "residual", not "assay", and
# 5% by default, which is about where it comes down to in modelling (Steven L.
# Shafer, 2026-11-13; he chose both defaults).  The estimate
# depends only on the ratio of the two (the objective, R/bayesian.R, scaled
# by sigma^2).  The defaults were 25% and 5% until 2026-12-09, which made a
# measurement weigh about 24 times the prior (inverse variance).  They are now
# 35% and 23%, near the medians of what published population models carry
# (Steven L. Shafer, 2026-12-09: "Move the defaults (in the absence of more
# specific guidance from the literature) towards median values").  The
# medians come from a first pass over the structured entries of the digest
# cards (papers/digests/), one value per card: between-subject variability
# 33% on clearance (n = 323) and 37% on volume (n = 208), proportional
# residual 23% (n = 297, 10th-90th percentile 10-40%).  35% was the slider
# step nearest to both while one value served clearance and volume
# (docs/bayesian-tdm-review.md); with a slider for each, it is still the step
# nearest to each median (33% and 37%, on a step of 5), so the split left
# every default estimate as it was.  Both stay at 35%, not at the medians
# themselves on a step of 1 (Steven L. Shafer, 2026-12-13: "Keep 35% for
# both"; the help page says the models examined have 33% and 37%).  A
# measurement now weighs about 2.2 times the prior.  A drug's own
# published values, once recorded, are the more specific guidance that
# should replace these.
# The original STANPUMP's generic clearance-and-volume update (BAYES.C,
# Maitre and Shafer) entered omega 0.26 and sigma 0.05, commented as "30%
# variability, ln(1.30) = .26", but its funk() divides by them unsquared, so
# they acted as variances: about 51% and 22% as coefficients of variation.
# The clearance's: the names, like the slider's input ID (bayesPKVariability),
# are from when one value served clearance and volume, and are kept so that a
# link made then still reads (its value is then the volume's too:
# bayesVolumeFromLink(), R/bayesian-server.R)
BAYES_PK_VARIABILITY_DEFAULT <- 35
BAYES_PK_VARIABILITY_MIN <- 5
BAYES_PK_VARIABILITY_MAX <- 100
# The volume's (the volume factor moves every volume and intercompartmental
# clearance, R/bayesian.R)
BAYES_VOLUME_VARIABILITY_DEFAULT <- 35
BAYES_VOLUME_VARIABILITY_MIN <- 5
BAYES_VOLUME_VARIABILITY_MAX <- 100
BAYES_RESIDUAL_VARIABILITY_DEFAULT <- 23
BAYES_RESIDUAL_VARIABILITY_MIN <- 1
BAYES_RESIDUAL_VARIABILITY_MAX <- 50
# The sliders' steps; a teaching scenario's values must lie on them, or the
# browser snaps a value the scenario's page prints (helpScenarioCheck())
BAYES_PK_VARIABILITY_STEP <- 5
BAYES_VOLUME_VARIABILITY_STEP <- 5
BAYES_RESIDUAL_VARIABILITY_STEP <- 1
# The most measured concentrations the table holds
MAX_BAYES_OBSERVATIONS <- 30L
# The latest measurement an update uses, minutes: the longest plot the app
# offers (365 days).  The fit simulates to its last measurement, so a time
# with no ceiling (1e12 minutes, typed or in a link) ran tciSchedule() or a
# schedule's repeats for hours; in the app the end of the plot is the limit
# (bayesianUpdateDrugs(maximum =)).
BAYES_MAX_TIME <- max(MAX_TIME_VALUES)
# The most a caller may raise that to for itself (bayesianLongest(),
# R/bayesian.R): ten years.  AmiodaroneR (R/amiodaroneApp.R) is the one
# caller that does, for a drug taken for years whose terminal half-life is 55
# days.  stanpumpR, TDMEngineR and the HTTP APIs keep BAYES_MAX_TIME.  Ten
# years is Claude's figure (2026-12-30): well past the longest follow-up in
# Pollak 2000, 92 months, and a bound all the same, which is what the limit
# above is for.
BAYES_LONGEST_LIMIT <- 10 * MINS_PER_YEAR
# Rows the table is drawn with when empty
BAYES_TABLE_BLANK_ROWS <- 4L
# The estimate is searched within this factor of the model's clearance and
# volume either way (exp(+/- log(20)), 20 times the 25% prior's standard
# deviation): a bound the prior never reaches in practice, there only so that
# a measurement that no clearance can explain (a level entered in the wrong
# units) cannot drive the search to a volume of zero.
BAYES_FACTOR_LIMIT <- 20
# The parameters the Simulation API's pkMultipliers scale, each on its own
# (validateIndividual(), pkParameterProblem()), and how far: as far as the
# Bayesian update's search goes, 20 times either way
PK_MULTIPLIER_PARAMETERS <- c("v1", "v2", "v3", "cl1", "cl2", "cl3")
PK_MULTIPLIER_LIMIT <- BAYES_FACTOR_LIMIT
# The scales a source may print a between-patient variability on
# (inst/extdata/pkVariability.csv).  The scale is READ from the source, never
# assumed: a paper may print omega, omega squared or a per cent CV under
# headings that do not distinguish them.  "cv_percent" is the exact log-normal
# coefficient of variation, 100 sqrt(exp(omega^2) - 1), which bayesianSD()
# inverts; a source that prints 100 omega instead and calls it %CV, as many do
# without saying so, gives a larger omega, by an amount that GROWS WITH THE CV:
# 1.5% at a CV of 25, 4.8% at 45, 17.5% at 92 (R/pkVariability.R tabulates it,
# and says which direction those figures are in; the reverse reading is larger).
# So that residual ambiguity is tolerated for a modest CV and is not small for a
# large one; omega against omega squared, a factor of two, is never tolerated.
PK_VARIABILITY_SCALES <- c("cv_percent", "omega_sd", "omega_variance")
# An off-diagonal of the between-patient Omega matrix: a covariance between two
# parameters, on a row whose `parameter` is the pair "a:b" (both in
# PK_MULTIPLIER_PARAMETERS) and whose `value` is the covariance as printed, on
# the LOG scale, the same units as omega_variance, so it drops straight into the
# matrix beside the squared omega_sd diagonal (pkVariabilityOmegaMatrix()).  It
# is read, never assumed, and populated ONLY where a source prints the
# off-diagonal; most print the diagonal alone, and a guessed correlation is the
# same hazard as a guessed scale.  A covariance may be of either sign, so it is
# not held positive as the diagonal scales are.
PK_VARIABILITY_COVARIANCE_SCALE <- "omega_covariance"
# The verification values that mean the source itself was read, so the row may
# be used (pkVariabilityOmega()); anything else is recorded and not used, as in
# therapeuticRanges.csv and pregnancyRegistry.csv
PK_VARIABILITY_READ <- c("read_full_text", "read_abstract")
# A row that no source prints: this project's own re-estimate from a source's
# individual data, with the document that records it named in `source`
# (amiodarone, docs/bayesian-tdm-review/amiodarone.md).  It is its own label so
# that nobody takes it for a published number, and it is used for ONE thing,
# the starting priors of a drug's therapeutic drug monitoring page
# (pkVariabilityPrior(), below).  The probability of target attainment takes
# only what was read in a primary source (PK_VARIABILITY_READ), as before.
PK_VARIABILITY_REESTIMATED <- "reestimated"
# The verification values a monitoring page's starting priors may come from
PK_VARIABILITY_PRIOR <- c(PK_VARIABILITY_READ, PK_VARIABILITY_REESTIMATED)
# The registry's residual row, a proportional (or log-transformed) residual
PK_VARIABILITY_RESIDUAL <- "residual_proportional"
# Which of a drug's recorded parameters the Bayesian update's two factors
# start from (pkVariabilityPrior(); Steven L. Shafer, 2026-12-31, "Build it
# that way").  The clearance factor multiplies cl1 and takes cl1's.  The
# volume factor multiplies every volume and every intercompartmental
# clearance, and one number has to stand for them: the central volume's,
# which nearly every source reports and many report alone, and where a source
# estimated none on the central volume (amiodarone, whose data support none
# there) the first it did report, in this order.
PK_PRIOR_CLEARANCE_PARAMETER <- "cl1"
PK_PRIOR_VOLUME_ORDER <- c("v1", "v2", "v3", "cl2", "cl3")
# Probability of target attainment (R/targetAttainment.R).  The samples are a
# compromise: the standard error of a probability near 0.95 is
# sqrt(0.95 x 0.05 / n), so 400 samples give about 1.1 percentage points, which
# is finer than the number is displayed to, and each sample costs a PK rebuild
# and a simulation, 0.007 to 0.018 s since 2026-12-28, so 400 is 3 to 7 s,
# on the app's own path as from a script (0.067 s and 27 s until 2026-12-27,
# and about twice this on the app's path until 2026-12-28:
# R/targetAttainment.R, WHAT IT COSTS).
TARGET_ATTAINMENT_SAMPLES <- 400L
# The times a probability is reported at, where the caller names none: even
# steps over the simulation, fine enough that the time a redose is prompted at
# is read to better than a minute over an ordinary operating day
TARGET_ATTAINMENT_TIMES <- 200L
# Fixed, so that the same patient and regimen always give the same probability:
# a figure that moved between two identical redraws would read as a defect.
TARGET_ATTAINMENT_SEED <- 20261217L
# The probability a prophylactic regimen is held to, and so the level at which
# a redose is prompted (Steven L. Shafer, 2026-12-17: "to have a 95% probability
# of continuously remaining above the MIC for Staph Aureus")
TARGET_ATTAINMENT_PROBABILITY <- 0.95
# The panel's name and units.  A derived panel like % MEAC and % effect: read
# off the drug's own threshold and its published variability, so it is drawn
# directly under the drug's own panel and nothing is simulated for the plot
# that the panel does not simulate for itself.
TARGET_ATTAINMENT_PANEL <- "target attainment"
TARGET_ATTAINMENT_UNITS <- "% above threshold"
# The band drawn on it: from the probability a regimen is held to up to 100%,
# the "where you want to be" band, as the SpO2 panel's GAS_SPO2_BAND is
TARGET_ATTAINMENT_BAND <- c(100 * TARGET_ATTAINMENT_PROBABILITY, 100)
# The even steps the panel is computed at: fewer than TARGET_ATTAINMENT_TIMES,
# because every one of them is a row of every sample's output grid and the
# probability curve is smooth between the dose times.  AT a dose it is not,
# so each dose's own time and the instant before it are read as well, whatever
# this is (targetAttainmentTimes()).
TARGET_ATTAINMENT_PANEL_TIMES <- 120L
# How long before each dose that instant is, minutes: the engine's own
# pre-dose point (PRE_DOSE_OFFSET), so before a bolus it is a point every
# sample's time line already has.  A dose's own time is read AFTER the dose,
# so the lowest share of a regimen of boluses, the one just before a redose,
# is at no time an even grid holds unless one happens to fall there: with
# cefazolin redosed at 192.25 minutes the share was 0.95 at 189.58, 0.9475 at
# 192.24 and 1 at 192.25, and on the panel's 120 even steps the first
# shortfall was reported at 403 minutes (2026-12-28; the HTTP endpoint's grid
# had the same gap, Devin's review of PR 1469).  What a redose restores is not
# what was held.
TARGET_ATTAINMENT_BEFORE_DOSE <- PRE_DOSE_OFFSET
# How far the redose prompt rounds the crossing time, minutes.  The crossing is
# much noisier than the probability -- near it the probability curve is nearly
# flat, and the same cefazolin regimen gave 183, 215, 191 and 193 minutes at
# n = 50, 100, 200 and 400 -- so the prompt must not read to the minute.
TARGET_ATTAINMENT_ROUNDING <- 5
# The most iterations of the search (bayesianSearch(), about three
# simulations each); the fits measured take 3 to 8
BAYES_MAX_ITERATIONS <- 50L
# The relative step of the search's finite differences (bayesianSearch())
BAYES_JACOBIAN_STEP <- 1e-6
# The longest an update searches, seconds, all drugs together: no further
# simulation is started after it.  A worker runs one session's R at a time,
# so a fit holds every session on it; six interacting antiseizure drugs over
# 52 weeks, each simulation of them seconds long, held one for more than
# eight minutes (Carbon's second UI audit, 2026-11-15, F3).  The fits
# measured take 1 to 10 seconds.
BAYES_MAX_SECONDS <- 30
# The label of the population curve drawn beside the individualized one, and
# the label added to the individualized (posterior) curve in the legend when
# its population companion is drawn, so the two fits read apart (Steven L.
# Shafer, 2026-12-16: "add '(individual)' to help clarify the population fit
# from the individual fit")
BAYES_PRIOR_LABEL <- "population"
BAYES_INDIVIDUAL_LABEL <- "individual"
# How far its colour is mixed towards black or white (alternativeModelColor()):
# further than the other companions' 0.45, so that a drug with the
# population line and another companion (Minto or Schnider, "no
# interactions") draws the two in different colours
BAYES_PRIOR_COLOR_AMOUNT <- 0.7
# With the antiseizure interactions on, the measured drugs are updated in
# turn, at most this many times, until no estimate moves by more than
# BAYES_JOINT_TOLERANCE (relative) from one pass to the next (R/bayesian.R;
# Carbon's fourth UI audit, 2026-11-15, H8).  A pass whose inputs did not
# change reuses its fits, so a single measured drug costs one fit.
BAYES_JOINT_PASSES <- 6L
BAYES_JOINT_TOLERANCE <- 1e-3

# Suggest a schedule (R/tdm-schedule.R, docs/tdm-dose-schedule.md; Steven L.
# Shafer, 2026-12-11).  The metrics a target can be read as, phase 1: the
# concentration at every time in the window, the trough before each dose, the
# concentration a stated time after each dose, the average over each dosing
# interval, a maintenance regimen's steady-state area under the curve over 24
# hours (24 * the interval average, the vancomycin AUC24/MIC target of Rybak
# 2020), and a course's area under the curve.
TDM_SCHEDULE_METRICS <- c("Concentration" = "curve", "Trough before each dose" = "trough",
                          "Time after each dose" = "after",
                          "Average over each dosing interval" = "average",
                          "Area under the curve over 24 hours" = "auc24",
                          "Area under the curve of the course" = "auc")
# The times between levels the dialog's slider offers, minutes: the dose
# changes only where a level is drawn (Steven L. Shafer, 2026-12-13: "a
# slider could represent time to next assay, with a log scale from 1 day to
# 360 days"; "Build the time-to-next-level slider").  About evenly spaced on
# a log scale, each a time a clinician would choose; from 4 hours, not 1
# day, for the drugs measured every 12 to 24 hours (vancomycin) and the
# courses that last a day (high-dose methotrexate).  A scheduled unit's
# slider starts at its own dosing interval, which is always one of them.
TDM_SCHEDULE_LEVEL_TIMES <- c(c(4, 6, 8, 12) * MINS_PER_HOUR,
                              c(1, 2, 3, 4, 5, 7, 10, 14, 21, 28, 42, 56, 90, 120, 180, 270,
                                360) * MINS_PER_DAY)
# How often the dose may change, the control the slider replaced: an R
# caller may still name one ("dose" is the unit's own interval)
TDM_SCHEDULE_CHANGES <- c("Every dose" = "dose", "Every day" = "day", "Every week" = "week",
                          "Every two weeks" = "twoWeeks")
TDM_SCHEDULE_CHANGE_MINUTES <- c(day = MINS_PER_DAY, week = MINS_PER_WEEK,
                                 twoWeeks = 2 * MINS_PER_WEEK)
# The time axis's tick steps past the app's longest plot, minutes, by unit,
# and the most ticks' intervals (tdmEngineAxisStep(), R/tdmEngineApp.R).
# Only an edition of the TDM page with longer plots of its own gets there:
# AmiodaroneR's run to five years, which stanpumpR's own steps (60 days at
# most) would tick thirty times.
TDM_LONG_AXIS_STEPS <- list(days = MINS_PER_DAY * c(60, 90, 120, 180, 365),
                            weeks = MINS_PER_WEEK * c(8, 13, 26, 52))
TDM_LONG_AXIS_MAX_TICKS <- 13
# How long an example loaded into an edition's page waits for the browser to
# report the patient's fields it was asked to change, milliseconds
# (tdmEngineServer()).  Its doses and levels are placed when the fields hold
# its patient, which takes a fraction of a second; after this long without
# that it is given up, nothing placed, and the page says
# TDM_EXAMPLE_NOT_LOADED.  Five seconds, so that a slow connection is not
# taken for a failure.
TDM_EXAMPLE_WAIT_MS <- 5000
TDM_EXAMPLE_NOT_LOADED <- paste(
  "The example was not loaded: the patient's fields did not take its values.",
  "The doses and levels on the page are as they were. Choose Load this example again.")
# A patient's laboratory fields, which an example loaded into the page can
# only empty: a number in one is in the units the page is showing
# (R/internationalUnits.R), so a teaching scenario that sets one is not
# offered as an example (tdmEngineExampleCovariates())
TDM_EXAMPLE_NUMBER_FIELDS <- c("creatinine", "albumin", "ast", "gestationalAge")
# TDMEngineR's drug link (R/tdmEngineApp.R; Steven L. Shafer, 2026-12-31):
# "?drug=<name>" in the page's address opens the page for that one drug.  The
# name is whatever somebody put in an address, so it is read as untrusted:
# from a query string of at most TDM_LINK_SEARCH_MAX bytes, given once, and
# shown back on the page only where it has the shape of a library name,
# letters and digits and no more than TDM_LINK_NAME_MAX of them (the longest
# name in the library is 31), so that a link cannot put a sentence of its
# sender's on the page.
TDM_LINK_PARAMETER <- "drug"
TDM_LINK_SEARCH_MAX <- 2048
TDM_LINK_NAME_MAX <- 40
# How many of the drugs the page offers are suggested for a name it has not
TDM_LINK_SUGGESTIONS <- 4
# The page's variability sliders run from 0 to this, CV per cent; a starting
# value read from the registry (tdmEnginePriors()) is held between 1 and it
TDM_VARIABILITY_SLIDER_MAX <- 100
# The most segments a schedule has, the maintenance included: each costs a
# simulation of the drug for its basis
TDM_SCHEDULE_MAX_SEGMENTS <- 16L
# The default time between levels follows the route of the schedule's dose
# unit ([decision 3] of the design; Steven L. Shafer, 2026-12-14: "Use 12
# hours as the default time between levels for intravenous drugs, and 1 week
# as the default time between levels for oral drugs"), and is never less
# than a repeated unit's dosing interval.  Sublingual is taken as oral, as
# the schedule rules take it (R/scheduled.R).
TDM_SCHEDULE_LEVELS_INTRAVENOUS <- 12 * MINS_PER_HOUR
TDM_SCHEDULE_LEVELS_ORAL <- MINS_PER_WEEK
TDM_SCHEDULE_ORAL_ROUTES <- c(ROUTE_PO, ROUTE_SL)
# The other routes (SC, IM, IN, RA, TD), which his rule does not name, keep
# the rule it replaced: a level a week where the drug's terminal half-life
# is at least this long (minutes), else a level a day (Claude's default, 3
# days; a [decision] for him)
TDM_SCHEDULE_WEEKLY_HALF_LIFE <- 3 * MINS_PER_DAY
# The weights of the objective's parts against the window's mean squared
# relative error: a level outside the band (stiff; above its top anywhere,
# below its bottom from the reach-by time on), the
# maintenance at its steady state, and the change between neighboring
# segments in the continuous fit (Claude's, from the amiodarone prototype).
# The fit's squared change only smooths the starting point the rounding
# searches from: the rounding charges each change a fixed cost instead.
TDM_SCHEDULE_BAND_WEIGHT <- 10
TDM_SCHEDULE_STEADY_WEIGHT <- 1
TDM_SCHEDULE_CHANGE_WEIGHT <- 0.3
# What the rounding charges for each change of dose between neighboring
# segments, whatever its size ([decision 4]; Steven L. Shafer, 2026-12-13:
# "Use a fixed cost per change in the rounding search. Fewer changes would be
# the goal, because future dose changes require more drug assays, which are
# expensive").  In the objective's units, the window's mean squared relative
# miss: a change is made only where it brings the schedule closer by more
# than a miss of 5% held across the whole window would cost (0.05^2).  The
# size is Claude's, not yet his.  Since the time between levels became the
# dialog's slider (the same day), the dose changes only where a level is
# already drawn, so a change costs no assay of its own and the cost stands
# for the change itself: a new prescription, and the chance of an error in
# giving it.  A smaller cost was tried for that reason and left: at 2% to
# 4% the amiodarone scenario's patient with a within-patient variability of
# 5% was given 200 mg/day, then 300 for three weeks, then 200 again, to
# trade the window against the maintenance's steady state, where at 5% he
# is given 200 throughout.  It is the default of the dialog's slider (below).
TDM_SCHEDULE_CHANGE_COST <- 0.05^2
# The dialog's slider between fewer changes and closer to the target (Steven
# L. Shafer, 2026-12-14: "clinicians would welcome the choice between simpler
# schedule (everyone's preference) and target precision (important for some
# drugs, like warfarin and anti-seizure drugs, and nearly irrelevant for
# others, like vitamin D)"): each position is the steady miss, a fraction of
# the target, whose cost a change of dose must outweigh, the cost being its
# square.  From fewer changes (the left) to closer to the target (the
# right); the default is TDM_SCHEDULE_CHANGE_COST's 5%.  The positions are
# Claude's.  There is no 0%: with nothing charged for a change, the closest
# schedule on a step of 25 mg/day in the amiodarone scenario changed the
# dose eight times, 275 and 300 by turns week after week, each change buying
# a fraction of a per cent, and the search could not prove it the closest
# in the 12 seconds it took; at 1% it changes three times.
TDM_SCHEDULE_CHANGE_MISSES <- c(20, 15, 10, 7, 5, 3, 2, 1) / 100
# The maintenance is judged at its steady state this many terminal
# half-lives after it starts, if that is within BAYES_MAX_TIME
TDM_SCHEDULE_STEADY_HALF_LIVES <- 5
# A trough is read this many minutes before the dose
TDM_SCHEDULE_TROUGH_OFFSET <- 1
# The points a concentration target is read at across the window, and the
# points each dosing interval's average is taken over
TDM_SCHEDULE_CURVE_POINTS <- 240L
TDM_SCHEDULE_AVERAGE_POINTS <- 8L
# A course's area under the curve ("auc", built 2026-12-12 for the
# methotrexate teaching scenario, Evans 1998's target): the trapezoidal rule
# on this many points from the course's start to this many course lengths
# past its end, then the terminal phase's tail
TDM_SCHEDULE_AUC_POINTS <- 960L
TDM_SCHEDULE_AUC_TAIL_COURSES <- 3
# The largest difference between the schedule as the engine simulates it and
# as the sum of its segments predicts it, relative to the target, for which
# the drug is taken as linear in its dose (phase 1 refuses a drug that is not)
TDM_SCHEDULE_LINEAR_TOLERANCE <- 1e-3
# The longest a schedule is searched, seconds (BAYES_MAX_SECONDS's reason)
TDM_SCHEDULE_MAX_SECONDS <- BAYES_MAX_SECONDS
# The rounding tries every combination of the step below and the step above
# each fitted dose while there are at most this many (2^16, all of them for
# TDM_SCHEDULE_MAX_SEGMENTS), compared this many at a time
TDM_SCHEDULE_ROUND_BOX <- 2^16
TDM_SCHEDULE_ROUND_CHUNK <- 4096L
# The most schedules the rounding's sphere search visits before it stops and
# keeps the best it has found (a few seconds in R)
TDM_SCHEDULE_ROUND_NODES <- 200000L
# The most single-step moves the rounding's first pass makes: one step at a
# time, a step tiny against the doses walked for ever toward an optimum the
# fit had stopped short of, in steps (Devin's and CodeRabbit's reviews of PR
# 1267); the sphere search after it finds the rest
TDM_SCHEDULE_ROUND_MOVES <- 1000L
# What the page says while a schedule is searched for, from the click
# (Steven L. Shafer, 2026-12-12, his words)
TDM_SCHEDULE_WORKING_TEXT <- "Executing lattice search. This may take a minute or two."
# Said under a schedule suggested while the Physiology panel is off normal:
# the schedule is for the patient the levels found, at normal physiology
# (scheduleDrugs() in app_server(); Steven L. Shafer, 2026-12-15, "Schedule
# ignores sliders")
TDM_SCHEDULE_PHYSIOLOGY_NOTE <- paste(
  "The Physiology panel's settings are not used here: the schedule is for the patient",
  "the measured levels found (with no levels, the model's patient for these covariates),",
  "at normal physiology. The plot still shows the settings, as a what-if.")
