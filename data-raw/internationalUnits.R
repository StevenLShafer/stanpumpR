# Builds inst/extdata/internationalUnits.csv, the molecular weights behind a
# molar drug concentration (R/internationalUnits.R, the "Units used outside
# the United States" option; the review is docs/international-units.md).
#
#   Rscript data-raw/internationalUnits.R
#
# TWO THINGS HAVE TO BE TRUE before a drug's concentration is shown in molar
# units, and a row is `applied` only when both were READ, never recalled:
#
#   1. A molecular weight whose MOIETY matches the plotted analyte.  A label's
#      stated weight is very often the salt's: the phenytoin labels state
#      fosphenytoin's 406.24, quetiapine's the fumarate's 883.11,
#      eslicarbazepine's the acetate's 296.32, metoprolol's the tartrate's
#      684.82, venlafaxine's the hydrochloride's 313.87.  So the weight is
#      taken from a sentence that names the moiety (usually with the molecular
#      formula beside it), and `weight_source` says where.
#
#   2. Evidence that the drug's concentration IS reported in molar units
#      somewhere.  The rule is per drug, never per category (Steven L. Shafer,
#      2026-12-16: "only if molar units are used somewhere", and "Why ask
#      about any drug category? The math is the same").  Two guidelines
#      establish it for a whole table of drugs at once: the ILAE position
#      paper (Patsalos 2008, Epilepsia 49:1239-76, p. 1241, on "laboratories
#      quoting preferentially molar units", with a factor for each drug in
#      Table 1) and the AGNP consensus update (Hart 2026, Pharmacopsychiatry
#      59:166-295, pp. 247-248: results are reported "either in mass or molar
#      units" and "Laboratories vary", with a conversion factor for each drug
#      in Table 5).  Elsewhere `molar_source` is the source read for the drug.
#
# A printed conversion factor is a CROSS-CHECK, never the weight: Table 5
# misprints several (lacosamide 2.66, buprenorphine 2.38, fluoxetine 3.32,
# temazepam 3.19, trazodone 3.39, norketamine 3.84, amantadine 5.98; its
# amitriptyline row gives amitriptyline nortriptyline's factor; its morphine
# row is morphine SULFATE's, two morphines to a formula), each read on the
# page image on 2026-12-16.  `ilae_factor` and `agnp_factor` keep the figure
# as printed, and the test holds every other one to the weight within 1%.
#
# The molar prefix: an antiseizure drug in ILAE Table 1 takes umol/L, ILAE's
# unit, as does an antiseizure drug whose AGNP range is in ug/mL; any other
# drug takes the prefix of the mass unit its AGNP range is printed in
# (ng/mL to nmol/L, ug/mL to umol/L).
#
# A `pending_verification` row is a LEAD: the weight it carries, where one was
# found, is a candidate and is NOT applied.  `missing` says what the row still
# needs.  The queue of the weights the FDA labels in papers/labels/ state is in
# docs/international-units.md; a row here is one somebody has looked at.

applied <- function(drug, analyte, weight, unit, weightSource, molarSource, note = "",
                    formula = "", ilae = NA_real_, agnp = NA_real_)
  data.frame(drug = drug, analyte = analyte, molecular_weight = weight,
             formula = formula, molar_unit = unit, status = "applied",
             weight_source = weightSource, molar_source = molarSource,
             ilae_factor = ilae, agnp_factor = agnp,
             missing = "", note = note, stringsAsFactors = FALSE)

pending <- function(drug, analyte, weight, missing, weightSource = "", note = "")
  data.frame(drug = drug, analyte = analyte,
             molecular_weight = if (is.na(weight)) NA_real_ else weight,
             formula = "", molar_unit = "", status = "pending_verification",
             weight_source = weightSource, molar_source = "",
             ilae_factor = NA_real_, agnp_factor = NA_real_,
             missing = missing, note = note, stringsAsFactors = FALSE)

# ---- The two guidelines -------------------------------------------------
#
# A drug in ILAE Table 1 (Patsalos 2008) or AGNP Table 5 (Hart 2026) passes
# the second gate by the guideline's own statement that laboratories report
# these concentrations in molar units.  Both papers are in the archive
# (PMID_18397299.pdf, PMID_42392224.pdf) with digest cards in papers/digests/,
# and both were read on 2026-12-16, Table 5's factors on its page images for
# every one that disagrees with its weight.  The weight is the moiety's own,
# from ChEMBL's record of the parent compound (salt-free, free base or acid),
# read 2026-12-16, or from the US label where an earlier read had it; the
# guideline's factor is the cross-check, kept as printed.  The three weights
# applied before (quinidine, paclitaxel, chloroquine) have their formulas from
# ChEMBL too: CHEMBL1294 (324.42), CHEMBL428647 (853.92), CHEMBL76 (319.88).

ILAE_SOURCE <- paste(
  "Patsalos 2008 (ILAE position paper), Epilepsia 49:1239-76, read in full 2026-12-16:",
  "\"laboratories quoting preferentially molar units\" (p. 1241), and Table 1's",
  "conversion factor (umol/L = F x mg/L)")
AGNP_SOURCE <- paste(
  "Hart 2026 (AGNP consensus update), Pharmacopsychiatry 59:166-295, read 2026-12-16:",
  "the drug and its active metabolites are reported \"either in mass or molar units\",",
  "and \"Laboratories vary in the presentation of their results\" (ng/mL, ug/L, umol/L",
  "or nmol/L; pp. 247-248)")

factorText <- function(printed, weight) {
  given <- 1000 / weight
  agrees <- abs(as.numeric(printed) / given - 1) <= 0.01
  sprintf("%s (this weight gives %.3f%s)", printed, given,
          if (agrees) "" else "; the printed figure does not match it")
}

fromGuidelines <- function(drug, analyte, weight, formula, unit, weightSource,
                           ilae = NA, ilaeRow = "", agnp = NA, agnpPage = NA,
                           agnpRow = "", note = "") {
  parts <- character(0)
  if (!is.na(ilae))
    parts <- c(parts, sprintf("%s, %s for %s", ILAE_SOURCE, factorText(ilae, weight),
                              if (nzchar(ilaeRow)) ilaeRow else analyte))
  if (!is.na(agnp))
    parts <- c(parts, sprintf("%s; Table 5 (p. %d) prints CF %s for %s", AGNP_SOURCE, agnpPage,
                              factorText(agnp, weight), if (nzchar(agnpRow)) agnpRow else analyte))
  if (is.na(ilae) && is.na(agnp))
    parts <- AGNP_SOURCE
  applied(drug, analyte, weight, unit, weightSource, paste(parts, collapse = ". "), note,
          formula = formula,
          ilae = if (is.na(ilae)) NA_real_ else as.numeric(ilae),
          agnp = if (is.na(agnp)) NA_real_ else as.numeric(agnp))
}

chembl <- function(id, name, formula, weight, extra = "")
  sprintf("ChEMBL %s (%s), the parent compound %s: %s g/mol, read 2026-12-16%s",
          id, name, formula, format(weight, nsmall = 2), extra)

label <- function(file, chemblId, chemblWeight)
  sprintf("US prescribing information (papers/labels/%s, read 2026-12-16); ChEMBL %s gives %s",
          file, chemblId, chemblWeight)

guidelineRows <- function() rbind(

  # ---- Antiseizure drugs: umol/L, ILAE's unit ----------------------------

  fromGuidelines("phenytoin", "total phenytoin", 252.27, "C15H12N2O2", "umol/L",
                 chembl("CHEMBL16", "PHENYTOIN", "C15H12N2O2", 252.27,
                        "; the labels in papers/labels/ state fosphenytoin's 406.24, a prodrug, and phenytoin sodium is a salt"),
                 ilae = "3.96", agnp = "3.96", agnpPage = 208L),
  fromGuidelines("valproate", "total valproic acid", 144.21, "C8H16O2", "umol/L",
                 chembl("CHEMBL109", "VALPROIC ACID", "C8H16O2", 144.21,
                        "; the Depakene label rounds it to 144, and the injection label's 166.2 is the sodium salt's"),
                 ilae = "6.93", ilaeRow = "valproic acid", agnp = "6.93", agnpPage = 215L,
                 agnpRow = "valproic acid"),
  fromGuidelines("phenobarbital", "phenobarbital", 232.24, "C12H12N2O3", "umol/L",
                 chembl("CHEMBL40", "PHENOBARBITAL", "C12H12N2O3", 232.24),
                 ilae = "4.31",
                 note = "AGNP's row for primidone and phenobarbital prints primidone's factor only"),
  fromGuidelines("ethosuximide", "ethosuximide", 141.17, "C7H11NO2", "umol/L",
                 chembl("CHEMBL696", "ETHOSUXIMIDE", "C7H11NO2", 141.17),
                 ilae = "7.08", note = "AGNP Table 5 has no row for ethosuximide"),
  fromGuidelines("lamotrigine", "lamotrigine", 256.09, "C9H7Cl2N5", "umol/L",
                 label("NJ_label-lamictal_020764_2026-08-20.pdf", "CHEMBL741", "256.1"),
                 ilae = "3.90", agnp = "3.9", agnpPage = 198L),
  fromGuidelines("levetiracetam", "levetiracetam", 170.21, "C8H14N2O2", "umol/L",
                 label("NJ_label-keppra_021035_2024-03-13.pdf", "CHEMBL1286", "170.21"),
                 ilae = "5.87", agnp = "5.88", agnpPage = 199L),
  fromGuidelines("topiramate", "topiramate", 339.36, "C12H21NO8S", "umol/L",
                 label("NJ_label-topamax_020505_2026-03-12.pdf", "CHEMBL220492", "339.37"),
                 ilae = "2.95", agnp = "2.95", agnpPage = 214L),
  fromGuidelines("zonisamide", "zonisamide", 212.23, "C8H8N2O3S", "umol/L",
                 label("NJ_label-zonisamides_020789_2020-04-14.pdf", "CHEMBL750", "212.23"),
                 ilae = "4.71", agnp = "4.71", agnpPage = 217L),
  fromGuidelines("tiagabine", "total tiagabine", 375.56, "C20H25NO2S2", "umol/L",
                 chembl("CHEMBL1027", "TIAGABINE", "C20H25NO2S2", 375.56,
                        "; the hydrochloride, the dosed salt, is 412.02"),
                 ilae = "2.66", agnp = "2.66", agnpPage = 214L,
                 note = "plotted in ng/mL and shown in umol/L, ILAE's unit for every antiseizure drug"),
  fromGuidelines("clonazepam", "clonazepam", 315.72, "C15H10ClN3O3", "umol/L",
                 chembl("CHEMBL452", "CLONAZEPAM", "C15H10ClN3O3", 315.72),
                 ilae = "3.17", agnp = "3.17", agnpPage = 192L,
                 note = "plotted in ng/mL and shown in umol/L, ILAE's unit; it is in ILAE Table 1 as an antiseizure drug"),
  fromGuidelines("eslicarbazepine", "eslicarbazepine", 254.29, "C15H14N2O2", "umol/L",
                 chembl("CHEMBL315985", "ESLICARBAZEPINE, (S)-licarbazepine", "C15H14N2O2", 254.29,
                        "; the APTIOM label states the acetate's 296.32, the prodrug, and the plotted analyte is the active metabolite"),
                 ilae = "3.96", ilaeRow = "oxcarbazepine's MHD, (R,S)-licarbazepine (footnote e)",
                 agnp = "3.37", agnpPage = 195L, agnpRow = "eslicarbazepine acetate",
                 note = "AGNP's 3.37 is the acetate's (296.33 gives 3.375): the row is the prodrug's"),
  fromGuidelines("cenobamate", "cenobamate", 267.67, "C10H10ClN5O2", "umol/L",
                 label("NJ_label-xcopri_212839_2025-08-20.pdf", "CHEMBL3989949", "267.68"),
                 agnp = "3.74", agnpPage = 190L),
  fromGuidelines("lacosamide", "lacosamide", 250.30, "C13H18N2O3", "umol/L",
                 label("NJ_label-vimpat_022253_2023-10-20.pdf", "CHEMBL58323", "250.3"),
                 agnp = "2.66", agnpPage = 198L,
                 note = "AGNP prints 2.66, the same figure as tiagabine's; lacosamide's own is 4.00 (read on the page image)"),

  # ---- Parkinson disease ---------------------------------------------------

  fromGuidelines("levodopa", "levodopa", 197.19, "C9H11NO4", "umol/L",
                 chembl("CHEMBL1009", "LEVODOPA", "C9H11NO4", 197.19),
                 agnp = "5.07", agnpPage = 199L,
                 note = "AGNP prints its range in ug/mL, so umol/L"),
  fromGuidelines("levodopaIntestinalGel", "levodopa", 197.19, "C9H11NO4", "umol/L",
                 chembl("CHEMBL1009", "LEVODOPA", "C9H11NO4", 197.19),
                 agnp = "5.07", agnpPage = 199L, agnpRow = "levodopa"),
  fromGuidelines("levodopaSimon", "levodopa", 197.19, "C9H11NO4", "umol/L",
                 chembl("CHEMBL1009", "LEVODOPA", "C9H11NO4", 197.19),
                 agnp = "5.07", agnpPage = 199L, agnpRow = "levodopa"),
  fromGuidelines("levodopaEntacaponeIntestinalGel", "levodopa", 197.19, "C9H11NO4", "umol/L",
                 chembl("CHEMBL1009", "LEVODOPA", "C9H11NO4", 197.19),
                 agnp = "5.07", agnpPage = 199L, agnpRow = "levodopa"),
  fromGuidelines("amantadineER", "amantadine", 151.25, "C10H17N", "nmol/L",
                 chembl("CHEMBL660", "AMANTADINE", "C10H17N", 151.25,
                        "; the hydrochloride is 187.71"),
                 agnp = "5.98", agnpPage = 185L, agnpRow = "amantadine",
                 note = "AGNP prints 5.98, which matches neither the base (6.61) nor the hydrochloride (5.33)"),
  fromGuidelines("pimavanserin", "pimavanserin", 427.56, "C25H34FN3O2", "nmol/L",
                 chembl("CHEMBL2111101", "PIMAVANSERIN", "C25H34FN3O2", 427.56,
                        "; the tartrate (2:1) is 1005.21"),
                 agnp = "2.34", agnpPage = 209L),

  # ---- Antipsychotics --------------------------------------------------------

  fromGuidelines("aripiprazole", "aripiprazole", 448.38, "C23H27Cl2N3O2", "nmol/L",
                 label("NJ_label-abilify_021436_2025-02-03.pdf", "CHEMBL1112", "448.39"),
                 agnp = "2.23", agnpPage = 187L),
  fromGuidelines("dehydroaripiprazole", "dehydroaripiprazole", 446.38, "C23H25Cl2N3O2", "nmol/L",
                 chembl("CHEMBL161792", "unnamed, found by structure", "C23H25Cl2N3O2", 446.38,
                        "; aripiprazole less two hydrogens, as the metabolite's name says"),
                 note = "AGNP prints no factor of its own for the metabolite"),
  fromGuidelines("clozapine", "clozapine", 326.83, "C18H19ClN4", "nmol/L",
                 chembl("CHEMBL42", "CLOZAPINE", "C18H19ClN4", 326.83),
                 agnp = "3.06", agnpPage = 193L),
  fromGuidelines("norclozapine", "norclozapine", 312.80, "C17H17ClN4", "nmol/L",
                 chembl("CHEMBL845", "N-DESMETHYLCLOZAPINE", "C17H17ClN4", 312.80),
                 note = "AGNP prints no factor of its own for the metabolite"),
  fromGuidelines("haloperidol", "haloperidol", 375.87, "C21H23ClFNO2", "nmol/L",
                 chembl("CHEMBL54", "HALOPERIDOL", "C21H23ClFNO2", 375.87,
                        "; the lactate is 465.95 and the decanoate a prodrug"),
                 agnp = "2.66", agnpPage = 197L),
  fromGuidelines("haloperidolIV", "haloperidol", 375.87, "C21H23ClFNO2", "nmol/L",
                 chembl("CHEMBL54", "HALOPERIDOL", "C21H23ClFNO2", 375.87,
                        "; the lactate, the intravenous salt, is 465.95"),
                 agnp = "2.66", agnpPage = 197L, agnpRow = "haloperidol"),
  fromGuidelines("olanzapine", "olanzapine", 312.44, "C17H20N4S", "nmol/L",
                 label("NJ_olanzapineprescribinginformationusla_020592_2026-02-05.pdf", "CHEMBL715", "312.44"),
                 agnp = "3.2", agnpPage = 206L),
  fromGuidelines("quetiapine", "quetiapine", 383.52, "C21H25N3O2S", "nmol/L",
                 chembl("CHEMBL716", "QUETIAPINE", "C21H25N3O2S", 383.52,
                        "; the label states the fumarate's 883.11 (two quetiapines), and R/antipsychotics.R's QUETIAPINE_MW is 383.5"),
                 agnp = "2.61", agnpPage = 210L),
  fromGuidelines("risperidone", "risperidone", 410.49, "C23H27FN4O2", "nmol/L",
                 label("NJ_label-risperdal_020272_2026-10-26.pdf", "CHEMBL85", "410.49"),
                 agnp = "2.44", agnpPage = 211L),
  fromGuidelines("hydroxyrisperidone", "9-hydroxyrisperidone", 426.49, "C23H27FN4O3", "nmol/L",
                 chembl("CHEMBL1621", "PALIPERIDONE", "C23H27FN4O3", 426.49),
                 agnp = "2.35", agnpPage = 211L, agnpRow = "9-hydroxyrisperidone"),

  # ---- Antidepressants -------------------------------------------------------

  fromGuidelines("amitriptyline", "amitriptyline", 277.41, "C20H23N", "nmol/L",
                 chembl("CHEMBL629", "AMITRIPTYLINE", "C20H23N", 277.41,
                        "; the hydrochloride is 313.87"),
                 agnp = "3.80", agnpPage = 186L, agnpRow = "amitriptyline",
                 note = "AGNP's amitriptyline row labels 3.80 amitriptyline's and 3.60 nortriptyline's; the two are swapped (3.60 is amitriptyline's, and its own nortriptyline row prints 3.8)"),
  fromGuidelines("nortriptyline", "nortriptyline", 263.38, "C19H21N", "nmol/L",
                 chembl("CHEMBL445", "NORTRIPTYLINE", "C19H21N", 263.38,
                        "; the hydrochloride is 299.85"),
                 agnp = "3.8", agnpPage = 206L),
  fromGuidelines("bupropion", "bupropion", 239.75, "C13H18ClNO", "nmol/L",
                 chembl("CHEMBL894", "BUPROPION", "C13H18ClNO", 239.75,
                        "; the hydrochloride is 276.21"),
                 agnp = "4.17", agnpPage = 189L),
  fromGuidelines("hydroxybupropion", "hydroxybupropion", 255.75, "C13H18ClNO2", "nmol/L",
                 chembl("CHEMBL4561343", "unnamed, found by structure", "C13H18ClNO2", 255.75,
                        "; bupropion plus one oxygen, and ChEMBL's other records of it (CHEMBL3544616, radafaxine CHEMBL1172928) are the same formula"),
                 agnp = "3.91", agnpPage = 189L),
  fromGuidelines("citalopram", "racemic citalopram", 324.40, "C20H21FN2O", "nmol/L",
                 chembl("CHEMBL549", "CITALOPRAM", "C20H21FN2O", 324.40),
                 agnp = "3.08", agnpPage = 191L, agnpRow = "citalopram"),
  fromGuidelines("escitalopram", "escitalopram", 324.40, "C20H21FN2O", "nmol/L",
                 chembl("CHEMBL1508", "ESCITALOPRAM", "C20H21FN2O", 324.40,
                        "; the oxalate is 414.43"),
                 agnp = "3.08", agnpPage = 195L),
  fromGuidelines("desvenlafaxine", "O-desmethylvenlafaxine", 263.38, "C16H25NO2", "nmol/L",
                 chembl("CHEMBL1118", "DESVENLAFAXINE", "C16H25NO2", 263.38,
                        "; the succinate is 381.47"),
                 agnp = "3.80", agnpPage = 193L, agnpRow = "desvenlafaxine"),
  fromGuidelines("desvenlafaxineER", "desvenlafaxine", 263.38, "C16H25NO2", "nmol/L",
                 chembl("CHEMBL1118", "DESVENLAFAXINE", "C16H25NO2", 263.38,
                        "; the succinate, the dosed salt, is 381.47"),
                 agnp = "3.80", agnpPage = 193L),
  fromGuidelines("venlafaxine", "venlafaxine", 277.41, "C17H27NO2", "nmol/L",
                 chembl("CHEMBL637", "VENLAFAXINE", "C17H27NO2", 277.41,
                        "; the hydrochloride is 313.87"),
                 agnp = "3.61", agnpPage = 215L),
  fromGuidelines("duloxetine", "duloxetine", 297.42, "C18H19NOS", "nmol/L",
                 chembl("CHEMBL1175", "DULOXETINE", "C18H19NOS", 297.42,
                        "; the hydrochloride is 333.88"),
                 agnp = "3.36", agnpPage = 195L),
  fromGuidelines("fluoxetine", "fluoxetine", 309.33, "C17H18F3NO", "nmol/L",
                 chembl("CHEMBL41", "FLUOXETINE", "C17H18F3NO", 309.33,
                        "; the hydrochloride is 345.79"),
                 agnp = "3.32", agnpPage = 196L,
                 note = "AGNP prints 3.32, the digits of 3.23 transposed (read on the page image)"),
  fromGuidelines("norfluoxetine", "norfluoxetine", 295.30, "C16H16F3NO", "nmol/L",
                 chembl("CHEMBL1494", "NORFLUOXETINE", "C16H16F3NO", 295.30),
                 agnp = "3.39", agnpPage = 196L, agnpRow = "N-desmethylfluoxetine"),
  fromGuidelines("mirtazapine", "mirtazapine", 265.36, "C17H19N3", "nmol/L",
                 chembl("CHEMBL654", "MIRTAZAPINE", "C17H19N3", 265.36),
                 agnp = "3.77", agnpPage = 204L),
  fromGuidelines("paroxetine", "paroxetine", 329.37, "C19H20FNO3", "nmol/L",
                 chembl("CHEMBL490", "PAROXETINE", "C19H20FNO3", 329.37,
                        "; the mesylate is 425.48"),
                 agnp = "3.04", agnpPage = 207L),
  fromGuidelines("sertraline", "sertraline", 306.24, "C17H17Cl2N", "nmol/L",
                 chembl("CHEMBL809", "SERTRALINE", "C17H17Cl2N", 306.24,
                        "; the hydrochloride is 342.70"),
                 agnp = "3.27", agnpPage = 212L),
  fromGuidelines("trazodone", "trazodone", 371.87, "C19H22ClN5O", "nmol/L",
                 chembl("CHEMBL621", "TRAZODONE", "C19H22ClN5O", 371.87,
                        "; the hydrochloride is 408.33"),
                 agnp = "3.39", agnpPage = 214L,
                 note = "AGNP prints 3.39; trazodone's own is 2.69 (read on the page image)"),

  # ---- Hypnotics, sedatives, stimulants and opioids ------------------------

  fromGuidelines("alprazolam", "alprazolam", 308.77, "C17H13ClN4", "nmol/L",
                 chembl("CHEMBL661", "ALPRAZOLAM", "C17H13ClN4", 308.77),
                 agnp = "3.22", agnpPage = 185L),
  fromGuidelines("diazepam", "diazepam", 284.75, "C16H13ClN2O", "nmol/L",
                 chembl("CHEMBL12", "DIAZEPAM", "C16H13ClN2O", 284.75),
                 agnp = "3.51", agnpPage = 194L),
  fromGuidelines("lorazepam", "lorazepam", 321.16, "C15H10Cl2N2O2", "nmol/L",
                 chembl("CHEMBL580", "LORAZEPAM", "C15H10Cl2N2O2", 321.16),
                 agnp = "3.2", agnpPage = 200L,
                 note = "AGNP prints 3.2; lorazepam's own is 3.11"),
  fromGuidelines("temazepam", "temazepam", 300.75, "C16H13ClN2O2", "nmol/L",
                 chembl("CHEMBL967", "TEMAZEPAM", "C16H13ClN2O2", 300.75),
                 agnp = "3.19", agnpPage = 213L,
                 note = "AGNP prints 3.19; temazepam's own is 3.33 (read on the page image)"),
  fromGuidelines("midazolam", "midazolam", 325.77, "C18H13ClFN3", "nmol/L",
                 chembl("CHEMBL655", "MIDAZOLAM", "C18H13ClFN3", 325.77,
                        "; the hydrochloride is 362.24"),
                 agnp = "3.07", agnpPage = 204L,
                 note = "plotted in mcg/mL; AGNP prints its range in ng/mL, so nmol/L"),
  fromGuidelines("zolpidem", "zolpidem", 307.40, "C19H21N3O", "nmol/L",
                 chembl("CHEMBL911", "ZOLPIDEM", "C19H21N3O", 307.40,
                        "; the tartrate (2:1) is 764.88"),
                 agnp = "3.25", agnpPage = 216L),
  fromGuidelines("diphenhydramine", "diphenhydramine", 255.36, "C17H21NO", "nmol/L",
                 chembl("CHEMBL657", "DIPHENHYDRAMINE", "C17H21NO", 255.36,
                        "; the hydrochloride is 291.82"),
                 agnp = "3.92", agnpPage = 194L),
  fromGuidelines("esketamine", "S(+)-ketamine", 237.73, "C13H16ClNO", "nmol/L",
                 chembl("CHEMBL395091", "ESKETAMINE", "C13H16ClNO", 237.73,
                        "; the hydrochloride is 274.19"),
                 agnp = "4.21", agnpPage = 198L, agnpRow = "ketamine/esketamine",
                 note = "plotted in mcg/mL; AGNP prints its range in ng/mL, so nmol/L"),
  fromGuidelines("noresketamine", "S(+)-norketamine", 223.70, "C12H14ClNO", "nmol/L",
                 chembl("CHEMBL467126", "unnamed, found by structure", "C12H14ClNO", 223.70,
                        "; racemic norketamine, CHEMBL1039, has the same weight"),
                 agnp = "3.84", agnpPage = 198L, agnpRow = "norketamine",
                 note = "AGNP prints 3.84; norketamine's own is 4.47 (read on the page image)"),
  fromGuidelines("methylphenidate", "methylphenidate", 233.31, "C14H19NO2", "nmol/L",
                 chembl("CHEMBL796", "METHYLPHENIDATE", "C14H19NO2", 233.31),
                 agnp = "4.29", agnpPage = 203L),
  fromGuidelines("methylphenidatePediatric", "methylphenidate", 233.31, "C14H19NO2", "nmol/L",
                 chembl("CHEMBL796", "METHYLPHENIDATE", "C14H19NO2", 233.31),
                 agnp = "4.29", agnpPage = 203L),
  fromGuidelines("modafinil", "total modafinil (R + S)", 273.36, "C15H15NO2S", "nmol/L",
                 chembl("CHEMBL1373", "MODAFINIL", "C15H15NO2S", 273.36),
                 agnp = "3.66", agnpPage = 204L, agnpRow = "modafinil",
                 note = "plotted in mcg/mL; AGNP prints its range in ng/mL, so nmol/L"),
  fromGuidelines("mixedAmphetamineSalts", "d-amphetamine", 135.21, "C9H13N", "nmol/L",
                 chembl("CHEMBL612", "DEXTROAMPHETAMINE", "C9H13N", 135.21,
                        "; the products' doses are of salts, and the plotted analyte is the base"),
                 agnp = "7.40", agnpPage = 186L, agnpRow = "amphetamine formulations"),
  fromGuidelines("lisdexamfetamine", "d-amphetamine", 135.21, "C9H13N", "nmol/L",
                 chembl("CHEMBL612", "DEXTROAMPHETAMINE", "C9H13N", 135.21,
                        "; lisdexamfetamine is the prodrug, and the plotted analyte is d-amphetamine"),
                 agnp = "7.40", agnpPage = 186L, agnpRow = "amphetamine formulations"),
  fromGuidelines("buprenorphine", "buprenorphine", 467.65, "C29H41NO4", "nmol/L",
                 chembl("CHEMBL511142", "BUPRENORPHINE", "C29H41NO4", 467.65,
                        "; the hydrochloride is 504.11"),
                 agnp = "2.38", agnpPage = 188L,
                 note = "AGNP prints 2.38; buprenorphine's own is 2.14 (read on the page image)"),
  fromGuidelines("methadone", "(R,S)-methadone", 309.45, "C21H27NO", "nmol/L",
                 chembl("CHEMBL651", "METHADONE", "C21H27NO", 309.45),
                 agnp = "3.23", agnpPage = 203L, agnpRow = "methadone",
                 note = "plotted in mcg/mL; AGNP prints its range in ng/mL, so nmol/L"),
  fromGuidelines("morphine", "morphine", 285.34, "C17H19NO3", "nmol/L",
                 chembl("CHEMBL70", "MORPHINE", "C17H19NO3", 285.34),
                 agnp = "1.50", agnpPage = 205L, agnpRow = "morphine sulfate",
                 note = "AGNP's 1.50 is morphine SULFATE's, two morphines to the formula (668.8 gives 1.495); morphine's own is 3.50.  Plotted in mcg/mL; AGNP prints its range in ng/mL, so nmol/L"),
  fromGuidelines("diamorphine", "diacetylmorphine", 369.42, "C21H23NO5", "nmol/L",
                 chembl("CHEMBL459324", "DIACETYLMORPHINE", "C21H23NO5", 369.42,
                        "; the hydrochloride is 405.88"),
                 agnp = "2.71", agnpPage = 193L)
)

rows <- rbind(

  # ---- Applied ----------------------------------------------------------

  applied("carbamazepine", "carbamazepine", 236.27, "umol/L",
          "Tegretol/carbamazepine US prescribing information (papers/labels/NJ_label-tegretolxr_020234_2026-07-29.pdf, read 2026-12-16): \"Its molecular weight is 236.27 g/mol\", of carbamazepine itself (C15H12N2O)",
          "the non-US Tegretol product information quoted in inst/extdata/therapeuticRanges.csv: total plasma carbamazepine about 4 to 12 mcg/mL (17 to 50 umol/L)",
          "4 to 12 mg/L is 17 to 51 umol/L here, which is the range that product information prints",
          formula = "C15H12N2O", ilae = 4.23, agnp = 4.23),

  applied("gabapentin", "gabapentin", 171.24, "umol/L",
          "NEURONTIN US prescribing information (papers/labels/NJ_label-neurontin_020235_2025-04-25.pdf, read 2026-12-16): \"The molecular formula of gabapentin is C9H17NO2 and the molecular weight is 171.24\"",
          "Johannessen Landmark 2015, read in full for inst/extdata/therapeuticRanges.csv: the Oslo laboratory's reference range is 70 to 120 umol/L (12 to 20.5 mg/L), other laboratories use a lower limit of 10 to 20 umol/L",
          "",
          formula = "C9H17NO2", ilae = 5.84, agnp = 5.84),

  applied("pregabalin", "pregabalin", 159.23, "umol/L",
          "LYRICA US prescribing information (papers/labels/NJ_label-lyrica_021446_2025-04-29.pdf, read 2026-12-16): \"The molecular formula is C8H17NO2 and the molecular weight is 159.23\"",
          "Johannessen Landmark 2015, read in full for inst/extdata/therapeuticRanges.csv: the laboratory range is 10 to 30 umol/L (1.6 to 4.8 mg/L)",
          "",
          formula = "C8H17NO2", ilae = 6.28, agnp = 6.28),

  applied("methotrexate", "methotrexate", 454.44, "umol/L",
          "methotrexate injection US prescribing information (papers/labels/NJ_label-methotrexate-injection_011719_2026-11-03.pdf, read 2026-12-16): \"a molecular weight of 454.44\" with the formula C20H22N8O5; the same weight R/drugs_methotrexatePediatric.R already holds",
          "the same label states plasma methotrexate concentrations in micromole per liter (the glucarpidase criterion, >1 micromole per liter), and the rescue thresholds are in umol/L in the United States too",
          "the one drug in the library whose concentration is molar in US practice as well",
          formula = "C20H22N8O5", ilae = NA, agnp = NA),

  applied("paclitaxel", "paclitaxel", 853.9, "umol/L",
          "R/drugs_paclitaxelJoerger.R's PACLITAXEL_MW, read for the model (\"853.9 g/mol: 1 umol = 0.8539 mg\")",
          "the exposure measure recorded in inst/extdata/therapeuticRanges.csv is the time above 0.05 or 0.1 umol/L",
          "",
          formula = "C47H51NO14", ilae = NA, agnp = NA),

  applied("quinidine", "quinidine", 324.43, "umol/L",
          "quinidine sulfate tablets US labeling (papers/labels/NJ_label-quinidine-sulfate-tablets_unapproved_2023-12-21.pdf, read 2026-12-16): \"it is the d-isomer of quinine, and its molecular weight is 324.43\"; the same label gives the sulfate as 782.96, of which 82.9% is base",
          "the same label prints the range in both units: \"A typical 'therapeutic' concentration range is 2 to 6 mg/L (6.2 to 18.5 umol/L)\"",
          "2 to 6 mg/L is 6.2 to 18.5 umol/L here, exactly the label's own figures",
          formula = "C20H24N2O2", ilae = NA, agnp = NA),

  applied("chloroquine", "chloroquine", 319.8, "umol/L",
          "R/drugs_chloroquine.R, read for the model's own check (\"541 umol.h/L at 319.8 g/mol\")",
          "Abd-Rahman 2020, recorded in inst/extdata/therapeuticRanges.csv: the whole-blood EC50 for parasite killing is 0.28 umol/L (about 90 ng/mL)",
          "plotted in ng/mL, so umol/L and not nmol/L: that is the unit its own source states",
          formula = "C18H26ClN3", ilae = NA, agnp = NA),

  # ---- Leads: a weight read, the rest still wanting ----------------------

  pending("ketamine", "ketamine", 237.73,
          "the dose table's TCI target rows: ketamine takes a plasma or effect-site target, typed in mcg/mL and not converted, so a molar plot would show 4,206 nmol/L where the row says 1",
          "ChEMBL CHEMBL742 (KETAMINE), the parent compound C13H16ClNO: 237.73 g/mol, read 2026-12-16",
          "molar reporting is established (Hart 2026, Table 5 p. 198, CF 4.21); held only until the target rows are converted"),

  pending("oxycodone", "oxycodone", 315.37,
          "the dose table's TCI target rows: oxycodone takes a target, typed in ng/mL and not converted, so a molar plot would show 3.17 nmol/L where the row says 1",
          "ChEMBL CHEMBL656 (OXYCODONE), the parent compound C18H21NO4: 315.37 g/mol, read 2026-12-16",
          "molar reporting is established (Hart 2026, Table 5 p. 207, CF 3.17); held only until the target rows are converted"),

  pending("allopurinol", "oxypurinol", 152.11,
          "which analyte the drug's panel draws: inst/extdata/therapeuticRanges.csv records the row's analyte as oxypurinol (the 100 umol/L of Stamp 2011) while the model's own name is allopurinol, and a molar unit must name the moiety it belongs to",
          "R/drugs_allopurinol.R's OXYPURINOL_MW (152.11) and ALLOPURINOL_MW (136.11), both read for the model",
          "the evidence of molar reporting is there; the analyte is not settled"),

  pending("metoprolol", "metoprolol", NA,
          "the base's molecular weight: the US labels state only the salts (tartrate 684.82, succinate 652.8), and the plotted analyte is metoprolol",
          "papers/labels/NJ_label-lopressor_017963_2024-01-03.pdf and NJ_label-toprolxl_019962_2023-03-14.pdf, read 2026-12-16",
          "the molar evidence is there: the label maps 30 to 80% of maximal beta-1 blockade onto 30 to 540 nmol/L"),

  pending("digoxin", "digoxin", 780.95,
          "a source read for digoxin in nmol/L: the LANOXIN label gives ng/mL only",
          "papers/labels/NJ_label-lanoxin_020405_2019-02-25.pdf, read 2026-12-16: \"its molecular formula is C41H64O14, its molecular weight is 780.95\"",
          "digoxinIV draws the same analyte and would take the same row"),

  pending("acetaminophen", "acetaminophen", 151.16,
          "a source read for a plasma paracetamol in umol/L (the US nomogram is in mcg/mL, the UK's in mg/L)",
          "papers/labels/NJ_label-acetaminophen_022450_2018-10-18.pdf, read 2026-12-16", ""),

  pending("voriconazole", "voriconazole", 349.3,
          "a source read for voriconazole in umol/L; mg/L is the unit of its own exposure-response literature",
          "papers/labels/NJ_label-vfend_021267_2026-03-23.pdf, read 2026-12-16 (C16H14F3N5O, 349.3)", ""),

  pending("fluconazole", "fluconazole", 306.3,
          "a source read for fluconazole in umol/L",
          "papers/labels/NJ_label-diflucan_019949_2026-04-09.pdf, read 2026-12-16 (C13H12F2N6O, 306.3)", ""),

  pending("posaconazole", "posaconazole", 700.8,
          "a source read for posaconazole in umol/L",
          "papers/labels/NJ_label-noxafil_205596_2026-03-06.pdf, read 2026-12-16 (C37H42F2N8O4, 700.8)", ""),

  pending("busulfan", "busulfan", 246,
          "which molar prefix: busulfan exposure is stated in umol x min/L, so a concentration would be umol/L and not the nmol/L its ng/mL plot would otherwise take",
          "papers/labels/NJ_label-busulfan-injection_205672_2021-08-11.pdf, read 2026-12-16: \"a molecular weight of 246 g/mole\"", ""),

  pending("sirolimus", "sirolimus", 914.2,
          "evidence that a sirolimus concentration is reported in molar units: ng/mL is the unit of every transplant guideline read for this library",
          "papers/labels/NJ_label-rapamune_021083_2026-10-26.pdf, read 2026-12-16 (C51H79NO13, 914.2)", ""),

  pending("everolimus", "everolimus", 958.2,
          "evidence that an everolimus concentration is reported in molar units",
          "papers/labels/NJ_label-afinitor_022334_2026-06-11.pdf, read 2026-12-16 (C53H83NO14, 958.2; the Zortress label states 958.25)", "")
)

rows <- rbind(rows, guidelineRows())
rows <- rows[order(rows$status != "applied", rows$drug), ]
path <- file.path("inst", "extdata", "internationalUnits.csv")
utils::write.csv(rows, path, row.names = FALSE, na = "")
message(sprintf("wrote %s: %d rows, %d applied", path, nrow(rows), sum(rows$status == "applied")))
