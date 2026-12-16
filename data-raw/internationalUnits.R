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
#      somewhere.  Molar reporting is not universal and is not a property of
#      being outside the United States: the immunosuppressants, the
#      antidepressants and the antipsychotics are reported in ng/mL almost
#      everywhere, and showing one of them in nmol/L would invent a convention
#      rather than translate one.  `molar_source` is the source read for it,
#      most of them already recorded in inst/extdata/therapeuticRanges.csv.
#
# A `pending_verification` row is a LEAD: the weight it carries, where one was
# found, is a candidate and is NOT applied.  `missing` says what the row still
# needs.  The queue of the weights the FDA labels in papers/labels/ state is in
# docs/international-units.md; a row here is one somebody has looked at.

applied <- function(drug, analyte, weight, unit, weightSource, molarSource, note = "")
  data.frame(drug = drug, analyte = analyte, molecular_weight = weight,
             molar_unit = unit, status = "applied",
             weight_source = weightSource, molar_source = molarSource,
             missing = "", note = note, stringsAsFactors = FALSE)

pending <- function(drug, analyte, weight, missing, weightSource = "", note = "")
  data.frame(drug = drug, analyte = analyte,
             molecular_weight = if (is.na(weight)) NA_real_ else weight,
             molar_unit = "", status = "pending_verification",
             weight_source = weightSource, molar_source = "",
             missing = missing, note = note, stringsAsFactors = FALSE)

rows <- rbind(

  # ---- Applied ----------------------------------------------------------

  applied("carbamazepine", "carbamazepine", 236.27, "umol/L",
          "Tegretol/carbamazepine US prescribing information (papers/labels/NJ_label-tegretolxr_020234_2026-07-29.pdf, read 2026-12-16): \"Its molecular weight is 236.27 g/mol\", of carbamazepine itself (C15H12N2O)",
          "the non-US Tegretol product information quoted in inst/extdata/therapeuticRanges.csv: total plasma carbamazepine about 4 to 12 mcg/mL (17 to 50 umol/L)",
          "4 to 12 mg/L is 17 to 51 umol/L here, which is the range that product information prints"),

  applied("gabapentin", "gabapentin", 171.24, "umol/L",
          "NEURONTIN US prescribing information (papers/labels/NJ_label-neurontin_020235_2025-04-25.pdf, read 2026-12-16): \"The molecular formula of gabapentin is C9H17NO2 and the molecular weight is 171.24\"",
          "Johannessen Landmark 2015, read in full for inst/extdata/therapeuticRanges.csv: the Oslo laboratory's reference range is 70 to 120 umol/L (12 to 20.5 mg/L), other laboratories use a lower limit of 10 to 20 umol/L",
          ""),

  applied("pregabalin", "pregabalin", 159.23, "umol/L",
          "LYRICA US prescribing information (papers/labels/NJ_label-lyrica_021446_2025-04-29.pdf, read 2026-12-16): \"The molecular formula is C8H17NO2 and the molecular weight is 159.23\"",
          "Johannessen Landmark 2015, read in full for inst/extdata/therapeuticRanges.csv: the laboratory range is 10 to 30 umol/L (1.6 to 4.8 mg/L)",
          ""),

  applied("methotrexate", "methotrexate", 454.44, "umol/L",
          "methotrexate injection US prescribing information (papers/labels/NJ_label-methotrexate-injection_011719_2026-11-03.pdf, read 2026-12-16): \"a molecular weight of 454.44\" with the formula C20H22N8O5; the same weight R/drugs_methotrexatePediatric.R already holds",
          "the same label states plasma methotrexate concentrations in micromole per liter (the glucarpidase criterion, >1 micromole per liter), and the rescue thresholds are in umol/L in the United States too",
          "the one drug in the library whose concentration is molar in US practice as well"),

  applied("paclitaxel", "paclitaxel", 853.9, "umol/L",
          "R/drugs_paclitaxelJoerger.R's PACLITAXEL_MW, read for the model (\"853.9 g/mol: 1 umol = 0.8539 mg\")",
          "the exposure measure recorded in inst/extdata/therapeuticRanges.csv is the time above 0.05 or 0.1 umol/L",
          ""),

  applied("quinidine", "quinidine", 324.43, "umol/L",
          "quinidine sulfate tablets US labeling (papers/labels/NJ_label-quinidine-sulfate-tablets_unapproved_2023-12-21.pdf, read 2026-12-16): \"it is the d-isomer of quinine, and its molecular weight is 324.43\"; the same label gives the sulfate as 782.96, of which 82.9% is base",
          "the same label prints the range in both units: \"A typical 'therapeutic' concentration range is 2 to 6 mg/L (6.2 to 18.5 umol/L)\"",
          "2 to 6 mg/L is 6.2 to 18.5 umol/L here, exactly the label's own figures"),

  applied("chloroquine", "chloroquine", 319.8, "umol/L",
          "R/drugs_chloroquine.R, read for the model's own check (\"541 umol.h/L at 319.8 g/mol\")",
          "Abd-Rahman 2020, recorded in inst/extdata/therapeuticRanges.csv: the whole-blood EC50 for parasite killing is 0.28 umol/L (about 90 ng/mL)",
          "plotted in ng/mL, so umol/L and not nmol/L: that is the unit its own source states"),

  # ---- Leads: a weight read, the rest still wanting ----------------------

  pending("allopurinol", "oxypurinol", 152.11,
          "which analyte the drug's panel draws: inst/extdata/therapeuticRanges.csv records the row's analyte as oxypurinol (the 100 umol/L of Stamp 2011) while the model's own name is allopurinol, and a molar unit must name the moiety it belongs to",
          "R/drugs_allopurinol.R's OXYPURINOL_MW (152.11) and ALLOPURINOL_MW (136.11), both read for the model",
          "the evidence of molar reporting is there; the analyte is not settled"),

  pending("metoprolol", "metoprolol", NA,
          "the base's molecular weight: the US labels state only the salts (tartrate 684.82, succinate 652.8), and the plotted analyte is metoprolol",
          "papers/labels/NJ_label-lopressor_017963_2024-01-03.pdf and NJ_label-toprolxl_019962_2023-03-14.pdf, read 2026-12-16",
          "the molar evidence is there: the label maps 30 to 80% of maximal beta-1 blockade onto 30 to 540 nmol/L"),

  pending("phenytoin", "total phenytoin", NA,
          "phenytoin's own molecular weight: every phenytoin label in papers/labels/ that states one states fosphenytoin's 406.24 (CEREBYX), and phenytoin sodium is a salt of the plotted analyte",
          "papers/labels/NJ_label-cerebyx_020450_2022-04-29.pdf, read 2026-12-16",
          "umol/L is the usual unit in Nordic and Dutch laboratories; the ILAE table (Patsalos 2008) prints both units"),

  pending("eslicarbazepine", "eslicarbazepine", NA,
          "eslicarbazepine's own molecular weight: the APTIOM label states the acetate's 296.32, and the plotted analyte is the active metabolite",
          "papers/labels/NJ_label-aptiom_022416_2013-11.pdf, read 2026-12-16", ""),

  pending("quetiapine", "quetiapine", 383.5,
          "evidence that a quetiapine concentration is reported in molar units: Hart 2026 (AGNP) Table 5, the source of its band, gives ng/mL",
          "R/antipsychotics.R's QUETIAPINE_MW, the free base, already held there for nmol/L to ng/mL",
          "the weight is verified; what is missing is the convention"),

  pending("digoxin", "digoxin", 780.95,
          "a source read for digoxin in nmol/L: the LANOXIN label gives ng/mL only",
          "papers/labels/NJ_label-lanoxin_020405_2019-02-25.pdf, read 2026-12-16: \"its molecular formula is C41H64O14, its molecular weight is 780.95\"",
          "digoxinIV draws the same analyte and would take the same row"),

  pending("lamotrigine", "lamotrigine", 256.09,
          "a source read for lamotrigine in umol/L",
          "papers/labels/NJ_label-lamictal_020764_2026-08-20.pdf, read 2026-12-16 (C9H7N5Cl2, 256.09)", ""),

  pending("levetiracetam", "levetiracetam", 170.21,
          "a source read for levetiracetam in umol/L",
          "papers/labels/NJ_label-keppra_021035_2024-03-13.pdf, read 2026-12-16 (C8H14N2O2, 170.21)", ""),

  pending("lacosamide", "lacosamide", 250.30,
          "a source read for lacosamide in umol/L",
          "papers/labels/NJ_label-vimpat_022253_2023-10-20.pdf, read 2026-12-16 (C13H18N2O3, 250.30)", ""),

  pending("topiramate", "topiramate", 339.36,
          "a source read for topiramate in umol/L",
          "papers/labels/NJ_label-topamax_020505_2026-03-12.pdf, read 2026-12-16 (C12H21NO8S, 339.36)", ""),

  pending("zonisamide", "zonisamide", 212.23,
          "a source read for zonisamide in umol/L",
          "papers/labels/NJ_label-zonisamides_020789_2020-04-14.pdf, read 2026-12-16 (C8H8N2O3S, 212.23)", ""),

  pending("cenobamate", "cenobamate", 267.67,
          "a source read for cenobamate in umol/L",
          "papers/labels/NJ_label-xcopri_212839_2025-08-20.pdf, read 2026-12-16 (C10H10ClN5O2, 267.67)", ""),

  pending("valproate", "valproic acid", 144,
          "a source read for valproate in umol/L",
          "papers/labels/NJ_label-depakene_018081_2020-05-20.pdf, read 2026-12-16: \"Valproic acid (pKa 4.8) has a molecular weight of 144\"; the injection label gives the sodium salt's 166.2",
          "the label rounds to 144; valproic acid is C8H16O2, 144.21"),

  pending("acetaminophen", "acetaminophen", 151.16,
          "a source read for a plasma paracetamol in umol/L (the US nomogram is in mcg/mL, the UK's in mg/L)",
          "papers/labels/NJ_label-acetaminophen_022450_2018-10-18.pdf, read 2026-12-16", ""),

  pending("olanzapine", "olanzapine", 312.44,
          "evidence that an olanzapine concentration is reported in molar units: Hart 2026 (AGNP) Table 5 gives ng/mL",
          "papers/labels/NJ_olanzapineprescribinginformationusla_020592_2026-02-05.pdf, read 2026-12-16 (C17H20N4S, 312.44; the pamoate's 718.8 is the long-acting product)", ""),

  pending("risperidone", "risperidone", 410.49,
          "evidence that a risperidone concentration is reported in molar units: its band is for the active moiety and is not drawn",
          "papers/labels/NJ_label-risperdal_020272_2026-10-26.pdf, read 2026-12-16 (C23H27FN4O2, 410.49)", ""),

  pending("aripiprazole", "aripiprazole", 448.38,
          "evidence that an aripiprazole concentration is reported in molar units: Hart 2026 (AGNP) Table 5 gives ng/mL",
          "papers/labels/NJ_label-abilify_021436_2025-02-03.pdf, read 2026-12-16 (C23H27Cl2N3O2, 448.38)", ""),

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

rows <- rows[order(rows$status != "applied", rows$drug), ]
path <- file.path("inst", "extdata", "internationalUnits.csv")
utils::write.csv(rows, path, row.names = FALSE, na = "")
message(sprintf("wrote %s: %d rows, %d applied", path, nrow(rows), sum(rows$status == "applied")))
