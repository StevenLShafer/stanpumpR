# Help pages generated from the drug library.  See R/help-drugs.R.

drugDefaults <- getDrugDefaultsGlobal()
# A combination product (Coartem) has no model of its own; its page lists
# its components, which are checked here as drugs (R/combination-products.R)
ivDrugs <- drugDefaults$Drug[!isGasDrug(drugDefaults$Drug) &
                               !isCombinationProduct(drugDefaults$Drug)]
gasDrugs <- drugDefaults$Drug[isGasDrug(drugDefaults$Drug)]

# The investigators named in a citation are links (R/help-investigators.R);
# a citation is compared with the links taken off.
withoutLinks <- function(html) gsub("<a [^>]*>|</a>", "", html)

test_that("every drug in the library has a narrative", {
  for (drug in drugDefaults$Drug) {
    expect_true(helpHasMarkdown(paste0("drugs/", drug)),
                info = paste("missing inst/app-help/drugs/", drug, ".md: every drug needs one (see docs/adding-a-drug.md)"))
  }
})

test_that("every narrative belongs to a drug in the library", {
  files <- sub("^drugs/", "", grep("^drugs/", helpMarkdownIds(), value = TRUE))
  expect_true(all(files %in% drugDefaults$Drug), info = paste("orphan:", setdiff(files, drugDefaults$Drug)))
})

# Every drug page gets its Pregnancy section from the drug's row of the
# pregnancy registry (helpDrugPregnancyHTML()), so a narrative with its own
# Pregnancy heading shows two of them, back to back (Devin's browser QA of
# 2026-12-01, PRs 1103, 1107 and 1113).  What a narrative would say about
# pregnancy goes into the row, in data-raw/pregnancyRegistry.R.
test_that("no narrative carries a Pregnancy heading of its own", {
  dir <- system.file("app-help", "drugs", package = "stanpumpR")
  files <- list.files(dir, pattern = "[.]md$", full.names = TRUE)
  expect_gt(length(files), 0)
  offending <- Filter(function(f) {
    any(grepl("^\\s*#{1,6}\\s*Pregnan", readLines(f, warn = FALSE, encoding = "UTF-8"),
              ignore.case = TRUE))
  }, files)
  expect_identical(basename(offending), character(0),
                   info = "move the text into the drug's row of data-raw/pregnancyRegistry.R")
})

# Drugs with no effect site of their own.  codeine, tramadol and prednisone
# are prodrugs whose effect is the metabolite's; the antibiotics, the other
# steroids, sugammadex and glycopyrrolate are plasma-only by design, because
# there is no equilibration model to attach (see each drug's header);
# mannitol is plotted as serum osmolality and has no published ke0
# (R/drugs_mannitol.R); gabapentin has no estimated human equilibration delay
# yet (GABAPENTIN_TPEAK in R/drugs_gabapentin.R); amiodarone and
# desethylamiodarone are both active, with no published human ke0 for the
# antiarrhythmic effect, and so is amiodaroneIV (2026-10-08).  Called
# `prodrugs` until amiodarone, an active parent, joined it (2026-10-07).
# Clonazepam's, zolpidem's and temazepam's published effects are direct
# functions of plasma concentration (R/drugs_clonazepam.R, R/drugs_zolpidem.R,
# R/drugs_temazepam.R) (2026-10-09).
plasmaOnly <- c(
  "codeine", "tramadol", "prednisone",
  "methylergonovine",  # no measured time of peak effect (2026-11-25)
  "cefazolin", "clindamycin", "cefalexin", "ceftriaxone", "vancomycin",
  "vancomycinKidneyTransplant",
  "metronidazole", "gentamicin",
  "hydrocortisone", "methylprednisolone", "dexamethasone", "prednisolone",
  "sugammadex", "glycopyrrolate", "mannitol", "gabapentin",
  "amiodarone", "desethylamiodarone", "amiodaroneIV",
  # Antihypertensives: no drug in the library plots a blood pressure
  "lisinopril", "olmesartan", "valsartan", "benazepril",
  "enalapril", "enalaprilat", "fosinopril", "losartan", "EXP3174",
  # The antidepressants: response lags weeks, no ke0 exists
  "escitalopram", "citalopram", "sertraline", "paroxetine", "duloxetine",
  "mirtazapine", "bupropion", "hydroxybupropion", "fluoxetine", "norfluoxetine", "venlafaxine", "desvenlafaxine",
  "clonazepam", "zolpidem", "temazepam",
  "methylphenidate", "lisdexamfetamine", "mixedAmphetamineSalts", "methylphenidatePediatric",
  # no equilibration model for antiemesis (2026-10-10)
  "ondansetron", "aprepitant", "fosaprepitant",
  # systemic plasma concentration, not the nerve block (2026-10-10)
  "bupivacaine", "ropivacaine", "mepivacaine",
  # NSAIDs with no published ke0 (2026-10-10; diclofenacEC 2026-10-11);
  # naproxen's effect follows its plasma with no delay (Bjornsson 2011,
  # R/drugs_naproxen.R)
  "diclofenac", "diclofenacEC", "meloxicam", "ketorolac", "naproxen",
  # aspirin and the salicylate it forms (2026-10-10): no ke0
  "aspirin", "salicylate",
  # the toxic metabolites (2026-11-13): no published ke0
  "MEGX", "norpethidine", "PPX",
  # the antiseizure drugs: plotted as plasma, no established concentration-
  # linked effect site (2026-10-10)
  "phenytoin", "valproate", "phenobarbital", "pentobarbital", "ethosuximide",
  "topiramate", "lacosamide", "lamotrigine", "zonisamide", "tiagabine",
  "levetiracetam", "eslicarbazepine", "carbamazepine", "cenobamate",
  # diamorphine (2026-10-10): opt-in illicit research model, parent plasma only
  "diamorphine",
  # The opt-in illicit research models (2026-10-17) are plasma only: see
  # inst/extdata/illicitRouteRegistry.csv and each drug's header.
  "cocaine", "methamphetamine", "LSD", "psilocybin", "MDMA", "GHB",
  # carfentanil (2026-10-18) borrows sufentanil's DISPOSITION only, so
  # sufentanil's tPeak deliberately does not come with it: R/drugs_carfentanil.R
  "carfentanil",
  # Antipsychotics: occupancy is a direct function of plasma, or no effect is
  # established.  Aripiprazole and haloperidol, with PET ke0s, are the exceptions.
  "quetiapine", "risperidone", "hydroxyrisperidone", "dehydroaripiprazole",
  "olanzapine", "droperidol", "droperidolIM",
  # Intravenous calcium (2026-10-13): plotted as the change in ionized
  # calcium, which is the end point itself; no ke0.
  "calcium",
  # The antidiabetic drugs (2026-10-17): concentration only; glucose,
  # HbA1c, UGE and DPP-4 inhibition are endpoints of their own, with no ke0
  # (inst/app-help/models/antidiabetics.md)
  "semaglutide", "tirzepatide", "liraglutide", "liraglutideOvergaard", "metformin", "metforminER",
  "empagliflozin", "ertugliflozin", "dulaglutide", "dapagliflozin",
  "pioglitazone", "pramlintideIV", "exenatide", "linagliptin", "vildagliptin", "liraglutideWatson", "dapagliflozinKobuchi", "canagliflozin", "lixisenatide",
  "semaglutideOral", "cetagliptin", "alogliptin", "glimepiride",
  # (the insulins and glyburide have effect sites since 2026-11-19:
  # R/insulinEffectSite.R, R/drugs_glyburide.R)
  # Anticoagulants (2026-10-17): plasma activity or concentration, or the INR;
  # no effect site, MEAC or recovery (R/drugs_heparin.R and the others).
  "heparin", "heparinCPB", "bivalirudin", "apixaban", "apixabanVTE", "rivaroxaban", "warfarin",
  "edoxaban", "dabigatran", "dabigatranHip", "argatroban", "enoxaparin", "tinzaparin", "fondaparinux",
  "fluindione", "acenocoumarol",
  # The antihypertensives (2026-10-17): concentration only.  Neither source
  # publishes an equilibration rate constant, and no blood pressure is
  # plotted for any drug in the library (docs/antihypertensives.md).
  "clevidipine", "fenoldopamPediatric", "carvedilol",
    "azilsartan", "chlorthalidone", "hydrochlorothiazide",
    # vasoactive and resuscitation drugs (2026-10-18): plasma only
    "magnesiumSulfate", "labetalol", "nitroglycerin",
    "procainamide", "dopamine",
    "digoxin",
    "milrinonePediatric",
    "digoxinIVPediatric",
    "methyleneBlue",
    # levosimendan (2026-11-25): no measured time to peak haemodynamic effect
    "levosimendan", "OR1896",
    # noresketamine (2026-11-30): esketamine's metabolite, formed and drawn
    # as a concentration only (R/drugs_noresketamine.R)
    "noresketamine",
    # narrow-therapeutic-window drugs (2026-11-12): plasma only
    "theophylline", "lithiumCarbonate", "tranexamicAcid", "caffeineNeonatal", "caffeine", "tacrolimus", "sotalol", "voriconazole", "posaconazole", "fluconazole", "micafungin", "caspofungin", "caspofunginWurthwein", "caspofunginXu", "cefuroxime", "cefuroximeAlqahtani", "cefuroximeMouton", "cefuroximeSchouwenburg", "levofloxacin", "levofloxacinPreston", "levofloxacinTao", "cetirizine", "cetirizineFDA", "cetirizinePitsiu", "moxifloxacin", "amoxicillin", "doxycycline", "azithromycin", "ciprofloxacin", "polymyxinB", "fosfomycin", "clonidine", "isavuconazole", "micafunginJullien", "micafunginWasmann", "teicoplanin", "teicoplaninKim", "teicoplaninZhang", "clozapine", "norclozapine", "tobramycin", "amikacin", "linezolid", "ganciclovir", "sirolimus", "everolimus", "cyclosporine", "scopolamine", "flecainide", "mexiletine", "amitriptyline", "dofetilide", "quinidine", "nortriptyline", "meropenem", "piperacillin", "baclofen", "trimethoprim", "sulfamethoxazole", "amphotericinBLiposomal", "atazanavir",
    # pulmonary hypertension (2026-11-15): plasma only
    "treprostinil", "sildenafil", "tadalafil", "riociguat", "selexipag", "ACT333679",
    # suzetrigine and its metabolite (2026-11-16): plasma only
    "suzetrigine", "M6SUZ",
    # ambrisentan (2026-11-16): plasma only
    "ambrisentan", "macitentan", "aprocitentan",
    # bosentan (Miura 2026, 2026-11-18): plasma only
    "bosentan",
    # the pulmonary hypertension groups' candidates (2026-11-18): plasma only
    "sildenafilFDA", "sildenafilMiura", "tadalafilFergusonSells", "tadalafilMiura",
    "ambrisentanOkour", "ambrisentanMiura",
    # levothyroxine (Inada 1975, 2026-11-18): plasma only
    "levothyroxine",
    # liothyronine (Van Tassell 2019, 2026-11-18): plasma only
    "liothyronine",
    # tafenoquine (Thakkar 2018, 2026-11-20): plasma only
    "tafenoquine",
    # dolutegravir (Zhang 2015, 2026-11-27): plasma only
    "dolutegravir",
    # maribavir (Sun 2025, 2026-12-01): plasma only
    "maribavir",
    # letermovir (Prohn 2021, 2026-12-01): plasma only
    "letermovir",
    # lamivudine (Bouazza 2011, 2026-11-30): plasma only
    "lamivudine",
    "efavirenz",
    # zanamivir (Zuo 2020, 2026-12-01): serum only
    "zanamivir",
    # rilpivirine (Aouri 2017, 2026-11-30): plasma only
    "rilpivirine",
    # tecovirimat (Leeds 2013), maraviroc (Chan 2008), quinine and its
    # candidates (Kloprogge 2014, Le Jouan 2005), 2026-11-28: plasma only
    "tecovirimat", "maraviroc", "quinine", "quinineKloprogge", "quinineLeJouan", "primaquine", "emtricitabine", "tenofovirAlafenamide", "tenofovir", "bictegravir", "raltegravir", "cabotegravir", "doravirine", "abacavir", "nevirapine", "zidovudine", "darunavir", "molnupiravir",
    "tecovirimat", "maraviroc", "quinine", "quinineKloprogge", "quinineLeJouan", "primaquine", "emtricitabine", "tenofovirAlafenamide", "tenofovir", "bictegravir", "raltegravir", "cabotegravir", "doravirine", "abacavir", "nevirapine", "zidovudine", "darunavir", "nirmatrelvir",
    "tecovirimat", "maraviroc", "quinine", "quinineKloprogge", "quinineLeJouan", "primaquine", "emtricitabine", "tenofovirAlafenamide", "tenofovir", "bictegravir", "raltegravir", "cabotegravir", "doravirine", "abacavir", "nevirapine", "zidovudine", "darunavir", "oseltamivir", "oseltamivirCarboxylate", "clopidogrel", "clopidogrelH4",
    "tecovirimat", "maraviroc", "quinine", "quinineKloprogge", "quinineLeJouan", "primaquine", "emtricitabine", "tenofovirAlafenamide", "tenofovir", "bictegravir", "raltegravir", "cabotegravir", "doravirine", "abacavir", "nevirapine", "zidovudine", "darunavir", "nirmatrelvir", "lopinavir",
    "tecovirimat", "maraviroc", "quinine", "quinineKloprogge", "quinineLeJouan", "primaquine", "emtricitabine", "tenofovirAlafenamide", "tenofovir", "bictegravir", "raltegravir", "cabotegravir", "doravirine", "abacavir", "nevirapine", "zidovudine", "darunavir", "baloxavir", "baloxavirKoshimichi", "baloxavirRetout",
    "tecovirimat", "maraviroc", "quinine", "quinineKloprogge", "quinineLeJouan", "primaquine", "emtricitabine", "tenofovirAlafenamide", "tenofovir", "bictegravir", "raltegravir", "cabotegravir", "doravirine", "abacavir", "nevirapine", "zidovudine", "darunavir", "remdesivir", "remdesivirGS441524",
    # hydroxychloroquine (Carmichael 2003, 2026-11-28): whole blood, plasma only
    "hydroxychloroquine",
    # chloroquine (Abd-Rahman 2020, 2026-11-29): whole blood, plasma only
    "chloroquine",
    # Yaz's and Yasmin's components (Reif 2013, 2026-12-02): plasma only
    "ethinylEstradiol", "drospirenone",
    # Coartem's components (Ding 2026, 2026-11-24): plasma only
    "artemether", "dihydroartemisinin", "lumefantrine",
    # ceftolozane, drawn for Zerbaxa (Zhang 2021, 2026-11-25): plasma only
    "ceftolozane",
    # ceftazidime, drawn for Avycaz (Franzese 2022, 2026-11-25): plasma only
    "ceftazidime",
    # imipenem (Patel 2022, 2026-11-25): plasma only
    "imipenem",
    # tamsulosin (Tsuda 2010, 2026-11-19): plasma only
    "tamsulosin",
    # rosuvastatin (Courlet 2021, 2026-11-19): plasma only
    "rosuvastatin",
    # atorvastatin (Stillemans 2022, 2026-11-30): plasma only
    "atorvastatin",
    # amlodipine (Song 2013, 2026-11-30): plasma only
    "amlodipine",
    # pantoprazole (Knebel 2011, 2026-11-30): plasma only
    "pantoprazole",
    # trazodone (Oggianu 2023, 2026-12-01): plasma only
    "trazodone",
    # furosemide (Van Wart 2014, 2026-12-01): plasma only
    "furosemide",
    # allopurinol, plotted as oxypurinol (Hishe 2023, 2026-12-01): plasma only
    "allopurinol",
    # spironolactone and canrenone (Tatipalli 2021, 2026-12-01): plasma only
    "spironolactone", "canrenone",
    # evolocumab (Kuchimanchi 2018, 2026-11-19): plasma only, Michaelis-Menten engine
    "evolocumab",
    # tocilizumab (Moes 2022, 2026-11-28): plasma only, Michaelis-Menten engine
    "tocilizumab",
    # basiliximab and its three age-group candidates (Simulect label, 2026-11-30)
    "basiliximab", "basiliximabAdults", "basiliximabChildren", "basiliximabAdolescents",
    # vilobelimab (FDA EUA review, 2026-11-30): plasma only, saturable
    "vilobelimab",
    # mirabegron (FDA review of NDA 202611, 2026-11-19): plasma only
    "mirabegron",
    # anakinra (Urien 2013, 2026-11-25): plasma only
    "anakinra",
    "factorVIII",
    "efmoroctocogAlfa",
    "eftrenonacogAlfa",
    "fibrinogen",
    "immunoglobulin",
    "antithrombin",
    "antithrombinAlfa",
    "vonicogAlfa", "factorVIIIvwf", "humateP", "idarucizumab", "eptacogAlfa",
    "factorII", "factorVII", "factorIX", "factorX",  # Kcentra's factors (2026-11-29)
    "antithrombinIlias",
    "antithrombinMoffett",
    "thrombomodulinAlfa",
    # emicizumab (Retout 2020, 2026-11-25): plasma only, subcutaneous
    "emicizumab", "adalimumab", "dexmethylphenidate", "desvenlafaxineER",
    "tenecteplase",
    # alteplase (Tanswell 1992, 2026-11-29): plasma only, thrombolytic
    "alteplase",
    # irbesartan (Karatza 2020, 2026-11-20): plasma only, provisional
    "irbesartan",
    # modafinil (FDA review of NDA 20-717, 2026-11-19): plasma only, R + S parallel systems
    "modafinil",
    # nalbuphine (Nie 2023, 2026-11-25): plasma only
    "nalbuphine",
    # colistimethate and the colistin it forms (2026-11-16): plasma only, no
    # line until the MIC decision (R/drugs_colistin.R)
    "colistimethate", "colistin",
    # cefepime (Barreto 2023, 2026-11-17): plasma only, the MIC line, no band
    "cefepime",
    # Parkinson disease drugs (2026-10-19): plasma only; levodopa (all four
    # models) and apomorphine have an effect site (inst/app-help/models/parkinsons.md)
    "pramipexole", "pramipexoleER", "safinamide", "opicapone",
    "istradefylline", "amantadineER", "pimavanserin", "tolcapone",
    # Transplant (2026-11-25): plasma only (inst/app-help/drugs/mycophenolate.md)
    "mycophenolate",
    # Chemotherapy (2026-11-05): plasma only (inst/app-help/models/chemotherapy.md)
    "cladribine", "fluorouracil", "fluorouracilBriki", "carboplatin", "carboplatinDuffull", "busulfan",
    "methotrexatePediatric", "methotrexate", "carboplatinPeng", "methotrexateIbarra", "fluorouracilTan", "cytarabine", "doxorubicinPerezBlanco", "doxorubicinolPerezBlanco", "fludarabine", "bendamustine", "oxaliplatinNikanjam", "capecitabine", "capecitabine5FU", "gemcitabine", "gemcitabineDFDU", "etoposideDuong", "melphalanPediatric", "carboplatinPediatric", "daunorubicin", "doxorubicinPediatric", "doxorubicinolPediatric", "etoposide", "etoposideKroghMadsen", "cisplatin", "cisplatinBound", "vinorelbine", "topotecan", "irinotecan", "irinotecanSN38", "doxorubicin", "doxorubicinJoerger", "doxorubicinol", "doxorubicinolJoerger", "cyclophosphamide", "cyclophosphamideJoerger", "cyclophosphamideMcCune", "ifosfamide", "epirubicin", "temozolomide", "temozolomideOstermann", "temozolomidePanetta", "dacarbazine", "bleomycin", "paclitaxelProteinBound", "thioguanine", "doxorubicinLiposomal", "doxorubicinLiposomalFree", "thioguanineIV", "docetaxel", "vincristine", "vincristineIgarashi", "melphalan", "melphalanNath", "etoposidePediatric", "pemetrexed", "paclitaxel", "paclitaxelJoerger", "paclitaxelCrombag", "vincristinePediatric", "oxaliplatin", "oxaliplatinBastian"
)

test_that("the parameter table evaluates every intravenous model at the reference patients", {
  patients <- helpReferencePatients()
  expect_equal(nrow(patients), 6)
  for (drug in ivDrugs) {
    tab <- helpDrugParameterTable(drug, drugDefaults, patients)
    expect_false(is.null(tab), info = drug)
    expect_equal(nrow(tab), nrow(patients), info = drug)
    expect_true(all(is.finite(tab$V1) & tab$V1 > 0), info = drug)
    expect_true(all(is.finite(tab$CL1) & tab$CL1 > 0), info = drug)
    expect_true(all(is.finite(tab$halfLife1)), info = drug)
    expect_true(all(nzchar(tab$reference)), info = drug)
    if (drug %in% plasmaOnly) {
      expect_true(all(tab$ke0 == 0), info = drug)
      expect_true(all(tab$tPeak == 0), info = drug)
    } else {
      expect_true(all(is.finite(tab$ke0) & tab$ke0 > 0), info = drug)
      # desmetramadol supplies ke0 directly and has no tPeak of its own
      expect_true(all(tab$tPeak > 0 | tab$ke0Supplied), info = drug)
    }
    expect_true(all(tab$tPeakRoute %in% TPEAK_ROUTES), info = drug)
  }
  # one-compartment models report the absent compartments as absent, not as 1 L
  cod <- helpDrugParameterTable("codeine", drugDefaults, patients)
  expect_true(all(is.na(cod$V2) & is.na(cod$V3)))
  expect_true(all(is.na(cod$halfLife2)))
  expect_equal(unique(cod$metabolite), "morphine")
  hyd <- helpDrugParameterTable("hydrocodone", drugDefaults, patients)
  expect_equal(unique(hyd$tPeakRoute), ROUTE_PO)
  des <- helpDrugParameterTable("desmetramadol", drugDefaults, patients)
  expect_true(all(des$ke0Supplied))
})

test_that("a supplied ke0 is explained by the parent only for a drug never dosed", {
  # Desmetramadol has no units and gets its ke0 from its parent's dose;
  # acetaminophen, ibuprofen and alprazolam are dosed directly and supply a
  # published equilibration rate.
  expect_match(helpDrugPageHTML("desmetramadol"), "never dosed directly", fixed = TRUE)
  for (drug in c("acetaminophen", "ibuprofen", "alprazolam")) {
    page <- helpDrugPageHTML(drug)
    expect_match(page, "reports the equilibration rate itself", fixed = TRUE, info = drug)
    expect_false(grepl("never dosed directly", page, fixed = TRUE), info = drug)
  }
})

test_that("the fat-free-mass switch is reported from the code", {
  expect_true(helpDrugRespondsToFFM("morphine"))
  expect_false(helpDrugRespondsToFFM("propofol"))
  # Hydrocodone's own covariates (Melhem's BSA and creatinine clearance) see
  # the pharmacokinetic weight with the switch on, so it now responds.
  expect_true(helpDrugRespondsToFFM("hydrocodone"))
  # Oxytocin (Shafer 2025) evaluates its own weight terms at the
  # pharmacokinetic weight, so it responds too.
  expect_true(helpDrugRespondsToFFM("oxytocin"))
  html <- helpDrugPageHTML("morphine")
  expect_match(html, "Adjust weight to fat-free mass", fixed = TRUE)
  expect_match(html, 'data-help-page="models/fat-free-mass"', fixed = TRUE)
  expect_match(helpDrugPageHTML("propofol"), "does not change this model", fixed = TRUE)
})

test_that("prodrugs, metabolites and oral-only drugs are described from the code", {
  expect_setequal(helpParentDrugs("morphine"), "codeine")
  expect_setequal(helpParentDrugs("hydromorphone"), "hydrocodone")
  expect_setequal(helpParentDrugs("oxymorphone"), "oxycodone")
  expect_setequal(helpParentDrugs("desmetramadol"), "tramadol")
  expect_length(helpParentDrugs("propofol"), 0)

  cod <- helpDrugPageHTML("codeine")
  expect_match(cod, "no effect site of its own", fixed = TRUE)
  expect_match(cod, "Active metabolite", fixed = TRUE)
  expect_match(cod, 'data-help-page="drugs/morphine"', fixed = TRUE)
  expect_match(cod, "Effect of CYP2D6 phenotype", fixed = TRUE)
  expect_match(cod, "Ultrarapid", fixed = TRUE)
  expect_match(cod, "none: no effect site", fixed = TRUE)

  mor <- helpDrugPageHTML("morphine")
  expect_match(mor, "Formed as a metabolite", fixed = TRUE)
  expect_match(mor, 'data-help-page="drugs/codeine"', fixed = TRUE)

  hyd <- helpDrugPageHTML("hydrocodone")
  expect_match(hyd, "Oral only", fixed = TRUE)
  expect_match(hyd, "after an oral dose", fixed = TRUE)

  des <- helpDrugPageHTML("desmetramadol")
  expect_match(des, "cannot be entered in the dose table", fixed = TRUE)
  expect_match(des, "ke0 supplied by the model", fixed = TRUE)
  expect_match(des, "appears only as the active metabolite of Tramadol", fixed = TRUE)

  oxy <- helpDrugPageHTML("oxymorphone")
  expect_match(oxy, 'data-help-page="drugs/oxycodone"', fixed = TRUE)

  prop <- helpDrugPageHTML("propofol")
  expect_match(prop, "Plasma target and Effect site target", fixed = TRUE)
  expect_false(grepl("Active metabolite</h2>", prop, fixed = TRUE))
  expect_false(grepl("Formed as a metabolite", prop, fixed = TRUE))
})

test_that("an active parent with no effect site is not described as a prodrug", {
  # Amiodarone forms an active metabolite and has no effect site, which the
  # page would otherwise read as a prodrug; its model says prodrug = FALSE.
  # (Claude Code, 2026-10-07.)
  expect_setequal(helpParentDrugs("desethylamiodarone"), "amiodarone")
  amio <- helpDrugPageHTML("amiodarone")
  expect_match(amio, "Oral only", fixed = TRUE)
  expect_match(amio, "mg/day PO", fixed = TRUE)
  expect_match(amio, "Active metabolite", fixed = TRUE)
  expect_match(amio, 'data-help-page="drugs/desethylamiodarone"', fixed = TRUE)
  expect_match(amio, "This model has <strong>no effect site</strong>", fixed = TRUE)
  expect_match(amio, "Not an opioid", fixed = TRUE)
  expect_match(amio, "timed on the plasma (no effect site in the model)", fixed = TRUE)
  expect_false(grepl("no effect site of its own", amio, fixed = TRUE))
  expect_false(grepl("the effect is the metabolite", amio, fixed = TRUE))
  # The prodrugs are unchanged
  expect_match(helpDrugPageHTML("prednisone"), "no effect site of its own", fixed = TRUE)

  dea <- helpDrugPageHTML("desethylamiodarone")
  expect_match(dea, "appears only as the active metabolite of Amiodarone", fixed = TRUE)
  expect_match(dea, "cannot be entered in the dose table", fixed = TRUE)
  expect_match(dea, "None: no range applies to this model", fixed = TRUE)
  expect_false(grepl("0 to 0", dea, fixed = TRUE))
  # A drug with no dosing unit has no default unit either (not "NA")
  expect_false(grepl("<td>NA</td>", dea, fixed = TRUE))
  expect_match(helpDrugIndexHTML(drugDefaults), "<td>none</td>", fixed = TRUE)
})

test_that("half-lives of a day or more are also given in days", {
  expect_equal(helpFormatHalfLife(c(10, 1439, 1440, 79717.909, NA)),
               c("10", "1,440", "1,440 (1 d)", "79,700 (55.4 d)", "—"))
  # Amiodarone's terminal half-lives, 55.7 days (parent) and 60.8 days
  # (desethylamiodarone), at the reference adult
  expect_match(helpDrugPageHTML("amiodarone"), "(55.7 d)", fixed = TRUE)
  expect_match(helpDrugPageHTML("desethylamiodarone"), "(60.8 d)", fixed = TRUE)
})

test_that("the table shows the covariate switches", {
  dex <- helpDrugParameterTable("dexmedetomidine")
  expect_equal(length(unique(dex$reference)), 2)
  expect_match(dex$events[dex$Patient == "Infant"], "CPBStart")
  expect_equal(dex$events[dex$Patient == "Reference adult"], PK_EVENT_DEFAULT)

  remi <- helpDrugParameterTable("remifentanil")
  obese <- remi[remi$Patient == "Obese adult", ]
  adult <- remi[remi$Patient == "Reference adult", ]
  expect_false(isTRUE(all.equal(obese$V1 / 120, adult$V1 / 70)))

  # Alfentanil has no covariates of its own: its parameters are identical at
  # every patient with the fat-free-mass switch off. (With it on, they vary by
  # size like every scaled model.)
  alfOff <- helpDrugParameterTable("alfentanil", adjustToFFM = FALSE)
  expect_equal(length(unique(alfOff$V1)), 1)
  alfOn <- helpDrugParameterTable("alfentanil", adjustToFFM = TRUE)
  expect_true(length(unique(alfOn$V1)) > 1)
})

test_that("an unknown drug gives a message, not an error", {
  expect_null(helpDrugParameterTable("notadrug"))
  expect_match(helpDrugPageHTML("notadrug"), "no drug called")
})

test_that("every intravenous drug page carries its citation, units and tables", {
  for (drug in ivDrugs) {
    html <- helpDrugPageHTML(drug, drugDefaults)
    row <- drugDefaults[drugDefaults$Drug == drug, ]
    pk <- helpDrugPK(drug, helpReferencePatients()[1, ], drugDefaults)
    # The investigators in the citation are links (R/help-investigators.R)
    expect_match(withoutLinks(html), htmltools::htmlEscape(helpReferenceShort(pk$reference)), fixed = TRUE, info = drug)
    # desmetramadol has no dosing unit at all (it appears only as a metabolite)
    if (!is.na(row$Default.Units) && nzchar(row$Default.Units)) {
      expect_match(html, row$Default.Units, fixed = TRUE, info = drug)
    }
    # except a curve computed from its parent's model (factorVIIIvwf), whose
    # PK set is a placeholder the page does not show
    if (!isTRUE(helpDrugModelOutput(drug, helpReferencePatients()[1, ])$pkPlaceholder))
      expect_match(html, "Volumes and clearances", fixed = TRUE, info = drug)
    expect_match(html, "About this model", fixed = TRUE, info = drug)
    expect_match(html, 'data-help-page="drugs/index"', fixed = TRUE, info = drug)
  }
})

test_that("the propofol page reads from the code, not from a hand-written table", {
  html <- helpDrugPageHTML("propofol")
  expect_match(html, 'data-investigator="eleveld-d">Eleveld DJ</a> et al., Br J Anaesth 2018', fixed = TRUE)
  expect_match(html, "pubmed.ncbi.nlm.nih.gov/29661412", fixed = TRUE)
  expect_match(html, "mcg/mL", fixed = TRUE)
  expect_match(html, "this model has covariates", fixed = TRUE)
  alf <- helpDrugPageHTML("alfentanil")
  expect_match(alf, "no covariates of its own", fixed = TRUE)
})

test_that("extravascular routes and events are described where the model has them", {
  oxy <- helpDrugPageHTML("oxycodone")
  expect_match(oxy, "Extravascular routes", fixed = TRUE)
  expect_match(oxy, "Oral (PO)", fixed = TRUE)
  hydro <- helpDrugPageHTML("hydromorphone")
  expect_match(hydro, "Intranasal (IN)", fixed = TRUE)
  prop <- helpDrugPageHTML("propofol")
  expect_false(grepl("Extravascular routes", prop, fixed = TRUE))

  dex <- helpDrugPageHTML("dexmedetomidine")
  expect_match(dex, "Events that change the kinetics", fixed = TRUE)
  expect_match(dex, "CPBStart", fixed = TRUE)
  expect_false(grepl("Events that change the kinetics", prop, fixed = TRUE))
})

test_that("gas pages carry GasMan's parameters and the MAC table", {
  for (gas in gasDrugs) {
    html <- helpDrugPageHTML(gas, drugDefaults)
    expect_match(html, "At a glance", fixed = TRUE, info = gas)
    expect_match(html, 'data-help-page="inhaled-agents"', fixed = TRUE, info = gas)
  }
  sevo <- helpDrugPageHTML("sevoflurane")
  expect_match(sevo, "Physical properties", fixed = TRUE)
  expect_match(sevo, "MAC and age", fixed = TRUE)
  expect_match(sevo, helpFormatNumber(macForAge(1.8, 80)), fixed = TRUE)
  air <- helpDrugPageHTML("air")
  expect_false(grepl("MAC and age", air, fixed = TRUE))
  n2o <- helpDrugPageHTML("nitrousOxide")
  expect_match(n2o, ">104<", fixed = TRUE)
})

test_that("the drug index links every drug", {
  html <- helpDrugIndexHTML(drugDefaults)
  for (drug in drugDefaults$Drug) {
    expect_match(html, sprintf('data-help-page="drugs/%s"', drug), fixed = TRUE, info = drug)
  }
  expect_match(withoutLinks(html), "Eleveld DJ et al.", fixed = TRUE)
  expect_match(html, "Anesthetic agent", fixed = TRUE)
  expect_match(html, "Ventilator setting", fixed = TRUE)
  expect_match(html, "metabolite only", fixed = TRUE)
  expect_match(html, "IV, TCI", fixed = TRUE)
})

test_that("the bibliography lists every model citation once, with its drugs", {
  html <- helpReferencesHTML(drugDefaults)
  cites <- withoutLinks(html)
  # a drug whose model the program chooses cites its chosen candidate, listed
  # under the candidate's own name (R/modelSelection.R)
  listed <- setdiff(ivDrugs, names(MODEL_GROUPS))
  refs <- unique(unlist(lapply(listed, function(d) helpDrugParameterTable(d, drugDefaults)$reference)))
  for (r in refs) {
    short <- htmltools::htmlEscape(helpReferenceShort(r))
    expect_equal(lengths(regmatches(cites, gregexpr(short, cites, fixed = TRUE))), 1, info = r)
  }
  expect_match(html, 'data-help-page="drugs/fentanyl"', fixed = TRUE)
  expect_match(html, 'data-help-page="drugs/alfentanil"', fixed = TRUE)
  expect_match(html, "Sheiner LB", fixed = TRUE)
})

test_that("drug pages reflect a library edited in the session", {
  edited <- drugDefaults
  edited$Lower[edited$Drug == "propofol"] <- 1.25
  edited$Upper[edited$Drug == "propofol"] <- 9
  html <- helpDrugPageHTML("propofol", edited)
  expect_match(html, "1.25 to 9 mcg/mL", fixed = TRUE)
})

# A model that declares cyp2b6 (methadone) gets a generated clearance-by-
# phenotype table from cypSection(), as the cyp2c9 and cyp2d6 drugs do.
test_that("the methadone page tabulates clearance by CYP2B6 phenotype", {
  html <- helpDrugPageHTML("methadone")
  expect_match(html, "Effect of CYP2B6 phenotype", fixed = TRUE)
  expect_match(html, "Clearance CL1 (L/min)", fixed = TRUE)
  expect_match(html, "Relative to normal", fixed = TRUE)
  for (label in c("Poor", "Intermediate", "Normal", "Rapid", "Ultrarapid")) {
    expect_match(html, label, fixed = TRUE, info = label)
  }
  # the narrative says where the multipliers come from and what the field is not
  expect_match(html, "Anesthesiology", fixed = TRUE)
  expect_match(html, "not a dosing rule", fixed = TRUE)
  # a drug that does not declare it gets no such table
  expect_false(grepl("Effect of CYP2B6 phenotype", helpDrugPageHTML("fentanyl"), fixed = TRUE))
})

# -----------------------------------------------------------------------------
# Saturable elimination on a generated drug page.  Without this section the
# two parameter tables describe a Michaelis-Menten drug as a linear one: its
# Vmax and Km appear nowhere, and a peripheral compartment declared through
# k23/k32 reads as absent because it is not V2.
# Claude Code, 2026-10-17, at the request of Steven L. Shafer.
# -----------------------------------------------------------------------------

test_that("a saturable drug's page gives its Vmax, Km and peripheral volume", {
  for (drug in c("GHB", "phenytoin")) {
    html <- helpDrugPageHTML(drug)
    expect_true(grepl("Saturable elimination", html, fixed = TRUE), info = drug)
    expect_true(grepl("Vmax", html, fixed = TRUE), info = drug)
    expect_true(grepl("Km", html, fixed = TRUE), info = drug)
    # and the reader is warned that CL1 and the half-lives above are limits
    expect_true(grepl("elimination saturates", html, fixed = TRUE), info = drug)
  }
  # GHB carries a peripheral compartment through k23/k32, which Chen's own
  # Table S4 footnote derives as 5.33 L; phenytoin has none.
  expect_true(grepl("5.33", helpDrugPageHTML("GHB"), fixed = TRUE))
  # The salt factor is named by what it applies to, not by its key
  expect_true(grepl("the default oral form", helpDrugPageHTML("GHB"), fixed = TRUE))
})

test_that("a linear drug's page has no saturable section", {
  for (drug in c("propofol", "MDMA", "LSD"))
    expect_false(grepl("Saturable elimination", helpDrugPageHTML(drug), fixed = TRUE),
                 info = drug)
})

test_that("helpDrugUnits gives the same units whichever drug library it is handed", {
  # getDrugDefaultsGlobal() returns Units as a list column, already split;
  # with splitUnits = FALSE it is the raw comma-joined string.  Read without
  # splitting, doseRoute() sees one long unit and finds only the LAST route,
  # so a drug offering two routes silently loses one.  Caught when the
  # generated illicit-drug table showed diamorphine with no intranasal route.
  split <- getDrugDefaultsGlobal()
  joined <- getDrugDefaultsGlobal(FALSE)
  for (drug in c("diamorphine", "phenytoin", "GHB", "propofol", "calcium")) {
    a <- helpDrugUnits(split[split$Drug == drug, ][1, ])
    b <- helpDrugUnits(joined[joined$Drug == drug, ][1, ])
    expect_setequal(a, b)
    expect_setequal(doseRoute(a), doseRoute(b))
    expect_gt(length(a), 0)
  }
})

test_that("a saturable drug's terminal half-life is its own, not the linear tables'", {
  # The parameter table's half-lives come from the linear compartments alone,
  # so a drug whose peripheral compartment lives in the saturable block's
  # k23/k32 (GHB) is reported there as one-compartment.  GHB's displayed
  # t-half is 17.9 min; its true low-concentration terminal half-life is 82,
  # because the peripheral compartment the table cannot see slows the tail.
  # Caught by CodeRabbit on #528, after this page's own warning claimed the
  # displayed value WAS the below-Km limit.
  ghb <- helpDrugModelOutput("GHB", helpReferencePatients()[1, ])
  expect_equal(helpSaturableTerminalHalfLife(ghb), 81.7, tolerance = 0.01)
  shown <- helpDrugParameterTable("GHB")$halfLife1[1]
  expect_equal(shown, 17.9, tolerance = 0.01)
  expect_gt(helpSaturableTerminalHalfLife(ghb) / shown, 4)

  # With no peripheral compartment the two agree, since the linear limit is
  # then genuinely one-compartment (phenytoin).
  phen <- helpDrugModelOutput("phenytoin", helpReferencePatients()[1, ])
  expect_equal(helpSaturableTerminalHalfLife(phen),
               helpDrugParameterTable("phenytoin")$halfLife1[1], tolerance = 1e-6)

  # and the page states it rather than only disclaiming the other one
  html <- helpDrugPageHTML("GHB")
  expect_true(grepl("Terminal", html, fixed = TRUE))
  expect_true(grepl("81.7", html, fixed = TRUE))
})

test_that("the saturable section reads the antidiabetics' engine fields", {
  # Exenatide's low-concentration limit includes its parallel linear clearance
  # and its peripheral compartment, declared as the PK set's cl2 and v2: the
  # slower root of the linear two-compartment system, as its parameter table
  # computes it.
  ex <- helpDrugModelOutput("exenatide", helpReferencePatients()[1, ])
  set <- ex$PK[[PK_EVENT_DEFAULT]]
  expect_equal(helpSaturableTerminalHalfLife(ex),
               helpDrugParameterTable("exenatide")$halfLife2[1], tolerance = 1e-3)
  html <- helpDrugPageHTML("exenatide")
  expect_true(grepl("Vmax (ng/min)", html, fixed = TRUE))
  # Saturable binding (the DPP-4 inhibitors) has no Vmax/Km limit and is
  # described as binding, not elimination.
  lin <- helpDrugModelOutput("linagliptin", helpReferencePatients()[1, ])
  expect_true(is.na(helpSaturableTerminalHalfLife(lin)))
  expect_true(grepl("Saturable binding", helpDrugPageHTML("linagliptin"), fixed = TRUE))
  expect_false(grepl("Saturable elimination", helpDrugPageHTML("vildagliptin"), fixed = TRUE))
})

test_that("Km is shown with the drug's own concentration units, not a fixed one", {
  # Hardcoding mg/L would be right for GHB and phenytoin and wrong for any
  # drug reported in ng/mL.
  expect_true(grepl("Km is in mcg/mL", helpDrugPageHTML("GHB"), fixed = TRUE))
  md <- helpIllicitPKTableMarkdown(getDrugDefaultsGlobal(FALSE))
  ghb <- grep("GHB", strsplit(md, "\n", fixed = TRUE)[[1]], value = TRUE)
  expect_true(grepl("Km 18.2 mcg/mL", ghb, fixed = TRUE))
})

test_that("a combination product's page lists its components and its label", {
  html <- helpDrugPageHTML("Coartem", drugDefaults)
  expect_match(html, "Components", fixed = TRUE)
  expect_match(html, 'data-help-page="drugs/artemether"', fixed = TRUE)
  expect_match(html, 'data-help-page="drugs/lumefantrine"', fixed = TRUE)
  expect_match(html, "20 mg a tablet", fixed = TRUE)
  expect_match(html, "120 mg a tablet", fixed = TRUE)
  expect_match(html, "tablet PO", fixed = TRUE)
  expect_match(html, "NDA 022268", fixed = TRUE)
  # and a component's page says where it is given
  expect_match(helpDrugPageHTML("artemether", drugDefaults),
               "a component of Coartem", fixed = TRUE)
  expect_match(helpDrugPageHTML("dihydroartemisinin", drugDefaults),
               "active metabolite of Artemether", fixed = TRUE)
})
