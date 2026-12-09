# Which drugs hospital laboratories measure: assay availability for Bayesian TDM

Dated 2026-12-09. Steven L. Shafer's point: a Bayesian estimate needs a measured concentration, so therapeutic drug monitoring (TDM) cannot exist for a drug that no laboratory measures while the patient is being treated. This page sorts the drugs the Bayesian review asked about by how they are measured in practice, so that the library can decide which models most need their published variability terms (see `tdm-variability-inventory.md` beside it).

**Classes.**
- **A**: measured in-house, same day, in most hospital laboratories. In practice that means a CLIA-regulated analyte, or a drug on the menus of the main chemistry and immunoassay analyzers.
- **B**: measured in-house at many larger or academic hospitals, often by LC-MS/MS or a specialized immunoassay. Examples are the immunosuppressants at transplant centers and voriconazole.
- **C**: mostly sent out to a reference laboratory, with results in days.
- **D**: research only, or essentially never measured clinically.

Each row says whether the class is for the US, for other countries, or both. Where no evidence was found and a class or detail rests on general knowledge, it is labeled **unsourced**.

**How the evidence was gathered, and its limits.**
- **CLIA regulation.** The analyte list of 42 CFR 493.937 and the 2022 rule were read through search-engine excerpts of the eCFR, Cornell LII, Federal Register, CMS and CDC pages. The session's network proxy refused every one of those hosts, so no regulatory text was opened directly.
- **FDA device databases.** These were queried directly through openFDA, on 2026-12-08 and 2026-12-09: the device classification and 510(k) endpoints, plus the De Novo database on accessdata.fda.gov. An FDA clearance shows that a US laboratory can buy a ready-made assay. It does not show how many laboratories run it.
- **Vendor menus.** These were read through search excerpts only, because every manufacturer site was blocked. No Beckman Coulter menu was found.
- **CAP proficiency testing.** CAP's current participant counts per analyte are not public, and cap.org was blocked. The only counts found are in CAP studies from 1996 to 2001, plus a coagulation figure from 2012.
- **Practice surveys.** These were found and read in PubMed (abstracts), with two full texts read in PubMed Central where noted.
- **Gideon Koren.** No cited paper has him as an author; every author list was checked in the PubMed record.

**What the regulatory and vendor sources show, in brief.**
- **CLIA-regulated drugs.** Since 2024, the CLIA toxicology analytes for proficiency testing (42 CFR 493.937, as amended by CMS-3355-F of July 11, 2022, effective July 11, 2024) are:
  - acetaminophen (serum), alcohol (blood) and blood lead;
  - carbamazepine (total), digoxin (total), phenobarbital, phenytoin (total), valproic acid (total) and theophylline;
  - gentamicin, tobramycin and vancomycin;
  - lithium and salicylate.
- **The 2022 rule.** It **added** acetaminophen, salicylate and vancomycin. It **deleted** ethosuximide, quinidine, primidone, procainamide and N-acetylprocainamide. One of its stated criteria for selecting analytes was the volume of patient testing nationwide, so this list is the best regulatory proxy there is for "measured in most US laboratories". Acceptance limits seen in the excerpts:
  - gentamicin: target ±25%;
  - vancomycin: ±15% or ±2 mcg/mL, whichever is greater;
  - lithium: ±15% or ±0.3 mmol/L;
  - carbamazepine: ±20% or ±1.0 mcg/mL (from the 2022 CMS memo).
- **Drugs with an FDA-cleared assay.** The CLIA drugs have one, and so do:
  - amikacin, cyclosporine, tacrolimus, sirolimus, everolimus and mycophenolic acid;
  - methotrexate, caffeine, lamotrigine, levetiracetam, free phenytoin and heparin anti-Xa;
  - three by De Novo: voriconazole (2017), clozapine (2020) and plazomicin (2018).
- **Drugs with no FDA-cleared level assay** (openFDA, by device name and product code). Every beta-lactam, linezolid, posaconazole, isavuconazole, fluconazole, itraconazole, ganciclovir, busulfan, carboplatin, amiodarone and warfarin (as a drug level). The only devices found for these are antimicrobial susceptibility tests and genotyping systems. Fluorouracil has a product code (OXR, "5-Fluorouracil Assay", unclassified), but no 510(k) or De Novo was found under it.

## The drugs asked about

| Drug | Class | Assay type | Evidence (cited) | Notes |
|---|---|---|---|---|
| Vancomycin | US A; international A | Homogeneous immunoassay on chemistry and immunoassay analyzers | CLIA analyte, added by the 2022 rule [CLIA-937], [CMS-3355-F]. 31 FDA clearances under product code LEH, the latest Siemens Atellica CH Vancomycin K222439 (2023), Roche ONLINE TDM Vancomycin Gen.3 K152245 (2016) and Abbott ARCHITECT iVancomycin K123947 (2013) [openFDA-510k]. On the Abbott, Roche (US) and VITROS menus [Abbott-TDM], [Roche-menu], [VITROS-US]. TDM by 90% of 538 ICU respondents in 45 countries [Williams 2023]; glycopeptides in 89% of European ICUs using TDM [Lanckohr 2021]. | The best-supported drug on the list. |
| Gentamicin | US A; international A | Immunoassay | CLIA analyte (±25%) [CLIA-937]. 37 clearances under LCD, the latest ARCHITECT iGentamicin K243500 (2025) [openFDA-510k]. On the Abbott and VITROS menus [Abbott-TDM], [VITROS-US]. Aminoglycoside TDM by 82% of international ICU respondents [Williams 2023]; an established TDM drug in Australian hospitals [Imani 2020]. | |
| Tobramycin | US A; international A | Immunoassay | CLIA analyte [CLIA-937]. Clearances under LCR and LFW: QMS Tobramycin K060998 (2006), VITROS GENT/TOBRA/VANC K042479 (2005) [openFDA-510k]. Listed on Abbott's TDM page [Abbott-TDM]. | The newest US clearance found is from 2006. Abbott's Alinity c multi-drug calibrator listing does not name tobramycin [Alinity-cal], so check by platform. |
| Amikacin | US A (not CLIA-regulated); international A | Immunoassay | Not in 493.937 [CLIA-937]. Clearances under KLP and KLQ: Roche ONLINE TDM AMIKA K032279, QMS Amikacin K052815 [openFDA-510k]. On Abbott's TDM page and Alinity c calibrator [Abbott-TDM], [Alinity-cal], the Roche US cobas c menu [Roche-menu] and the Thermo QMS menu [Thermo-TDM]. Aminoglycoside TDM 77-82% [Williams 2023], [Lanckohr 2021]. | On every major menu found, but lower in volume than gentamicin. |
| Piperacillin | US C; international B (academic ICUs in France, Belgium, the Netherlands and Australia) | Laboratory-developed LC-MS/MS or HPLC | No FDA-cleared level assay; openFDA finds only susceptibility devices [openFDA-510k]. Only 10-20% of hospitals have beta-lactam TDM, and US commercial laboratories take 2-5 days, "generally seen as impractical" (full text) [Barreto 2023]. TDM by 43% of international ICU respondents, more in high-income countries [Williams 2023]. France: 75% of ICUs have access, 60% of those on site, results in 24-48 h for 41% [Tritscher 2022]. All 9 ICUs with a beta-lactam TDM service measured it [Wong 2014]. Netherlands: other beta-lactams analyzable in-house for 3-17% of respondents [Ewoldt 2022]. Australia: 25% of hospitals had on-site testing for any emerging TDM drug [Sandaradura 2022]. | The library draws piperacillin as the component of Zosyn. |
| Meropenem | US C; international B | LC-MS/MS or HPLC | No FDA-cleared assay [openFDA-510k]. TDM by 39% of international ICU respondents [Williams 2023]; carbapenems in 32% of European ICUs using TDM [Lanckohr 2021]; measured by all 9 ICUs with a service [Wong 2014]. US turnaround as for piperacillin [Barreto 2023]. | |
| Cefepime | US C; international C | LC-MS/MS (multi-beta-lactam panels) | No FDA-cleared assay; only susceptibility devices [openFDA-510k]. Cephalosporins in 17% of European ICUs using TDM [Lanckohr 2021]. US beta-lactam TDM generally [Barreto 2023]. | No source names cefepime specifically; its availability is **unsourced** beyond the class figures. |
| Ceftazidime | US C; international B/C | LC-MS/MS or HPLC | No FDA-cleared assay [openFDA-510k]. Measured by 78% of the 9 ICUs with a beta-lactam TDM service [Wong 2014]; cephalosporins 17% [Lanckohr 2021]. | |
| Cefazolin | US D; international C (a few specialized ICUs) | LC-MS/MS or HPLC | No FDA-cleared assay [openFDA-510k]. Measured by 43% of the 9 ICUs with a beta-lactam TDM service [Wong 2014]. | Perioperative cefazolin concentrations are a research measurement in the US (**unsourced**). |
| Linezolid | US C; international C (B at a few centers) | LC-MS/MS or HPLC | No FDA-cleared assay [openFDA-510k]. Linezolid in 16% of European ICUs using TDM [Lanckohr 2021]. One of the eight emerging TDM drugs for which only 25% of Australian hospitals had any on-site testing [Sandaradura 2022]. | |
| Voriconazole | US B (C at community hospitals); international B | Immunoassay (ARK, FDA De Novo) or LC-MS/MS | FDA De Novo DEN160033, ARK Voriconazole II (2017-05-05), which created 21 CFR 862.3970 [FDA-DeNovo]. 90% of 523 North American ID specialists use TDM in treatment, and 74% cite long send-out turnaround as a barrier (full text) [Benedict 2023]. Benelux: possible in 26 of 32 centers (81%) [Aerts 2025]. Germany: TDM in 89.5% of high-risk institutions against 50% of others [Salmanton-García 2024]. Latin America: TDM available in 36% of 619 centers [Pasqualotto 2026]. Australia treats it as an established TDM drug [Imani 2020]. | Surprise: a cleared immunoassay has existed since 2017, yet US specialists still report send-out turnaround as the chief barrier. |
| Posaconazole | US C; international B (Europe) | LC-MS/MS | No FDA-cleared assay [openFDA-510k]. TDM by 72% of ID specialists in treatment, 55% in prophylaxis, with send-out turnaround the main barrier [Benedict 2023]. Benelux: possible in 75% of centers [Aerts 2025]. | |
| Isavuconazole | US C; international C | LC-MS/MS | No FDA-cleared assay [openFDA-510k]. TDM by 40% of ID specialists in treatment (46% in teaching hospitals against 21% elsewhere) [Benedict 2023]. In Italy, 11 of 22 pediatric oncology centers described when they sample, and 5 of 22 said they do no TDM [Chiusaroli 2026]. | |
| Fluconazole | US C; international C | LC-MS/MS or HPLC | No FDA-cleared assay; only susceptibility devices [openFDA-510k]. TDM by 10% of ID specialists in treatment and 4% in prophylaxis [Benedict 2023]. | Rarely ordered. |
| Ganciclovir | US C; international C (B at a few European centers) | LC-MS/MS | No FDA-cleared assay [openFDA-510k]. LC-MS/MS is the most common bioanalysis [Märtson 2022]. One of the eight emerging drugs rarely measured on site in Australia [Sandaradura 2022]. | |
| Tacrolimus | US B; international B | Immunoassay (CMIA, ECLIA, ACMIA, QMS) or LC-MS/MS, whole blood | Not CLIA-regulated [CLIA-937]. Clearances under MLM: Elecsys Tacrolimus K173857 (2018), Dimension TAC K150168 (2015), QMS Tacrolimus K123343 (2013), ARCHITECT K070820 (2007), Genext K203833 (2023) [openFDA-510k]. On the Roche US cobas e, Siemens and Thermo menus [Roche-menu], [Siemens-ISD], [Thermo-TDM]. 177 laboratories in the AACC/CAP immunosuppressant survey of 1999-2001, against about 5,000 in the general TDM survey [Steele 2003], [Steele 2001a]. Survey of 76 laboratories in 14 countries [Christians 2015]. 95% of 27 Argentine centers monitor it, 92% of them by immunoassay [Schaiquevich 2016]. Trough monitoring is standard [Sharma 2026]. ACMIA against LC-MS/MS [Tempestilli 2013]. | Same-day in-house at transplant centers. Not in most general hospitals, whose transplant patients are followed by the center. |
| Mycophenolic acid | US B (seldom ordered); international B/C | Immunoassay (Roche total MPA, CEDIA, Dimension) or HPLC/LC-MS/MS | Clearances under OAV: Roche Total MPA K063520, CEDIA MPA K081083, Dimension MPAT K102772 [openFDA-510k]. On the Roche US cobas c menu (total MPA) and Siemens ISD menu [Roche-menu], [Siemens-ISD]. 78% of 142 kidney transplant centers in India, Australia and New Zealand never use MPA concentrations [Sharma 2026]. Only a few Argentine centers measure it [Schaiquevich 2016]. Described as "probably also" needing TDM [Christians 2015]. | The assay exists far more often than it is used. |
| Cyclosporine | US B; international B | Immunoassay or LC-MS/MS, whole blood | Clearances under MKW: ARCHITECT K080751, ADVIA Centaur K071455, Dimension Vista K062236, EMIT 2000 K053061 [openFDA-510k]. Roche US menu marks it "in development" [Roche-menu]; Siemens ISD menu [Siemens-ISD]. 292 laboratories in the CAP survey of 1999-2001 [Steele 2003]. 95% of Argentine centers [Schaiquevich 2016]. | |
| Everolimus | US B (often C); international B | QMS immunoassay or LC-MS/MS | Only two clearances, QMS Everolimus K100144 (2011) and K122766 (2013) [openFDA-510k]. Thermo QMS menu [Thermo-TDM]. Roche Elecsys everolimus outside the US [Roche-ISD], not in the US menu excerpt [Roche-menu]. Monitored "to a lesser extent" than the calcineurin inhibitors in Argentina [Schaiquevich 2016]. | |
| Sirolimus | US B; international B | Immunoassay or LC-MS/MS, whole blood | Clearances under NRP: ARCHITECT K070822, Dimension K081857, EMIT 2000 K083487, CEDIA DEN040008 [openFDA-510k]. Siemens ISD menu [Siemens-ISD]. "Lesser extent" in Argentina [Schaiquevich 2016]. | |
| Busulfan | US C (B at some transplant centers); international B/C | LC-MS/MS or GC-MS, laboratory-developed (method **unsourced**) | No FDA-cleared assay [openFDA-510k]. 41 laboratories worldwide have joined the SKML proficiency program since 2020; 78% of concentrations and only 60-69% of dose recommendations were accurate [Kweekel 2023], [McCune 2021]. 17 of 106 EBMT centers used pharmacokinetics to adjust myeloablative doses [Ruutu 2019]. A consensus unit for exposure [McCune 2019]. | Dose adjustment after the first doses needs a fast turnaround. How US centers achieve it (in-house or a few specialized reference laboratories) is **unsourced**. |
| Fluorouracil | US D; international C (**unsourced**) | None cleared; product code OXR exists | Product code OXR, "5-Fluorouracil Assay", unclassified, with no 510(k) or De Novo under it [openFDA-class]. IATDMCT strongly recommends TDM for common colorectal and head-and-neck regimens [Beumer 2019]. | Recommended but not available as a cleared assay. How often it is practiced is **unsourced**. |
| Methotrexate | US B (A at cancer centers, **unsourced**); international B | Immunoassay | Ten clearances under LAO: Roche ONLINE TDM Methotrexate K233454 (2024), ARK Methotrexate II K232017 (2023), ARK K163359 (2017) [openFDA-510k]. VITROS US menu 2026 [VITROS-US]; Siemens Methotrexate II on Atellica [Siemens-TDM]. Not CLIA-regulated [CLIA-937]. | Measured wherever high-dose methotrexate is given. After glucarpidase, immunoassays cross-react with its metabolite DAMPA, so chromatography is needed then (**unsourced**). |
| Carboplatin | US D; international D | Platinum by ICP-MS or AAS, research | No FDA-cleared assay [openFDA-510k]. | Dosed by the Calvert formula on renal function, not by levels (**unsourced**). |
| Phenytoin (total) | US A; international A | Immunoassay | CLIA analyte [CLIA-937]. 44 clearances under DIP, among them ARCHITECT iPhenytoin K080696 and Roche ONLINE TDM Phenytoin K030428 [openFDA-510k]. On the Abbott menu [Abbott-TDM]. | |
| Phenytoin (free) | US B; international B (**unsourced**) | Ultrafiltration, then immunoassay | Not CLIA-regulated (only total phenytoin is) [CLIA-937]. Clearances under MOJ: Roche ONLINE TDM Phenytoin free phenytoin application K230161 (2023), Abbott TDx Free Phenytoin II K950280 (1995) [openFDA-510k]. | Surprise: a new free-phenytoin application was cleared in 2023. That many hospitals send it out is **unsourced**. |
| Carbamazepine | US A; international A | Immunoassay | CLIA analyte (±20% or ±1.0 mcg/mL) [CLIA-937], [QSO-22-21]. 56 clearances under KLT, the latest Roche Carbamazepine Gen 4 K151578 (2015) [openFDA-510k]. Abbott menu [Abbott-TDM]. | |
| Valproate | US A; international A | Immunoassay | CLIA analyte (total) [CLIA-937]. 35 clearances under LEG: ARCHITECT iValproic K090358, Roche ONLINE Valproic K060690, VITROS VALP K042476 [openFDA-510k]. Abbott menu [Abbott-TDM]. | |
| Phenobarbital | US A; international A | Immunoassay | CLIA analyte [CLIA-937]. 35 clearances under DLZ, the latest VITROS PHBR K210858 (2021) [openFDA-510k]. Abbott menu [Abbott-TDM]. | |
| Lamotrigine | US B; international B | Immunoassay (ARK, QMS) on open chemistry analyzers, or LC-MS/MS | Clearances under ORH: ARK K101305 (2010), QMS K062966 (2007) [openFDA-510k]. Steady growth in participants in CAP's extended TDM survey (ZE), 2013-2018, with immunoassays comparable to chromatography (abstract) [Krasowski 2021]. | Not on the Abbott or Roche menus found. Third-party reagents run on general chemistry analyzers. |
| Levetiracetam | US B; international B | Immunoassay (ARK) or LC-MS/MS | Clearances under ORI: ARK Levetiracetam II K232522 (2024), K091653 (2009) [openFDA-510k]. "The majority of participating laboratories now use enzyme immunoassays to measure levetiracetam" (abstract) [Krasowski 2021]. | |
| Ethosuximide | US C; international **unsourced** | Immunoassay or chromatography | Deleted from the CLIA analytes by the 2022 rule [CMS-3355-F]. The last FDA clearance found is EMIT ethosuximide K881607 (1988) [openFDA-510k]. | Present-day availability is **unsourced**. The deletion was a volume decision. |
| Digoxin | US A; international A | Immunoassay | CLIA analyte (total) [CLIA-937]. 85 clearances under KXT, the latest ADVIA Centaur Digoxin K193397 (2021) and Elecsys Digoxin K153301 (2016) [openFDA-510k]. Abbott menu [Abbott-TDM]. | |
| Amiodarone | US C; international C (**unsourced**) | HPLC or LC-MS/MS at reference laboratories (**unsourced**) | No FDA-cleared assay [openFDA-class], [openFDA-510k]. | The reference-laboratory catalogs that would confirm it were blocked. |
| Clozapine | US C (B at some academic centers); international B (China) | Immunoassay (Saladax, FDA De Novo) or LC-MS/MS | FDA De Novo DEN190028, MyCare Psychiatry Clozapine (2020-04-16), creating 862.3245 [FDA-DeNovo]. Immunoassays were set up at Johns Hopkins (Roche c501) and the University of Pennsylvania (Beckman AU480); the remnant samples came from a reference laboratory (ARUP) [Clarke 2021]. More than 100 Chinese laboratories in one external quality assessment [Zhou 2025]. | |
| Theophylline | US A; international A | Immunoassay | CLIA analyte [CLIA-937]. 71 clearances under KLS, including Roche ONLINE Theophylline K020740 and ARCHITECT i Theophylline K070810 [openFDA-510k]. Abbott menu [Abbott-TDM]. | |
| Caffeine | US B (hospitals with a NICU); international B (**unsourced**) | Immunoassay | Clearances: EMIT Caffeine K042407 (2004), VITROS CAFFN K042520 (2004) [openFDA-510k]. On the VITROS US 2026 and Siemens menus [VITROS-US], [Siemens-TDM]. 94.8% of 231 levels in 101 preterm neonates fell within 5.1-20 mg/L at standard doses, so routine levels were judged of little value [Natarajan 2007]. | The assay exists but is seldom needed. |
| Warfarin (INR) | US A; international A | Prothrombin time / INR on coagulation analyzers | About 4,000 coagulation laboratories in CAP proficiency testing [Fritsma 2012]. CAP hemostasis proficiency testing covers PT [Cunningham 2007]. | Universal. The INR is a pharmacodynamic endpoint, which is what the library's warfarin model plots. |
| Warfarin (drug level) | US D; international D (**unsourced**) | LC-MS/MS, reference or research | No FDA-cleared level assay; openFDA finds only CYP2C9 and VKORC1 genotyping devices [openFDA-510k]. | Measured only to investigate resistance, nonadherence or poisoning (**unsourced**). |
| Heparin (aPTT) | US A; international A | aPTT on coagulation analyzers | aPTT for unfractionated heparin monitoring, from CAP data on about 4,000 laboratories [Fritsma 2012]. CAP proficiency testing includes heparin monitoring [Cunningham 2007]. | Universal, but reagent-dependent [Fritsma 2012]. The library's heparin model (Jia 2015) plots anti-IIa activity, which the aPTT does not measure, so this class does not carry over to that model (`reread-list.md`). |
| Heparin (anti-Xa) | US B (A at many larger hospitals, **unsourced**); international B | Chromogenic anti-Xa on coagulation analyzers | 47 clearances under KFF, among them Stago STA Liquid Anti-Xa K260214 (2026), HemosIL Liquid Anti-Xa K213464 (2022) and Siemens INNOVANCE Heparin K162540 (2017) [openFDA-510k]. CAP proficiency testing of heparin monitoring [Cunningham 2007]. | The share of US hospitals that run anti-Xa in-house was not found. |
| Enoxaparin (anti-Xa) | US B; international B | The same chromogenic anti-Xa assay, LMWH-calibrated | Same KFF assays; HemosIL Liquid Heparin with LMW and UF controls K090209 [openFDA-510k]. Monitoring is reserved for renal impairment, obesity and pregnancy [Nutescu 2009]. All 8 Dutch pregnancy heart teams measure weekly peak anti-Xa in women with mechanical valves [Voortman 2022]. | Measured in-house where anti-Xa is offered, but ordered only in special populations. |

**By class.**
- **A**: vancomycin, gentamicin, tobramycin, amikacin, phenytoin (total), carbamazepine, valproate, phenobarbital, digoxin, theophylline, warfarin (INR), heparin (aPTT).
- **B**: tacrolimus, cyclosporine, sirolimus, everolimus, mycophenolic acid (seldom ordered), methotrexate, voriconazole, free phenytoin, lamotrigine, levetiracetam, caffeine, heparin (anti-Xa), enoxaparin (anti-Xa).
  - Outside the US, also piperacillin, meropenem, posaconazole, ceftazidime (B/C) and busulfan (B/C).
- **C**:
  - US: piperacillin, meropenem, cefepime, ceftazidime, linezolid, posaconazole, isavuconazole, fluconazole, ganciclovir, busulfan, ethosuximide, amiodarone, clozapine.
  - Outside the US: cefepime, linezolid, isavuconazole, fluconazole, ganciclovir, amiodarone (**unsourced**), cefazolin (a few specialized ICUs) and fluorouracil (**unsourced**).
- **D**: carboplatin, fluorouracil (US), cefazolin (US), warfarin (drug level).

## Commonly measured drugs that are not on the list

The library status is from `inst/extdata/drugDefaults_global.csv`.

- **Lithium.**
  - Evidence: a CLIA analyte (±15% or ±0.3 mmol/L) [CLIA-937], [CDC-PT]. Clearances under NDW, the latest Diazyme Colorimetric Lithium K243462 (2025), plus Roche and Siemens Dimension Vista [openFDA-510k]. On the Abbott menu [Abbott-TDM]. **Class A.**
  - Library: `lithiumCarbonate`.
- **Acetaminophen.**
  - Evidence: a CLIA analyte, added in 2022 [CMS-3355-F]. 39 clearances, the latest Atellica CH Acetaminophen 2 K261364 (2026) [openFDA-510k]. **Class A.**
  - Library: `acetaminophen`.
- **Salicylate.**
  - Evidence: a CLIA analyte, added in 2022 [CMS-3355-F]. 30 clearances, e.g. ADVIA Chemistry Salicylate K093939 [openFDA-510k]. **Class A.**
  - Library: `salicylate`, metabolite of `aspirin`.
- **Primidone.**
  - Evidence: deleted from the CLIA analytes in 2022 [CMS-3355-F]. The last FDA clearance found is from 2003 [openFDA-510k]. Probably **class C** today (**unsourced**).
  - Library: absent.
- **Procainamide and N-acetylprocainamide (NAPA).**
  - Evidence: deleted from the CLIA analytes in 2022 [CMS-3355-F]. Roche ONLINE TDM Procainamide K060773 (2006) [openFDA-510k].
  - Library: `procainamide` is present; NAPA is not.
- **Quinidine.**
  - Evidence: deleted from the CLIA analytes in 2022 [CMS-3355-F]. QMS Quinidine K052826 (2005) [openFDA-510k].
  - Library: `quinidine`.
- **Lidocaine.**
  - Evidence: QMS Lidocaine K090282 (2009), Dimension K033809, Roche ONLINE TDM K032334 [openFDA-510k]. On Siemens' TDM pages [Siemens-TDM]. Not CLIA-regulated.
  - Library: `lidocaine`, with its toxic metabolite `MEGX`.
- **Topiramate, zonisamide and lacosamide.**
  - Evidence: immunoassays under NWM, ARK Topiramate K083799, ARK Zonisamide K091884 and ARK Lacosamide K201089 (2021) [openFDA-510k]. CAP ZE survey [Krasowski 2021]. **Class B.**
  - Library: all three present.
- **Oxcarbazepine (monohydroxy derivative).**
  - Evidence: ARK Oxcarbazepine Metabolite K153596 (2016) [openFDA-510k].
  - Library: absent. `eslicarbazepine` is present; whether the MHD assay serves it was not checked.
- **Gabapentin.**
  - Evidence: ARK Gabapentin K101574 (2010) [openFDA-510k].
  - Library: `gabapentin`.
- **Plazomicin.**
  - Evidence: De Novo DEN180030, QMS Plazomicin (2018), the only aminoglycoside-specific De Novo [FDA-DeNovo].
  - Library: absent.
- **Teicoplanin.**
  - Evidence: one of the emerging TDM drugs in Australia [Sandaradura 2022]. Not marketed in the US (**unsourced**).
  - Library: `teicoplanin`, `teicoplaninKim`, `teicoplaninZhang`.
- **Flucytosine.**
  - Evidence: an emerging TDM drug in Australia [Sandaradura 2022]. No FDA level assay [openFDA-510k].
  - Library: absent.
- **Itraconazole (with hydroxyitraconazole).**
  - Evidence: TDM by 72% of North American ID specialists in treatment [Benedict 2023]. No FDA assay [openFDA-510k].
  - Library: absent.
- **Tricyclic antidepressants.**
  - Evidence: Alinity c Tricyclic Antidepressants K231020 (2023), a class screen rather than a drug-specific level [openFDA-510k].
  - Library: `amitriptyline` and `nortriptyline` present; imipramine and desipramine absent.
- **Other antipsychotics** (aripiprazole, olanzapine, quetiapine, risperidone, paliperidone).
  - Evidence: immunoassays evaluated at two US academic centers [Clarke 2021]; Chinese external quality assessment [Zhou 2025]. Only clozapine's has an FDA authorization found [FDA-DeNovo].
  - Library: aripiprazole, olanzapine, quetiapine and risperidone present.
- **Infliximab and adalimumab.**
  - Evidence: De Novo Procise IFX DEN210056 and Procise ADL DEN220023 (2023-09-29) [FDA-DeNovo].
  - Library: `adalimumab` present; infliximab absent.
- **Direct oral anticoagulants** (dabigatran, rivaroxaban, apixaban).
  - Evidence: drug-calibrated anti-Xa and ecarin assays in CAP proficiency testing [Volod 2022]. FDA product code QLU, "Anti-Factor Xa Activity Test System, Apixaban": De Novo DEN190032 (2020), HemosIL K223187 (2023), INNOVANCE K240315 (2024) [openFDA-510k].
  - Library: apixaban, rivaroxaban, dabigatran and edoxaban present.
- **Digitoxin.**
  - Evidence: Dimension Vista Digitoxin K062024 [openFDA-510k]. Not marketed in the US (**unsourced**).
  - Library: absent.
- **Blood alcohol and blood lead.** CLIA analytes, but not drugs the library models.

## Sources

**Regulation.** All were read through search-engine excerpts only, because each host was refused by the network proxy.
- [CLIA-937] 42 CFR 493.937, Toxicology.
  - eCFR: https://www.ecfr.gov/current/title-42/chapter-IV/subchapter-G/part-493/subpart-I/subject-group-ECFRefb3c9d811d8641/section-493.937
  - Cornell LII: https://www.law.cornell.edu/cfr/text/42/493.937
- [CMS-3355-F] CMS final rule, "CLIA Proficiency Testing Regulations Related to Analytes and Acceptable Performance", 87 FR, July 11, 2022, document 2022-14513.
  - Federal Register: https://www.federalregister.gov/documents/2022/07/11/2022-14513/clinical-laboratory-improvement-amendments-of-1988-clia-proficiency-testing-regulations-related-to
  - govinfo PDF: https://www.govinfo.gov/content/pkg/FR-2022-07-11/pdf/2022-14513.pdf
  - CMS fact sheet: https://cms.gov/files/document/clia-1988-proficiency-testing-regulations-related-analytes-and-acceptable-performance-cms-3355-f.pdf
- [QSO-22-21] CMS memo QSO-22-21-CLIA (2022-07-11): https://www.cms.gov/files/document/qso-22-21-clia-original-release-2022-07-11.pdf
- [QSO-24-15] CMS memo QSO-24-15-CLIA (revised 2024-07-08): https://www.cms.gov/files/document/qso-24-15-clia-revised-2024-07-08.pdf
- [CDC-PT] CDC.
  - CLIA PT final rule page: https://www.cdc.gov/clia/pt-rule.html
  - Presentation (2023): https://reach.cdc.gov/sites/default/files/2023-09/09.07_%20CLIA%20PT_PennyKeller.pdf

**FDA.** All were queried directly, 2026-12-08 and 2026-12-09.
- [openFDA-class] Device classification API: https://api.fda.gov/device/classification.json. Queried by `medical_specialty:TX` (clinical toxicology, 21 CFR 862) and by device name.
- [openFDA-510k] 510(k) API: https://api.fda.gov/device/510k.json. Queried by product code and by device name. For example:
  - https://api.fda.gov/device/510k.json?search=product_code:LEH (vancomycin)
  - https://api.fda.gov/device/510k.json?search=k_number:K233454 (methotrexate)
- [FDA-DeNovo] De Novo database: https://www.accessdata.fda.gov/scripts/cdrh/cfdocs/cfpmn/denovo.cfm?id=DEN160033 (voriconazole, opened). The same pattern serves DEN190028 (clozapine), DEN180030 (plazomicin), DEN210056 (infliximab), DEN220023 (adalimumab) and DEN040008 (CEDIA sirolimus). The last five were found through openFDA.

**Analyzer menus.** All were read through search excerpts only; the manufacturer sites were refused by the proxy. No Beckman Coulter menu was found.
- [Abbott-TDM] Abbott Core Laboratory, therapeutic drug monitoring: https://www.corelaboratory.abbott/us/en/offerings/segments/therapeutic-drug-monitoring.html
- [Alinity-cal] McKesson listing of the Alinity c TDM multiconstituent calibrator (Abbott 08P7404): https://mms.mckesson.com/product/1161343/Abbott-08P7404
- [Roche-menu] Roche cobas assay menu documents.
  - https://assets.roche.com/f/173850/x/682f25061d/menu_cobas_portfolio.pdf
  - https://diagnostics.roche.com/content/dam/acadia/sellsheet/171/139/cobas%20pro%20and%20cobas%20pure%20integrated%20solutions%20assay%20menu.pdf
  - The excerpt describing the US menu of May 2025 could not be tied to one of these two documents with certainty.
- [Roche-ISD] Roche Elecsys immunosuppressive drug panel (Switzerland): https://diagnostics.roche.com/ch/fr/products/params/elecsys-immunosuppressive-drug-assay-panel.html
- [Siemens-ISD] Siemens Healthineers, immunosuppressive drug assays (US): https://www.siemens-healthineers.com/en-us/drug-testing-diagnostics/drug-testing-assays/tdm-isd
- [Siemens-TDM] Siemens Healthineers TDM assays.
  - Ireland: https://www.siemens-healthineers.com/en-ie/drug-testing-diagnostics/drug-testing-assays/tdm
  - Global overview: https://www.siemens-healthineers.com/laboratory-diagnostics/assays-by-diseases-conditions/therapeutic-drug-monitoring/therapeutic-drug-monitoring-assay
- [Thermo-TDM] Thermo Fisher TDM.
  - Brochure: https://assets.thermofisher.com/TFS-Assets/CDD/brochures/BR-10017506-MTL-Therapeutic-Drug-Monitoring.pdf
  - QMS catalog: https://www.thermofisher.com/order/catalog/product/0373910
- [VITROS-US] QuidelOrtho VITROS US assay menu (2026.03): https://www.quidelortho.com/content/dam/quidelortho/north-america/docs/english/MenuAssays_Vitros_US_PR-15145_2026.03.pdf

**Papers.** All were verified in PubMed. "Abstract" means that only the PubMed abstract was read.

*CAP proficiency testing studies.*
- [Steele 2001a] Steele BW et al. Sources of variability: a College of American Pathologists Therapeutic Drug Monitoring study. *Arch Pathol Lab Med* 2001;125:183-90. [PMID 11175632](https://pubmed.ncbi.nlm.nih.gov/11175632/), DOI 10.5858/2001-125-0183-SOV. Abstract. About 5,000 laboratories in the 1996 Z/ZM survey, 25 drugs.
- [Steele 2001b] Steele BW et al. An evaluation of analytic goals for assays of drugs. *Arch Pathol Lab Med* 2001;125:729-35. [PMID 11371222](https://pubmed.ncbi.nlm.nih.gov/11371222/), DOI 10.5858/2001-125-0729-AEOAGF. Abstract.
- [Steele 2003] Steele BW et al. A longitudinal replicate study of immunosuppressive drugs. *Arch Pathol Lab Med* 2003;127:283-8. [PMID 12653570](https://pubmed.ncbi.nlm.nih.gov/12653570/), DOI 10.5858/2003-127-0283-ALRSOI. Abstract.
- [Krasowski 2021] Krasowski MD et al. Therapeutic drug monitoring of second- and third-generation antiepileptic drugs. *Arch Pathol Lab Med* 2021;145:1485-91. [PMID 33720327](https://pubmed.ncbi.nlm.nih.gov/33720327/), DOI 10.5858/arpa.2020-0562-CP. Abstract; participant counts not in the abstract.
- [Cunningham 2007] Cunningham MT et al. Quality assurance in hemostasis: the perspective from the CAP proficiency testing program. *Semin Thromb Hemost* 2007;33:250-8. [PMID 17427059](https://pubmed.ncbi.nlm.nih.gov/17427059/), DOI 10.1055/s-2007-971811. Abstract.
- [Fritsma 2012] Fritsma GA et al. Recommendations for appropriate activated partial thromboplastin time reagent selection and utilization. *Am J Clin Pathol* 2012;137:904-8. [PMID 22586049](https://pubmed.ncbi.nlm.nih.gov/22586049/), DOI 10.1309/AJCP3J1ZKYBFQXJM. Abstract.
- [Volod 2022] Volod O et al. Interlaboratory performance in measurement of dabigatran and rivaroxaban. *Arch Pathol Lab Med* 2022;146:145-53. [PMID 34133726](https://pubmed.ncbi.nlm.nih.gov/34133726/), DOI 10.5858/arpa.2020-0633-CP. Abstract.

*Antimicrobial TDM practice.*
- [Williams 2023] Williams PG et al. International survey of antibiotic dosing and monitoring in adult intensive care units. *Crit Care* 2023;27:241. [PMID 37331935](https://pubmed.ncbi.nlm.nih.gov/37331935/), DOI 10.1186/s13054-023-04527-1. Abstract.
- [Wong 2014] Wong G et al. An international, multicentre survey of beta-lactam antibiotic therapeutic drug monitoring practice in intensive care units. *J Antimicrob Chemother* 2014;69:1416-23. [PMID 24443514](https://pubmed.ncbi.nlm.nih.gov/24443514/), DOI 10.1093/jac/dkt523. Abstract.
- [Tritscher 2022] Tritscher P et al. Assessment of current practice for beta-lactam TDM in French ICUs in 2021. *J Antimicrob Chemother* 2022;77:2650-7. [PMID 36059108](https://pubmed.ncbi.nlm.nih.gov/36059108/), DOI 10.1093/jac/dkac291. Abstract.
- [Ewoldt 2022] Ewoldt TMJ et al. Barriers and facilitators for TDM of beta-lactams and ciprofloxacin in the ICU: a nationwide cross-sectional study. *BMC Infect Dis* 2022;22:611. [PMID 35831793](https://pubmed.ncbi.nlm.nih.gov/35831793/), DOI 10.1186/s12879-022-07587-w. Abstract.
- [Barreto 2023] Barreto EF et al. Why is the implementation of beta-lactam TDM for the critically ill falling short? *Ther Drug Monit* 2023;45:508-18. [PMID 37076424](https://pubmed.ncbi.nlm.nih.gov/37076424/), DOI 10.1097/FTD.0000000000001059. Full text read (PMC10348918).
- [Lanckohr 2021] Lanckohr C et al. Antimicrobial stewardship, TDM and infection management in the ICU: results from the international A-TEAMICU survey. *Ann Intensive Care* 2021;11:131. [PMID 34436688](https://pubmed.ncbi.nlm.nih.gov/34436688/), DOI 10.1186/s13613-021-00917-2. Abstract.
- [Sandaradura 2022] Sandaradura I et al. Emerging TDM of anti-infective agents in Australian hospitals. *Br J Clin Pharmacol* 2022;88:669-79. [PMID 34289135](https://pubmed.ncbi.nlm.nih.gov/34289135/), DOI 10.1111/bcp.14995. Abstract.
- [Imani 2020] Imani S et al. TDM of commonly used anti-infective agents: a nationwide survey of Australian hospital practices. *Int J Antimicrob Agents* 2020;56:106180. [PMID 32987102](https://pubmed.ncbi.nlm.nih.gov/32987102/), DOI 10.1016/j.ijantimicag.2020.106180. Abstract.
- [Märtson 2022] Märtson AG et al. Therapeutic drug monitoring of ganciclovir: where are we? *Ther Drug Monit* 2022;44:138-47. [PMID 34610621](https://pubmed.ncbi.nlm.nih.gov/34610621/), DOI 10.1097/FTD.0000000000000925. Abstract.

*Antifungal TDM practice.*
- [Benedict 2023] Benedict K et al. Antifungal TDM practices: results of an Emerging Infections Network survey. *Open Forum Infect Dis* 2023;10:ofad468. [PMID 37771852](https://pubmed.ncbi.nlm.nih.gov/37771852/), DOI 10.1093/ofid/ofad468. Full text read (PMC10533201).
- [Aerts 2025] Aerts R et al. ESCMID-EFISG survey on diagnostic and therapeutic capacity for invasive fungal infections in Belgium, the Netherlands, and Luxembourg. *Mycoses* 2025;68:e70092. [PMID 40650433](https://pubmed.ncbi.nlm.nih.gov/40650433/), DOI 10.1111/myc.70092. Abstract.
- [Salmanton-García 2024] Salmanton-García J et al. Insights into invasive fungal infection diagnostic and treatment capacities in tertiary care centres of Germany. *JAC Antimicrob Resist* 2024;6:dlae083. [PMID 38812581](https://pubmed.ncbi.nlm.nih.gov/38812581/), DOI 10.1093/jacamr/dlae083. Abstract.
- [Pasqualotto 2026] Pasqualotto AC et al. Fungal diagnostics and antifungal drug access in Latin America and the Caribbean. *Nat Commun* 2026;17. [PMID 42521684](https://pubmed.ncbi.nlm.nih.gov/42521684/), DOI 10.1038/s41467-026-73165-2. Abstract.
- [Chiusaroli 2026] Chiusaroli L et al. A survey on the institutional practices of the use of isavuconazole in onco-hematological children. *Eur J Pediatr* 2026;185. [PMID 42773305](https://pubmed.ncbi.nlm.nih.gov/42773305/), DOI 10.1007/s00431-026-07432-1. Abstract.

*Immunosuppressants.*
- [Christians 2015] Christians U et al. Impact of laboratory practices on interlaboratory variability in TDM of immunosuppressive drugs. *Ther Drug Monit* 2015;37:718-24. [PMID 26291980](https://pubmed.ncbi.nlm.nih.gov/26291980/), DOI 10.1097/FTD.0000000000000205. Abstract.
- [Sharma 2026] Sharma S et al. A multi-national survey on immunosuppressive regimens and mycophenolate monitoring practices after kidney transplantation. *Kidney Blood Press Res* 2026;51:27-35. [PMID 41385487](https://pubmed.ncbi.nlm.nih.gov/41385487/), DOI 10.1159/000549997. Abstract.
- [Schaiquevich 2016] Schaiquevich P et al. Current status and regulation of bioanalytical laboratories quantifying immunosuppressants in Argentina. *Rev Panam Salud Publica* 2016;39:142-8. [PMID 27754526](https://pubmed.ncbi.nlm.nih.gov/27754526/), no DOI in PubMed. Abstract.
- [Tempestilli 2013] Tempestilli M et al. Low plasma concentrations of albumin influence the ACMIA method for tacrolimus. *Ther Drug Monit* 2013;35:96-100. [PMID 23191996](https://pubmed.ncbi.nlm.nih.gov/23191996/), DOI 10.1097/FTD.0b013e318279dfd2. Abstract.

*Oncology.*
- [Beumer 2019] Beumer JH et al. TDM in oncology: IATDMCT recommendations for 5-fluorouracil therapy. *Clin Pharmacol Ther* 2019;105:598-613. [PMID 29923599](https://pubmed.ncbi.nlm.nih.gov/29923599/), DOI 10.1002/cpt.1124. Abstract.
- [Kweekel 2023] Kweekel DM et al. Busulfan interlaboratory proficiency testing program revealed worldwide errors in drug quantitation and dose recommendations. *Ther Drug Monit* 2023;45:760-5. [PMID 37199431](https://pubmed.ncbi.nlm.nih.gov/37199431/), DOI 10.1097/FTD.0000000000001107. Abstract.
- [McCune 2021] McCune JS et al. Quality control of busulfan plasma quantitation, modeling, and dosing. *Ther Drug Monit* 2021;43:657-63. [PMID 33675302](https://pubmed.ncbi.nlm.nih.gov/33675302/), DOI 10.1097/FTD.0000000000000862. Abstract.
- [Ruutu 2019] Ruutu T et al. Use of busulfan in conditioning for allogeneic HSCT in adults: a survey by the EBMT. *Bone Marrow Transplant* 2019;54:2013-9. [PMID 31160806](https://pubmed.ncbi.nlm.nih.gov/31160806/), DOI 10.1038/s41409-019-0579-0. Abstract.
- [McCune 2019] McCune JS et al. Harmonization of busulfan plasma exposure unit (BPEU). *Biol Blood Marrow Transplant* 2019;25:1890-7. [PMID 31136799](https://pubmed.ncbi.nlm.nih.gov/31136799/), DOI 10.1016/j.bbmt.2019.05.021. Abstract.

*Psychiatry, neonatology and anticoagulation.*
- [Clarke 2021] Clarke WA et al. Multi-site evaluation of immunoassays for antipsychotic drug measurement in clinical samples. *J Appl Lab Med* 2021;6:1541-50. [PMID 34329438](https://pubmed.ncbi.nlm.nih.gov/34329438/), DOI 10.1093/jalm/jfab062. Abstract.
- [Zhou 2025] Zhou W et al. Standardization challenges in antipsychotic drug monitoring: a national survey in Chinese TDM practices. *Clin Chem Lab Med* 2025;63:1800-13. [PMID 40304505](https://pubmed.ncbi.nlm.nih.gov/40304505/), DOI 10.1515/cclm-2025-0186. Abstract.
- [Natarajan 2007] Natarajan G et al. Therapeutic drug monitoring for caffeine in preterm neonates: an unnecessary exercise? *Pediatrics* 2007;119:936-40. [PMID 17473094](https://pubmed.ncbi.nlm.nih.gov/17473094/), DOI 10.1542/peds.2006-2986. Abstract.
- [Nutescu 2009] Nutescu EA et al. Low-molecular-weight heparins in renal impairment and obesity. *Ann Pharmacother* 2009;43:1064-83. [PMID 19458109](https://pubmed.ncbi.nlm.nih.gov/19458109/), DOI 10.1345/aph.1L194. Abstract.
- [Voortman 2022] Voortman M et al. Strategies for LMWH management in pregnant women with mechanical prosthetic heart valves: a nationwide survey of Dutch practice. *Int J Cardiol Congenit Heart Dis* 2022;9:100373. [PMID 39713552](https://pubmed.ncbi.nlm.nih.gov/39713552/), DOI 10.1016/j.ijcchd.2022.100373. Abstract.

## Sources that could not be reached

The session's network proxy refused these hosts:
- the regulatory text: ecfr.gov, federalregister.gov (and its public-inspection site), govinfo.gov, cms.gov, cdc.gov (and reach.cdc.gov), law.cornell.edu;
- CAP: cap.org and documents.cap.org;
- the manufacturer sites: Abbott Core Laboratory, Roche Diagnostics, Siemens Healthineers, Beckman Coulter, Thermo Fisher, QuidelOrtho;
- the reference-laboratory catalogs: Mayo Clinic Laboratories, ARUP, Quest;
- others: doi.org, web.archive.org, the NCBI E-utilities.

PubMed Central pages began answering with a reCAPTCHA after the first full text. CAP's current participant counts per analyte, which the task named as the best proxy for how widely a drug is measured, were not found in any reachable or published source; the newest counts here are from 1999-2001 (immunosuppressants) and 2012 (coagulation). Whether a drug is in-house or sent out at a given US hospital is best settled by that hospital's laboratory test directory. None was consulted.
