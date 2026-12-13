# Which papers to re-read for their variability, in order

Dated 2026-12-09. This list combines two documents beside it:

- `tdm-variability-inventory.md` says how much of each source's variability the digest card already holds.
- `hospital-drug-assays.md` says how widely hospitals can measure each drug.

Steven L. Shafer's point fixes the order: a Bayesian estimate needs a measured concentration, so the drugs hospitals measure come first.

**The four classes.**
- **A**: measured the same day in most hospital laboratories.
- **B**: measured in-house at larger or academic hospitals.
- **C**: mostly sent out to a reference laboratory.
- **D**: research only.

Within a class, papers already in the archive come before papers that must be obtained first. The rule being served is the card template's Variability block (`papers/digests/README.md`). Each paper below has a row in `papers/pending-work.csv`, keyed by PMID and drug. A pending row whose paper is in the archive without a card goes to the front of the digest queue.

Four drugs were added after the inventory, from the assay survey's list of measured drugs:
- **Lithium** (class A): Findling 2010 has no card.
- **Acetaminophen** (class A): Morse 2022's card records no variability.
- **Lacosamide, topiramate, gabapentin and lidocaine** (class B): each card is missing a scale, a residual or values.

## To re-read or obtain

| Rank | Drug | Class | Source (PMID) | In archive | What is missing |
|---|---|---|---|---|---|
| 1 | warfarin | A (INR) | Xue 2017 (27763679) | yes, with sup0001, sup0002 and the erratum | The scale of every term; the card says "log scale assumed" |
| 2 | acetaminophen | A | Morse 2022 (35366213) | yes | No variability recorded at all. Hospital levels are mostly drawn after an overdose, which this model was not built for |
| 3 | gentamicin | A | Smit 2020 (32785707) | main PDF only | Tables S1-S3; the residual |
| 4 | phenobarbital | A | Stoschus 2025 (40569218) | main PDF only | Appendix S1; the residual's scale |
| 5 | tobramycin | A | Conil 2011 (21143502) | yes (filed 2026-12-10) | Carded in PR #1258 (open on 2026-12-10): IIV on CL 0.095 and V1 0.045 as variances, proportional residual 0.055 (SD 23.5%); V2's fixed value not printed |
| 6 | lithiumCarbonate | A | Findling 2010 (20531219) | no | No card. The model was read from the author manuscript, PMC2967308 |
| 7 | methotrexatePediatric | B | Taylor 2023 (37503924) | yes, sup0002.pptx uncarded | No variability recorded |
| 8 | methotrexateIbarra | B | Ibarra 2023 (35998099) | yes, sup0001.docx uncarded | The IIV's scale: the card gives 25.4 and 90.0 with the unit "%" and no scale |
| 9 | levetiracetam | B | Rhee 2017 (28279893) | yes | The residual's scale |
| 10 | lacosamide | B | 41776608 | yes | Both scales ("variance (presumed)"; sigma unscaled) |
| 11 | topiramate | B | Bamgboye 2026 (41987705) | yes | The residual |
| 12 | gabapentin | B | Tran 2017 (29018999) | yes | Table 4 only partly legible |
| 13 | lidocaine | B | Schnider 1996 (8623997) | yes | IIV estimated, values not recorded |
| 14 | caffeine | B | Lammers 2017 (28229374) | yes | The card has only metoprolol's rows |
| 15 | caffeineNeonatal | B | Lee 2002 (12100222) | no | No card |
| 16 | cyclosporine | B | Fanta 2007 (17662086) | no | No card |
| 17 | voriconazole | B | Friberg 2012 (22430956) | no | No card |
| 18 | ceftazidime | C (US) | Franzese 2022 (34687548) | yes, sup0001 | Only the BSV on CL; no residual |
| 19 | isavuconazole | C | Desai 2016 (27381396) | yes | The scale |
| 20 | ethosuximide | C | Diezi 2023 (36537292) | yes | Text and table disagree; the residual has no units |
| 21 | amiodarone | C | Pollak 2000 (10872646) | yes | The residual values. Re-read 2026-12-09: the paper prints none. They were re-estimated in NONMEM from the authors' own data and recorded on the card (PR #1257, merged; `amiodarone.md`). Shafer chose the fit that matches the paper on 2026-12-11 (card, PR #1262). Amiodarone is Tier 1 by Shafer's word of the same day; its rank stays with assay class C |
| 22 | piperacillin | C (US) | Kong 2025 (39722108) | yes, with ESM1-ESM4 | Done: carded 2026-12-09 (PR #1246), complete. ESM3's listing reproduces every value; the covariance step aborted, so no omega or sigma has a standard error |
| 23 | cefepime | C | Barreto 2023 (37882514) | no | No card. Supplied in a session on 2026-11-17 and never filed |
| 24 | meropenem | C (US) | Trang 2021 (34097490) and the FDA review of NDA 209776 | Trang yes, with Supplemental File 1; the review no | Trang carded 2026-12-09 (PR #1246). Its Table S1 is the library's model, with the IIV and residual recorded, but neither scale is stated. The FDA review still has no card (register row '-') and may state them |
| 25 | linezolid | C | Boak 2014 (24514086) | no | No card |
| 26 | fluorouracilBriki | D (US) | Briki 2026 (42283826) | yes, ESM1 | The library runs supplement Table S3's model; the card holds only the main model's variability |

Left off the register as class D with nothing urgent: carboplatinDuffull (Duffull 1997, whether Table 2's CVs are omegas) and carboplatinPeng (Peng 1995). Peng 1995 already has a pending row.

## Already complete

These need nothing:

- **Class A:** vancomycin (Thomson 2009), amikacin (Tod 1998), phenytoin (Odani 1996), carbamazepine (Graves 1998), valproate (Teixeira-da-Silva 2022), digoxin (Yukawa 2001).
- **Class B:** tacrolimus (Woillard 2011), mycophenolate (van Hest 2005), sirolimus (Dansirikul 2006), everolimus (the FDA review) and lamotrigine (Milosheska 2016). Also enoxaparin (Berges 2007), zonisamide (Silva 2025), procainamide (Grasela 1984) and quinidine (Fattinger 1991).
- **Class C and D:** busulfan (McCune 2014 and its supplement cards), clozapine (Li 2012), ganciclovir (Caldés 2009) and fluconazole (Vuong 2026). Also cefazolin (Komatsu 2024), fluorouracilTan (Tan 2026) and carboplatinPediatric (Duong 2019).

Heparin (Jia 2015) has a complete card but is not class A. The model plots anti-IIa activity, and the class A hospital test for heparin is the aPTT, which does not measure it. Whether a clinical laboratory offers a chromogenic anti-IIa assay was not established in `hospital-drug-assays.md`, so no measurement the update could take is known to be widely available. heparinCPB, which plots the activated clotting time, is the heparin model a measured value can reach (the ACT, at the point of care in cardiac surgery).

## No omega to capture

- **Theophylline** (class A): built from a label.
- **Posaconazole**: built from a label. Van Iersel 2018's variability is already carded, if it is ever wanted as a prior.
- **digoxinIV**: Cheng 1997 gives group means and regressions.
- **Salicylate** (class A): Koh 2025's variability is recorded. The model is for low-dose aspirin, though, and hospital salicylate levels are drawn mostly after an overdose.

## Housekeeping

The busulfan card `PMID_24218510.md` still says that supplements S2-S7 are missing. Cards for sup0001-sup0005 now exist, so that note is stale.
