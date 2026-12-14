# Which papers to re-read for their variability, in order

Dated 2026-12-09.

*Updated 2026-12-13.* Every paper on this list has now been read or obtained and carded: PRs #1241, #1243, #1246, #1258 and #1262. Every row of `papers/pending-work.csv` raised for them is done. Of the 26, 13 are now complete. For the other 13, what is missing is not printed in the paper or in the supplements that were read, so only the authors or their control streams could supply it. Bamgboye 2026's supplement (topiramate), the one paper then still worth obtaining, was read on 2026-12-14 and does not settle what topiramate lacks. The table below gives each row's status and what is still missing; `tdm-variability-inventory.md` gives what each card records.

This list combines two documents beside it:

- `tdm-variability-inventory.md` says how much of each source's variability the digest card already holds.
- `hospital-drug-assays.md` says how widely hospitals can measure each drug.

Steven L. Shafer's point fixes the order: a Bayesian estimate needs a measured concentration, so the drugs hospitals measure come first.

**The four classes.**
- **A**: measured the same day in most hospital laboratories.
- **B**: measured in-house at larger or academic hospitals.
- **C**: mostly sent out to a reference laboratory.
- **D**: research only.

Within a class, papers already in the archive come before papers that must be obtained first. The rule being served is the card template's Variability block (`papers/digests/README.md`). Each paper below has a row in `papers/pending-work.csv`, keyed by PMID and drug. A pending row whose paper is in the archive without a card goes to the front of the digest queue.

Six drugs were added after the inventory, from the assay survey's list of measured drugs:
- **Lithium** (class A): Findling 2010 has no card.
- **Acetaminophen** (class A): Morse 2022's card records no variability.
- **Lacosamide, topiramate, gabapentin and lidocaine** (class B): each card is missing a scale, a residual or values.

## To re-read or obtain, and what came of it

| Rank | Drug | Class | Source (PMID) | Status (2026-12-13) | What is still missing |
|---|---|---|---|---|---|
| 1 | warfarin | A (INR) | Xue 2017 (27763679) | PARTIAL (PR #1241) | Both supplements were read. No source says whether a term is omega or omega^2, or gives sigma^2: only the control stream (not in the archive) or the authors |
| 2 | acetaminophen | A | Morse 2022 (35366213) | COMPLETE (PR #1241) | Nothing. Hospital levels are mostly drawn after an overdose, which this model was not built for |
| 3 | gentamicin | A | Smit 2020 (32785707) | COMPLETE (PR #1243) | Nothing. The supplement was obtained and adds nothing on variability |
| 4 | phenobarbital | A | Stoschus 2025 (40569218) | COMPLETE (PR #1243) | Nothing. Appendix S1 gives the CV formula; the residual is an SD |
| 5 | tobramycin | A | Conil 2011 (21143502) | COMPLETE (PR #1258) | V2's fixed variance is not printed and is read as 0 |
| 6 | lithiumCarbonate | A | Findling 2010 (20531219) | PARTIAL (PR #1262) | The BSV of Vc, Vp and CLic were estimated and not printed, and how the % was computed is not stated |
| 7 | methotrexatePediatric | B | Taylor 2023 (37503924) | NONE RECORDED | No value is printed in the paper or either supplement, nor in Taylor 2020 (32558929, the MTXPK.org model it started from, carded in PR #1262), whose IIV has no scale and whose residual has no value. Only the authors or MTXPK.org |
| 8 | methotrexateIbarra | B | Ibarra 2023 (35998099) | COMPLETE (PR #1262) | Nothing. Supplement Table S3 prints the omegas as SDs, which are Table 2's 25.4% and 90.0% as log-normal CVs |
| 9 | levetiracetam | B | Rhee 2017 (28279893) | PARTIAL (PR #1241) | The residual is settled (an SD of 0.395 on log concentrations). The CV formula, and whether 0.0758 is a correlation or a covariance, are not; Appendix A holds no variability |
| 10 | lacosamide | B | 41776608 | PARTIAL (PR #1241) | Neither omega nor sigma is stated to be a variance or an SD; the supplement's simulation implies variances. Only the control stream |
| 11 | topiramate | B | Bamgboye 2026 (41987705) | PARTIAL (PR #1241) | The residual is recorded (12.8%). Whether the three off-diagonal terms are correlations or covariances is stated neither in the paper nor in its supplement (read 2026-12-14). Only the authors' control stream |
| 12 | gabapentin | B | Tran 2017 (29018999) | PARTIAL (PR #1241) | Table 4 was read on the page images. The residual's scale, and the eta on ID50 that the appendix code carries, are not settled |
| 13 | lidocaine | B | Schnider 1996 (8623997) | PARTIAL (PR #1241) | Parameter set C's IIV is recorded (V1 53.4%, V2 33.0%, Cl1 24.5%, Cl2 35.4%), and set C is the library's since 2026-10-28. The CV formula is not stated. The residual was never estimated as a variance, only as the cross-validation error (MDACV 14%), as the authors' 1995 drafts also say |
| 14 | caffeine | B | Lammers 2017 (28229374) | PARTIAL (PR #1241) | Caffeine's rows are recorded. The CV formula and the residual's scale are not stated |
| 15 | caffeineNeonatal | B | Lee 2002 (12100222) | PARTIAL (PR #1262) | Carded: CL 17.5% and V 20.3%. The random effects' form and the error model are not stated |
| 16 | cyclosporine | B | Fanta 2007 (17662086) | COMPLETE (PR #1262) | The signs within the shared V2, Q4 and V4 eta are not printed |
| 17 | voriconazole | B | Friberg 2012 (22430956) | COMPLETE (PR #1262) | The full correlation matrix is not printed. The journal lists no supplement |
| 18 | ceftazidime | C (US) | Franzese 2022 (34687548) | COMPLETE (PR #1241) | Nothing. Table S2 and its control stream give the IIV as variances and the residual as SDs |
| 19 | isavuconazole | C | Desai 2016 (27381396) | COMPLETE (PR #1241) | The formula, 100 x omega, is inferred from the printed standard errors |
| 20 | ethosuximide | C | Diezi 2023 (36537292) | PARTIAL (PR #1241) | Text and table are reconciled (one set of variances, two formulas). The residual's scale and its additive unit are not printed |
| 21 | amiodarone | C | Pollak 2000 (10872646) | COMPLETE | The paper prints no residual value (re-read 2026-12-09). The variability was re-estimated in NONMEM from the authors' own data (PR #1257), and Shafer chose the fit that matches the paper on 2026-12-11 (PR #1262). The values are the re-estimate's, not the paper's (`amiodarone.md`). Amiodarone is Tier 1 by Shafer's word; its rank stays with its assay class |
| 22 | piperacillin | C (US) | Kong 2025 (39722108) | COMPLETE (PR #1246) | Nothing. ESM3's listing reproduces every value; the covariance step aborted, so no omega or sigma has a standard error |
| 23 | cefepime | C | Barreto 2023 (37882514) | PARTIAL (PR #1262) | Carded with its supplement. The residual's form (Monolix's combined1 or combined2) and its constant part's unit are not printed |
| 24 | meropenem | C (US) | Trang 2021 (34097490) and the FDA review of NDA 209776 | PARTIAL (PRs #1246, #1262) | The review is now carded, and prints the same numbers as Trang's Table S1. Neither states the residual's scale, the %CV formula, or which clearance carries the IIV |
| 25 | linezolid | C | Boak 2014 (24514086) | COMPLETE (PR #1262) | How the eta on total clearance enters the renal-plus-nonrenal equation is not stated |
| 26 | fluorouracilBriki | D (US) | Briki 2026 (42283826) | COMPLETE (PR #1241) | Nothing. The card now carries the variability of supplement Table S3's model, which the library runs |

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

The busulfan card's stale note, that supplements S2-S7 were missing, was removed on 2026-12-09 (PR #1241).
