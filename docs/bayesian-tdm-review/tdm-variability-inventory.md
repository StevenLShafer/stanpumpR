# Variability terms of the therapeutically monitored drugs' source models: an inventory

This is a triage list, dated 2026-12-09. It covers the library models of the drugs that are therapeutically monitored. For each model it records how much of its source's variability the digest card (`papers/digests/`) already holds, and whether the source's supplements are in the private paper archive (`stanpumpRPapers` on Google Drive). It serves Steven L. Shafer's standing rule of 2026-12-09 (`papers/digests/README.md`, the "Record the variability..." rule and the template's `### Variability` block). Under that rule, a card captures each population PK source's variability exactly as printed, with its scale:

- the inter-individual variability (IIV), with any covariance or correlation;
- the inter-occasion variability (IOV);
- the residual error model.

The scale means a variance (omega squared), a standard deviation (omega) or a %CV. A card writes "not reported" only after the supplement and control stream have been read.

No PDF was read or downloaded for this inventory. The status comes from the cards, the drug headers in `R/drugs_*.R`, and title searches of the archive through the Google Drive connector. The connector could see the folder; the `_build/text` and `_build/context` copies were excluded.

**Tiers.**
- Tier 1: drugs whose concentrations are monitored routinely in practice, many of them with established Bayesian dosing: vancomycin and the aminoglycosides, the immunosuppressants, busulfan, 5-fluorouracil, the triazoles that are monitored, warfarin, the classic antiseizure drugs and digoxin.
- Tier 2: drugs monitored in selected settings, such as beta-lactams in intensive care and caffeine in neonates.

Amiodarone was first listed in Tier 2. It was moved to Tier 1 the same day, on Shafer's word ("Add amiodarone to the drugs that need TDM", 2026-12-09). Its assay class stays C (sent out). Its variability, re-estimated from the authors' data, and its other sources are in `amiodarone.md`.

**Status key.**
- **COMPLETE.** The card records the IIV of every parameter that carries one, its scale, and the residual model with its values. An IOV, correlation or shrinkage the source printed is recorded too.
- **PARTIAL.** The card records some of the variability, but one or more of these holds:
  - the scale is unstated or ambiguous;
  - the residual is missing or has no values;
  - the variability recorded belongs to a different model from the one the library uses.
- **NONE RECORDED.** A card exists but holds no variability for the model the library uses.
- **NOT A POPULATION MODEL.** The source is a label, group means, or per-group regressions, so there is no omega to capture.
- **NO CARD.** The source has no digest card.

**Next step** is one of the following:
- none needed;
- re-read the paper's supplement;
- re-read the paper (no supplement);
- obtain the supplement (not in archive);
- no omega to capture (with the reason);
- write the missing card.

In the tables, "Card" gives the card's stem, and "Supplements in archive" lists the archive files found beside the main PDF.

## Tier 1

| Drug | Model source (author year, PMID) | Card | Variability recorded in card | Supplements in archive | Status | Next step |
|---|---|---|---|---|---|---|
| vancomycin | Thomson 2009, 19299472 | PMID_19299472 | IIV %CV on CL, V1, V2 and Q; combined residual (additive mg/L plus proportional %). No correlation or shrinkage printed. | none (main PDF only) | COMPLETE | none needed |
| gentamicin | Smit 2020, 32785707 | PMID_32785707 | IIV on CL and V1 with shrinkage; no residual recorded. The card notes that Tables S1-S3 were not available. | none | PARTIAL | obtain the supplement (not in archive) |
| tobramycin | Conil 2011, 21143502 | PMID_21143502 (PR #1258, open on 2026-12-10) | Table 2, all as variances: IIV on CL 0.095 (CV about 31%) and V1 0.045 (about 21%); Q's fixed at 0; V2's fixed, its value not printed and read as 0 | none (no supplement) | NO CARD | the card is written; COMPLETE once PR #1258 merges. Residual proportional, sigma^2 0.055 (SD 23.5%); no covariance, IOV or shrinkage reported |
| amikacin | Tod 1998, 9559795 | PMID_9559795 | IIV %CV (log-normal) on CL, V1, Vt and CLD; covariance tested and not retained; power residual model with its exponent and variance | none | COMPLETE | none needed |
| tacrolimus | Woillard 2011, 21284698 | PMID_21284698 | IIV on Ktr, CL/F, Q/F, Vc/F and Vp/F; IOV on Ktr, CL/F and Vc/F; proportional plus additive residual | none | COMPLETE | none needed |
| mycophenolate | van Hest 2005, 16176120 | PMID_16176120 | IIV on ka, V1, V2 and CL; IOV on ka, V1 and CL; additive residual on log data (SD) | none | COMPLETE | none needed |
| cyclosporine | Fanta 2007, 17662086 | none | none | not in archive (no PDF either) | NO CARD | write the missing card |
| everolimus | FDA Clinical Pharmacology review, NDA 22-334 (no PMID) | NJ_fda-nda22334_022334_022334s000-ClinPharmR | IIV %CV on V1, V2, CL and Q (ka fixed at 0), sponsor's and reviewer's estimates; V2-CL correlation; residual variances by data type | none (review PDF only) | COMPLETE | none needed |
| sirolimus | Dansirikul 2006, 16995863 | PMID_16995863 | BSV log-variances on CL, Q, Vc, Vp and ka (WinBUGS); covariances near zero; proportional residual SD | none | COMPLETE | none needed |
| busulfan | McCune 2014, 24218510 | PMID_24218510 plus cards for sup0001-sup0005 | BSV and BOV on CL, V1, Q and V2 (and BSV on the weight term); correlations (Table S5); additive plus proportional residual with BSV on the residual; shrinkage | sup0001-sup0005 | COMPLETE | none needed. The main card's note that S2-S7 are missing is stale, since the supplement cards exist. |
| fluorouracilBriki | Briki 2026, 42283826 | PMID_42283826 | Only the main model (Table 3): IIV on Vmax, CL and V1, proportional plus additive residual, and shrinkage. The library runs the alternative model of supplement Table S3, whose variability is not recorded. | PMID_42283826_ESM1.docx | PARTIAL | re-read the paper's supplement |
| fluorouracilTan | Tan 2026, 42168702 | PMID_42168702 | omega squared on Vmax (IIV on Vmax only) with shrinkage; proportional residual | none (an ESM exists at the publisher) | COMPLETE | none needed |
| voriconazole | Friberg 2012, 22430956 | none | none | not in archive (no PDF either) | NO CARD | write the missing card |
| posaconazole | Derived from the NOXAFIL label; van Iersel 2018 (29712663) is carded beside it | PMID_29712663 (van Iersel, not the library's source) | The label has none. The van Iersel card records IIV, IOV, a ka-D1 correlation and a log residual for the tablet. | PMID_29712663_sup0001.pdf (figures only) | NOT A POPULATION MODEL | no omega to capture (label-derived model; van Iersel's variability is already carded if it is ever used as a prior) |
| warfarin | Xue 2017, 27763679 (erratum 28597521) | PMID_27763679 | BSV on the S and R clearances and F; BOV on F and V_S; PD variability on C50, Hill and T2PCA; residuals for S, R and the INR; full-model Table S4. The card says "log scale assumed", because the scale is not stated where it was read. | sup0001.docx, sup0002.docx, erratum PDF | PARTIAL | re-read the paper's supplement (to settle the scale) |
| phenytoin | Odani 1996, 8924916 | PMID_8924916 | omega (%) on Vmax, Km and V; proportional residual (page images of the scanned paper were read) | none | COMPLETE | none needed |
| carbamazepine | Graves 1998, 9545146 | PMID_9545146 | IIV %CV on CL/F and V/F; additive residual SD | none | COMPLETE | none needed |
| valproate | Teixeira-da-Silva 2022, 35456645 | PMID_35456645 | IIV %CV on CL/F (V fixed) with shrinkage; RUV %CV with shrinkage. The authors' own bootstrap value differs, and the card records that. | none | COMPLETE | none needed |
| phenobarbital | Stoschus 2025, 40569218 | PMID_40569218 | IIV %CV on V and CL; IOV on CL; proportional residual without a stated scale. Appendix S1 is not in the archive. | none | PARTIAL | obtain the supplement (not in archive) |
| digoxin | Yukawa 2001, 11707062 | PMID_11707062 | IIV %CV on CL and Q (V1 and V2 not estimable); residual %CV | none | COMPLETE | none needed |
| digoxinIV | Cheng 1997, 9165563 | PMID_9165563 | Group two-compartment fits (n = 6 each) and regressions on creatinine clearance | none | NOT A POPULATION MODEL | no omega to capture (group means and regressions, no mixed-effects fit) |
| amiodarone | Pollak 2000, 10872646 | PMID_10872646 | IIV %CV on the parent's V2/F, CL1/F and CL2/F and the metabolite's V1, V2, CL1 and CL2. The residual model is named (combined for the parent, proportional for the metabolite), but the paper prints no values for it. | none | COMPLETE | none printed: the paper was re-read on 2026-12-09 and prints no residual value. Re-estimated in NONMEM from the authors' own data, with the typical values fixed at Table II, and recorded on the card (PR #1257, merged 2026-12-10). The values are the re-estimate's, not the paper's. Shafer chose the fit that matches the paper (76 patients, the paper's error model: 19.4% proportional plus 0.173 mg/L additive for the parent, 21.9% for the metabolite), recorded on the card in PR #1262 (open on 2026-12-11). Summary in `amiodarone.md` |

## Tier 2

| Drug | Model source (author year, PMID) | Card | Variability recorded in card | Supplements in archive | Status | Next step |
|---|---|---|---|---|---|---|
| piperacillin (drawn for Zosyn) | Kong 2025, 39722108 | PMID_39722108 (2026-12-09, PR #1246) | IIV %CV (from omega, exponential) on V1, CL_PIP, CL_TAZ, V2 and Q2, with V1, V2 and Q2 sharing one eta between the two drugs; diagonal OMEGA, no IOV; proportional plus additive residual for each kind of sample (total, unbound, tazobactam); shrinkage. ESM3's NONMEM listing reproduces every value. No standard errors: the covariance step aborted, so the only precision is the paper's SIR intervals. | ESM1-ESM4 (ESM3 the control stream and listing) | COMPLETE | none needed |
| meropenem | FDA Clinical Pharmacology review, NDA 209776, checked against Trang 2021 (34097490) | PMID_34097490 (2026-12-09, PR #1246); none for the review | Trang's Table S1 (the initial model) is exactly the library's FDA-review model. Its IIV: 44.8% on CL (printed on the CLR,max row), 44.3% on Vc, 11.6% on Vp, each with its %SEM; plasma residual 0.0388 proportional and 0.0213 additive. Neither scale is stated, and no covariances are printed. The final model of Table 2 is recorded too. | Supplemental File 1 (Tables S1-S3) | PARTIAL | the scales: only the control stream, the FDA review (no card yet) or the authors would settle them |
| cefepime | Barreto 2023, 37882514 | none | none. The paper and its supplement were supplied in-session on 2026-11-17. | not in archive | NO CARD | write the missing card |
| ceftazidime | Franzese 2022, 34687548 | PMID_34687548 plus PMID_34687548_sup0001 | The main card points to the supplement. The supplement card holds the control stream and Table S2, but records only the BSV on CL (%CV) and no residual. | sup0001.pdf, erratum PDF | PARTIAL | re-read the paper's supplement |
| cefazolin | Komatsu 2024, 38771029 | PMID_38771029 | IIV %CV on CL, Vc, Q, Vp and Bmax (Kd fixed); proportional residuals for unbound and total drug | none | COMPLETE | none needed |
| linezolid | Boak 2014, 24514086 | none | none | not in archive (no PDF either) | NO CARD | write the missing card |
| isavuconazole | Desai 2016, 27381396 | PMID_27381396 | IIV (%) on CL (healthy and patients), Vp, RA, Q and GAM1; residual %. The scale is unstated, and the card marks it `[check]`. | none | PARTIAL | re-read the paper (no supplement) |
| fluconazole | Vuong 2026, 41085604 | PMID_41085604 | IIV as %CV and omega squared on CL (off and on CRRT) and Vc; CL-Vc covariance; proportional residual | PMID_41085604_ESM1.pdf (control stream) | COMPLETE | none needed |
| ganciclovir | Caldés 2009, 19738014 | PMID_19738014 | omega squared on CL, V1, ka and F; additive plus proportional residual with IIV on the residual; IOV not significant; shrinkage | none | COMPLETE | none needed |
| lamotrigine | Milosheska 2016, 27096250 | PMID_27096250 | Base model (the one the library uses): IIV on ka, CL/F and V/F, and proportional residual. The final model is recorded too. | none | COMPLETE | none needed |
| levetiracetam | Rhee 2017, 28279893 (clearance only; V and the renal split from the label) | PMID_28279893 | IIV on CL/F and V/F; additive residual with an ambiguous scale | none | PARTIAL | re-read the paper (no supplement) |
| ethosuximide | Diezi 2023, 36537292 | PMID_36537292 | BSV on CL/F, Vc/F and ka, where the text and the table disagree; proportional plus additive residual without units or scale | none | PARTIAL | re-read the paper (no supplement) |
| clozapine | Li 2012, 22820910 | PMID_22820910 | IIV on CL/F and V/F for clozapine and on CLM and VM for norclozapine; combined residual for each moiety | none | COMPLETE | none needed |
| theophylline | B. Braun label, NDA 019826 | none (label in `papers/labels/`) | none | not applicable | NOT A POPULATION MODEL | no omega to capture (label-derived model) |
| caffeine (adult) | Lammers 2017, 28229374 (disposition and F) with Csajka 2005, 15752380 (oral ka) | PMID_28229374 (metoprolol rows only); PMID_15752380 | The Lammers card has no caffeine rows. The Csajka card records caffeine IIV on CL/F, V/F and ka, which covers only the borrowed ka. | none for either | NONE RECORDED | re-read the paper (no supplement): Lammers 2017's caffeine rows |
| caffeineNeonatal | Lee 2002, 12100222 | none | none (P-Pharm; the abstract gives %CV for CL and V) | not in archive (no PDF either) | NO CARD | write the missing card |
| heparin | Jia 2015, 25638272 | PMID_25638272 | omega squared on CL, V1 and Q (V2 fixed at 0); proportional sigma squared | none | COMPLETE | none needed (the model plots anti-IIa activity, not what the aPTT measures; see `reread-list.md`) |
| enoxaparin | Berges 2007, 17509040 | PMID_17509040 | IIV on CL and the central and peripheral volumes (ka and Q fixed); proportional residual %CV | none | COMPLETE | none needed |
| methotrexateIbarra | Ibarra 2023, 35998099 | PMID_35998099 | IIV on CL and V1 (no IOV); exponential residual SD | PMID_35998099_sup0001.docx (uncarded) | PARTIAL | the IIV's scale: Table 2's 25.4 and 90.0 are carded with the unit "%" and no scale; re-read Table 2 and the supplement (pending-work row 35998099) |
| methotrexatePediatric | Taylor 2023, 37503924 | PMID_37503924 | none. The card says IIV and the residual are not in the main text. | sup0001.pdf (Figures S1-S3 only); sup0002.pptx (uncarded) | NONE RECORDED | re-read the paper's supplement (sup0002.pptx). If it lacks the tables, obtain them from MTXPK.org or the authors. |
| carboplatinDuffull | Duffull 1997, 9025772 | PMID_9025772 | Table 2 CVs printed beside geometric means, which may not be the omegas; error terms ERR1 (proportional) and ERR2 (mg/L) | none | PARTIAL | re-read the paper (no supplement) |
| carboplatinPediatric | Duong 2019, 30261554 | PMID_30261554 | IIV %CV on CL and VC with their covariance; proportional residual for each study | none | COMPLETE | none needed |
| carboplatinPeng | Peng 1995, 8541105 | PMID_8541105 | A two-stage prior: means and a variance-covariance matrix of unstated scale. No residual recorded. | none | PARTIAL | re-read the paper (no supplement) |

## Summary

**Counts (45 models).**

| Status | Tier 1 (22) | Tier 2 (23) | Total |
|---|---|---|---|
| COMPLETE | 13 | 9 | 22 |
| PARTIAL | 4 | 8 | 12 |
| NONE RECORDED | 0 | 2 | 2 |
| NOT A POPULATION MODEL | 2 | 1 | 3 |
| NO CARD | 3 | 3 | 6 |

**Papers to re-read first.** These are the PARTIAL and NONE RECORDED models, in this order: Tier 1 models with a supplement in the archive first, then the rest of Tier 1, then Tier 2.

1. Briki 2026 (42283826), ESM1. The variability of the Table S3 model the library runs. *Tier 1, supplement in archive.*
2. Xue 2017 (27763679), sup0001 and sup0002. The scale of every variability term. *Tier 1, supplement in archive.*
3. Smit 2020 (32785707). Obtain Tables S1-S3, then record the residual. *Tier 1, supplement not in archive.*
4. Stoschus 2025 (40569218). Obtain Appendix S1, then record the residual scale. *Tier 1, supplement not in archive.*
5. Pollak 2000 (10872646). The residual values. The paper prints none (re-read 2026-12-09). Done another way: re-estimated in NONMEM from the authors' data and recorded on the card (PR #1257, merged). *Tier 1, no supplement.*
6. Franzese 2022 (34687548), sup0001. The full Table S2 and the residual. *Tier 2, supplement in archive.*
7. Taylor 2023 (37503924), sup0002.pptx. IIV and residual. *Tier 2, supplement in archive.*
8. Ibarra 2023 (35998099), sup0001.docx. The scale of the IIV on clearance and V1, carded as "%" with no scale. *Tier 2, supplement in archive.*
9. Trang 2021 (34097490). The scales of Table S1's IIV and residual. Supplemental File 1 was read and does not state them, so the FDA review of NDA 209776 (no card yet) is the likelier source. *Tier 2, supplement in archive.*
10. Lammers 2017 (28229374). The caffeine rows. *Tier 2, no supplement.*
11. Desai 2016 (27381396). The scale. *Tier 2, no supplement.*
12. Rhee 2017 (28279893). The residual scale. *Tier 2, no supplement.*
13. Diezi 2023 (36537292). Text against table, and the residual's units. *Tier 2, no supplement.*
14. Duffull 1997 (9025772). Whether the Table 2 CVs are omegas. *Tier 2, no supplement.*
15. Peng 1995 (8541105). The scale of the variance-covariance matrix, and the residual. *Tier 2, no supplement.*

**Cards to write.** None of these sources is in the archive, so each must be filed before its card can be written.
- Tier 1: Conil 2011 (21143502; carded in PR #1258, open), Fanta 2007 (17662086), Friberg 2012 (22430956).
- Tier 2: Barreto 2023 (37882514) with its supplement; the FDA review of NDA 209776; Boak 2014 (24514086); Lee 2002 (12100222). Kong 2025 and Trang 2021 were carded on 2026-12-09 (PR #1246).

**Not determined here.**
- Whether a supplement exists at the publisher where the archive holds none.
- What three supplement files hold, since none has a card or was read: `PMID_35998099_sup0001.docx`, `PMID_37503924_sup0002.pptx`, and the variability part of `PMID_42283826_ESM1.docx`.
- The label files behind theophylline and posaconazole (in `papers/labels/`, not the archive).

**Gideon Koren.** No source listed here has him as an author. PubMed's author lists were checked for the eight uncarded sources and for the seven cards whose citations abbreviate the authors (42168702, 34687548, 38771029, 41085604, 36537292, 35998099, 37503924). The other cards' author lists were checked as written. Pollak 2000 has Shafer as a co-author.
