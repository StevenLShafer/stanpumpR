# Variability terms of the therapeutically monitored drugs' source models: an inventory

This is a triage list, dated 2026-12-09. It covers the library models of the drugs that are therapeutically monitored. For each model it records how much of its source's variability the digest card (`papers/digests/`) already holds, and whether the source's supplements are in the private paper archive (`stanpumpRPapers` on Google Drive). It serves Steven L. Shafer's standing rule of 2026-12-09 (`papers/digests/README.md`, the "Record the variability..." rule and the template's `### Variability` block). Under that rule, a card captures each population PK source's variability exactly as printed, with its scale:

- the inter-individual variability (IIV), with any covariance or correlation;
- the inter-occasion variability (IOV);
- the residual error model.

The scale means a variance (omega squared), a standard deviation (omega) or a %CV. A card writes "not reported" only after the supplement and control stream have been read.

*Updated 2026-12-13* for the cards written since: PRs #1241 and #1243 (variability recorded on eighteen cards, among them warfarin, gentamicin, phenobarbital, ceftazidime, isavuconazole and fluorouracilBriki), #1246, #1258 (tobramycin) and #1262 (lithium, caffeine in neonates, cyclosporine, voriconazole, cefepime, linezolid, the meropenem FDA review, both methotrexates and amiodarone). Every row of `papers/pending-work.csv` raised for these papers is done, and every model now has a card. Where a status is still PARTIAL or NONE RECORDED, the paper and its supplements have been read and do not print what is missing. The six drugs added after the inventory (`reread-list.md`) have their own table below.

*Updated 2026-12-14.* Bamgboye 2026's supplement was read from the copy Shafer supplied; it does not settle topiramate's off-diagonal terms. Lidocaine was corrected: the library has used Schnider 1996's parameter set C since 2026-10-28, and set C's between-patient variability is on the card, so lidocaine is PARTIAL, not NONE RECORDED.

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

- only the authors (the paper and its supplements have been read, and they do not print what is missing).

In the tables, "Card" gives the card's stem, and "Supplements in archive" lists the archive files found beside the main PDF.

## Tier 1

| Drug | Model source (author year, PMID) | Card | Variability recorded in card | Supplements in archive | Status | Next step |
|---|---|---|---|---|---|---|
| vancomycin | Thomson 2009, 19299472 | PMID_19299472 | IIV %CV on CL, V1, V2 and Q; combined residual (additive mg/L plus proportional %). No correlation or shrinkage printed. | none (main PDF only) | COMPLETE | none needed |
| gentamicin | Smit 2020, 32785707 | PMID_32785707 | IIV %CV on CL 36.3 and V1 32.4, computed as sqrt(exp(omega^2) - 1); their covariance in an OMEGA BLOCK (a correlation of about 0.67, derived); combined residual, proportional SD 0.306 and additive SD 0.253 mg/L; eta and epsilon shrinkage. The supplement adds nothing on variability. | Tables S1-S3, Figures S1-S8 (read for PR #1243) | COMPLETE | none needed. The additive term is read as an SD from its printed unit, mg/L |
| tobramycin | Conil 2011, 21143502 | PMID_21143502 (PR #1258) | Table 2, all as variances: IIV on CL 0.095 (CV about 31%) and V1 0.045 (about 21%); Q's fixed at 0; V2's fixed, its value not printed and read as 0. Proportional residual, sigma^2 0.055 (SD 23.5%). No covariance, IOV or shrinkage reported | none (no supplement) | COMPLETE | none needed. V2's fixed variance is read as 0, which the paper does not print |
| amikacin | Tod 1998, 9559795 | PMID_9559795 | IIV %CV (log-normal) on CL, V1, Vt and CLD; covariance tested and not retained; power residual model with its exponent and variance | none | COMPLETE | none needed |
| tacrolimus | Woillard 2011, 21284698 | PMID_21284698 | IIV on Ktr, CL/F, Q/F, Vc/F and Vp/F; IOV on Ktr, CL/F and Vc/F; proportional plus additive residual | none | COMPLETE | none needed |
| mycophenolate | van Hest 2005, 16176120 | PMID_16176120 | IIV on ka, V1, V2 and CL; IOV on ka, V1 and CL; additive residual on log data (SD) | none | COMPLETE | none needed |
| cyclosporine | Fanta 2007, 17662086 | PMID_17662086 (PR #1262) | Exponential IIV as CV on CL 0.17, V2, Q3, V3, Q4, V4, Ka and F, with V2, Q4 and V4 sharing one eta; IOV tested and not kept. Residual on log concentrations: intravenous 0.089 proportional plus 1.5 µg/L additive (SD), oral 0.2 proportional, with IIV on the residual (intravenous 0.43, oral 0.53) and an assay covariate of 2.6 on it. No shrinkage reported | none | COMPLETE | none needed. The signs within the shared eta are not printed |
| everolimus | FDA Clinical Pharmacology review, NDA 22-334 (no PMID) | NJ_fda-nda22334_022334_022334s000-ClinPharmR | IIV %CV on V1, V2, CL and Q (ka fixed at 0), sponsor's and reviewer's estimates; V2-CL correlation; residual variances by data type | none (review PDF only) | COMPLETE | none needed |
| sirolimus | Dansirikul 2006, 16995863 | PMID_16995863 | BSV log-variances on CL, Q, Vc, Vp and ka (WinBUGS); covariances near zero; proportional residual SD | none | COMPLETE | none needed |
| busulfan | McCune 2014, 24218510 | PMID_24218510 plus cards for sup0001-sup0005 | BSV and BOV on CL, V1, Q and V2 (and BSV on the weight term); correlations (Table S5); additive plus proportional residual with BSV on the residual; shrinkage | sup0001-sup0005 | COMPLETE | none needed. The main card's stale note that S2-S7 were missing was removed on 2026-12-09 (PR #1241) |
| fluorouracilBriki | Briki 2026, 42283826 | PMID_42283826 | Both models, each labelled: the main model of Table 3, and the alternative of supplement Table S3, which the library runs. Table S3: IIV %CV on Vmax 26, CL 31 and V1 75, computed as sqrt(exp(omega^2) - 1); residual proportional 23.8% (SID1 and SID2) and 21.7% (SID3), plus 0.0405 mg/L additive SD (SID3). The ESM1 control stream shows that the residual terms are SDs. Table S3's shrinkage is not reported. | PMID_42283826_ESM1.docx | COMPLETE | none needed. Table S3 prints its proportional terms without a unit; they are read as SDs x 100, as the main model's are |
| fluorouracilTan | Tan 2026, 42168702 | PMID_42168702 | omega squared on Vmax (IIV on Vmax only) with shrinkage; proportional residual | none (an ESM exists at the publisher) | COMPLETE | none needed |
| voriconazole | Friberg 2012, 22430956 | PMID_22430956 (PR #1262) | Exponential IIV as SD (omega) on Km, Vmax,1 (sharing Km's eta in adolescents and adults), CL, V2, V3, Q and ka (the young only), and on F1 on the logit scale with a Box-Cox shape; correlations named in the text (Km-Vmax,1, V3-Q, Km-Q, CL-Vmax,1); residual additive on log concentrations by study, with an eta on it in the young; eta and epsilon shrinkage. No IOV reported | none (the journal lists no supplement) | COMPLETE | none needed. The full correlation matrix is not printed |
| posaconazole | Derived from the NOXAFIL label; van Iersel 2018 (29712663) is carded beside it | PMID_29712663 (van Iersel, not the library's source) | The label has none. The van Iersel card records IIV, IOV, a ka-D1 correlation and a log residual for the tablet. | PMID_29712663_sup0001.pdf (figures only) | NOT A POPULATION MODEL | no omega to capture (label-derived model; van Iersel's variability is already carded if it is ever used as a prior) |
| warfarin | Xue 2017, 27763679 (erratum 28597521) | PMID_27763679 | BSV on the S and R clearances and F; BOV on V_S and F; PD variability on C50, Hill and T2PCA; residuals for S, R and the INR; the full model of Table S4. Both supplements were read (PR #1241): no source says whether a number is omega or omega^2, or gives sigma^2, so the card records every scale as not stated. | sup0001.docx, sup0002.docx, erratum PDF | PARTIAL | the scale is in no published source: only the NONMEM control stream (not in the archive) or the authors |
| phenytoin | Odani 1996, 8924916 | PMID_8924916 | omega (%) on Vmax, Km and V; proportional residual (page images of the scanned paper were read) | none | COMPLETE | none needed |
| carbamazepine | Graves 1998, 9545146 | PMID_9545146 | IIV %CV on CL/F and V/F; additive residual SD | none | COMPLETE | none needed |
| valproate | Teixeira-da-Silva 2022, 35456645 | PMID_35456645 | IIV %CV on CL/F (V fixed) with shrinkage; RUV %CV with shrinkage. The authors' own bootstrap value differs, and the card records that. | none | COMPLETE | none needed |
| phenobarbital | Stoschus 2025, 40569218 | PMID_40569218 | IIV as SD (omega) on V 0.71 and CL 0.4, the CVs by sqrt(exp(omega^2) - 1) (Appendix S1, Equation 1); IOV on CL 0.36; proportional residual SD 0.082 (Monolix). The appendix's mrgsolve script enters these SDs as variances, so the paper's own simulations may have used smaller variabilities. | Appendix S1 (read for PR #1243) | COMPLETE | none needed |
| digoxin | Yukawa 2001, 11707062 | PMID_11707062 | IIV %CV on CL and Q (V1 and V2 not estimable); residual %CV | none | COMPLETE | none needed |
| digoxinIV | Cheng 1997, 9165563 | PMID_9165563 | Group two-compartment fits (n = 6 each) and regressions on creatinine clearance | none | NOT A POPULATION MODEL | no omega to capture (group means and regressions, no mixed-effects fit) |
| amiodarone | Pollak 2000, 10872646 | PMID_10872646 | IIV %CV on the parent's V2/F, CL1/F and CL2/F and the metabolite's V1, V2, CL1 and CL2. The residual model is named (combined for the parent, proportional for the metabolite), but the paper prints no values for it. | none | COMPLETE | none printed: the paper was re-read on 2026-12-09 and prints no residual value. Re-estimated in NONMEM from the authors' own data, with the typical values fixed at Table II, and recorded on the card (PR #1257, merged 2026-12-10). The values are the re-estimate's, not the paper's. Shafer chose the fit that matches the paper (76 patients, the paper's error model: 19.4% proportional plus 0.173 mg/L additive for the parent, 21.9% for the metabolite), recorded on the card (PR #1262, merged). Summary in `amiodarone.md` |

## Tier 2

| Drug | Model source (author year, PMID) | Card | Variability recorded in card | Supplements in archive | Status | Next step |
|---|---|---|---|---|---|---|
| piperacillin (drawn for Zosyn) | Kong 2025, 39722108 | PMID_39722108 (2026-12-09, PR #1246) | IIV %CV (from omega, exponential) on V1, CL_PIP, CL_TAZ, V2 and Q2, with V1, V2 and Q2 sharing one eta between the two drugs; diagonal OMEGA, no IOV; proportional plus additive residual for each kind of sample (total, unbound, tazobactam); shrinkage. ESM3's NONMEM listing reproduces every value. No standard errors: the covariance step aborted, so the only precision is the paper's SIR intervals. | ESM1-ESM4 (ESM3 the control stream and listing) | COMPLETE | none needed |
| meropenem | FDA Clinical Pharmacology review, NDA 209776, checked against Trang 2021 (34097490) | NJ_fda-nda209776_209776_209776Orig1s000ClinPharmR (PR #1262); PMID_34097490 (PR #1246) | The review's Table 4.2-2 is the library's model: IIV %CV (log-normal) on CL 44.8, Vc 44.3 and Vp 11.6, none on CLd; combined residual, plasma 0.0388 proportional and 0.0213 additive, urine 0.210 and 0.0575. Trang's Table S1 prints the same numbers. Neither source says whether the residual terms are variances or SDs, how the %CV was computed, or whether the clearance IIV is on total clearance or on the maximal renal clearance. No covariance, IOV or shrinkage. | Supplemental File 1 (Trang) | PARTIAL | the scales are in neither source: only the sponsor's control stream |
| cefepime | Barreto 2023, 37882514 | PMID_37882514 (PR #1262) | Log-normal IIV as SD (omega) on CL1 0.24 (CV 23.9%) and V1 0.41 (CV 43.2%), none on Q or V2; combined residual (Monolix), constant part 0.97 and proportional part 0.27. No covariance, IOV or shrinkage reported | Tables S1-S2 (read with the paper for PR #1262) | PARTIAL | the residual's form (Monolix's combined1 or combined2) and the constant part's unit are not printed: only the authors |
| ceftazidime | Franzese 2022, 34687548 | PMID_34687548 plus PMID_34687548_sup0001 | Supplementary Table S2 and its control stream (PR #1241): exponential IIV as variances (omega^2) on CL 0.154, Vc 0.108, Q 0.203 and Vp 0.0236, diagonal; combined residual coded as SDs, phase I 0.172 proportional plus 125 ng/mL, phase II/III 0.374 plus 2560 ng/mL; shrinkage. No IOV. Avibactam's block is recorded too. | sup0001.pdf, erratum PDF | COMPLETE | none needed |
| cefazolin | Komatsu 2024, 38771029 | PMID_38771029 | IIV %CV on CL, Vc, Q, Vp and Bmax (Kd fixed); proportional residuals for unbound and total drug | none | COMPLETE | none needed |
| linezolid | Boak 2014, 24514086 | PMID_24514086 (PR #1262) | Log-normal IIV as SD (the table's "apparent CV") on Tlag 0.600, absorption half-life 0.147, total CL 0.489 and V 0.036; residual 0.309 mg/L additive plus 0.225 proportional, both SDs. No covariance, IOV or shrinkage reported | none (the paper cites no supplement) | COMPLETE | none needed. How the eta on total clearance enters the renal-plus-nonrenal equation is not stated |
| isavuconazole | Desai 2016, 27381396 | PMID_27381396 | Settled on the page images (PR #1241): IIV as percentages of exponential etas on CL (healthy subjects 31.30, patients 62.44), Vp, RA, Q and GAM1; residual W 44.94, an additive SD on log concentrations. No correlation, IOV or shrinkage reported | none | COMPLETE | none needed. The formula, 100 x omega, is inferred from the printed standard errors |
| fluconazole | Vuong 2026, 41085604 | PMID_41085604 | IIV as %CV and omega squared on CL (off and on CRRT) and Vc; CL-Vc covariance; proportional residual | PMID_41085604_ESM1.pdf (control stream) | COMPLETE | none needed |
| ganciclovir | Caldés 2009, 19738014 | PMID_19738014 | omega squared on CL, V1, ka and F; additive plus proportional residual with IIV on the residual; IOV not significant; shrinkage | none | COMPLETE | none needed |
| lamotrigine | Milosheska 2016, 27096250 | PMID_27096250 | Base model (the one the library uses): IIV on ka, CL/F and V/F, and proportional residual. The final model is recorded too. | none | COMPLETE | none needed |
| levetiracetam | Rhee 2017, 28279893 (clearance only; V and the renal split from the label) | PMID_28279893 | IIV %CV on CL/F 19.9 and V/F 60.8 (formula not stated); a CL/F-V/F term of 0.0758, labelled a correlation, which may be a covariance; additive residual on log concentrations, SD 0.395 (about 40% proportional). Appendix A holds no variability. | Appendix A (mmc1.docx, read 2026-12-09) | PARTIAL | the CV formula and the CL/F-V/F term: only the authors' control stream |
| ethosuximide | Diezi 2023, 36537292 | PMID_36537292 | BSV on CL/F, Vc/F and ka (syrup and granules). The text and the table are one set of variances read by two formulas, now reconciled (omega^2 derived). Proportional plus additive residual, whose scale and additive unit are not printed. Appendix S1 holds only figures. | Appendix S1 (read 2026-12-09) | PARTIAL | the residual's scale and unit: only the authors' control stream |
| clozapine | Li 2012, 22820910 | PMID_22820910 | IIV on CL/F and V/F for clozapine and on CLM and VM for norclozapine; combined residual for each moiety | none | COMPLETE | none needed |
| theophylline | B. Braun label, NDA 019826 | none (label in `papers/labels/`) | none | not applicable | NOT A POPULATION MODEL | no omega to capture (label-derived model) |
| caffeine (adult) | Lammers 2017, 28229374 (disposition and F) with Csajka 2005, 15752380 (oral ka) | PMID_28229374; PMID_15752380 | The Lammers card now has caffeine's rows (PR #1241): IIV on CL 34.6% and IOV on CL 17.5% (formula not stated); residual additive on log concentrations, 0.13, of unstated scale; eta and epsilon shrinkage below 20%. The Csajka card covers the borrowed ka. | none for either | PARTIAL | the residual's scale and the CV formula: only the control stream (not in the archive) |
| caffeineNeonatal | Lee 2002, 12100222 | PMID_12100222 (PR #1262) | P-Pharm: random effects on CL 17.5% and V 20.3% (CV, after weight), their form not stated; one residual sigma, 0.277, "for all parameters", with no error model stated. No covariance, IOV or shrinkage reported | none | PARTIAL | the random effects' form and the error model are not in the paper: only the authors |
| heparin | Jia 2015, 25638272 | PMID_25638272 | omega squared on CL, V1 and Q (V2 fixed at 0); proportional sigma squared | none | COMPLETE | none needed (the model plots anti-IIa activity, not what the aPTT measures; see `reread-list.md`) |
| enoxaparin | Berges 2007, 17509040 | PMID_17509040 | IIV on CL and the central and peripheral volumes (ka and Q fixed); proportional residual %CV | none | COMPLETE | none needed |
| methotrexateIbarra | Ibarra 2023, 35998099 | PMID_35998099 | Supplement Table S3 (final model): IIV as SD (omega) on CL 0.25 and V1 0.77, exactly Table 2's 25.4% and 90.0% as log-normal CVs; IOV tested and folded into the IIV; exponential residual 0.751, an SD on the log scale by Monolix's convention (PR #1262). | PMID_35998099_sup0001.docx (read for PR #1262) | COMPLETE | none needed. The residual's scale is Monolix's convention, not stated in the paper |
| methotrexatePediatric | Taylor 2023, 37503924 | PMID_37503924; Taylor 2020 (32558929), the MTXPK.org model it started from, carded in PR #1262 | Taylor 2023 prints the forms only (exponential IIV, a proportional residual); no value is in the paper or in either supplement. Taylor 2020 prints IIV on CL 0.08, V2 0.12, Q3 0.13 and V3 0.10 (V1 and Q2 fixed at 0) without a scale, and no residual value. | sup0001.pdf and sup0002.pptx (both read); Taylor 2020's s001 and s002 (read for PR #1262) | NONE RECORDED | no published values: only the authors or MTXPK.org |
| carboplatinDuffull | Duffull 1997, 9025772 | PMID_9025772 | Table 2 CVs printed beside geometric means, which may not be the omegas; error terms ERR1 (proportional) and ERR2 (mg/L) | none | PARTIAL | re-read the paper (no supplement) |
| carboplatinPediatric | Duong 2019, 30261554 | PMID_30261554 | IIV %CV on CL and VC with their covariance; proportional residual for each study | none | COMPLETE | none needed |
| carboplatinPeng | Peng 1995, 8541105 | PMID_8541105 | A two-stage prior: means and a variance-covariance matrix of unstated scale. No residual recorded. | none | PARTIAL | re-read the paper (no supplement) |

## Added after the inventory

These six were added from the assay survey's list of measured drugs (`hospital-drug-assays.md`; their assay classes are in `reread-list.md`). They are not tiered.

| Drug | Model source (author year, PMID) | Card | Variability recorded in card | Supplements in archive | Status | Next step |
|---|---|---|---|---|---|---|
| lithiumCarbonate | Findling 2010, 20531219 | PMID_20531219 (PR #1262) | Exponential BSV in % on CL 42.2, T1/2abs 32.2 and Tlag 82.6, how computed from omega not stated; the BSV of Vc, Vp and CLic were estimated and not printed; residual 38.6% proportional plus 0.1 mEq/L additive SD (fixed). No covariance or shrinkage; a single dose, so no IOV | none | PARTIAL | the unprinted BSVs and the % formula: only the authors |
| acetaminophen | Morse 2022, 35366213 | PMID_35366213 plus PMID_35366213_ESM1 | Exponential PPV as 100 x sqrt(omega^2) on CL 17.3, Q2, V1, V2, F, T1/2abs and Tlag, and on the residual SD; proportional and additive residual SDs; correlations of the CL, V1, Q2 and V2 effects (Supplementary Table S2) (PR #1241) | ESM1 | COMPLETE | none needed. Hospital levels are mostly drawn after an overdose, which this model was not built for |
| lacosamide | Yu 2026, 41776608 | PMID_41776608 | Exponential IIV on CL/F only, omega 0.041; proportional sigma 0.066; neither stated to be a variance or an SD. The authors' own simulation (Supplementary Fig S3) implies omega is a variance, about 20% CV, read from a figure. Eta and epsilon shrinkage | Supplementary Material 1 (no control stream) | PARTIAL | only the authors' control stream |
| topiramate | Bamgboye 2026, 41987705 | PMID_41987705 | Exponential IIV %CV, by sqrt(exp(omega^2) - 1), on CL 33.5, V1 18.1 and V2 19.3; three off-diagonal terms labelled Correlation, of unstated scale (read as covariances, one exceeds 1); proportional residual 12.8% (0.02 read as the variance); shrinkage. The supplement prints no omega matrix. Its covariate search falls 30.3 in the objective function from a diagonal omega to "IIV on CL, V1 and V2", which leans toward covariances, but it does not say the second matrix is a full block | the supplement (Tables S1-S3, Figure S1), read 2026-12-14 from the copy Shafer supplied | PARTIAL | only the authors' control stream |
| gabapentin | Tran 2017, 29018999 | PMID_29018999 | Table 4 on the page images: exponential IIV as omega^2 on CL 0.139, V 0.115, ka 0.241 and ALAG1 0.302; CL-V covariance 0.111 (a correlation of 0.88, derived); additive residual on log concentrations, 0.0240, of unstated scale; shrinkage. The appendix code also has an eta on ID50 that Table 4 does not report | none | PARTIAL | the residual's scale and the ID50 eta: only the authors' control stream |
| lidocaine | Schnider 1996, 8623997 (parameter set C, the library's since 2026-10-28) | PMID_8623997 | Log-normal IIV %CV on V1 53.4, V2 33.0, Cl1 24.5 and Cl2 35.4, estimated with the structure fixed at the naive pooled values; CV formula not stated. A proportional residual was assumed and never estimated as a variance: the paper's residual is its cross-validation error (MDACV 14%). The authors' 1995 drafts say the same | none (no supplement) | PARTIAL | none: the patients' concentrations were not among the authors' working files on Shafer's Google Drive (searched 2026-12-14), so the residual cannot be estimated from the data |

## Summary

**Counts (45 models).**

| Status | Tier 1 (22) | Tier 2 (23) | Total | On 2026-12-09 |
|---|---|---|---|---|
| COMPLETE | 19 | 13 | 32 | 22 |
| PARTIAL | 1 | 8 | 9 | 12 |
| NONE RECORDED | 0 | 1 | 1 | 2 |
| NOT A POPULATION MODEL | 2 | 1 | 3 | 3 |
| NO CARD | 0 | 0 | 0 | 6 |

The six drugs added after the inventory: 1 COMPLETE, 5 PARTIAL.

**What is still missing.** Every paper this inventory listed to re-read, obtain or card has now been read. What the PARTIAL and NONE RECORDED models lack is not printed in the papers or the supplements that were read, so it could come only from the authors or their control streams. In the order of the earlier list:

1. Xue 2017 (27763679), warfarin. Whether each term is omega or omega^2, and sigma^2. *Tier 1.*
2. The FDA review of NDA 209776 and Trang 2021 (34097490), meropenem. The residual's scale, the %CV formula, and which clearance carries the IIV. *Tier 2.*
3. Taylor 2023 (37503924) and Taylor 2020 (32558929), methotrexatePediatric. Any value at all. *Tier 2.*
4. Lammers 2017 (28229374), caffeine. The residual's scale and the CV formula. *Tier 2.*
5. Rhee 2017 (28279893), levetiracetam. The CV formula, and whether the CL/F-V/F term is a correlation or a covariance. *Tier 2.*
6. Diezi 2023 (36537292), ethosuximide. The residual's scale and its additive unit. *Tier 2.*
7. Barreto 2023 (37882514), cefepime. The residual's form and its constant part's unit. *Tier 2.*
8. Lee 2002 (12100222), caffeineNeonatal. The random effects' form and the error model. *Tier 2.*
9. Duffull 1997 (9025772) and Peng 1995 (8541105), carboplatin. Unchanged since 2026-12-09. *Tier 2.*

Of the six drugs added after the inventory, none has a paper still worth obtaining. Bamgboye 2026's supplement (41987705), read on 2026-12-14, does not settle topiramate's three off-diagonal terms. Lithium, lacosamide, topiramate and gabapentin lack only what their authors did not print. Lidocaine's residual was never estimated as a variance. The authors' 1995 working files on Shafer's Google Drive (the manuscript drafts, the table drafts and a cross-validation workbook) give the same CVs and no residual, and the patients' concentrations were not among them.

**Cards to write.** None. Every source listed here has a card.

**Not determined here.**
- Whether a supplement exists at the publisher where the archive holds none.
- The label files behind theophylline and posaconazole (in `papers/labels/`, not the archive).

**Gideon Koren.** No source listed here has him as an author. PubMed's author lists were checked for the eight uncarded sources and for the seven cards whose citations abbreviate the authors (42168702, 34687548, 38771029, 41085604, 36537292, 35998099, 37503924). The other cards' author lists were checked as written. Pollak 2000 has Shafer as a co-author. On 2026-12-13 PubMed's author lists were checked for every source carded since, and for the six drugs added after the inventory: 20531219, 32558929, 35366213, 41776608, 41987705, 29018999, 8623997, 12100222, 17662086, 22430956, 37882514, 24514086 and 21143502. None has him as an author; Barreto 2023's collective author, the BLOOM Study Group, was not expanded. The FDA review of NDA 209776 has no PubMed record. Schnider 1996 has Shafer as a co-author.
