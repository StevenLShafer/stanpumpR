# The estimator is current; the priors are not

*A review of the 2015-2026 literature on Bayesian therapeutic drug monitoring and model-informed precision dosing, set against stanpumpR's Bayesian update (`R/bayesian.R`), written 2026-12-08 at Steven L. Shafer's request. The research notes behind it, with every citation's PMID or DOI as checked in PubMed, are in `docs/bayesian-tdm-review/`. They were read from PubMed abstracts and PubMed Central full texts, not from the paper archive. Each notes file lists the full texts it read. The recommendations are evidence for Shafer to weigh; step 1 has since been acted on, as the next paragraph says, and the others have not.*

*Update, 2026-12-09.* Shafer moved the defaults to the library's medians, 35% between-patient and 23% within-patient variability (`R/constants.R`), and the help page's residual paragraph was rewritten. That is step 1 below. At the new defaults the standard deviations on the log scale are 0.340 and 0.227, so a level weighs about 2.2 times the prior, not about 24 times. For Thomson's vancomycin model the prior now weighs about 1.4 times the model's own on clearance and about 0.45 on volume. Where this review gives a number for "the defaults" without saying otherwise, it is the defaults it assessed on 2026-12-08, 25% and 5%. The mapbayr agreement was measured at 25% and 5%, the settings its test uses, and holds there.*

*Amiodarone, the same day.* Shafer moved amiodarone into the drugs that need TDM (Tier 1 of the inventory). Pollak 2000 prints no residual error. At Shafer's request the variability was re-estimated in NONMEM from the authors' own data, with every typical value fixed at the paper's (card `PMID_10872646`, PR #1257). Shafer chose the fit that matches the paper (2026-12-11; recorded on the card in PR #1262): the paper's 76 patients and its own error model. Its CL1/F log-domain SD is 0.31, as published (0.312). Its residual is 19.4% proportional plus 0.173 mg/L additive, which the update's log-normal residual matches only at one level (`bayesian-tdm-review/amiodarone.md`).

*Update, 2026-12-13.* At Shafer's request the between-patient slider was split into one for clearance and one for volume (`input$bayesPKVariability`, kept for links, and `input$bayesVolumeVariability`), each 35% by default, so the two factors no longer share one prior. Both stay at 35% (Shafer, 2026-12-13: "Keep 35% for both"), although the published models examined have medians of 33% on clearance and 37% on volume; the help page says both. The CL-V correlation of published models is still not used.

stanpumpR's Bayesian update matches the state of the art in its estimator and falls behind it in what the estimator is given and what it reports. The engine minimizes the MAP objective with a log-normal prior and a log residual. That is the Vozeh objective BAYES.C used, and essentially every MIPD tool still runs it. stanpumpR reproduces mapbayr 0.10.2 to about seven significant figures (at 25% and 5%, the settings the test uses). The field has moved on in four places:
- **The prior.** Current tools use each drug's published between-subject variances, with the clearance-volume covariance, and its fitted residual model.
- **What is estimated.** They estimate whichever random effects the drug's model and data can identify.
- **Model choice.** They increasingly average over candidate models, weighted by the measured levels.
- **Output.** They are beginning to report uncertainty.

stanpumpR instead applies one shared prior and one residual to about 450 models. When this review was written they were a 25% CV and a 5% proportional residual, which gave every level about 24 times the weight of the prior, whatever the drug; since 2026-12-09 they are 35% and 23%, and a level weighs about 2.2 times the prior. The help page then said the 5% was what population modeling "typically comes down to". That figure fits a good assay's error. It is smaller than the fitted residuals of published TDM models, which also absorb timing, dosing and model error: for example, 19.9% proportional plus 2.4 mg/L for one vancomycin model.

Estimating clearance and volume is right for vancomycin, the aminoglycosides, intravenous AUC-targeted oncology drugs and intraoperative intravenous PK. It does not match practice for two drugs:
- **Warfarin.** Every Bayesian INR tool found estimates a clearance and a sensitivity (EC50), and warfarin is the five-minute tour's Bayesian showcase.
- **Phenytoin.** Bayesian practice since 1981 estimates Km as well as Vmax.

In priority order, the evidence supports:
1. rewording the residual text and setting the defaults as a deliberate prior weight (done 2026-12-09);
2. letting each model declare the parameters it updates, warfarin first and phenytoin second;
3. giving the classic TDM drugs their published priors, with the slider as a flattening factor;
4. then showing uncertainty, broadening verification, and handling combined error, BLQ results and changes over time.

The stakes are bounded but real. The randomized evidence for MIPD shows better exposure-target attainment, not lower mortality, and target attainment depends on exactly these choices.

## The estimator matches the field to seven significant figures

**MAP estimation is still the field's engine.** A 2022 review calls MAP "the most frequently used Bayesian methodology for TDM", developed 50 years ago and "still dominantly used" ([Lee 2022, PMID 35215240](https://doi.org/10.3390/ph15020127)). All 18 tools in one scoping review are Bayesian ([Del Valle-Moreno 2023, PMID 37514045](https://doi.org/10.3390/pharmaceutics15071859)), as are 14 of 15 antimicrobial programs in a survey ([Jager 2022, PMID 35429656](https://doi.org/10.1016/j.cmi.2022.03.041)).

The open engines all minimize the same objective that stanpumpR does, with fixed population parameters, Ω and Σ:
- mapbayr uses L-BFGS-B ([Le Louedec 2021, PMID 34342170](https://doi.org/10.1002/psp4.12689));
- posologyr uses L-BFGS-B with random restarts ([Leven 2022, PMID 35214174](https://doi.org/10.3390/pharmaceutics14020442));
- Tucuxi uses Polak-Ribière conjugate gradients ([Ravix 2025, PMID 40674641](https://doi.org/10.1002/psp4.70077));
- InsightRX's PKPDmap uses BFGS ([PKPDmap source](https://raw.githubusercontent.com/InsightRX/PKPDmap/master/R/get_map_estimates.R)).

stanpumpR's objective is the special case with a diagonal two-eta Ω, equal variances and a log-additive residual. No other tool documents a Levenberg-Marquardt search. It is the natural choice here, because with a log residual the objective is exactly a sum of squares.

Fixing lag times and zero-order inputs also keeps stanpumpR out of the one place mapbayr disagreed with NONMEM. Its discordances concentrated where lag time or zero-order duration was estimated, because those parameters make the objective discontinuous ([Le Louedec 2021](https://doi.org/10.1002/psp4.12689)).

The test suite pins stanpumpR to mapbayr's 0.6111885 and 0.7970002, at 25% and 5% (`tests/testthat/test-bayesian.R`). That is a Δη of order 1e-7, against the 0.001 that mapbayr's authors call "excellent". The two agree this closely for a structural reason: mapbayr's `select_eta` (since 0.9.0) can estimate only the clearance and volume etas, which reproduces stanpumpR's design ([mapbayr NEWS](https://raw.githubusercontent.com/FelicienLL/mapbayr/main/NEWS.md)).

**Estimating two parameters is the historical standard, and still the core of vancomycin practice, but it is no longer how tools choose what to estimate.** The lineage includes:
- Sheiner's demonstration that one digoxin level improved forecast precision by 40% and two by 67% ([Sheiner 1979, PMID 466923](https://doi.org/10.1002/cpt1979263294));
- Vozeh's Bayesian phenytoin method ([Vozeh 1981, PMID 7277205](https://doi.org/10.1007/BF01068078));
- Maitre and Stanski's alfentanil forecasting, where one level at 80 minutes cut the prediction error from 24.3% to 13.8% ([Maitre & Stanski 1988, PMID 3142308](https://doi.org/10.1097/00000542-198811000-00004)).

Abbottbase and SeBA-GEN estimated clearance and volume because those were the random effects of their one-compartment models ([Duffull 1997, PMID 9131944](https://doi.org/10.1046/j.1365-2125.1997.05341.x); [Kirkpatrick 1999, PMID 10383541](https://pubmed.ncbi.nlm.nih.gov/10383541/)). Current tools estimate whatever random effects the published model defines, with its own variances and residual structure ([Berezowska 2025, PMID 39568428](https://pubmed.ncbi.nlm.nih.gov/39568428/)).

No current tool was found that, by default, estimates only clearance and volume under one user-set CV for every drug. The nearest precedents all start from the model's own Ω:
- Abbottbase's per-parameter CVs, set by the vendor for each drug ([Lee 2022](https://doi.org/10.3390/ph15020127));
- mapbayr's `lambda`, PKPDmap's `weight_prior` and InsightRX Nova's "flattened priors", all of which scale the model's own Ω rather than replacing it ([Hughes & Keizer 2021, PMID 34270885](https://doi.org/10.1002/psp4.12684)).

**The guidelines ask for little that stanpumpR lacks, and are silent on the rest.** The 2020 vancomycin guideline has these parts ([Rybak 2020 executive summary, PMID 32659787](https://pubmed.ncbi.nlm.nih.gov/32659787/)):
- It endorses Bayesian software whose prior is "based on richly sampled vancomycin data".
- It accepts one or two levels with at least one trough, and prefers two (A-II).
- It accepts a trough alone only conditionally (B-II).
- It credits Bayesian estimation with not needing steady state.

The Japanese guideline prefers two points and advises clinicians to assume a ±20% error in Bayesian AUC and to aim at 500 ([Matsumoto 2022, PMID 35335866](https://pubmed.ncbi.nlm.nih.gov/35335866/)). The ICU position paper asks for "a suitable population PK model matching the target population" as the prior ([Abdul-Aziz 2020, PMID 32383061](https://pubmed.ncbi.nlm.nih.gov/32383061/)).

None of these documents specifies how many parameters to estimate, the Ω, the residual model, the handling of results below the limit of quantification (BLQ), or how to display uncertainty. stanpumpR meets their requirements in part:
- Its population-based model selector serves the "matching" requirement where a drug has candidate models.
- It updates before steady state.
- It treats one level and two levels with the same apparent confidence, which the guidelines do not.

The field's own statements of the state of the art go further: fit-for-purpose validation for each drug, the model's own variance terms as the prior, and increasingly a quantified uncertainty ([Wicha 2021, PMID 33565627](https://pubmed.ncbi.nlm.nih.gov/33565627/); [Minichmayr 2024, PMID 39159868](https://pubmed.ncbi.nlm.nih.gov/39159868/); [Berezowska 2025](https://pubmed.ncbi.nlm.nih.gov/39568428/)).

**The proven payoff of MIPD is exposure, not survival.** A meta-analysis of 10 RCTs of individualized antimicrobial dosing reported ([Sanz-Codina 2023, PMID 36965694](https://pubmed.ncbi.nlm.nih.gov/36965694/)):
- target attainment RR 1.41;
- treatment failure RR 0.70;
- nephrotoxicity RR 0.55;
- mortality RR 0.86, not significant.

The largest ICU trial, DOLPHIN, was neutral even on target attainment ([Ewoldt 2022, PMID 36350354](https://pubmed.ncbi.nlm.nih.gov/36350354/)). The positive trials each used a drug-specific model in dedicated software:
- pediatric vancomycin: AUC in range in 71.8% against 53.9% ([De Cock 2026, PMID 41974145](https://pubmed.ncbi.nlm.nih.gov/41974145/));
- tacrolimus ([Størset 2015, PMID 25886918](https://pubmed.ncbi.nlm.nih.gov/25886918/); [Kuypers 2026, PMID 41074581](https://pubmed.ncbi.nlm.nih.gov/41074581/));
- warfarin with NextDose ([Xue 2024, PMID 38439157](https://doi.org/10.1002/cpt.3207)).

The measurable stake is therefore forecast accuracy, and that is what the prior, the residual and the parameterization control. The regulatory literature places dosing-recommendation software in medical-device territory ([Angehrn 2020, PMID 32625083](https://pubmed.ncbi.nlm.nih.gov/32625083/)). That is consistent with stanpumpR's own statement that it is an advisory simulator not reviewed or cleared by any regulator.

| Component | stanpumpR | Current open engines and surveyed tools | Where stanpumpR stands |
|---|---|---|---|
| Estimator | MAP, Levenberg-Marquardt within 20x | MAP by quasi-Newton or conjugate gradient; nonparametric multiple-model in BestDose | Matches |
| Objective | Σ η²/ω² + Σ (log residual)²/σ² | Same form, with the full Ω and the fitted Σ | Matches in form |
| Numerical verification | One two-compartment vancomycin case against mapbayr | 35 models × 4,000 subjects against NONMEM POSTHOC (mapbayr, posologyr, Tucuxi) | Right kind of test, narrow scope |
| Parameters estimated | Clearance and volume factors (Vmax for Michaelis-Menten drugs) | The published model's random effects; a subset by choice in mapbayr | Right for vancomycin, aminoglycosides and IV AUC drugs; not for warfarin, phenytoin or tacrolimus |
| Prior variance | One user CV, diagonal, for both (25% when written; 35% since 2026-12-09) | The published Ω with covariances; prior weight adjustable | Behind |
| Residual | Log, one user CV (5% when written; 23% since 2026-12-09) | The model's fitted Σ: proportional, additive or combined | A choice with a trade-off |
| BLQ results | Not handled | M3 likelihood (mapbayr, PKPDmap) | Behind |
| Inter-occasion variability and drift | One constant factor; all levels weighted equally | IOV in 5 of 10 benchmarked tools; sequential MAP evaluated | Behind for long courses |
| Model choice | One model, chosen by source population before any level | Automated selection; averaging weighted by the levels | Partly matches |
| Output | Point estimate and curve | Probability of target attainment in 5 of 10 tools; percentiles; Hessian, SIR or MCMC in open tools | Behind |

Survey counts are from [Kantasiripitak 2020, PMID 32457619](https://doi.org/10.3389/fphar.2020.00620); verification frameworks from [Le Louedec 2021](https://doi.org/10.1002/psp4.12689), [Leven 2022](https://doi.org/10.3390/pharmaceutics14020442) and [Ravix 2025](https://doi.org/10.1002/psp4.70077).

## One shared CV and one residual fix the prior's weight for every drug

**Only the ratio ω/σ moves the estimate.** The help page says so correctly, and Hughes and Keizer write the commercial objective the same way: multiplying the prior term by w is the same as rescaling Ω ([Hughes & Keizer 2021](https://doi.org/10.1002/psp4.12684)). At the defaults this review assessed, 25% and 5%, the standard deviations on the log scale were 0.246 and 0.050, a ratio of 4.9, so each level weighed about 24 times the prior. At the defaults of 2026-12-09, 35% and 23%, they are 0.340 and 0.227, a ratio of 1.5, so each level weighs about 2.2 times the prior. Published models carry their own ratios, which differ by drug.

Roberts' vancomycin model, as used for ICU MAP, has ω(CL) 0.389 and ω(V) 0.374 with a residual of 19.9% proportional plus 2.4 mg/L additive ([Guo 2020, PMID 32830297](https://doi.org/10.1007/s11095-020-02908-7)). For that model alone, ignoring the additive term, the defaults of 2026-12-08 amounted to multiplying the prior term by about 0.16. That is a flattened prior. The defaults of 2026-12-09 amount to about 1.7.

stanpumpR's own vancomycin is Thomson's model (`R/drugs_vancomycin.R`). It has between-subject variability of 27% on clearance and 15% on V1, and a residual of 15% proportional plus 1.6 mg/L additive ([Thomson 2009, PMID 19299472](https://doi.org/10.1093/jac/dkp085), as recorded in the project's digest card). Leaving out the additive term, which would only deepen the flattening at low concentrations, the defaults of 2026-12-08 weighted the prior at about 0.13 of Thomson's on clearance and about 0.04 on volume. The calculation is (σ/ω)² at the defaults divided by (σ/ω)² in the model: 0.0413/0.309 and 0.0413/1.0. At the defaults of 2026-12-09, (σ/ω)² is 0.446, so the prior weighs about 1.4 times Thomson's on clearance and about 0.45 on volume. The volume figure is only approximate, because stanpumpR's volume factor also moves V2 and Q, whose variabilities in Thomson's model are 130% and 49%.

**For that model the old defaults' flattening was stronger than the best evidence supports, and much stronger on volume. Elsewhere it lands wherever each model's own ratio puts it.** Hughes and Keizer studied 4,679 adults, with three models that include Thomson's ([Hughes & Keizer 2021](https://doi.org/10.1002/psp4.12684)):
- Next-level RMSE was lowest at prior weights of 0.3-0.6.
- A weight of 1/8 beat conventional MAP in 42-55% of individual decisions.
- A weight of 0.02 gave "markedly higher RMSE", from occasional large errors.
- A per-decision rule using the last residual and the cumulative bias cut RMSE by 5-18%. A machine-learning classifier cut it by 11-22%.

On clearance, the old defaults' 0.13 was Hughes and Keizer's 1/8. That weight beat conventional MAP in about half of individual decisions, but it is below the 0.3-0.6 at which average error was lowest. On volume, 0.04 was closer to the 0.02 that did markedly worse. At the defaults of 2026-12-09, volume's 0.45 is inside the 0.3-0.6, and clearance's 1.4 is a little stronger than the model's own prior, a weight Hughes and Keizer did not test. They flattened every parameter together, so these comparisons are indirect.

By contrast, in sunitinib and pazopanib "flattening priors rarely improved or worsened the predictions". The exception was one model with a 30-40% proportional residual, which flattening rescued ([Le Louedec 2026, PMID 41801644](https://doi.org/10.1007/s40262-026-01628-2)).

The pattern is consistent. Flattening helps misspecified models and atypical patients, is roughly neutral for good models, and does best when chosen per decision. One fixed weight for 450 drugs is none of these.

The project's own record adds a striking detail. STANPUMP's BAYES.C entered ω 0.26 and σ 0.05 but used them unsquared, so they acted as standard deviations of about 0.51 and 0.22 (`R/constants.R`). That is a ratio of about 2.3, close to Roberts' 2. The defaults of 2026-11-13 to 2026-12-08, which implemented what the old comments intended, gave a level about 4.7 times more weight relative to the prior than STANPUMP actually did. The defaults of 2026-12-09, a ratio of 1.5, give it about 0.42 times as much. Shafer chose both; this review was evidence for him to weigh, not a correction.

**The old 5% default described a good assay. It did not describe a fitted population residual.** Taylor's tutorial says the residual should reflect the assay's validation. It notes that assay variability is typically less than 15% at most concentrations and less than 20% at the lowest measurable ones, and that above about 30% the observations carry little weight ([Taylor 2023, PMID 37771190](https://doi.org/10.1002/psp4.13056)). Those are upper bounds, so a 5% assay is consistent with them.

A model's fitted residual is larger than its assay error because it also absorbs dosing-record error, sampling-time error and model misspecification. Timing uncertainty of only ±5 minutes biased the estimated proportional residual by 75.5% for meropenem ([Alihodzic 2020, PMID 32194411](https://doi.org/10.3389/fphar.2020.00172)). This is why Roberts' vancomycin residual is 19.9% plus an additive term, and why the help page's sentence that the residual "in population modelling typically comes down to about 5%" did not match the fitted values in the literature. The sentence was removed on 2026-12-09.

The other side is real. The IATDMCT pharmacometrics group estimated AUC from three sparse samples on rich-data profiles. Shrinking the residual from its published value to 1% cut the RMSE of the individual AUC by 30-40%; for tacrolimus it fell from 28.5% to 16.3% ([Berrah 2026, PMID 41358610](https://doi.org/10.1097/FTD.0000000000001413)). A small residual therefore helps to reconstruct exposure over the sampled interval when the records are exact.

What has not been shown is that it helps to forecast a later occasion from imperfectly timed levels. There, a 5% residual makes each level nearly binding, so one mistimed sample moves the estimate strongly. The help page already advises raising the residual "when the sample times are uncertain"; that advice is the right instinct. The choice between the two uses is Shafer's. The text should say which use the default serves.

**One CV for clearance and volume discards what the models know about each.** In simulations across 15 neonatal vancomycin models, the between-subject variability in clearance predicted the number of patients outside the target (R² = 0.88). The residual variability did not ([El Hassani 2026, PMID 41746756](https://doi.org/10.1080/17512433.2026.2639035)). So the width of the clearance prior is the property that most changes decisions.

Volume behaves differently from clearance:
- From sparse cefepime TDM, MAP clearance stayed within ±20% bias in every sampling scenario, while central volume missed in most ([König 2025, PMID 40353524](https://doi.org/10.1002/phar.70029)).
- In ICU vancomycin the clearance eta drifted over the stay while the volume eta stayed stable ([Guo 2020](https://doi.org/10.1007/s11095-020-02908-7)).

A shared CV gives volume the same latitude as clearance whatever the model's own ω(V) is, and drops the clearance-volume covariance. No 2015-2026 study compared a full Ω against a diagonal one or a single user CV within one dataset. The expected benefit of published priors is therefore well reasoned but not measured.

A practical obstacle sits in the code: none of the 449 drug model functions returns its published ω or residual as data, and about 51 mention variability only in header comments. Per-drug priors would start with data entry.

**Proportional-only error and no BLQ handling distort the levels near the assay limit.** A log residual gives a concentration near the limit of quantification a tiny absolute error. Published models carry an additive term to stop such levels from dominating. With a 5% CV, a low aminoglycoside trough becomes nearly binding.

A reported "<LLOQ" cannot enter a log residual at all. Dropping it loses the information that the concentration is low, and imputing a value biases the estimate. Beal found that treating such observations as censored has "some overall statistical advantage" and that replacing them with 0 "should not be used" ([Beal 2001, PMID 11768292](https://doi.org/10.1023/a:1012299115260)). The censored (M3) likelihood gave the best bias and precision in population estimation ([Wijk 2025, PMID 40067154](https://doi.org/10.1002/psp4.70015)). It is built into mapbayr since 0.9.0 and into PKPDmap ([PKPDmap source](https://raw.githubusercontent.com/InsightRX/PKPDmap/master/R/get_map_estimates.R)).

BLQ results are not rare in TDM: in cystic fibrosis, 32 of 70 tobramycin courses were not evaluable by log-linear regression "due to detection limits or timing issues" ([Tong 2025, PMID 39791873](https://doi.org/10.1128/aac.01040-24)). The simplest combined model in the tools is HMCtdm's assay-based σ = CV·C + SD ([Lee 2022](https://doi.org/10.3390/ph15020127)). No MIPD-specific evaluation of M3 in individual forecasting was found.

## Two factors suit vancomycin and misread warfarin and phenytoin

**For intravenous drugs with AUC targets, clearance plus volume is what practice estimates.** SeBA-GEN "returns estimates of the values of gentamicin CL and Vd" ([Kirkpatrick 1999](https://pubmed.ncbi.nlm.nih.gov/10383541/)). Trough-only vancomycin estimation with a rich-data prior gave AUCs 97% of the truth ([Neely 2014, PMID 24165176](https://doi.org/10.1128/AAC.01653-13)). Even so, a single sample 2-6.5 hours after the dose beats a trough, and a second sample cut imprecision from about 23% to about 18% ([Uster & Wicha 2022, PMID 35259285](https://doi.org/10.1002/psp4.12782)). Five commercial programs given a trough alone had biases of 5.1-21.2% ([Turner 2018, PMID 30362592](https://doi.org/10.1002/phar.2191)).

Several other settings reduce to the same parameters:
- **Continuous infusion.** At steady state a level identifies clearance alone, and stanpumpR's update reduces to that correctly. This is 5-FU practice ([Gamelin 2008, PMID 18445839](https://pubmed.ncbi.nlm.nih.gov/18445839/)).
- **Carboplatin.** MAP from one sample gave a median AUC bias of 3% and a precision of 6% ([Peng 1995, PMID 8541105](https://pubmed.ncbi.nlm.nih.gov/8541105/)).
- **Busulfan.** MAP's simulated true target attainment was 91-93% against 63-66% for noncompartmental analysis. The gap came from the infusion-phase shape and time-dependent clearance ([Hughes 2024, PMID 38520573](https://doi.org/10.1007/s10928-024-09915-w)).
- **Intraoperative intravenous drugs.** Maitre and Stanski's design is the benchmark, and stanpumpR's volume factor carries the intercompartmental clearances with it, keeping the distribution rate constants. That is a sensible reduction for multicompartment models.

What modern anesthesia individualizes in real time is the BIS response, not the PK ([De Smet 2008, PMID 18806028](https://pubmed.ncbi.nlm.nih.gov/18806028/)). stanpumpR does not claim to do that.

With troughs only, volume stays near its prior and clearance carries the update. That is benign for AUC but not for aminoglycoside peaks.

**Oral drugs monitored at steady state support clearance over F, and little else.** With one sample per patient, carbamazepine clearance estimates were "highly correlated" with volume ([Carlsson 2005, PMID 15978311](https://pubmed.ncbi.nlm.nih.gov/15978311/)). Because stanpumpR fixes absorption and F, any difference in F is absorbed into the clearance factor. That is acceptable for continuing the same product and wrong for switching route or formulation.

Tacrolimus and mycophenolate are in the library (`R/drugs_tacrolimus.R`, an Erlang-absorption two-compartment model in apparent parameters; `R/drugs_mycophenolate.R`, lagged first-order absorption). Here practice differs most in kind:
- IATDMCT proposes tacrolimus AUC as "the best TDM option early after transplantation" ([Brunet 2019, PMID 31045868](https://pubmed.ncbi.nlm.nih.gov/31045868/)).
- The French IMPAKT models are specific to the period after transplantation. Their MAP from samples at 0, 1 and 3 hours gave AUC bias of −4.0% to −2.5% and RMSE of 5.5-9.2% ([Marquet 2021, PMID 33230714](https://pubmed.ncbi.nlm.nih.gov/33230714/)).
- A systematic review found that most studies support trough samples plus samples more than 2 hours after the dose ([Tejashree 2026, PMID 42170752](https://pubmed.ncbi.nlm.nih.gov/42170752/)).

Those samples inform absorption parameters that carry individual variability. With absorption fixed, stanpumpR pushes absorption-phase misfit into clearance and volume. From troughs it estimates only apparent clearance.

**Warfarin is the largest mismatch, and it is the drug the tour teaches with.** Every Bayesian INR tool found estimates a rate parameter and a sensitivity parameter:
- Hamberg's decision tool estimates k10 and EC50, and agrees with NONMEM POSTHOC dose estimates to within 5.0% ([Hamberg 2015, PMID 25889768](https://pubmed.ncbi.nlm.nih.gov/25889768/)).
- Wright and Duffull's TCIWorks design "will provide stable estimates of warfarin clearance and EC50" ([Wright & Duffull 2011, PMID 21301936](https://pubmed.ncbi.nlm.nih.gov/21301936/)).
- Sasaki's algorithm estimates S-warfarin clearance and EC50 ([Sasaki 2009, PMID 19663670](https://pubmed.ncbi.nlm.nih.gov/19663670/)).

The rationale is pharmacogenetic: VKORC1 acts on sensitivity, and CYP2C9 acts on clearance ([Hamberg 2007, PMID 17301738](https://pubmed.ncbi.nlm.nih.gov/17301738/)).

stanpumpR's warfarin is Xue 2017's model ([Xue 2017, PMID 27763679](https://pubmed.ncbi.nlm.nih.gov/27763679/)), which is also the model behind the NextDose RCT. Its update holds the INR link fixed. It attributes every INR discrepancy to clearance, plus a volume that INR data cannot identify. The scenario `warfarin-bayesian-inr` is step 7 of the five-minute tour.

The consequence is a reasoned inference, not a measured result. The steady-state INR depends on the dose relative to the product of clearance and EC50. A clearance-only fit can therefore reproduce a steady-state INR in a VKORC1-sensitive patient and still misforecast how fast the INR responds to a dose change, because the fitted clearance also changes the S-warfarin half-life. The response to a dose change is exactly what a dosing tool is used for.

Precision also needs data: TCIWorks needed three or more INRs (RMSE below 0.53 against 0.96) ([Wright & Duffull 2013, PMID 23329393](https://pubmed.ncbi.nlm.nih.gov/23329393/)). No Bayesian literature was found for fluindione or acenocoumarol.

**For phenytoin, Bayesian practice has estimated Km as well as Vmax since Vozeh.** Vozeh's Bayesian method treated the other single-level methods as "theoretically suboptimal special cases" ([Vozeh 1981](https://doi.org/10.1007/BF01068078)). In Chan's comparison of single-level methods in 66 patients, the worst performer was the non-Bayesian "fixed Km" method, which solves algebraically for Vmax with no prior: bias 20.1% and RMSE 88.0% of dose. Fixed-Vmax and Bayesian feedback both performed at about 21-22% ([Chan 1997, PMID 9292403](https://pubmed.ncbi.nlm.nih.gov/9292403/)).

stanpumpR is not that method, since it has a prior. Two facts bring it close, which is an inference:
- At steady state the volume factor does not move the concentration, so one level is fitted by Vmax alone with Km fixed.
- At a prior weight of 1/24 per level, the MAP lands near the algebraic fixed-Km answer.

No 2015-2026 study compared Bayesian estimation of Vmax alone against Vmax and Km together.

Vmax and Km are separated by a second level at another dose rate, or by a non-steady-state level ([Godley 1987, PMID 3691009](https://pubmed.ncbi.nlm.nih.gov/3691009/); [Okamoto 2022, PMID 35879140](https://pubmed.ncbi.nlm.nih.gov/35879140/)). Low Vmax and low Km tend to occur together ([Taylor 1983, PMID 6883953](https://pubmed.ncbi.nlm.nih.gov/6883953/)), which argues for a correlated prior. Separately, hypoalbuminemia lowers total phenytoin while unbound Vmax and Km stay the same ([Boucher 1987, PMID 3677565](https://pubmed.ncbi.nlm.nih.gov/3677565/); [Tobler 2016, PMID 26746902](https://pubmed.ncbi.nlm.nih.gov/26746902/)). A clearance factor fitted to total concentrations reads that as faster elimination.

## A constant point estimate ignores drift and hides risk

**Old levels hurt forecasts when clearance drifts.** stanpumpR fits one constant factor to the whole record, weighting every level equally. In 408 ICU vancomycin patients, data older than one day made standard MAP forecasts worse ([Guo 2020](https://doi.org/10.1007/s11095-020-02908-7)). Mean median prediction errors were:

| Method | How it treats past data | Mean median prediction error |
|---|---|---|
| Standard MAP | All levels weighted equally | −7.7% |
| Weighted MAP | Each older day's likelihood down-weighted | −6.7% |
| Adaptive MAP | Each posterior becomes the next prior | −4.5%, also most precise |

Down-weighting the likelihood helped little because the prior stayed unchanged.

For inter-occasion variability, the most precise of five approaches was to include IOV when estimating and to exclude it when forecasting. Precision across approaches ranged from a 97.5th-percentile error of 61% to 528% ([Abrantes 2019, PMID 30767254](https://doi.org/10.1111/bcp.13901)). IOV can be large:
- rifampicin: IOV 25.8% against IIV 25.4% ([Keutzer & Simonsson 2020, PMID 32536870](https://doi.org/10.3389/fphar.2020.00794));
- tacrolimus clearance after pediatric liver transplant: IOV 124% on the second postoperative day ([Jung 2026, PMID 42846006](https://doi.org/10.3389/fphar.2026.1896778)).

Within one anesthetic, none of this matters. Over weeks of warfarin, months of antiseizure drugs, a busulfan course or the first weeks after transplant, it does.

The event engine already switches PK sets at given times (physiology events, busulfan's course steps). Occasion-specific factors under a random-walk prior would therefore need new estimator dimensions, not a new engine. That is an inference from the code, not a tested design.

**A MAP curve is neither the most probable outcome nor a measure of risk.** Maier and colleagues state that MAP-based forecasting "does neither necessarily predict the most probable outcome nor does it quantify the risks", because any nonlinear quantity of interest evaluated at the MAP is not that quantity's mode ([Maier 2020, PMID 31905420](https://doi.org/10.1002/psp4.12492)). Tools report uncertainty in several ways:
- probability of target attainment, in five of ten benchmarked tools ([Kantasiripitak 2020](https://doi.org/10.3389/fphar.2020.00620));
- prior and posterior percentiles, in Tucuxi ([Ravix 2025](https://doi.org/10.1002/psp4.70077));
- a Hessian-based covariance with delta-method intervals, in mapbayr, which its changelog labels experimental and unvalidated ([mapbayr NEWS, CRAN](https://cran.r-project.org/web/packages/mapbayr/news/news.html));
- SIR and MCMC posteriors, in posologyr, whose dose proposals agreed with Monolix in 97% of simulated cases ([Leven 2022](https://doi.org/10.3390/pharmaceutics14020442)).

The reviews recommend re-simulation and display of the share of the posterior within, above and below the target ([Berezowska 2025](https://pubmed.ncbi.nlm.nih.gov/39568428/)). Choosing doses on the posterior's tails rather than its mode cut both grade 0 and grade 4 neutropenia in simulation ([Maier 2021, PMID 33470053](https://doi.org/10.1002/psp4.12588)). No trial has tested uncertainty-aware dosing against MAP dosing on patient outcomes.

**The cheap route has a known failure, and two dimensions make the exact route affordable.** Levenberg-Marquardt ends with J'J, so a Laplace approximation on the log factors is almost free and cannot give negative values. But Maier found the normal approximation at the MAP badly underestimated the risk of grade 4 neutropenia and had the largest error of all methods tested ([Maier 2020](https://doi.org/10.1002/psp4.12492)).

With a single level, clearance and volume are not separately identifiable, so the posterior is a ridge that the prior shapes. That is exactly where an ellipse misleads. With only two parameters, a grid of a few hundred points, or SIR with the Laplace fit as the proposal, gives a faithful posterior. This would cost one forward simulation per point:
- **Closed-form drugs:** feasible within the 30-second budget.
- **Michaelis-Menten drugs, at seconds per solve:** not feasible. Laplace, clearly labeled, is the honest limit there.

The posterior would also let the tool show:
- the probability of being within the band;
- the difference between one level and two, which the guidelines care about;
- optimal sampling times, given that a trough was the best single sample in only 32% of critically ill children ([Downes 2025, PMID 39846757](https://doi.org/10.1097/FTD.0000000000001293)).

One caution decides the order of work: an interval is only as honest as its ω and σ. With the old 5% residual and 25% prior, any band would have been too narrow for most drugs. The medians of 2026-12-09 are closer, but they are still generic.

**Model averaging is the best-supported extension, but the library mostly lacks the candidates it needs.** stanpumpR's selector picks one model by source population before any level is seen, much as DoseMeRx, ID-ODS, InsightRX Nova and PrecisePK select automatically ([Kantasiripitak 2020](https://doi.org/10.3389/fphar.2020.00620)). Published models differ enormously, and MAP does not erase the difference:
- Among 31 vancomycin models, a priori bias ranged from −122.7% to 68% ([Broeker 2019, PMID 30872102](https://doi.org/10.1016/j.cmi.2019.02.029)).
- Only 4 of 12 were clinically acceptable even with Bayesian forecasting ([Cunio 2021, PMID 32673799](https://doi.org/10.1016/j.cmi.2020.07.005)).

Letting the levels weight the candidates is consistently as good as or better than the best single model:
- In 180 vancomycin patients, single models had 28-62% imprecision and −16% to +25% inaccuracy, against 29-30% and −5% to 0% for selection and averaging ([Uster 2021, PMID 32996120](https://doi.org/10.1002/cpt.2065)).
- Averaging was systematically best for infliximab ([Kantasiripitak 2022, PMID 35706358](https://doi.org/10.1002/psp4.12813)).
- For kinase inhibitors, averaging "should be preferred to using a single model" ([Le Louedec 2026](https://doi.org/10.1007/s40262-026-01628-2)).

Averaging fits the rule that the program, not the physician, chooses the model. But it needs several validated candidates per drug, and the library's TDM drugs mostly have one.

## Nine changes, ranked by evidence and cost

The ranking weighs three things: how directly the literature contradicts current behavior, how many patients or teaching scenarios the gap touches, and what the change costs in an engine that is otherwise sound. Steps 1 to 3 change what the estimator is told. Step 4 changes what it reports. The rest broaden it.

| Rank | Change | What it addresses | Main evidence | Cost |
|---|---|---|---|---|
| 1 | Rewrite the residual paragraph of `inst/app-help/models/bayesian.md`; choose the defaults as an explicit prior weight and say which use they serve (reconstructing exposure, or forecasting). Done 2026-12-09 | A statement the fitted residuals in the literature do not bear out; an unstated flattened prior | Guo 2020; Taylor 2023; Alihodzic 2020; Berrah 2026; Hughes & Keizer 2021 | Trivial for the text; the default is Shafer's decision |
| 2 | Let a model declare the factors it updates (a `select_eta` equivalent): warfarin and the other vitamin K antagonists get clearance plus EC50, with no volume; phenytoin gets Vmax plus Km where two levels allow | Wrong parameterization for the tour's showcase drug and for the classic Michaelis-Menten drug | Hamberg 2015; Wright & Duffull 2011; Sasaki 2009; Vozeh 1981; Chan 1997 | Moderate: a factor on the INR link's sensitivity; a Km factor in the Michaelis-Menten engine |
| 3 | Add the published ω (with the CL-V covariance) and the residual model to the classic TDM drugs; make the PK-variability slider a multiplier on that ω | One generic prior applied to every drug | Berezowska 2025; El Hassani 2026; König 2025; Hughes & Keizer 2021 | Data entry from the sources for about 15-20 drugs; keep the generic prior, labeled as generic, for the rest. A first part is built, 2026-12-31: the page a drug link opens in TDMEngineR starts its sliders from the drug's rows of `inst/extdata/pkVariability.csv`, and says which values are the drug's own (`docs/tdm-engine-r.md`, *The drug link*). The covariance is not used, the sliders are still CVs and not multipliers, and stanpumpR's own panel keeps the generic prior |
| 4 | Report uncertainty: a Laplace band labeled approximate everywhere; a grid or SIR posterior and the probability of being within the band for closed-form drugs | A point estimate that hides one-level against two-level confidence and tail risk | Maier 2020, 2021; Kantasiripitak 2020; Matsumoto 2022 | Moderate; only after steps 1 and 3 make ω and σ honest |
| 5 | Extend the numerical verification to the Michaelis-Menten, oral (lag, transit) and INR paths against mapbayr with `select_eta` | Verification of one model only | Le Louedec 2021; Leven 2022; Ravix 2025 | Low: more test cases |
| 6 | Weight levels by time: a window or sequential (adaptive) MAP for long records, or occasion-specific factors | One constant factor over weeks | Guo 2020; Abrantes 2019; Keutzer 2020; Jung 2026 | Moderate to high |
| 7 | Combined additive-proportional error and an M3 term for results below the limit of quantification | Over-weighted low troughs; BLQ results unusable | Beal 2001; Wijk 2025; Tong 2025; Lee 2022 | Moderate: the objective is no longer a pure log sum of squares |
| 8 | Model averaging, weighted by the levels, for drugs with more than one validated model | A wrong prior model not corrected by sparse levels | Uster 2021; Heus 2022; Kantasiripitak 2022; Le Louedec 2026; van Os 2025 | Needs candidate models added first |
| 9 | Advice on sampling times, and a risk-based Suggest Dosing | Troughs that cannot separate clearance from volume | Downes 2025; Bayard & Neely 2017; Leven 2022 | Follows from step 4 |

The full references for the table are cited in the sections above, apart from Bayard and Neely ([Bayard & Neely 2017, PMID 27909942](https://doi.org/10.1007/s10928-016-9498-5)) and van Os ([van Os 2025, PMID 40734640](https://doi.org/10.1002/psp4.70084)).

**Step 1 came first because it was nearly free and touched every update.** It was done on 2026-12-09: the residual paragraph was rewritten and the defaults moved to the library's medians, 35% and 23%. What it asked for was:
- The help text should keep its correct point that the residual includes timing and model error.
- It should drop or qualify the claim that population models arrive at about 5%.
- It should say plainly that the defaults weight each level about 24 times the prior. For Thomson's vancomycin model that is a prior weight of about 0.13 on clearance and 0.04 on volume, which is more flattening than the vancomycin evidence finds best.

Whether to keep 5% was a choice between two goals. A small residual helps reconstruct exposure over the sampled interval (Berrah 2026). A larger one makes forecasts robust to mistimed levels (Alihodzic 2020; Hughes & Keizer 2021). Shafer chose the medians of the published models.

**Step 2 ranks above the per-drug priors** because no prior can repair a parameterization the data do not support. Warfarin is also the scenario every new user is shown.

**Step 4 waits for steps 1 and 3**, because an interval built on a 5% residual is a confident wrong answer.

**Leave alone:** the Levenberg-Marquardt search, the 20-fold bounds, the log-normal prior, and fixing absorption and lag by default. Fixing lag is what keeps the objective smooth.

**Do not adopt:**
- XGBoost AUC estimators. They are trained for each drug, regimen and sampling design ([Woillard 2021, PMID 33253425](https://doi.org/10.1002/cpt.2123)), which does not fit a general simulator.
- Particle filters. Their advantage of constant cost on streaming data does not apply to a tool that re-solves the whole dose table.

## Conclusion

The gap between stanpumpR and current practice is not computational. It is a shortage of data about each drug. The engine is finished and verified. What it lacks is what each of its 449 models does not yet carry: the published ω and σ, and the parameters that drug's measurements can identify. The one fact with the widest reach was that the 5:1 ratio of the defaults this review assessed quietly made stanpumpR a flattened-prior tool: a level weighed about 4.7 times as much, relative to the prior, as it did in STANPUMP's accidental arithmetic. Thomson's vancomycin is the one model where the setting can be checked against evidence. There its weight on clearance was the 1/8 that Hughes and Keizer found better than conventional MAP in about half of decisions, but below the weight at which average error was lowest, and its weight on volume was lower still. The defaults of 2026-12-09 take the ratio to 1.5, which for Thomson's model weights the prior at about 1.4 of the model's own on clearance and 0.45 on volume. For other drugs the weight still lands wherever each model's own variances happen to put it, untested.

The library's breadth is also its main difficulty here. The field has moved toward validating each drug for its intended use, and most tools support a handful of drugs well. stanpumpR applies one well-verified estimator to about 450 models, of which one has been checked numerically and none for forecasting accuracy. The honest claim today is that the update is a correctly implemented MAP with generic priors, best used for teaching and for drugs whose models resemble vancomycin's. Steps 1 to 3 would let it make a stronger claim for the drugs where TDM is actually practiced.
