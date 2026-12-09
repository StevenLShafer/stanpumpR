# Bayesian TDM / MIPD software tools: their algorithms, uncertainty reporting, model handling and validation (2015-2026)

Scope note. The papers below were found and checked through PubMed. Each PMID and DOI comes from PubMed's own record, and each paper is linked by its DOI. None of the cited papers has Gideon Koren as an author; the author lists were checked in the PubMed records.

Where a claim comes from a tool's source code or documentation, the URL is given, and I fetched it on 2026-12-08. Code from GPL or AGPL packages is described here and never copied; only argument names and short phrases are quoted.

"stanpumpR" means the implementation described in the assignment and in `AGENTS.md` (*Bayesian updating*):
- what is estimated: the MAP of two factors, a clearance multiplier and a volume multiplier on the library's covariate model;
- prior: independent log-normal etas with ONE user CV (default 25% when these notes were written on 2026-12-08; 35% since 2026-12-09) shared by clearance and volume;
- residual: log (proportional) with a user CV (default 5% then; 23% since 2026-12-09);
- objective: sum(eta^2)/omega^2 + sum(log residual^2)/sigma^2;
- search: Levenberg-Marquardt;
- output: a point estimate only;
- validation: checked against mapbayr 0.10.2 on a two-compartment vancomycin model.

Everything said about stanpumpR in the Inferences sections is my reasoning, not a claim of any paper.

## 1. What each tool's Bayesian engine estimates, and by what algorithm

### Takeaway
Almost every current MIPD tool estimates the individual's random effects (etas) by MAP Bayesian estimation, i.e., parametric empirical Bayes. The prior is the published population model.

The exceptions:
- **Nonparametric engines.** BestDose and its predecessor USC*PACK use NPEM/NPAG support points with MAP, multiple-model (MM), interacting-MM (IMM) or hybrid-MM (HMM) posteriors.
- **Full-posterior research packages.** posologyr runs MCMC and SIR, and HMCtdm runs Hamiltonian Monte Carlo in Stan/Torsten.

The R packages (mapbayr, posologyr, PKPDmap) and Tucuxi document their objective function and optimiser openly. The commercial tools (DoseMeRx, InsightRX Nova, MwPharm++, PrecisePK, RxStudio/ID-ODS, Kinetidex) do not. What is known about them comes from benchmark reviews and vendor surveys, not from published algorithms.

### Cited Findings

**Surveys**
- **Del Valle-Moreno 2023 (scoping review, full text read).** All 18 MIPD tools analysed "employ Bayesian statistical methods".
  - Labelled nonparametric: BestDose.
  - Labelled parametric: DoseMeRx, MwPharm, RxStudio and TCIWorks.
  - Labelled simply "Bayesian": InsightRX Nova, Kinetidex, NextDose, PrecisePK, TDMx, Tucuxi and others.
  - AutoKinetics, CAPCIL and PKS also offer linear and nonlinear regression.
  - Successions: RxStudio is the new version of ID-ODS, and CAPCIL of SIMKIN.
  - Kinetidex is from Thomson Reuters (a merger of Simkin and Micromedex) and was created in 2001.
  - MwPharm is Johannes H. Proost's program (University of Groningen; company Mediware), created in 1987.
  - PKS is Abbott Laboratories' program.
  - PrecisePK (Healthware Inc.) succeeds T.D.M.S.
  - Source: [Del Valle-Moreno 2023, Pharmaceutics 15:1859, PMID 37514045](https://doi.org/10.3390/pharmaceutics15071859)
- **Kantasiripitak 2020 (benchmark of 10 tools, full text read).**
  - Company tools: DoseMeRx, InsightRX Nova, MwPharm++ and PrecisePK.
  - Non-company tools: AutoKinetics, BestDose, ID-ODS, NextDose, TDMx and Tucuxi.
  - Source languages: AutoKinetics Asp.net/vb.net; BestDose Fortran and R; DoseMeRx Perl, R and Python; ID-ODS Ionic and R; InsightRX Nova R and JavaScript; MwPharm++ C#; NextDose JavaScript, PHP, MySQL and NM-TRAN; PrecisePK C++ and PHP; TDMx R/C++; Tucuxi C++.
  - InsightRX Nova "has partnered up with BestDose to incorporate BestDose's non-parametric optimization algorithms and its models".
  - Source: [Kantasiripitak 2020, Front Pharmacol 11:620, PMID 32457619](https://doi.org/10.3389/fphar.2020.00620)

**mapbayr** (R package, built on mrgsolve)
- MAP-BE with Θ, Ω (full variance-covariance) and Σ fixed. The OFV is minimised over η by L-BFGS-B (optimx), and the ODEs are solved by LSODA, equivalent to NONMEM's ADVAN13. [Le Louedec 2021, CPT Pharmacometrics Syst Pharmacol 10:1208, PMID 34342170](https://doi.org/10.1002/psp4.12689) (full text read)
- Later releases, from the package's NEWS ([NEWS.md](https://raw.githubusercontent.com/FelicienLL/mapbayr/main/NEWS.md)):
  - 0.8.0: optimisation by `stats::optim()` L-BFGS-B or `minqa::newuoa()`, replacing `optimx`.
  - 0.9.0: `select_eta`, to estimate only chosen etas (the "ETAs not of interest, e.g. in case of inter-occasion variability or non-identifiability" are held at zero), and `lambda`, which scales the weight of the priors.

**posologyr** (R package, built on rxode2)
- MAP (`poso_estim_map`), with starting values drawn from N(0,Ω) to avoid local minima.
- MCMC (`poso_estim_mcmc`): Metropolis-Hastings adapted from saemix.
- SIR (`poso_estim_sir`): proposals from N(0,Ω) weighted by the likelihood.
- No dependence on NONMEM or Monolix.
- Sources: [Leven 2022, Pharmaceutics 14:442, PMID 35214174](https://doi.org/10.3390/pharmaceutics14020442) (full text read); function list at [posologyr reference](https://levenc.github.io/posologyr/reference/index.html).

**Tucuxi** (C++, open source)
- Closed-form solutions for linear models; other models by fourth-order Runge-Kutta.
- A posteriori predictions "rely on the Bayesian maximum a posteriori probability (MAP) method, using the Polak-Ribière variant" of the conjugate gradient.
- Models are defined in "drug files" structured "somewhat similar to that of a NONMEM run file".
- Source: [Ravix 2025, CPT Pharmacometrics Syst Pharmacol, PMID 40674641](https://doi.org/10.1002/psp4.70077) (full text read)

**PKPDmap** (InsightRX's open-source R package, MIT)
- `get_map_estimates()` takes:
  - `omega` as "the lower triangle of the covariance matrix of random effects";
  - `weight_prior` (default 1);
  - `type = c("map", "pls", "ls")`;
  - `error` with additive and/or proportional parts;
  - `ltbs` (log-transform both sides);
  - `iov_bins` (passed to PKPDsim);
  - `censoring` (<LLOQ or >ULOQ);
  - `optimizer = "optim"` with `method = "BFGS"` (finite-difference gradients).
- It returns a variance-covariance matrix from a FOCE Jacobian or a numerical Hessian.
- Source: [PKPDmap R/get_map_estimates.R](https://raw.githubusercontent.com/InsightRX/PKPDmap/master/R/get_map_estimates.R)

**BestDose** (nonparametric)
- Four posterior methods are implemented: MAP, MM, IMM and HMM.
  - IMM fitted past concentrations best, and MM was least precise for that.
  - MM best predicted future amikacin concentrations.
  - MAP and HMM were better for future vancomycin concentrations.
  - The authors conclude that the results "challenge the widely accepted assumption in PK modeling that a better data fit indicates better forecasting".
  - Source: [Goutelle 2021, Ther Drug Monit 43:461, PMID 34250963](https://doi.org/10.1097/FTD.0000000000000879)
- A nonparametric teicoplanin population model was implemented "in the BestDose multiple-model Bayesian adaptive control algorithm". [Ramos-Martín 2017, Antimicrob Agents Chemother 61(10), PMID 28760897](https://doi.org/10.1128/AAC.00707-17)
- Predecessor USC*PACK: NPEM population models used for Bayesian fitting and for "'multiple model' dosage design, which allows the target goals to be achieved specifically with maximum precision". [Bondareva 2004, J Clin Pharm Ther 29:105, PMID 15068399](https://doi.org/10.1111/j.1365-2710.2003.00538.x) (pre-2015, historical)

**HMCtdm** (open-source R package)
- Full Bayesian estimation by Hamiltonian Monte Carlo (Torsten/Stan). It transplants the Abbottbase PKS population models for amikacin, vancomycin, theophylline and phenytoin.
- Its MAP comparison was run with mapbayr, and the MAP results "were similar to those of the MCMC estimation".
- Source: [Lee 2022, Pharmaceuticals 15:127, PMID 35215240](https://doi.org/10.3390/ph15020127) (full text read)

**tdmore** (AGPL-3)
- Described as "a research tool to investigate precision dosing" providing "bayesian fit of a virtual population" ([DESCRIPTION](https://raw.githubusercontent.com/tdmore-dev/tdmore/master/DESCRIPTION)).
- Exports `vcov` and `confint` methods for fits, and `tdmore_mixture()` ([NAMESPACE](https://raw.githubusercontent.com/tdmore-dev/tdmore/master/NAMESPACE)).

**AutoKinetics**
- An EHR-integrated clinical decision support system (Metavision, Epic). A dosing algorithm keeps exposure within constraints, and "adaptive dosing using Bayesian estimation is applied if plasma levels are available". [Roggeveen 2020, Front Pharmacol 11:646, PMID 32499697](https://doi.org/10.3389/fphar.2020.00646)

**TDMx**
- A web-based open-access tool. The letter introducing it has no abstract in PubMed. [Wicha 2015, Int J Antimicrob Agents 45:442, PMID 25631677](https://doi.org/10.1016/j.ijantimicag.2014.12.010)
- Model selection and averaging algorithms were implemented in it. [Uster 2021, Clin Pharmacol Ther 109:175, PMID 32996120](https://doi.org/10.1002/cpt.2065)

**Edsim++ and MwPharm++** (Medimatics)
- Models are entered as an object-oriented diagram with fixed effects, between-subject variability (CV%), between-occasion variability (SD) and residual error tabulated from the paper.
- The model's input is checked against hand-calculated covariate scenarios and against digitised published curves.
- An author is President of Medimatics.
- Source: [Taylor 2023, CPT Pharmacometrics Syst Pharmacol 12:1827, PMID 37771190](https://doi.org/10.1002/psp4.13056) (full text read)

**Abbottbase (historical)**
- "ABBOTTBASE uses the maximum a posteriori estimator (MAP) algorithm which analyses all available serum drug concentration data for individual patients simultaneously, while the prior model remains unchanged".
- SeBA-GEN instead "analyses each data set sequentially while continually modifying the individual patient's prior model".
- Source: [Duffull 1997, Br J Clin Pharmacol, PMID 9131944](https://doi.org/10.1046/j.1365-2125.1997.05341.x) (pre-2015, historical)

### Inferences
- The R packages agree on one formula: the MAP OFV with the published full Ω and Σ, minimised by a quasi-Newton or conjugate-gradient method. stanpumpR minimises the same formula, specialised to a diagonal two-eta Ω with equal variances and a log residual. The difference lies in the prior and the residual, not in the estimator.
- stanpumpR's search is Levenberg-Marquardt, i.e. Gauss-Newton on a sum of squares. No other tool documents that search. It is a legitimate choice, because the MAP objective with a log residual is exactly a sum of squares.
- Nonparametric MM, IMM and HMM (BestDose) is the only family in routine clinical use that is not MAP. It is also the only family with prospective clinical evidence (section 5) that does not come from a parametric tool.

### Gaps
- No published description of the estimation algorithm was found for any of these: DoseMeRx, InsightRX Nova, MwPharm++, PrecisePK, RxStudio/ID-ODS, Kinetidex, CAPCIL, NextDose, iDose, JPKD, RxKinetics or TCIWorks.
  - NextDose lists NM-TRAN among its languages, which suggests NONMEM underneath; this is not verified.
  - Whether InsightRX Nova runs on PKPDmap is not stated in anything I read.
  - DoseMeRx's optimiser was verified against the GNU Scientific Library (section 5), which says nothing about which algorithm it is.
- "Lindy" (named in the assignment) was not found in PubMed or in the reviews read. Edsim++ appears only in Taylor 2023, which describes model entry rather than estimation.
- The NextDose site (clinpharmacol.fmhs.auckland.ac.nz), the DoseMeRx site (doseme-rx.com) and the PAGE abstract archive (www.page-meeting.org) failed DNS resolution in this session, so they could not be read.
- The meaning of PKPDmap's `type = "pls"` was not confirmed from documentation.

## 2. Which model components the tools use: full Ω, IIV on which parameters, residual error model, IOV, BLQ, user-defined models

### Takeaway
Open tools carry the published model whole:
- the full Ω including covariances (mapbayr, posologyr, PKPDmap, Tucuxi);
- additive, proportional, combined or exponential residual error;
- IOV;
- in mapbayr and PKPDmap, censored (BLQ) data by the M3 likelihood.

Among the ten tools Kantasiripitak evaluated, five carry IOV models and four let users define models. Choosing which etas to estimate is offered explicitly only by mapbayr's `select_eta`. Changing the prior's weight is offered by mapbayr's `lambda`, PKPDmap's `weight_prior` and InsightRX Nova's flattened priors.

### Cited Findings

**Kantasiripitak 2020** ([PMID 32457619](https://doi.org/10.3389/fphar.2020.00620))
- "Models with inter-occasion variability are incorporated into five software tools (InsightRX Nova, MwPharm++, NextDose, PrecisePK, and Tucuxi)".
- "Users are allowed to define models and model parameter values in four software tools (MwPharm++, PrecisePK, Tucuxi, and TDMx)".

**mapbayr** ([PMID 34342170](https://doi.org/10.1002/psp4.12689))
- Ω is the full variance-covariance matrix of η, and Σ that of the residual.
- The validation models covered:
  - proportional, additive, mixed and log-additive error;
  - parent and metabolite fitted together;
  - lag time, zero-order input, bioavailability;
  - Michaelis-Menten elimination;
  - time-varying covariates;
  - IIV up to ω² = 2 on every parameter.
- M3 BLQ handling (`LLOQ`/`BLQ` variables) arrived in 0.9.0 ([NEWS.md](https://raw.githubusercontent.com/FelicienLL/mapbayr/main/NEWS.md)).

**posologyr**
- "Random effects of individual models (inter-individual, inter-occasion), and residual error models are implemented". [PMID 35214174](https://doi.org/10.3390/pharmaceutics14020442)

**Tucuxi**
- The verification models had IIV of 45-141% on all PK parameters, "with or without a correlation between clearance and volume of distribution".
- They covered additive, proportional and mixed residual error and time-varying covariates (allometric weight, creatinine clearance). [PMID 40674641](https://doi.org/10.1002/psp4.70077)

**PKPDmap**
- Lower-triangle Ω, additive/proportional error, IOV bins, LLOQ/ULOQ censoring, log-transform-both-sides and a prior weight. [get_map_estimates.R](https://raw.githubusercontent.com/InsightRX/PKPDmap/master/R/get_map_estimates.R)

**The precedent closest to stanpumpR: independent per-parameter CV priors**
- The Abbottbase PKS models that HMCtdm transplanted are a mean and a CV per parameter, with lower and upper bounds, and no covariances. Examples:
  - amikacin: CL slope 0.815 (CV 0.4); non-renal CL 0.0417 mL/min/kg (CV 0.25); V 0.27 L/kg (CV 0.3);
  - vancomycin: k12 1.12 /h (CV 0.25) and k21 0.48 /h (CV 0.25).
- HMCtdm converted each CV to a standard deviation of a log-normal.
- Its MAP objective is Σ(Cobs - Cest)²/σ² + Σ(ln Pmean - ln Pest)²/ω², with σ = CV_assay·C_pred + S_assay. In other words, the residual was set from the assay's CV and its absolute error, not from the model's fitted residual.
- Source: [Lee 2022, PMID 35215240](https://doi.org/10.3390/ph15020127) (full text read)

**Guidance on the residual**
- A tutorial on entering models into MIPD software advises that "a certain degree of intrinsic error should be assumed in observed concentrations, which is reflective of the validation of the assay". Assay variability is "typically less than 15% at most concentrations and less than 20% at the lowest measurable concentrations".
- It also warns that with residual variability above 30% "the impact of observed concentrations is relatively low".
- Source: [Taylor 2023, PMID 37771190](https://doi.org/10.1002/psp4.13056) (full text read)

**How IOV should be used**
- The most precise approach estimated EBEs from a model that includes IOV, then excluded the IOV part from the parameters used to compute the next dose. [Abrantes 2019, Br J Clin Pharmacol 85:1326, PMID 30767254](https://doi.org/10.1111/bcp.13901)

### Inferences
- Within the published tools, stanpumpR's combination is unusual: a two-eta diagonal prior with one CV shared by CL and V, set by the user rather than taken from the model. Its nearest precedents are:
  - Abbottbase PKS: vendor-set independent CVs per parameter;
  - mapbayr with `select_eta` restricted to the CL and V etas;
  - mapbayr's `lambda`, PKPDmap's `weight_prior` and InsightRX Nova's flattened priors, all of which scale the model's Ω.

  A single user CV applied to every drug resembles a scaling of Ω, but it also discards the model's own ratio of CL to V variance and the CL-V covariance.
- stanpumpR's default residual of 5% (23% since 2026-12-09) was consistent with Taylor 2023's assay variability, which is typically below 15% at most concentrations and below 20% at the lowest measurable ones. Those are typical upper values, not floors. The 5% was below the HMCtdm assay-based σ and well below published models' fitted residuals. Every tool whose method I could read takes the residual from the model, or at least from the assay. In stanpumpR the user-set residual governs the balance between data and prior, through the ratio ω/σ, together with the prior CV (25% when written; 35% since 2026-12-09).
- stanpumpR has no IOV, no BLQ (M3) term, no additive error component, and no user choice of which parameters to estimate. Each of these is standard in at least the open tools.

### Gaps
- For the commercial tools, whether the full published Ω (with covariances) or a diagonal is used was not documented in anything I read. Nor was how residual error is chosen, or whether BLQ data are handled.
- Taylor 2023 describes how BSV, BOV and residual error are entered into Edsim++/MwPharm++. It does not say how MwPharm++ uses them in its Bayesian step.

## 3. Which tools report uncertainty, and by what method

### Takeaway
Most tools report a point estimate and a dose. Uncertainty, where it is offered, takes one of four forms:
- **probability of target attainment (PTA):** five of the ten tools in Kantasiripitak 2020;
- **concentration percentiles a priori and a posteriori:** Tucuxi;
- **a normal approximation from the Hessian at the MAP, with delta-method or simulated intervals:** mapbayr, PKPDmap's variance-covariance matrix, tdmore's `vcov`/`confint`;
- **a sampled posterior:** posologyr's MCMC and SIR, HMCtdm's HMC, and BestDose's multiple-model posterior.

No tool lets the user set the PTA it should achieve.

### Cited Findings
- **Kantasiripitak 2020.**
  - "The probability of target attainment is calculated and reported in five software tools (BestDose, ID-ODS, InsightRX Nova, MwPharm++, and TDMx). However, the user cannot define the desired probability of target attainment in any software."
  - An optimal-sampling-time module is in BestDose, MwPharm++ and TDMx.
  - Source: [PMID 32457619](https://doi.org/10.3389/fphar.2020.00620)
- **Tucuxi.**
  - It can "calculate a priori and a posteriori concentration percentiles".
  - "Unlike most existing MIPD software, Tucuxi displays both individualized predictions and population/a priori percentiles."
  - Source: [PMID 40674641](https://doi.org/10.1002/psp4.70077)
- **mapbayr 0.6.0.** It added the Hessian (`stats::optimHess()`) as a normal approximation of the conditional distribution (`get_cov()`), `use_posterior(update_omega = TRUE)` to simulate with that uncertainty, and confidence intervals on predictions by the delta method or by simulation. [NEWS.md](https://raw.githubusercontent.com/FelicienLL/mapbayr/main/NEWS.md)
- **posologyr.**
  - Its MCMC and SIR estimates were checked against Monolix's conditional distributions.
  - Dose proposals from SIR estimates were acceptable in 97% of cases (median bias 0.65%).
  - MCMC estimates showed 4.17% discrepancies from Monolix overall. Discordance was larger for high-IIV models: SIR 8.3%, MCMC-based proposals 10.8%.
  - Source: [PMID 35214174](https://doi.org/10.3390/pharmaceutics14020442)
- **HMCtdm.** "Unlike MAP, MCMC can estimate the variance". It reports intervals around estimated concentrations. [PMID 35215240](https://doi.org/10.3390/ph15020127)
- **PKPDmap.** It returns a variance-covariance matrix from a FOCE Jacobian or a numerical Hessian. [get_map_estimates.R](https://raw.githubusercontent.com/InsightRX/PKPDmap/master/R/get_map_estimates.R)
- **Bayesian data assimilation.** "Current Bayesian forecasting tools typically rely only on the most probable model parameters (maximum a posteriori (MAP) estimate). This MAP-based approach, however, does neither necessarily predict the most probable outcome nor does it quantify the risks of treatment inefficacy or toxicity". Sequential Bayesian data assimilation handled IOV most efficiently. [Maier 2020, CPT Pharmacometrics Syst Pharmacol 9:153, PMID 31905420](https://doi.org/10.1002/psp4.12492)

### Inferences
- stanpumpR reports a point estimate only, as most commercial tools appear to (on the reviews' evidence). It does not compute or return the Hessian at its estimate: `bayesianSearch()` returns only the parameters, the objective and whether it converged, and after an accepted final step its last Jacobian belongs to the previous parameters. A Hessian or Laplace interval, which is how mapbayr and PKPDmap add uncertainty at little cost, would need one more simulation per fitted parameter, two per drug. The sibling notes `uncertainty-and-alternatives.md` treat that option in detail.
- Reporting PTA is the commonest form of uncertainty in commercial tools. It needs a predictive distribution, so it would follow from any of these interval methods.

### Gaps
- How BestDose, ID-ODS, InsightRX Nova, MwPharm++ and TDMx compute PTA was not documented in anything I read: from the MAP covariance, from the prior, or from the multiple-model posterior.
- No head-to-head study of uncertainty reporting across commercial tools was found.

## 4. Model selection, model averaging, flattened priors and continuous learning

### Takeaway
Since about 2020 the field has moved from "one published model, as published" to choosing or averaging among several models per patient:
- automated model selection: DoseMeRx, ID-ODS, InsightRX Nova and PrecisePK;
- model selection and averaging algorithms: TDMx, and mapbayr ≥ 0.10.0;
- machine-learning-guided selection or averaging (van Os 2025);
- adjustable prior weight ("flattened priors": InsightRX Nova, mapbayr `lambda`, PKPDmap `weight_prior`);
- continuous learning, i.e. refitting the population model on local data: the company tools, AutoKinetics, ID-ODS.

Averaging is consistently at least as good as the best single model. Flattening helps only some patients, and the result is mixed.

### Cited Findings
- **Kantasiripitak 2020.**
  - "Automated population model selection based on the patient's input data is activated in DoseMeRx, ID-ODS, InsightRX Nova, and PrecisePK."
  - "Model refinements with data collected from the intended clinical use are also possible for all the company software tools, AutoKinetics, and ID-ODS."
  - Source: [PMID 32457619](https://doi.org/10.3389/fphar.2020.00620)
- **Uster 2021 (TDMx).**
  - In six virtual populations, the model selection and averaging algorithms had imprecision of 9.9-24.2% and inaccuracy within ±8.2%, against 8.9-51.1% and up to 28.9% for single models.
  - In 180 vancomycin patients they were unbiased (imprecision 29% and 30%, inaccuracy -5% and 0%). Single models ranged from 28-62% imprecision and -16 to 25% inaccuracy.
  - Source: [PMID 32996120](https://doi.org/10.1002/cpt.2065)
- **Heus 2022.** In 169 patients with 923 levels on continuous-infusion vancomycin, model averaging or selection "performed equally as well as the individual popPK models". [Heus 2022, Int J Antimicrob Agents 59:106579, PMID 35341931](https://doi.org/10.1016/j.ijantimicag.2022.106579)
- **Le Louedec 2026 (mapbayr).** In sunitinib and pazopanib, "Flattening priors rarely improved or worsened the predictions. Model averaging was robust ... and should be preferred to using a single model". [Le Louedec 2026, Clin Pharmacokinet, PMID 41801644](https://doi.org/10.1007/s40262-026-01628-2)
- **Hughes & Keizer 2021.**
  - Prior weights of 1.0, 0.6, 0.3, 0.125 and 0.02 multiplied the Σ η²/ω² term. "The middle three values correspond approximately to levels of FP available in the InsightRX Nova software."
  - A machine-learning classifier then chose, per patient, between MAP and flattened priors.
  - Source: [Hughes & Keizer 2021, CPT Pharmacometrics Syst Pharmacol 10:1150, PMID 34270885](https://doi.org/10.1002/psp4.12684) (full text read)
- **Hughes 2021 (continuous learning, pediatric vancomycin).** Refitting simple models on local patients reduced population prediction error by 2-13% against published models, and at least 200 patients sufficed. [Hughes 2021, Clin Pharmacol Ther 109:233, PMID 33068298](https://doi.org/10.1002/cpt.2088)
- **van Os 2025.** In 343,636 vancomycin TDM records from 156 centres, machine-learning-ranked model selection and ML-based averaging "outperformed all single PK models, body mass index-based selection, and naive averaging" for a priori prediction. [van Os 2025, CPT Pharmacometrics Syst Pharmacol, PMID 40734640](https://doi.org/10.1002/psp4.70084)
- **Model averaging in other tools.** It is available in mapbayr from 0.10.0 (`model_averaging()`, [NEWS.md](https://raw.githubusercontent.com/FelicienLL/mapbayr/main/NEWS.md)). tdmore exports `tdmore_mixture()` ([NAMESPACE](https://raw.githubusercontent.com/tdmore-dev/tdmore/master/NAMESPACE)).

### Inferences
- stanpumpR's rule that "the program chooses the model, never the physician" (`AGENTS.md`, `R/modelSelection.R`) is a covariate-range model selection. It is analogous in purpose to the automated selection in DoseMeRx, ID-ODS, InsightRX Nova and PrecisePK. It differs from TDMx's and mapbayr's selection and averaging, which weight models by how well each fits the patient's own levels.
- After an update, stanpumpR does not re-choose or average models according to the measured levels. Model averaging is the extension with the most consistent evidence.
- A user-set CV wider than the model's own is a form of prior flattening. Its evidence is mixed: Hughes & Keizer found it helps a subset of patients, and Le Louedec found it rarely matters.

### Gaps
- How DoseMeRx, ID-ODS, InsightRX Nova and PrecisePK select a model (on covariates, on goodness of fit to the levels, or by machine learning) is not published for any of them.

## 5. Validation practice and regulatory status

### Takeaway
Numerical verification against NONMEM's POSTHOC (MAXEVAL=0) empirical Bayes estimates has become the de facto test of a MAP engine. Le Louedec 2021's simulation framework (thresholds on Δη) has been reused by posologyr and Tucuxi.

Kantasiripitak 2020 found seven of ten tools verified their optimiser against reference software. BestDose, MwPharm++ and PrecisePK had not.

Clinical validation consists of:
- cross-tool comparisons (BestDose against Tucuxi);
- accuracy against rich-sample reference AUCs;
- a few prospective studies (BestDose vancomycin, NextDose warfarin, AutoKinetics antibiotics).

Regulatory status:
- In Europe, CE-marking under the MDD, moving to the MDR: DoseMeRx and MwPharm++ in 2020, five vancomycin tools in 2026.
- In the US, only one Bayesian tool was registered (myPKFiT) as of 2020.

### Cited Findings

**Numerical verification against NONMEM**
- **mapbayr.**
  - Thresholds: Δη < 0.001 was "excellent" (Δθ < 0.1%) and Δη > 0.095 "discordant" (Δθ > 10%).
  - 35 models with 4,000 simulated subjects each were compared with NONMEM POSTHOC.
  - Results: 98% excellent, 0.5% acceptable and 1.5% discordant, median Δθ 0.0004%.
  - Discordance was concentrated in lag time and zero-order absorption with rich sampling, and in very large IIV.
  - In the 371 discordant estimates of the lag-time and zero-order runs, mapbayr's OFV was lower than NONMEM's in 225 (61%).
  - Source: [PMID 34342170](https://doi.org/10.1002/psp4.12689)
- **posologyr**, on the same framework and 35 models (140,000 subjects): 98.7% excellent, 0.58% discordant, median Δη 7.70e-6. In most discordant cases posologyr's OFV was below NONMEM's POSTHOC OFV. [PMID 35214174](https://doi.org/10.3390/pharmaceutics14020442)
- **Tucuxi**, against NONMEM 7.4.2 on a framework "inspired by Le Louedec": a median of 99.8% of predicted concentrations within 0.1%. [PMID 40674641](https://doi.org/10.1002/psp4.70077)

**Who verified what (Kantasiripitak 2020)**
- "Seven software tools, except for BestDose, MwPharm++, and PrecisePK, verified their optimization algorithm against well-established mathematical software tools":
  - NONMEM: AutoKinetics, InsightRx Nova, TDMx and Tucuxi;
  - R: AutoKinetics;
  - Matlab: ID-ODS;
  - GNU Scientific Library: DoseMeRx.
- "Two software tools are CE-marked and registered as a medical device in Europe (i.e., DoseMeRx and MwPharm++). In addition, DoseMeRx registered as a medical device in Australia."
- "The only Bayesian software that has been registered in the United States is myPKFiT", for factor VIII.
- Source: [PMID 32457619](https://doi.org/10.3389/fphar.2020.00620)

**Cross-tool comparisons**
- **BestDose against Tucuxi, daptomycin.** 94 patients, 264 levels. BestDose's nonparametric model was slightly better (ME -0.13 ± 5.16 against -1.90 ± 6.99 mg/L), "but overall results were in agreement". [Heitzmann 2022, Pharmaceutics 14:114, PMID 35057009](https://doi.org/10.3390/pharmaceutics14010114)
- **BestDose against Tucuxi, cefepime in ICU.** 34 patients, 89 levels.
  - Estimation: mean prediction error -0.7 ± 2.6 and -1.2 ± 3.1 mg/L.
  - Forecasting: -2.2 ± 16.1 and -4.2 ± 13.3 mg/L.
  - Dose requirements agreed except in two cases.
  - Source: [Percevault 2026, J Crit Care, PMID 43063662](https://doi.org/10.1016/j.jcrc.2026.155813)

**Accuracy against rich-sample reference AUCs**
- **Five programs, vancomycin AUC (APK, BestDose, DoseMe, InsightRx, PrecisePK).** 19 critically ill patients.
  - Trough-only accuracy ranged 0.79-1.03 and bias 5.1-21.2%.
  - A second level helped DoseMe and InsightRx but not PrecisePK or BestDose.
  - Two-level first-order equations did as well.
  - Source: [Turner 2018, Pharmacotherapy 38:1174, PMID 30362592](https://doi.org/10.1002/phar.2191)
- **Two programs (unnamed in the abstract) with seven vancomycin models.** The optimal single-sample time depended on the model (for example 1.5-6 h for Goti and 0.75-2 h for Thomson). [Shingde 2020, J Antimicrob Chemother 75:3293, PMID 32790842](https://doi.org/10.1093/jac/dkaa320)

**Prospective and economic evidence**
- **BestDose, vancomycin.** 252 adults; AUC-guided dosing was associated with less nephrotoxicity (8%, 0%, 2% by year), fewer samples and shorter therapy. [Neely 2018, Antimicrob Agents Chemother 62(2), PMID 29203493](https://doi.org/10.1128/AAC.02042-17)
- **NextDose, warfarin RCT.** 240 patients; time in range 63% against 56% over the first 28 days (P = 0.13). [Xue 2024, Clin Pharmacol Ther 115:1316, PMID 38439157](https://doi.org/10.1002/cpt.3207)
- **AutoKinetics RCT economics.** Target attainment 69% against 48%, the only significant difference. [Broulikova 2025, J Clin Monit Comput, PMID 39853643](https://doi.org/10.1007/s10877-024-01257-9)

**Model input validation**
- Hand-calculated covariate test scenarios, plus overlay on digitised published curves. [Taylor 2023, PMID 37771190](https://doi.org/10.1002/psp4.13056)

**Regulatory status in recent reviews**
- **Jager 2022:** of 15 responding antimicrobial programs, "four are registered with at least one regulatory agency"; 14 use Bayesian methods with PK models. [Jager 2022, Clin Microbiol Infect 28:1211, PMID 35429656](https://doi.org/10.1016/j.cmi.2022.03.041)
- **Dia 2026:** of 13 vancomycin tool providers, "Five tools were certified as conforming to European Union (EU) regulatory standards under the Medical Devices Directive and were in the process of obtaining EU conformity under the Medical Device Regulation". It also found "limited transparency on model selection and lack of model-level external validation". [Dia 2026, Clin Pharmacokinet 65:795, PMID 42082885](https://doi.org/10.1007/s40262-026-01638-0)
- **Aljutayli 2026:** eleven pediatric platforms "varying in ... regulatory status (e.g., CE-marked medical devices vs non-regulated clinical decision support)". [Aljutayli 2026, Paediatr Drugs, PMID 42627441](https://doi.org/10.1007/s40272-026-00763-4)

### Inferences
- stanpumpR's check against mapbayr 0.10.2 is the same kind of test as these, run tool against tool, with mapbayr standing in for NONMEM:
  - stanpumpR: factors 0.6111887/0.7970002 against mapbayr's 0.6111885/0.7970002 (`AGENTS.md`);
  - in the framework's terms, Δη of about 3e-7, which is "excellent".
- stanpumpR's check covers one two-compartment model with a log residual. The field's standard is the 35-model Le Louedec set: lag times, zero-order input, Michaelis-Menten, IOV, combined error, large IIV.
- stanpumpR could run its engine on that set, restricted to what it can represent (CL and V etas, log residual), across its Michaelis-Menten, transit-chain and closed-form engines. That would match the evidence the open tools publish.
- Regulatory status does not apply to stanpumpR's stated intended use (`AGENTS.md`, *Intended use*). Still, the reviews show that the commercial competitors' main differentiators are CE/MDR certification and EHR integration, not algorithm.

### Gaps
- No published numerical verification was found for BestDose, MwPharm++ or PrecisePK. Kantasiripitak 2020 says they had none; later ones were not found.
- InsightRX Nova and DoseMeRx state verification in the survey, but their detailed results were not found as papers.
- Shingde 2020's two programs are not named in the abstract, and the full text was not obtained.
- The full text of Neely 2018 was not available through PubMed Central in this session.

## 6. Reviews and head-to-head benchmarks of the tools, 2013-2026

### Takeaway
There are four structured benchmarks of the software itself (2013-2023):
- Fuchs 2013, 12 tools;
- Kantasiripitak 2020, 10 tools, scored against 41 criteria;
- Jager 2022, 18 antimicrobial programs, survey;
- Del Valle-Moreno 2023, 18 tools, scoping review.

These are joined by drug-specific benchmarks: tacrolimus (Hoffert 2024) and vancomycin (Chen 2022; Dia 2026). They compare features, populations, usability, integration and regulation. None compares the estimation algorithms numerically across tools. The numerical head-to-head comparisons are few and drug-specific.

### Cited Findings
- **Fuchs 2013.** 12 tools were tested on six clinical vignettes.
  - Ten perform a posteriori Bayesian computation.
  - "Among those applying Bayesian calculation, MM-USC*PACK uses the non-parametric approach".
  - MwPharm and TCIWorks ranked top.
  - Source: [Fuchs 2013, Clin Pharmacokinet 52:9, PMID 23196713](https://doi.org/10.1007/s40262-012-0020-y) (pre-2015, baseline)
- **Kantasiripitak 2020.** Ten tools against criteria in user-friendliness, user support, computational aspects, population models, quality and validation, output generation, privacy and cost. [PMID 32457619](https://doi.org/10.3389/fphar.2020.00620)
- **Kumar 2019.** User-friendliness of TDMx, InsightRx and DoseMe, rated by 27 pharmacists: 70%, 41% and 37% scored 4-5 for DoseMe, TDMx and InsightRx respectively. [Kumar 2019, Br J Clin Pharmacol 85:2436, PMID 31313335](https://doi.org/10.1111/bcp.14066)
- **Chen 2022.** Twelve vancomycin Bayesian programs: Adult and Pediatric Kinetics, BestDose, ClinCalc, DoseMeRx, ID-ODS, InsightRx, MwPharm++, NextDose, PrecisePK, TDMx, Tucuxi and VancoCalc. They "varied in the population PK models used as the Bayesian a priori". [Chen 2022, Pharmacol Res Perspect 10:e01026, PMID 36398492](https://doi.org/10.1002/prp2.1026)
- **Jager 2022.** 18 programs, 15 responded; 14 use concentrations, 6 integrate with EHRs, 4 registered. [PMID 35429656](https://doi.org/10.1016/j.cmi.2022.03.041)
- **Del Valle-Moreno 2023.** 18 tools; descriptive tables of developer, year, access, platform, populations and Bayesian type. [PMID 37514045](https://doi.org/10.3390/pharmaceutics15071859)
- **Hoffert 2024.** 80 tacrolimus models; 15 providers identified, 10 with a tacrolimus solution, 9 surveyed. [Hoffert 2024, Clin Pharmacokinet, PMID 39304577](https://doi.org/10.1007/s40262-024-01414-y)
- **Dia 2026.** 99 adult vancomycin models; 13 tools carrying 101 vancomycin models. [PMID 42082885](https://doi.org/10.1007/s40262-026-01638-0)
- **Alghamdi 2026.** 15 routine-practice studies. Platforms: InsightRx (6), DoseMeRx (4), Abbottbase, NextDose, ISBA. [Alghamdi 2026, J Clin Med 15:3838, PMID 42194799](https://doi.org/10.3390/jcm15103838)
- **Aljutayli 2026.** 11 pediatric platforms and 26 clinical studies (more than 4,000 patients). [PMID 42627441](https://doi.org/10.1007/s40272-026-00763-4)
- **Keizer 2018.** Advises adapting pharmacometric diagnostics to MIPD's "unique scientific challenges". [Keizer 2018, CPT Pharmacometrics Syst Pharmacol 7:785, PMID 30255663](https://doi.org/10.1002/psp4.12353)

### Inferences
- The benchmarks judge the tools as products. The algorithm is assumed adequate unless verified otherwise.
- For stanpumpR the useful comparators are therefore the open engines (mapbayr, posologyr, Tucuxi, PKPDmap), whose methods and verification are published. The commercial tools are not useful comparators here, because their algorithms are not described.

### Gaps
- No review found tabulates, tool by tool: which parameters are estimated, whether the full Ω is used, the residual model, or the optimiser. The commercial tools' internals remain undocumented in the peer-reviewed literature.

## 7. Precedent for estimating only CL and V with a user-chosen prior, and the historical lineage

### Takeaway
No current commercial or open tool was found that, by default, estimates only clearance and volume with a single user-set CV for both. The pieces exist separately:
- estimating a subset of etas (mapbayr `select_eta`);
- a user-adjustable prior weight (InsightRX Nova flattened priors, mapbayr `lambda`, PKPDmap `weight_prior`);
- independent per-parameter vendor CV priors (Abbottbase PKS).

Historically the design descends from:
- Sheiner's Bayesian forecasting (1979-1982) and Vozeh's phenytoin work (1981);
- Maitre and Stanski's alfentanil forecasting in anesthesia (1988);
- per `AGENTS.md`, STANPUMP's BAYES.C (Maitre and Shafer: CL and V1 estimated, k12/k21/k13/k31 fixed).

The lineage is parallel to Abbottbase's static prior MAP and Jelliffe's USC*PACK nonparametric multiple-model line.

### Cited Findings
- **Sheiner 1979.** An approach that "balances observed outcomes against prior expectations taking account of observation CP error". For digoxin one measured concentration improved forecast precision by 40%, and two by 67%. [Sheiner 1979, Clin Pharmacol Ther 26:294, PMID 466923](https://doi.org/10.1002/cpt1979263294)
- **Sheiner & Beal 1982.** A simple implementation of Bayesian individualisation, compared with non-Bayesian methods. [Sheiner & Beal 1982, J Pharm Sci 71:1344, PMID 7153881](https://doi.org/10.1002/jps.2600711209)
- **Vozeh 1981.** For phenytoin the Bayesian method beat other prediction methods, which "can be shown to be a theoretically suboptimal special case of the Bayesian one". [Vozeh 1981, J Pharmacokinet Biopharm 9:131, PMID 7277205](https://doi.org/10.1007/BF01068078)
- **Maitre & Stanski 1988.**
  - Bayesian regression on population alfentanil parameters with one level at 80 min improved prediction precision: mean absolute prediction error 13.8% against 24.3% with population values.
  - Precision improved most for "outlier" patients.
  - Which parameters were estimated is not stated in the abstract.
  - Source: [Maitre & Stanski 1988, Anesthesiology 69:652, PMID 3142308](https://doi.org/10.1097/00000542-198811000-00004)
- **Abbottbase.** A MAP with an unchanged prior, its population models being per-parameter mean and CV with bounds.
  - [Duffull 1997, PMID 9131944](https://doi.org/10.1046/j.1365-2125.1997.05341.x)
  - [Lee 2022, PMID 35215240](https://doi.org/10.3390/ph15020127)
  - Abbottbase is still named in routine-practice studies: [Alghamdi 2026, PMID 42194799](https://doi.org/10.3390/jcm15103838).
- **USC*PACK.** NPEM nonparametric population models with Bayesian fitting and multiple-model dosage design. [Bondareva 2004, PMID 15068399](https://doi.org/10.1111/j.1365-2710.2003.00538.x)
- **mapbayr.** `select_eta` estimates chosen etas only, and `lambda` scales the prior weight. [NEWS.md](https://raw.githubusercontent.com/FelicienLL/mapbayr/main/NEWS.md)
- **InsightRX Nova.** Exposes flattened-prior levels corresponding to prior weights of about 0.6, 0.3 and 0.125. [Hughes & Keizer 2021, PMID 34270885](https://doi.org/10.1002/psp4.12684)
- **STANPUMP BAYES.C** (the project's own record, not a peer-reviewed source):
  - CL and V1 were estimated, and k12, k21, k13 and k31 fixed.
  - The objective follows Vozeh 1985 (funk()).
  - The original generic case entered omega 0.26 and sigma 0.05, but used them unsquared, so they acted as variances.
  - Source: `/home/user/stanpumpR/AGENTS.md`, *Bayesian updating*.

### Inferences
- stanpumpR's two-factor design is closest to the original STANPUMP. One difference: in stanpumpR the volume factor multiplies every volume and intercompartmental clearance, so the distribution rate constants are preserved.
- Among current tools the design corresponds to mapbayr with `select_eta` on CL and V, a diagonal Ω with ω² = ln(1 + 0.25²), and a log-additive residual of ln(1 + 0.05²). It is no surprise that the two agree to seven figures.
- Abbottbase is the clearest commercial precedent for priors expressed as independent per-parameter CVs, but its CVs were vendor-set per drug and parameter, not one user CV for all.

### Gaps
- STANPUMP's BAYES.C and the 1980s-1990s anesthesia Bayesian work (Maitre, Shafer, Stanski) are documented here only through `AGENTS.md` and a 1988 abstract. No peer-reviewed description of BAYES.C was located.
- Whether any commercial tool lets the user set the prior CV directly (as opposed to choosing a flattening level) was not found.
- Vozeh 1985 (the funk() objective) was not retrieved in this pass.

## 8. The de facto industry standard, and where stanpumpR sits

### Takeaway
The de facto standard (2015-2026) has these parts:
- **Estimator:** parametric MAP Bayesian estimation (empirical Bayes, NONMEM-POSTHOC-equivalent) of the published population model's etas.
- **Model components:** the full Ω and Σ, IOV where the model has it, and combined or proportional residual error as fitted.
- **Validation:** against NONMEM POSTHOC, at ≥ 98% "excellent" agreement on the Le Louedec simulation framework.
- **Clinical layer:** a priori and a posteriori dose optimisation, often with PTA.
- **Regulation:** CE/MDR certification in Europe for commercial products.

Increasingly it also includes:
- automated model selection or model averaging;
- an adjustable prior weight;
- continuous learning on local data.

Nonparametric multiple-model Bayesian estimation (BestDose) is the established alternative. Full-posterior methods (MCMC, SIR, HMC) exist in research packages but not, on the evidence found, as the default in commercial tools.

### Cited Findings
- **MAP dominance.**
  - "The most frequently used Bayesian methodology for TDM is the maximum a posteriori (MAP) procedure ... Although the MAP estimation method was developed 50 years ago, it is still dominantly used". [Lee 2022, PMID 35215240](https://doi.org/10.3390/ph15020127)
  - Bayesian PK modelling is the commonest method (14 of 15 programs). [Jager 2022, PMID 35429656](https://doi.org/10.1016/j.cmi.2022.03.041)
  - All 18 tools are Bayesian. [Del Valle-Moreno 2023, PMID 37514045](https://doi.org/10.3390/pharmaceutics15071859)
- **Validation standard.**
  - [Le Louedec 2021, PMID 34342170](https://doi.org/10.1002/psp4.12689)
  - [Leven 2022, PMID 35214174](https://doi.org/10.3390/pharmaceutics14020442)
  - [Ravix 2025, PMID 40674641](https://doi.org/10.1002/psp4.70077)
  - [Kantasiripitak 2020, PMID 32457619](https://doi.org/10.3389/fphar.2020.00620)
- **Selection, averaging and flattening as the emerging layer.**
  - [Uster 2021, PMID 32996120](https://doi.org/10.1002/cpt.2065)
  - [Hughes & Keizer 2021, PMID 34270885](https://doi.org/10.1002/psp4.12684)
  - [van Os 2025, PMID 40734640](https://doi.org/10.1002/psp4.70084)
  - [Le Louedec 2026, PMID 41801644](https://doi.org/10.1007/s40262-026-01628-2)
- **Limits of MAP, and the alternatives.**
  - [Maier 2020, PMID 31905420](https://doi.org/10.1002/psp4.12492)
  - [Goutelle 2021, PMID 34250963](https://doi.org/10.1097/FTD.0000000000000879)

### Inferences
stanpumpR compared with the standard:
- **Same as the standard:**
  - the estimator (MAP);
  - the objective (log-normal prior, log residual);
  - the kind of validation (agreement with an established MAP engine).
- **Narrower than the standard:**
  - two etas instead of the model's full Ω, and one user CV instead of the published ω's and covariances;
  - a user residual (default 5% when written, smaller than most published models' fitted residuals; 23% since 2026-12-09) instead of the model's σ;
  - no IOV and no BLQ;
  - a point estimate only, with no interval or PTA;
  - one program-chosen model, with no averaging over the patient's levels;
  - verification on a single model.
- **Arguably broader than the standard:** the same two-factor update applies uniformly across every engine in the library, including saturable, transit-chain and INR/ACT models. Most tools are limited to the model forms each drug module was built with.

What would bring stanpumpR to the standard is, in order of how directly the literature supports it:
1. use each model's own ω and covariance where the library has them, with the user CV as a flattening factor;
2. default the residual to the model's or the assay's σ;
3. report a Laplace interval or PTA;
4. verify on the Le Louedec model set;
5. consider model averaging.

That is my synthesis, not a recommendation from any one paper.

### Gaps
- Commercial market share (which engine actually serves most patients) is not published. Alghamdi 2026's count of routine-practice studies (InsightRx 6, DoseMeRx 4) is a weak proxy.
- Whether commercial tools use full Ω or a diagonal, and how they set residual error, remains undocumented. So the "standard" above rests on the open engines plus the surveys.

## Full texts read
- Kantasiripitak W et al. 2020, Front Pharmacol 11:620 (PMC7224248, DOI 10.3389/fphar.2020.00620). PubMed Central, through the PubMed connector.
- Le Louedec F et al. 2021, CPT Pharmacometrics Syst Pharmacol, mapbayr (PMC8520754, DOI 10.1002/psp4.12689). PubMed Central, through the PubMed connector.
- Leven C, Coste A, Mané C 2022, Pharmaceutics, posologyr (PMC8879752, DOI 10.3390/pharmaceutics14020442). PubMed Central, through the PubMed connector.
- Ravix A et al. 2025, CPT Pharmacometrics Syst Pharmacol, Tucuxi verification (PMC12521040, DOI 10.1002/psp4.70077). PubMed Central, through the PubMed connector.
- Hughes JH, Keizer RJ 2021, CPT Pharmacometrics Syst Pharmacol, flattened priors (PMC8520755, DOI 10.1002/psp4.12684). PubMed Central, through the PubMed connector.
- Del Valle-Moreno P et al. 2023, Pharmaceutics 15:1859 (PMC10386689, DOI 10.3390/pharmaceutics15071859). PubMed Central, through the PubMed connector.
- Lee S et al. 2022, Pharmaceuticals 15:127, HMCtdm (PMC8875672, DOI 10.3390/ph15020127). PubMed Central, through the PubMed connector.
- Taylor ZL et al. 2023, CPT Pharmacometrics Syst Pharmacol 12:1827, MIPD model selection and input validation tutorial (PMC10725261, DOI 10.1002/psp4.13056). PubMed Central, through the PubMed connector. Searched for MwPharm++/Edsim++ estimation details, and found none.
- Letter on ID-ODS piperacillin dosing, einstein (São Paulo) 2020 (PMC7575038, PMID 33111810, DOI 10.31744/einstein_journal/2020CE5858). PubMed Central, through the PubMed connector. Contained no algorithm detail and is not cited above.
- Attempted, but no full text was returned: Neely MN et al. 2018 (PMC5786789). Only its abstract was used.
- Not papers, but read in full:
  - the PKPDmap source file `R/get_map_estimates.R` (MIT) from raw.githubusercontent.com;
  - mapbayr's `NEWS.md` from raw.githubusercontent.com;
  - tdmore's `README.md`, `DESCRIPTION` and `NAMESPACE` from raw.githubusercontent.com;
  - posologyr's pkgdown reference pages (`reference/index.html`, `reference/poso_estim_map.html`) from levenc.github.io.
- Every other source above was read as a PubMed abstract only. Sheiner 1979, Vozeh 1981, Maitre & Stanski 1988, Duffull 1997, Bondareva 2004 and Fuchs 2013 are pre-2015 and are cited as history or baseline.
