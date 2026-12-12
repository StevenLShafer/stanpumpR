# Rounding out stanpumpR: the library expansion

Steven L. Shafer chose the drugs on 2026-11-18, with a regular return to the list (daily for now; see *The weekly routine*):
- **Antibiotics:** tazobactam, imipenem, ceftazidime/avibactam, teicoplanin. Tazobactam became Zosyn and Zerbaxa, and avibactam Avycaz, the same day (see *Combination products* below).
- **Antifungals:** fluconazole, posaconazole, isavuconazole, caspofungin, micafungin.
- **Antimalarials** and **antivirals**.
- **Transplant:** mycophenolic acid, to go with tacrolimus.
- **Anesthesia:** single models of esketamine, ciprofol, landiolol, levosimendan and nalbuphine.
- **Biologics** relevant to surgery and to sepsis.

A second tranche followed the same day: the drugs most prescribed in US outpatients that stanpumpR lacks, from a report ChatGPT wrote for Steven (17 November 2026; see *The outpatient tranche* below).

The list will be revisited every week or so. Each drug is still added the ordinary way: `docs/adding-a-drug.md`, all seven items, every number read in the paper. This directory only finds the papers and keeps track.

## Files

| File | What it is | Edited by |
|---|---|---|
| `combination-only.csv` | One row per component given only in a combination product (Steven L. Shafer, 2026-11-18 and 2026-11-23: "Clavulanate isn't given as a drug by itself, so it should not be included in stanpumpR"). Gives its role, the US products that carry it, whether DailyMed has a single-ingredient label, and `status`: `not_included`, or `included` for a component kept as a drug of its own (ritonavir, a booster labelled alone). | Hand, checked against DailyMed. The cross-check reads it to set apart these components in `docs/nlmixr2lib/missing-drugs.md`. |
| `outpatient-priority-judgments.csv` (with `outpatient-priority-exclusions.csv`) | For each outpatient drug that nlmixr2lib models, stanpumpR lacks and MEPS reports: whether a definitive population pharmacokinetic model exists (`Yes`: an adult population fit of 100 or more subjects; `Partial`: an adult fit of fewer, healthy volunteers only, or a fit stanpumpR's review found a defect in; `No`: children or neonates only, PBPK or QSP only, or nothing usable), the best nlmixr2lib model, and where stanpumpR's review stands. | Hand. `data-raw/outpatientPriorities.R` joins it with the use counts into `outpatient-nlmixr2lib-priorities.csv` at the repository root. |
| `plan.csv` | One row per planned drug. Gives its category, the names nlmixr2lib files it under, priority, `status` and notes (product, dose basis, US approval). `status` is `planned`, `in_progress`, `blocked`, `done`, `library_change` for a change to a drug the library already has, which needs no paper, or `not_included` for a drug decided against (a component given only in a combination with no US product, as piperaquine; `combination-only.csv`). The candidates script and the weekly routine leave the last two alone. | Hand. The weekly routine updates `status`. |
| `candidates.csv` | Every nlmixr2lib model of every planned drug, ranked by study size. `pick` marks the papers to get first: the largest study, and the most recent if that is another paper. | `data-raw/libraryExpansionCandidates.R` |
| `outpatient-leads.csv` | The papers and FDA documents ChatGPT's report gave for each outpatient drug, one row per lead, with the report's evidence letter (P population fit, C compartmental, D descriptive, R FDA review or label) and what was checked. For a drug nlmixr2lib does not model, these are the papers to get. | Hand, from the report. |
| `archive-status.csv` | For each pick, and each lead of a drug nlmixr2lib does not model: its PMID and PMC ID (from PubMed's ID converter, or a PubMed search by DOI for a paper not in PMC), and whether it is in the stanpumpR paper archive (a Drive search by file name). | The weekly routine, or by hand. |
| `download-ids.txt` | The papers to download as a bare list, one PMID per line (a DOI where there is none): the picks not in the archive, then the leads of drugs nlmixr2lib does not model. Paste it into the local session that downloads papers. | `data-raw/libraryExpansionCandidates.R` |
| `downloads.md` | The picks not yet in the archive, by category, with DOI, PubMed and free-PMC links and the archive file name to save each under. | `data-raw/libraryExpansionCandidates.R` |

Rebuild after `plan.csv` or `archive-status.csv` changes, or after a fresh run of `data-raw/nlmixr2libCrossCheck.R`:

```bash
LC_ALL=C Rscript --vanilla data-raw/libraryExpansionCandidates.R .
```

## The outpatient tranche

ChatGPT's report ranked the drugs stanpumpR lacked against ClinCalc's 2024 US top 300 (prescription counts from MEPS), flagged FDA's oral narrow-therapeutic-index list, and gave starting papers for each. Its claims were checked before anything was recorded here:
- **The NTI claim holds.** FDA's April 2026 product-specific guidance list (p. 11) names 14 oral NTI ingredients. Of these, stanpumpR lacked levothyroxine and liothyronine. Levothyroxine has since been added (#771, with insulin aspart and insulin degludec), so **liothyronine** is the one left, at priority 1.
- **Every PMID is real, and none is by Gideon Koren.** Two papers are mislabelled: PMID 24888255 is a glucose-clamp study of IDegAsp, not a population fit; PMID 34201093 is a paediatric trial-design model. The adult levothyroxine DOI resolves to PMID 40348586. The insulin degludec DOI 10.1007/s00210-026-06074-2 is not in PubMed.
- **Several drugs are already in the antihypertensive or antidiabetic registries** with a status of their own (amlodipine's Donnelly 1993 is ready for source reproduction; losartan, furosemide, spironolactone, clonidine and nifedipine have records awaiting source extraction). `plan.csv` notes each.
- **Hydroxychloroquine** was already planned under Antimalarials, so it is not repeated. **Desvenlafaxine** is in the library only as venlafaxine's metabolite; its row is a route to add, not a new drug.

Priorities: 1 for an FDA oral NTI drug, 2 for ranks 1-50, 3 for ranks 51-147. The report's caveats (endogenous baselines for the hormones, prodrugs and active metabolites, release formulations, a drug whose only data are descriptive) are in each row's notes. They decide whether a drug can be modelled at all, before any parameter is read.

The report is a lead, not a source, like any other model's reading (AGENTS.md): every number in a model is still read in the paper.

## Status on 2026-11-18

- **First tranche: none of the 107 picks was in the archive.** Every one has a PMID, checked against a Drive search by `PMID_` and DOI file name. PubMed's ID converter knows only papers in PubMed Central, so five PMIDs came from a PubMed search by DOI instead. 101 of the 107 are free in PubMed Central, so they need no library login.
- **Outpatient tranche: 43 more picks, none in the archive**, 38 free in PubMed Central. Of the 42 report leads for drugs nlmixr2lib does not model, one is in the archive (losartan's Lo 1995, PMID 8529329, which the antihypertensive registry already cites).
- **`download-ids.txt` holds 191 PMIDs**: 150 picks and 41 leads.
- **The picks are chosen mechanically.** The "most recent" pick is sometimes a small or specialised study, such as a PBPK model or neonates only. Read the `candidates.csv` rows of a drug before settling on its source.

### Drugs nlmixr2lib does not model: leads from a PubMed search (2026-11-18)

| Drug | Leads |
|---|---|
| Idarucizumab | Wang 2020, healthy Chinese volunteers, PK/PD (PMID 32691242). Athavale 2020, a pharmacokinetic analysis of incomplete responses (PMID 32267185). The FDA's BLA review of Praxbind is the likely complete source. |
| Andexanet alfa | No human population model in PubMed. The FDA's BLA clinical pharmacology review of Andexxa is the likely source. |
| Alteplase | No population model found by this search. The label and the classic healthy-volunteer studies are to be found. Tenecteplase has Tang 2022 (PMID 36278839, already a pick). |
| Prothrombin complex concentrate | The search returns mostly factor IX papers. A four-factor PCC model (Kcentra) is to be found, probably in its FDA review. |
| Recombinant factor VIIa (eptacog alfa) | Older non-compartmental studies only, on a first look. |
| Vilobelimab | Lim 2023, PK in critically ill ventilated COVID-19 patients (PANAMO, PMID 37332066). |

### Weekly run, 2026-11-18 (the first)

- **nlmixr2lib moved** from e2b902f to d8a308a (4,228 to 4,581 models). The picks went from 150 to 153, and nine new picks were given PMIDs and PMC IDs. Two report leads dropped out because nlmixr2lib now models their drugs.
- **114 papers arrived** in the archive on 2026-11-18, all under `PMID_` names: 111 picks and 3 leads. **106 of the 153 picks are now in the archive**, covering 85 drugs. None arrived under a `DOI_` name.
- **Tazobactam and imipenem**, the first two drugs in plan order, were taken up. Both are `blocked`. `plan.csv` gives the numbers read and the reasons:
  - **Tazobactam:** its pick, Zhang 2021, is a *ceftolozane*-tazobactam fit. Whether it could stand for Zosyn's tazobactam, and the dose units, were put to Steven; he answered the same day (*Combination products* below).
  - **Imipenem:** its pick, Patel 2022, is read. Its Supplementary Methods (the Cockcroft-Gault weight) and the sources the antibiotic band needs (an imipenem MBC/MIC ratio and a plain-imipenem *P. aeruginosa* MIC) are still to get. The model's volumes and clearance change with pneumonia and with ventilation, and stanpumpR has no infection field. Steven decided on 2026-11-23: "Add an infection field. However, that should be a separate project." Imipenem and Zerbaxa wait for it.

### Weekly run, 2026-11-19

- **nlmixr2lib has not moved** (still d8a308a); the cross-check was rerun against stanpumpR 7e9b4f4, which adds liothyronine and two more shared papers.
- **67 more papers had arrived** in the archive on 2026-11-18 after that day's check (filed 15:34-18:00 UTC), all under `PMID_` names: 38 picks (among them hydroxychloroquine's Carmichael 2003, whose PMID 14639053 the status file lacked) and 29 report leads. **144 of the 153 picks are now in the archive.** None arrived under a `DOI_` name, and no supplement arrived for any pick read this run.
- **No drug could be implemented.** The first eight planned drugs in plan order were taken up and every one is now `blocked`, each with what was read and what would unblock it in `plan.csv`:
  - **Waiting on a supplement:** ceftazidime and Avycaz (Franzese 2022 prints its parameters only in Tables S2 and S3), posaconazole (van Iersel 2018's covariate equations are only in its Fig. S5).
  - **Waiting on a decision of Steven's:** Zerbaxa (Zhang 2021 is fully read, all in its Table 2; the infection state the curve represents is the only obstacle, and it is shared with imipenem and Avycaz), isavuconazole (Weibull oral absorption: discretise, or offer IV only), caspofungin (Yang 2022's steps at 70 kg and albumin 35 g/L), teicoplanin (Chae 2026's distribution comes from profiles simulated from two other models).
  - **The pick is the wrong population:** fluconazole (infants under 750 g; adults on CRRT). An adult source is needed.

### Weekly run, 2026-11-20

- **Nothing arrived.** No pick, report lead or requested supplement reached the archive since the 2026-11-19 run (the supplements `PMID_34687548_sup1`, `PMID_29712663_sup1` and `PMID_34704389_sup1` included). nlmixr2lib has not moved (still d8a308a); the cross-check was rerun against master 8739b9d. This run was built on the 2026-11-19 run's pull request (#799), which was still open.
- **Tafenoquine was implemented** (Thakkar 2018, 675 healthy volunteers and patients with *P. vivax* malaria) in its own draft pull request. Its curve is the patients'; whether a prophylaxis curve should use the healthy volunteers' volumes is a decision for Steven.
- **Micafungin is blocked on a better paper.** Its pick, Maseda 2018, is a nonparametric fit whose means and medians are far apart, the reason piperacillin's Felton 2014 was rejected. Wasmann 2019 (PMID 30649375) and Jullien 2017 (PMID 27609051) are the adult sources to get.
- **Four antimalarials are blocked without being read**, because the papers cannot settle what blocks them: artemether and lumefantrine are given only as Coartem, and piperaquine only with dihydroartemisinin, which the combination-product rule below makes a decision of Steven's; artesunate's US product is intravenous and its picks are rectal and oral.

### Combination products (Steven L. Shafer, 2026-11-18)

"Tazobactam should not be a drug at all. It is only used in combination with other antibiotics." So a component given only in combination is not a drug of its own. The product is the drug, dosed in the units of its FDA label:
- **Zosyn** (piperacillin/tazobactam), the name Steven chose: "I prefer generic names, but for combination products that can be a problem. Call it Zosyn." Dosed in g of the combined product for adults (2.25, 3.375 and 4.5 g; 8:1), mg/kg of the combined product for children (90 and 112.5 mg/kg). It is stanpumpR's piperacillin (Kong 2025), which already takes the product and plots piperacillin, so it is a `library_change` and needs no paper. Today it is dosed in mg pip-tazo.
- **Zerbaxa** (ceftolozane/tazobactam): g of the combined product for adults (1.5 g = 1 g ceftolozane + 0.5 g tazobactam; 3 g for HABP/VABP), mg/kg of the combined product for children (30, 60 and 75 mg/kg). A new drug, from Zhang 2021's ceftolozane model; the curve is labelled ceftolozane, as Zosyn's is piperacillin.
- **Avycaz** (ceftazidime/avibactam), by the same rule, replaces the planned avibactam; its curve is labelled ceftazidime.

A brand name is a valid R name (MEGX and MDMA are drugs already), so Zosyn needs no display name. "The PK should be labelled piperacillin": the drug is Zosyn and its curve is labelled piperacillin. Renaming the drug piperacillin leaves links that name it to be mapped. Steven named the other two the same way the same day: "Use Zerbaxa and Avycaz too." Both wait for the infection field (decided 2026-11-23, a separate project).

On 2026-11-23 Steven applied the rule to the rest of the plan ("Augmentin is a good example. Clavulanate isn't given as a drug by itself, so it should not be included in stanpumpR") and asked for such components to be recorded explicitly: `combination-only.csv` lists them, checked against DailyMed. The plan's rows follow it:
- **Augmentin** (amoxicillin/clavulanate) replaces the amoxicillin/clavulanate row; its curve is amoxicillin, clavulanate not plotted.
- **Coartem** (artemether/lumefantrine) replaces the artemether and lumefantrine rows. Both components are drawn (Steven, 2026-11-24, below).
- **Kaletra** (lopinavir/ritonavir) and **Paxlovid** (nirmatrelvir/ritonavir) replace the lopinavir and nirmatrelvir rows; their curves are lopinavir and nirmatrelvir.
- **Piperaquine** is `not_included`: its only product, Eurartesim (with dihydroartemisinin), is not US-approved.
- Cobicistat and ritonavir are labelled alone (Tybost, Norvir) though given almost only as boosters. Steven decided on 2026-11-23: cobicistat is `not_included` ("Leave out Cobicistat"), and ritonavir is `included`, a drug of its own with a row in `plan.csv` ("I would leave ritonavir in as a model, because the pharmacokinetics of CYP3A4 inhibition are interesting").

### Which moieties a combination product draws (Steven L. Shafer, 2026-11-24)

"For Coartem, both components are active. Both should appear. However, for combination products where one of the moieties exists solely to change the clinical efficacy of the other moiety, only show the clinically active moiety. For example, paxlovid should only show nirmatrelvir, not ritonivir. Zosyn should only show piperacillin."

So:
- **Every component with an effect of its own is drawn.** Coartem draws artemether (with its active metabolite dihydroartemisinin) and lumefantrine, each from its own model. Artemether's disposition is Ding 2026's (the Coartem row). This needs the product-expansion mechanism, in which one dose-table row becomes a row for each component, each simulated on its own model.
- **A component that is there only to change the other's efficacy or exposure is not drawn.** That covers a beta-lactamase inhibitor (tazobactam, clavulanate, avibactam, relebactam) and a pharmacokinetic booster (ritonavir in Paxlovid and Kaletra, cobicistat). So Zosyn draws piperacillin, Zerbaxa ceftolozane, Avycaz ceftazidime, Augmentin amoxicillin, Paxlovid nirmatrelvir and Kaletra lopinavir. These are single drugs plotting the active moiety, as Zosyn already is, and need no expansion.
- **The booster's effect is still in the curve.** A source for a boosted product is fitted in patients taking the booster, so the drawn moiety's disposition is its boosted disposition. Ritonavir on its own (Norvir) remains a drug of its own (2026-11-23); drawing its effect on another drug given separately would need an interaction model, a separate question.

## Downloading

`downloads.md` lists each paper with the file name the archive expects: `PMID_<pmid>.pdf`, or, for a paper with no PMID, `DOI_<doi>.pdf` with every character but letters, digits and dots made `_` (`DOI_10.2133_dmpk.13.376.pdf`). Save a supplement under the same name with a suffix, `_sup1`, `_sup2` and so on (or the publisher's own `_mmc1`, `_ESM1`, `_SDC1`), never under the paper's own name, which would replace it. The archive's pipeline takes it from there.

Lane Library is needed only for the few papers not free in PMC. Claude in Chrome can do the downloading, but only in a session on Steven's own computer, where Chrome runs: the Claude desktop app, or `claude remote-control` in the stanpumpR folder. A cloud session cannot reach that browser.

## The weekly routine

A scheduled task, **"stanpumpR weekly library expansion"**, runs a fresh cloud session every day at 8:41 pm Pacific (weekly on Sundays as first scheduled; Steven made it daily on 2026-11-18, "for now"). The first run was a trial on 2026-11-18, started by hand. Steven created it on 2026-11-18 from claude.ai's routines page, with the StevenLShafer/stanpumpR repository and the Google Drive and PubMed connectors. Each run:
1. refreshes the nlmixr2lib cross-check and this directory;
2. checks which picks and leads have reached the archive;
3. implements at most two planned drugs whose source papers are now in the archive, each as its own draft pull request, by the full procedure;
4. updates `plan.csv`;
5. ends with a report of what arrived, what was implemented, what to download next, and any decision only Steven can make.

It never merges, and it records every question for Steven where AGENTS.md says questions go.

Its prompt is `weekly-routine-prompt.md`, below the `---` line. A change to what the routine does is made in both places: that file, and the task's own prompt on the routines page. The page is where it runs from: a scheduled task made from a cloud session carries no connectors, so the task must be created or edited there.

### Weekly run, 2026-11-21

- **nlmixr2lib had not moved** (d8a308a); the lists were regenerated anyway.
- **63 picks and leads marked missing were in the archive** (filed 2026-11-18, `PMID_` names); `archive-status.csv` was stale. 10 picks and 10 leads are still to download (`downloads.md`); Pai 2025 (PMID 41159735, Zerbaxa's newest pick) and Ciprofol's PMID 38440939 are among them.
- **No drug was implemented this run.** Zerbaxa stays blocked on the infection-state decision; ceftazidime (Avycaz's partner) is next in plan order and needs the full seven items plus the antibiotic band sources, which this run did not complete.

### Weekly run, 2026-11-27

- **nlmixr2lib has not moved** since the last committed cross-check (05d1c08, 4,581 models); the lists were regenerated against master 8e49154, which drops the 17 drugs added to the library since (ceftolozane, fluconazole, posaconazole, micafungin, emicizumab, tenecteplase and others) from `docs/nlmixr2lib/missing-drugs.md`. The 2026-11-26 run's pull request (#943) was still open and is superseded by this run's.
- **Two papers had arrived** (both filed 2026-11-25): ciprofol's Liu 2024 (PMID 38440939) and tocilizumab's Jamois 2025 (PMID 40576759). 27 picks and 10 report leads are still to download (`downloads.md`).
- **Dolutegravir was implemented** (Zhang 2015, 563 previously untreated adults with HIV-1) in its own draft pull request, #997.
- **Three priority-1 drugs were taken up and are blocked**, each with the reason in `plan.csv`: ciprofol (Steven's choice of the population its curve describes, and a source for the time to peak effect), tocilizumab (Jamois 2025's parameters are in its supplement; Moes 2022 could be built now if Steven prefers), von Willebrand factor (Bauer 2023's equations are in its supplement).
- **`plan.csv` was brought up to date**: 14 drugs now in the library are `done`, and the duplicate rows for emicizumab and tenecteplase were removed.
- **Run the scripts in the C locale**: `LC_ALL=C Rscript --vanilla ...`, as the routine's commands now do (until 2026-11-29 they did not set it, and `Rscript --vanilla` does not). Under a UTF-8 locale `sort()` orders the model files differently, which changes which of several models of one paper each list names and rewrites hundreds of lines for no reason.

### Weekly run, 2026-11-28

- **nlmixr2lib moved** to e27cf73 (5,386 models). The cross-check and the candidate lists were rerun against master 15cb28e. Nine new picks were given PMIDs and PMC IDs with PubMed's ID converter; all nine are free in PubMed Central.
- **No new paper had arrived.** Two papers the status file still listed as missing were in the archive, both filed on 2026-11-25: ciprofol's Liu 2024 (PMID 38440939) and tocilizumab's Jamois 2025 (PMID 40576759); both drugs are already in the library. 32 picks and 9 report leads are still to download (`downloads.md`).
- **The 2026-11-26 and 2026-11-27 runs' pull requests (#943, #998) were still open** and conflict with master, which has overtaken them (ciprofol, tocilizumab and the others they discuss are merged). This run was built on master and supersedes both.
- **`plan.csv` was brought up to date**: 18 drugs now in the library are `done`; the drugs in open pull requests are `in_progress` with their links (imipenem #937, isavuconazole and caspofungin #1018 and #1017, Vonvendi #1019, dolutegravir #997); the duplicate rows for emicizumab and tenecteplase were removed; and the unescaped quotation marks in the posaconazole and esketamine notes, which R read but a strict CSV reader split into extra columns, were escaped.
- **Hydroxychloroquine was implemented** (Carmichael 2003, 123 adults with rheumatoid arthritis, whole blood) in its own draft pull request, #1020. Its steady-state average is the paper's; its one-compartment half-life of 42 hours is a middle phase, so accumulation and washout are drawn too fast, which its page says. Whether that is acceptable is a decision for Steven, in the pull request.
- **Primaquine is blocked on a decision**: its two sources differ 2.5-fold in apparent clearance (card `papers/digests/PMID_38773528.md`, `plan.csv`). Mihaly 1985 (PMID 4027117), an intravenous-tracer study, lies between them and is free in PubMed Central.
- **The six priority-1 biologics with no nlmixr2lib model** (recombinant factor VIIa, idarucizumab, andexanet alfa, prothrombin complex concentrate, alteplase, vilobelimab) still have no source in the archive. The leads are in the table under *Status on 2026-11-18*.

### Weekly run, 2026-11-29

- **nlmixr2lib had not moved** (e27cf73). The cross-check and candidate lists were rerun against master 2b038a4; dolutegravir, now in the library, drops out of `missing-drugs.md` and the picks.
- **No pick or report lead arrived.** All 49 papers marked missing were searched again by exact `PMID_` and `DOI_` file name, with a known file as the control. Thirteen PDFs were filed on 2026-11-27 and 2026-11-28, none of them a pick. Three of them settle rows elsewhere, not in this plan: Kim 2024 (PMID 38675160, teicoplanin, already in the library), Brekkan 2016 (PMID 26806557, a plasma-derived factor IX for the BeneFIX model Shafer asked for, a row of `papers/pending-work.csv`) and Hureau 2026 (PMID 42994620, fibrinogen in postpartum haemorrhage, the fibrinogen row's `to_obtain`). 30 picks and 9 report leads are still to download, all 30 picks free in PubMed Central.
- **Statuses brought up to date:** dolutegravir (#997), Avycaz (#933) and imipenem (#937) have merged and are `done`. Primaquine is `in_progress` in #1046 (Chotsiri 2024, Shafer's choice of 2026-11-29).
- **Chloroquine was implemented** in its own draft pull request, #1050. The source is Abd-Rahman 2020 (PMID 32415986), its whole-blood fit, chosen over nlmixr2lib's larger Höglund 2016, whose dose basis, matrix and Table 1 cannot be settled from the paper.
- **Amodiaquine is blocked** on a decision of Shafer's. It is given almost only with artesunate (ASAQ, not US-approved), and both picks are in pregnant women.
- **Mefloquine is blocked** on its pick's supplement (`PMID_30455233_sup1`): the dose basis and matrix are only there. Its cohort is pregnant women.
- **Not taken up this run:** atovaquone-proguanil, pyronaridine and sulfadoxine-pyrimethamine. They are next in plan order, and each is a two-component product, so each will meet the combination-product rule.

### Weekly run, 2026-11-30

- **nlmixr2lib had not moved** (e27cf73). The cross-check and candidate lists were rerun against master 59d48b6, which carried the 2026-11-29 run's unmerged changes (#1051) forward; this run supersedes that pull request.
- **No pick or report lead arrived.** All 49 papers marked missing were searched again by exact `PMID_` and `DOI_` file name, with `PMID_40796001.pdf` as the control (found). 29 picks and 9 report leads are still to download, all 29 picks free in PubMed Central.
- **Rilpivirine was implemented** (Aouri 2017, PMID 27799217; the oral 25 mg tablet) in its own draft pull request, #1078. Its 24-h half-life is shorter than the label's 50 h, the samples stopping by about 28 h, so washout and a missed dose are drawn too fast, which its page says.
- **Lamivudine was implemented** (Bouazza 2011, PMID 21576443; 580 children, adults by weight) in its own draft pull request, #1079.
- **Doravirine is blocked on papers**: its pick, Vaddady 2020, prints no parameters (they are in Table S1), and the model it re-estimates, Yee 2019 (PMID 30745394), is not in the archive; requested in `papers/pending-work.csv`.
- **Efavirenz was passed over**: the raltegravir pull request (#1077) records that the archive holds no complete efavirenz model and requests Csajka 2003 (PMID 12545140).
- **Statuses brought up to date:** bictegravir (Biktarvy, #1068) and raltegravir (#1077) are `in_progress`.
- **Pyronaridine and sulfadoxine-pyrimethamine** stay `planned` and were skipped again: neither is US-approved, and each is given only in combination (Pyramax; Fansidar), so whether to include them at all is a decision for Steven under the combination-only rule.

### Weekly run, 2026-12-01

- **nlmixr2lib had not moved** (e27cf73). The cross-check and candidate lists were rerun against master 8e5c9ab, which carried the 2026-11-30 run's unmerged changes (#1080) forward; this run supersedes that pull request and the 2026-11-29 one (#1051).
- **Three papers arrived**, all filed on 2026-11-30 under `PMID_` names and all already used by drugs built from copies Shafer supplied in session: moxifloxacin's Willmann 2019 (PMID 31310051), levofloxacin's Tao 2026 (PMID 42003577) and cefuroxime's Schouwenburg 2026 (PMID 41182478). The other 46 papers marked missing were searched again by exact `PMID_` and `DOI_` file name, with `PMID_40796001.pdf` as the control (found). 22 picks and 9 report leads are still to download, all 22 picks free in PubMed Central.
- **No drug was implemented.** The next two drugs in plan order that nobody else is on are both blocked on a decision of Steven's:
  - **Atazanavir**: its pick, Hong 2011 (PMID 21930880, read on the PDF), does not reproduce its own Table 5 adult exposures by superposition (the steady-state peak about 40% low). The alternative is Kengo 2025 (PMID 40796001), whose supplement is not archived. The question is on Hong's card.
  - **Kaletra**: its pick, Schipani 2012, already carries an open `[decision]` on its card about its combined clearance equation.
- **Statuses brought up to date:** primaquine, tenofovir (as tenofovir alafenamide's metabolite), emtricitabine, nevirapine and zidovudine are in the library and `done`; darunavir (#1112), amoxicillin (#1113), furosemide and allopurinol (#1115) are `in_progress`. Pyronaridine and sulfadoxine-pyrimethamine stay `planned`, skipped again on the combination-only question; efavirenz stays waiting for Csajka 2003.

### Weekly run, 2026-12-02

- **nlmixr2lib has not moved** (e27cf73). The cross-check was rerun against master 4f50bbb, which this run's branch merges with the 2026-12-01 run's #1117 (still open; superseded by this run's pull request).
- **Eight papers arrived**, all filed on 2026-12-01 under `PMID_` names. The control file, `PMID_40796001.pdf`, was found.
  - Picks: ritonavir's Mensing 2017 (PMID 27662429) and Tsirizani 2025 (PMID 41004270), ciprofloxacin's Guo 2022 (PMID 35262847), polymyxin B's Tang 2023 (PMID 37106370) and atazanavir's van Dyk 2026 (PMID 42467063).
  - Report leads: PMIDs 1976063, 8513955 and 8888072.
  - Ciprofloxacin and polymyxin B were already built from copies read in PubMed Central.
  - A new pick, amphotericin B deoxycholate's Le 2019, was given PMID 30420478 (PMC6355582).
- **Clopidogrel was implemented** from Danielak 2017 (PMID 28914344), plotted with its active H4 thiol metabolite, in #1163.
  - CYP2C19 intermediate and poor metabolisers take the source's *2 carrier factor.
  - Its H4 peak runs 2.8-fold below the Plavix label's at 75 mg daily, though its AUC is its source's. That is a `[decision]` on the card.
- **Ritonavir is blocked** on a decision for Steven. Both new picks are booster-dose fits: 100 mg with paritaprevir in hepatitis C, whose covariate sizes are in an unarchived supplement; and children whose ritonavir exposure depends on the companion protease inhibitor. Neither describes Norvir's own disposition.
- **Mefloquine and amodiaquine are blocked** on decisions for Steven:
  - **Mefloquine:** pregnant women with the dose basis only in a supplement, or young children on a non-US combination.
  - **Amodiaquine:** whether a non-US combination component is included at all.
- **Statuses brought up to date:**
  - `done`: 18 drugs now on master.
  - `in_progress`: atazanavir #1159, efavirenz #1144, zanamivir #1133, rilpivirine #1078, chloroquine #1050, and Augmentin and desvenlafaxine #1158.
  - `blocked`: tigecycline, daptomycin, ertapenem, aztreonam, flucytosine and acyclovir, each on the paper recorded in `papers/pending-work.csv` or its request.

## Outpatient priorities by US use (2026-12-02)

Steven L. Shafer asked for a list of the outpatient drugs nlmixr2lib models that stanpumpR still lacks, with each drug's category, whether a definitive population model exists, and how many people take it, "to prioritize those drugs that will be most important to clinicians and patients". `data-raw/outpatientPriorities.R` writes it to `outpatient-nlmixr2lib-priorities.csv` at the repository root (left out of the built package).

- **Use** is from AHRQ's Medical Expenditure Panel Survey 2024 (Prescribed Medicines file HC-254A, population from HC-256): the people in the US civilian noninstitutionalized population, 339.8 million, who filled at least one prescription containing the ingredient. These are the figures ClinCalc DrugStats publishes for its Top 300, and the script reproduces them (atorvastatin 29,693,563 against ClinCalc's 29,693,562); MEPS itself goes further down the list. An estimate from fewer than 100 sample persons is marked imprecise.
- **MEPS names a drug only when enough sampled people take it.** Of the drugs in `docs/nlmixr2lib/candidate-drugs.csv` not yet in the library, 52 are named in MEPS 2024; the rest (mostly oncology, biologics given in clinics, investigational and rarely used drugs) are below its reporting and are not in the list. The script stops if MEPS names a candidate, under its own name, its name less a salt or ester, or a route-qualified form, that has neither a judgment nor a stated reason in `outpatient-priority-exclusions.csv`.
- **One drug, every product MEPS names it under.** MEPS files some drugs under route-qualified names ("BETAMETHASONE TOPICAL" beside "BETAMETHASONE-CLOTRIMAZOLE TOPICAL"), so a judgment's `meps_key` lists every key whose users are counted, each person once (Devin's review of PR 1168, 2026-12-02).
- **Only the product the model describes.** Where nlmixr2lib's model is of one product among several (testosterone cypionate among the testosterone gels, enanthate and Jatenzo), `product_pattern` picks the fills MEPS names as that product, and the people not yet modelled are those; fills named only by the ingredient are left unallocated. Mometasone's model is of an inhaled product and MEPS 2024 names no inhaled mometasone, so it counts none, which is a limit of the survey, not a finding of no use (Devin's review of PR 1179).
- **Rank** is ClinCalc's for the ingredient, looked up by the drug's own name (clobetasol, not its MEPS key `clobetasoltopical`; Devin's review of PR 1179), then by its first MEPS key.
- **Order:** systemic drugs first, by the people not yet modelled (for dextroamphetamine and ritonavir, only the products the library does not already cover), then the drugs the 2026-11-15 rule left out of the library (inhaled, topical, ophthalmic, vitamins), for completeness.
- **Category** is the Multum therapeutic class MEPS assigns.
