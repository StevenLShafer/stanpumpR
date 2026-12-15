# The literature corpus

Steven L. Shafer, 2026-12-14. stanpumpR's two tools, a PubMed connection and the queries that find papers bearing on its models, together make an "aspirational" list: the manuscripts a drug class's pharmacology rests on. The antiseizure drugs come first. They have among the narrowest therapeutic windows. They interact with many drugs, and they induce or inhibit their own metabolism. So they are where the pharmacokinetic interaction engine will start. That engine is a second set of advance routines built from differential equations, and it gets a session of its own. This corpus is the database it will be built from.

The second class, on Shafer's choice of 2026-12-15, is the transplant immunosuppressants (tacrolimus, cyclosporine, sirolimus, everolimus and mycophenolate) with the mould-active azoles (voriconazole, posaconazole and isavuconazole). The immunosuppressants have narrow windows, are monitored in every patient, and are cleared by CYP3A and P-glycoprotein, mycophenolate by UGT and enterohepatic recirculation. The azoles are searched beside them because they are narrow-window drugs themselves and the immunosuppressants' main inhibitors, and the antiseizure inducers (carbamazepine, phenytoin, phenobarbital) are already in the first class. The run is `data-raw/literatureCorpus.R immunosuppressants`.

**Every row is a lead to a paper, never a value.** The corpus comes from titles and PubMed's indexing, not from reading. A number enters stanpumpR only after it is read in the paper itself (`docs/adding-a-drug.md`), and a card records what the paper says (`papers/digests/README.md`). A paper by Gideon Koren is listed with `koren` TRUE, so that it is never obtained and never used (AGENTS.md).

## How it is built

`data-raw/literatureCorpus.R <class>` asks PubMed's E-utilities (`eutils.ncbi.nlm.nih.gov`; three requests a second, NCBI's limit without a key) for each drug of the class, by name in the title or abstract, in humans, across thirteen topics:

| topic | what it finds | within pharmacokinetics |
|---|---|---|
| `popPK` | population models: NONMEM, nonlinear mixed effects | no |
| `pk` | pharmacokinetics at all | - |
| `interaction` | drug interactions, inducers, inhibitors, coadministration | yes |
| `supplementFood` | herbal products, dietary supplements, grapefruit, St John's wort, food effects, alcohol, smoking | yes |
| `genetic` | pharmacogenetics: genotypes, alleles, and the class's own genes (antiseizure: HLA-B, CYP2C9, CYP2C19, CYP3A5, UGT1A4, UGT2B7, ABCB1; immunosuppressants: CYP3A5, CYP3A4, P450 oxidoreductase, ABCB1, ABCC2, SLCO1B1, UGT1A9, UGT2B7, IMPDH1, IMPDH2, CYP2C19, CYP2C9, PXR) | no |
| `pregnancy` | pregnancy, postpartum, lactation | yes |
| `pediatric` | neonates, infants, children, adolescents | yes |
| `elderly` | older adults | yes |
| `organImpairment` | renal and hepatic impairment, dialysis, critical illness, ECMO, obesity | yes |
| `autoinduction` | autoinduction, time-dependent clearance, mechanism-based and time-dependent inhibition | no |
| `enzymeKinetics` | Ki, kinact, Km and Vmax, human liver microsomes and hepatocytes, recombinant CYPs and UGTs, IVIVE, PBPK | no |
| `monitoring` | therapeutic drug monitoring and reference ranges | no |
| `qtHerg` | the QT interval and hERG | no |

The last column says whether the topic is asked only among pharmacokinetic papers. Genetics, autoinduction, enzyme kinetics, monitoring and the QT interval are of interest in themselves:
- **Enzyme kinetics** is where a mechanistic interaction model's constants come from, mostly human in-vitro systems that a pharmacokinetic search would drop.
- **Autoinduction** is often not called an interaction.

A drug whose literature is mostly about another use is searched within the class's use. The benzodiazepines and barbiturates are searched within seizures, and everolimus within tuberous sclerosis. Otherwise midazolam's thousands of anaesthesia and CYP3A-probe papers would swamp the class; they belong to the anaesthesia corpus.

A name that is mostly laboratory work is asked only beside patients, recipients, volunteers or a transplant: rapamycin, FK506 and cyclosporin, whose records are largely mTOR, FKBP and mitochondrial cell biology. The clinical names (sirolimus, tacrolimus, cyclosporine, ciclosporin) and the brand names are asked as they are.

Set `LITERATURE_CORPUS_CACHE` to a file name and the script keeps what PubMed returned, so a change to the scoring or tiers reruns in seconds. The search is dated. A run with no cache file searches PubMed and records the date; a run with an existing cache file reuses that search and its original date; delete the file to search afresh and find what PubMed has indexed since. The cache records its class, and a cache for another class is refused, so use one file per class.

## What each class directory holds

- **`corpus.csv`**: one row per PMID, with:
  - the record's identifiers (`doi`, `pmcid`) and its year, first author, title and journal;
  - the drugs and topics it matched, its `score` and its `tier`;
  - flags for reviews, case reports and Koren;
  - its digest `card`, whether `papers/pending-work.csv` already asks for it, and whether nlmixr2lib transcribed it (`docs/nlmixr2lib/`).
- **`coverage.csv`**: by drug and topic, how many records PubMed holds and how many have a card.
- **`to-obtain.csv`**: the papers to get first, in tier order. These are population models, or records that score 5 or more, with no card and no case report. A case report is one PubMed types as one, or whose title says "case report" or "a case of", since a recent record may not be typed yet.
- **`nlmixr2lib.csv`**: every row of nlmixr2lib's lists (`docs/nlmixr2lib/`) that names a drug of the class. That is its models of the drug, with whether the card records the variability, and its interactions, genetic covariates, autoinduction, pharmacodynamic interactions and QT models. `inCorpus` says whether the PubMed search found the same paper. A paper it did not find is one the queries missed, worth checking by hand. `koren` marks a model whose reference names Gideon Koren (`docs/nlmixr2lib/koren-models.csv`): never obtained, never used.
- **`summary.md`**: the counts, the nlmixr2lib lists, and the drug-by-topic table with cards in brackets.

**Tiers.** These order the papers for the interaction engine:
1. A population model that bears on interactions, autoinduction or the patient (genetics, pregnancy, children, the elderly, organ impairment).
2. Any other population model.
3. Autoinduction or enzyme kinetics without a population model.
4. Interactions, genetics or special populations.
5. Everything else.

A review drops one tier. It is where the primary papers are found, not one of them.

## For Paper Management

`to-obtain.csv` is the list to work from, tier 1 first. Check the archive before obtaining a paper, since some may already be there unread. A paper with a `pmcid` has a free copy in PubMed Central. Write what each paper says into its card, following `papers/digests/README.md`, which asks for:
- the variability;
- the interactions, with supplements and foods;
- the genetic factors;
- the QT interval and hERG.
