# New drug candidates, and the papers for coming drugs

<!-- Written 2026-12-01 by the library-expansion session, at Steven L. Shafer's request: "Keep building the list of drugs and papers that might prove valuable ... What we identify as useful should have the imprimatur of peer review." -->

The papers for these drugs, and for every planned or blocked drug of `plan.csv`, are in `paper-requests.csv` beside this file. Each paper is peer-reviewed primary research in PubMed (reviews, letters, case reports, PBPK and model-based meta-analyses, animal studies and regulatory reviews excluded), checked against PubMed's metadata, with no paper by Gideon Koren. `priority` is 1 when the paper would let a model be built, 2 when it supplies a piece a model needs (a bioavailability, a renal term, an intravenous disposition) and 3 for a comparison. `has_card` says whether the archive already holds the paper (a digest card exists); `already_pending` whether `papers/pending-work.csv` already asks for it. The list is a guide for the Paper Management session, not a commitment: a drug here is added to `plan.csv` only on Shafer's decision.

Many of these leads came from nlmixr2lib, the model library maintained by Richard Hooijmaijers, Matthew Fidler, Bill Denney and Kiranmayi Vedantham (`docs/nlmixr2lib/README.md`): its citations were used to find papers, and every paper was then checked in PubMed. Its files are never copied or uploaded.


## Drugs chosen from nlmixr2lib's list of drugs stanpumpR lacks

Not in plan.csv and not in the Drug Library on origin/master (1ecf030e). Best paper = the first, priority-1 row in docs/library-expansion/paper-requests.csv; every PMID was checked with PubMed's metadata.

## Perioperative, anaesthesia and ICU
- tapentadol: oral opioid analgesic used after surgery. Xu 2010, PMID 20818833 (IR, 1827 subjects); Huntjens 2016, PMID 26798023 (ER).
- nefopam: non-opioid IV analgesic used in European perioperative care. Djerada 2014, PMID 24252055 (48 elderly postoperative patients, IV, measured GFR).
- amisulpride: IV amisulpride (Barhemsys) is an FDA-approved PONV drug. No IV population model was found; the best is oral, Li 2023, PMID 37731733 (921 adults, renal function on CL), priority 2.
- granisetron: 5-HT3 antiemetic. Only the transdermal system has a model: Li 2023, PMID 37435499 (priority 2).
- metoclopramide: antiemetic and prokinetic. Only a paediatric model: Ge 2020, PMID 32324313 (priority 2).
- aminocaproic acid: antifibrinolytic in cardiac surgery. Butterworth 1999, PMID 10360861 (adults at CABG, compartmental; small groups).
- ticagrelor: P2Y12 inhibitor that surgeons and anaesthetists have to time around surgery. Astrand 2019, PMID 30414387 (parent and active metabolite, platelet PD).
- dalteparin: LMWH for thromboprophylaxis; already pending in the anticoagulant registry. Only a paediatric model: Damle 2021, PMID 32827160 (priority 3).
- misoprostol: postpartum haemorrhage and labour induction, beside the library's oxytocin and methylergonovine. Vorontsova 2022, PMID 35587540 (47 women, vaginal and buccal).
- nalmefene: opioid antagonist (IV and intranasal products for overdose reversal). Kyhl 2016, PMID 26483076 (243 healthy subjects, oral; the IV/IN input would need another source).
- octreotide: ICU use for variceal bleeding and in endocrinology. Glatard 2025, PMID 40418492 (SC depot and immediate-release; priority 2).
- brexanolone: IV infusion for postpartum depression. Wald 2022, PMID 35869362 (priority 2).

## Antimicrobials
- ampicillin (with sulbactam): one of the most widely used IV beta-lactams and a surgical prophylaxis agent. Soto 2014, PMID 24102758; Reeder 2023, PMID 36920230 (intraoperative redosing).
- benzylpenicillin: penicillin G, IV and IM. Yoo 2025, PMID 40391929 (72 healthy adults, IV and IM).
- cefotaxime: third-generation cephalosporin used mainly in neonates. Leroux 2016, PMID 27572399 (paediatric; priority 2).
- ceftaroline: anti-MRSA cephalosporin. Das 2019, PMID 30380060 (951 subjects, 21 studies).
- cefiderocol: carbapenem-resistant gram-negative infections. Kawaguchi 2021, PMID 33257454; Kawaguchi 2018, PMID 29038272 (renal function).
- dalbavancin: long-acting lipoglycopeptide. Carrothers 2020, PMID 31087630.
- tedizolid: oxazolidinone (IV and oral). Li 2021, PMID 34516243.
- isoniazid: tuberculosis, with NAT2 acetylator status. Wilkins 2011, PMID 21320152 (235 patients).
- itraconazole: oral antifungal. Abuhelwa 2015, PMID 26149987 (itraconazole and hydroxyitraconazole, two formulations, fed and fasted).
- ivermectin: widely prescribed antiparasitic. Fimbo 2023, PMID 37638539.

## Common outpatient drugs
- oxcarbazepine: common antiseizure drug (in the antiseizure registry, not modelled). Jang 2021, PMID 33737678 (618 adults).
- brivaracetam: antiseizure drug with an IV form. Schoemaker 2016, PMID 27146213 (adults).
- clobazam: antiseizure benzodiazepine. Tolbert 2016, PMID 26224203 (clobazam and N-desmethylclobazam, 153 patients with LGS).
- torsemide: loop diuretic (furosemide is in the library). Jeong 2022, PMID 35456605 (healthy Korean men, CYP2C9 and OATP1B1).
- colchicine: gout and pericarditis; narrow therapeutic index. Wright 2025, PMID 40719983 (78 people with gout).
- varenicline: smoking cessation. Ravva 2009, PMID 19916991 (1878 smokers).
- vortioxetine: antidepressant. Naik 2016, PMID 26525043 (pooled individual data, 3160 patients; PubMed tags it Meta-Analysis, but it is a population PK of pooled patient data, not a model-based meta-analysis).
- paliperidone: long-acting injectable antipsychotic (risperidone's active moiety is in the library). Samtani 2009, PMID 19725593 (1795 patients, monthly IM palmitate).

## Considered and not chosen
- bumetanide and torasemide (nlmixr2lib entries): PBPK only.
- nitroprusside: Barrett 2015 is a hemodynamic model with no plasma concentrations; the vasoactive registry already records it as having no usable model.
- flurbiprofen: Zhang 2018 carries an Expression of Concern, and flurbiprofen axetil is not a US product.
- ketoprofen: Park 2001 is in a Korean society journal and is not on PubMed.
- cafedrine/theodrenaline: Dings 2026 models hemodynamics, not drug concentrations.
- the oncology kinase inhibitors, monoclonal antibodies for chronic disease, vaccines, gene and cell therapies, QSP and MBMA entries, and environmental chemicals that make up most of the list.
