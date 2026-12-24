# The open questions of the 2026-12-16/21 digest runs

Written 2026-12-23 by the Paper Management session, from the 832 cards recovered in
[#1383](https://github.com/StevenLShafer/stanpumpR/pull/1383) (runs `20261216` and `20261221-2105`).
Step 7 of the paper-archive skill: the cards' `open_questions:` read and the `[decision]` entries put
to Steven L. Shafer. **None of these questions had reached him**, because both runs died before
committing and the cards sat in one laptop's worktree for five days.

Counts: **1,727 open questions in 723 of the 832 cards** — 315 `[decision]`, 360 `[check]`,
1,052 `[source]`. Every one of the 315 decisions is a distinct text; none is a duplicate of another.
They are not repeated here one by one (they are in the cards, which is where a concurrent session will
meet them); this document groups them so they can be decided in batches rather than 315 at a time.

The corpus the two runs worked through is the antiseizure literature corpus, which is why
carbamazepine (115 decisions), phenytoin (99), phenobarbital (89), valproate (86), lamotrigine (45) and
topiramate (29) dominate.

---

## 1. Eighteen PDFs were filed under the wrong PMID (fixed 2026-12-23)

**This was the one item that is not a modelling decision, and it was the most consequential.** It was
also Paper Management's own to fix rather than Shafer's, once he had given the go-ahead.

Eighteen cards reported that the PDF did not hold the paper its filename named. Every one was then
confirmed by reading the PDF's own first page, and every destination PMID against PubMed; the cards
were right about the file's contents in all eighteen cases. In every case where a card named the
paper's true PMID, no file under that true name existed in the archive.

So the archive believed it held eighteen papers it did not hold, and held eighteen papers that were
invisible, filed under names nobody would ever look up. Eighteen cards were attached to the wrong
stem, which is how a card named `PMID_59311.md` came to describe Rodrigues 2020.

| filed as | actually contains | true PMID |
|---|---|---|
| `PMID_10506872` | Stöllberger & Finsterer 2023, *Eur J Intern Med* 118:6-13 | 37541924 |
| `PMID_10604819` | Gammaitoni 2018, *Clin Ther* 40:1338-1346 | 29941151 |
| `PMID_11180020` | Villanueva 2016, perampanel in adolescents | 27595590 |
| `PMID_11738014` | Yamamoto 2023, *Brain Dev* 45:285-292 | 36759254 |
| `PMID_15190386` | Xu 2006, *Mol Pharmacol* 69:56-65 | 16207822 |
| `PMID_19412474` | Baulac & Leppik 2007, *Epilepsy Res* 75:75-83 | 17553670 |
| `PMID_2091264` | Wilson & Wilkinson 1973, *J Pediatr* 83:484-489 | 4725155 |
| `PMID_23373097` | Lazorwitz 2017, *Contraception* 95:571 | 28288788 |
| `PMID_2355512` | Appleton 1991, *Am J Obstet Gynecol* 165:907-913 | 1951552 |
| `PMID_24554646` | Silverman 2018, *Pain Med* 19:419-428 | **duplicate** of 28525632 |
| `PMID_29210977` | Dahlin 2010, *Pediatr Neurol* 43:231-235 | 20837299 |
| `PMID_29955442` | Bouw 2021, *Epilepsy Res* 171:106567 | 33607532 |
| `PMID_31582605` | Mehrotra 2016, *Drug Metab Dispos* 44:924-933 | 27079249 |
| `PMID_59311` | Rodrigues 2020, *Drug Metab Dispos* 48:205-216 | 31879282 |
| `PMID_7332730` | Yamamoto 2014, *Epilepsy Behav* 34:124-126 | 24742983 |
| `PMID_7450925` | Ben Mahmoud 2017, *Rev Neurol* 173:159-163 | 28320517 |
| `PMID_8412467` | Köhle & Bock 2009, *Biochem Pharmacol* 77:689-699 | 18606396 |
| `PMID_995305` | Liporace 2004, *Epilepsy Behav* 5:102-105 | 14751214 |

The papers the eighteen stems name are therefore **still unobtained**, and several are wanted: PMID
10604819 is Contin 1999, the felbamate-on-clobazam interaction study that two of this run's
interaction decisions (§3) turn on.

The content does not sit near the stem in date or subject, so this is not a near-miss in matching: it
looks like the fetch step resolving a PMID to the wrong article. **Worth finding the cause before the
next download batch**, or the eighteen become more.

**Corrected and done, 2026-12-23**, on Shafer's go-ahead — which it needed, because the archive is
read-only except through its `_build` scripts and the one hand edit the skill allows is renaming a
*"needs a look"* PDF, a file the filer declined to place at all. These eighteen were already filed, so
they fell outside that exception, and no `_build` script corrects an already-filed name.

Before anything was renamed, all eighteen were confirmed against the PDFs' own first pages, and every
destination PMID against PubMed. That caught three things this section had wrong:

- **`PMID_24554646.pdf` was not a misfiling but a duplicate.** It is Silverman 2018, already correctly
  filed as `PMID_28525632.pdf` — same byte length, different checksum, so the pipeline's "same paper
  differently stamped" case. It went to the Recycle Bin through `_build/recycle.py` with an entry in
  `recycled_log.json`, and its duplicate card was dropped; the correctly-named pair stands. So the
  count is **17 renames and one duplicate**.
- **Two of the cards' guesses about the displaced paper were wrong**, both where the card said the
  corpus metadata was empty and asked for a lookup: PMID 19412474 is Wilfong and Willmore's zonisamide
  review (*Neuropsychiatr Dis Treat* 2006;2:269-80) and PMID 29955442 is Marvanova's AED
  pharmacokinetics review (*Ment Health Clin* 2016;6:8-20).
- **The `papers/pending-work.csv` rows this section asked for are not wanted.** All eighteen displaced
  papers were already on the corpus to-obtain list with no card against them, in both the antiseizure
  and immunosuppressant corpora, so the queue already wants every one; rows would have duplicated that
  in a file whose rows are never deleted. Nothing had to be "put back" either — the stems never left
  the list.

Each card now names its true PDF, carries the true PMID, and ends its misfiling question with a
RESOLVED note giving the displaced paper, so the next reader does not re-raise it.

**Two of the eighteen displaced papers are tier 2, and both bear on the surveys in #1379**: PMID
24554646 is Dolton 2014's voriconazole population pharmacokinetics, which is the CYP2C19 question of
§3's companion survey, and PMID 31582605 is Yano 2019, whose own abstract reports tacrolimus oral
clearance by CYP3A5 genotype in liver and intestine — the tacrolimus survey's subject.

Neither was in the archive at all: the file bearing Dolton's number held Silverman 2018 and the one
bearing Yano's held Mehrotra 2016. That is what made the misfiling expensive rather than merely untidy.
Because a file stood at each of those names, the archive counted both papers as obtained, so neither
showed up as missing while the surveys were being written — and a survey cannot ask for a paper its
own archive believes it already has.

---

## 1a. Why it happened, what now stops it, and the twenty-four more

Written the same day, after the eighteen were fixed.

### The cause

Every one of the eighteen arrived in `C:\dev\Pending Uploads` **already named `PMID_<wrong>.pdf`**,
and `_build/filing_log.json` records the same reason for each: `how: "named PMID_<n>"`. None came from
the archive's own fetchers — not one of the eighteen appears in `pmc_fetch_log.json` or
`unpaywall_fetch_log.json`, both of which check what they downloaded (`title_overlap`,
`author_on_page`). They were hand-downloaded during the antiseizure corpus work of 2026-12-15, and
every one holds **a different paper from that same corpus**: a cannabidiol review, a fenfluramine PK
study, a perampanel exposure-response, a levetiracetam TDM paper. A wrong PMID resolved at a publisher
would return the wrong article or nothing; a sibling from the same reading list is an alignment error
upstream of the archive, in whatever named the files.

**What let it through is in the archive, and that is the fixable part.** `identify()` in
`_build/file_downloads.py` began with

```python
if r and not why.startswith("named"):
```

— so *every* sanity check, the erratum and page-count guards included, was skipped for a file that
arrived already named `PMID_<n>.pdf`, and `identify_any()` returned on the name alone without opening
the file. The comment said so outright: *"a file already named PMID_ is taken as named."* That path is
more than half the archive — **3,605 of the filing log's 5,575 entries, 3,182 of them from the
inbox** — while the `DOI_<doi>.pdf`
path beside it confirms the DOI at Crossref *and* on page 1 and fails closed when PubMed cannot be
reached. It was the one door with no lock.

The queue then made it worse rather than catching it: `downloaded_at` for seventeen of the eighteen is
the same instant, `2026-12-15T16:43:26Z`, one of two bulk reconciliations that marked 722 and 730 rows
`done` that day on the strength of *a file of that name existing*. So the wrong name did not merely
mislabel a PDF; it told the archive the wanted paper had arrived.

### The guard

`named_content_check()` (`_build/file_downloads.py`, 2026-12-23) now reads pages 1-2 of a file that
arrives named `PMID_<n>.pdf` and tries to confirm the claim four ways — the expected DOI printed on the
page, four or more informative title words and most of them, the first author's surname with the year,
or the journal's own words with the year. `requested_ref()` already fetches all of that from PubMed for
every queue-requested PMID, so the check costs one `pdftotext` and nothing else.

It **refuses on proof only**: the page cites a year later than the paper's own, and no paper can cite
the future. Everything else files as before, with `CONTENT NOT CONFIRMED` recorded in the filing log's
`how` field instead of a silent pass.

Measured over all 3,608 by-name filings in the archive, and the three figures account for every one of
them. **3,462 pass**: 3,446 confirmed — 2,543 by the DOI, 366 by the author and year, 290 by the
journal and year, 247 by the title — plus 15 for which neither a DOI nor a title is known anywhere and
1 with no text layer, where the guard has nothing to check against and says so. **143 reach the year
test**, having matched nothing: of those **37 are refused** — 29 of the 37 have since been resolved
against PubMed and every one of the 29 is genuinely the wrong paper, while the remaining 8 are leads
nobody has read yet — and the other **106 file with `CONTENT NOT CONFIRMED`** — 72 of them print the expected year on
the page and are the right paper, an old scan whose journal name is an abbreviation and whose DOI the
publisher never minted, which is exactly why a bare "nothing matched" may not refuse. **3 have no text
extract** for the measurement to read; the guard itself reads the PDF, so it would judge those too.
Three calibration traps are recorded in
the code because each produced a false refusal when it was first measured: an element DOI printed with
an en dash where PubMed holds a hyphen (six AAC papers); a title too short to be evidence
(*"[The liver and metabolism of drugs]"* leaves `{liver, metabolism}`, which a lamotrigine-and-breast-
feeding paper also prints — three of the known misfilings were *confirmed* by that accident on the
first run); and "Horizon 2020" on a funding page, which reads as the future (Warnaby 2017).

Tests: `_build/test_named_check.py`, on the real archived PDFs, four of them asked for under both the
PMID they used to carry and their own.

### Twenty-four more candidates, not yet acted on

Three independent passes over the archive — the new guard over every by-name filing, a content sweep
of the pipeline's own text extracts against the corpora and the queue, and a grep of all 4,650 cards
for a misfiling flag — between them name **24 files whose content may not be what their name says**,
beyond the eighteen. Only two are named by all three passes, and fourteen by exactly one, so no single
pass is sufficient. The card column under-counts, and knowing why matters for anyone repeating this:
the census greps the cards for a fixed set of phrases (MISFILED, "wrong PMID", "is not PMID" and their
kin), and a card states the mismatch in whatever words its session chose — PMID 433368's reads *"The
archived file is named PMID_433368.pdf but its content is Ventura 2018"*, which names the fault
exactly and matches none of those phrases. So a card may have caught a misfiling the column does not
credit it with and the real number is a floor rather than a count: 1,054 extracts could not be
checked at all, having neither a known title nor a printed DOI, and those are precisely the old,
scanned, foreign-language papers where this failure hides.

| PMID the file is filed under | named by | what page 1 looks like |
|---|---|---|
| 433368 | guard, sweep | Ventura S et al., *Citrus aurantium*, Food Chem Toxicol 121 (2018) |
| 1053113 | guard | Fukuoka N et al., phenytoin dose adjustment in Japanese patients, Ther Drug Monit |
| 2355513 | card | the card says it is not Gomita 1990 |
| 3239295 | guard, sweep | Pressler RM et al., bumetanide for neonatal seizures (NEMO) |
| 3792943 | card | the card says it is not PMID 3792943 |
| 4007764 | card | You L, steroid hormone biotransformation, Chem Biol Interact 2004 (PMID 15135080) |
| 6849748 | guard, sweep, card | Paul KB et al., triclosan, Toxicol In Vitro 2013;27:2049-2060 (PMID 23899473) |
| 7198732 | guard, sweep | McDermott CA et al., lorazepam in critically ill neonates |
| 10383540 | guard, sweep, card | Matsubara T, Drug Metab Pharmacokinet 17(5):379-394 (2002) |
| 10548035 | guard, sweep | Drug Metab Pharmacokinet 29(4):341-347 (2014), tacrolimus in obese patients |
| 10763447 | sweep | Singh D, Kennedy DH, gabapentin for postherpetic neuralgia, Clin Ther |
| 15012174 | guard, sweep | Int Immunopharmacol 124 (2023) 110866, tacrolimus dosage optimization |
| 15227289 | guard, sweep | Kant S et al., Core Curriculum in Nephrology 2022 |
| 15981957 | card | the card says it is not Romano-Moreno 2005 |
| 16487217 | sweep, card | Mahmoud S et al., Eur J Med Chem 320 (2026) 119324 |
| 16871107 | card | the card says the PDF is unrelated to pharmacology |
| 17516704 | card | Verrotti A et al., eslicarbazepine acetate, Epilepsy Res 2014;108:1-10 |
| 21416779 | guard | Seizure 51 (2017) 22-26 |
| 22064545 | sweep | J Antimicrob Chemother 2023;78:2886-9, isavuconazole in paediatric cancer |
| 22606944 | guard, card | Kaszewska M et al., cannabis-based medicines, Biomed Pharmacother |
| 24487080 | card | the card says it is not PMID 24487080 |
| 31462352 | sweep | Birnbaum AK, PK of antiepileptic drugs in elderly nursing home residents |
| 38675145 | card | Chu-Shore & Thiele, Semin Pediatr Neurol 2010;17:214-223 |
| 40796001 | card | **probably not a misfiling**: the card's wording is about a parameter, not the file |

Each needed its PDF read and its true PMID confirmed in PubMed before
anything moved, as the eighteen did; four of the twelve files that looked wrong on page 1 turned out to
be right once the whole extract was read, because a scanned journal page often opens with the tail of
the preceding article (Fagan 1982's propranolol letter begins 4,351 characters in, on the same BJCP
page as somebody else's). **A page-1 mismatch is a lead, not a finding.** Of the twenty-four, eleven
already have cards written from the actual content — the digest sessions noticed and said so, one card
opening *"MISFILED. The PDF is …"* — which is how half of this list was found, and also how long an
unacted-on card can sit.

### Checked, 2026-12-23: twenty-two of the twenty-four were wrong, and a twenty-third was found

Every one of the twenty-four was resolved against PubMed. **Two are correctly filed** and the flags
were mine or the card's, not the archive's: PMID 16871107 is Chen L & Baker MD's paper on racial and
ethnic differences in urinary tract infections in febrile infants (Pediatr Emerg Care 2006;22:485-7),
which is what the file holds — the card said only that it is unrelated to pharmacology, which is a
question about why it was ever queued, not about its name; and PMID 40796001 prints its own DOI,
10.1002/bcp.70195, on page 1, the card's "misfiled" wording being about a parameter in the text layer.

The other **twenty-two were wrong**: twenty-one are renamed and one is deliberately held (below). A
**twenty-third surfaced in the doing**: the destination
for one of them, `PMID_15533655.pdf`, was already occupied — by Beers JL, Fu D & Jackson KD's paper on
cytochrome P450-catalysed metabolism of cannabidiol to 7-hydroxy-cannabidiol (Drug Metab Dispos
2021;49:882-891, PMID 34330718), itself filed under a 2004 Brain & Development PMID. It was filed the
same way on the same day, `how: "named PMID_15533655"` from the same inbox, and **none of the three
passes had named it**: the guard passed it on the title, Kosaki's *"A major influence of CYP2C19
genotype on the steady-state concentration of N-desmethylclobazam"* scoring 0.75 against a paper that
prints CYP2C19 and clobazam because that is the same interaction. So the title rule was tightened
again — a title now confirms only where four or more of its words appear **in a row**, scattered words
being no evidence — and on that rule the whole-archive measurement refuses 37 rather than 18, naming
eight further files nobody has looked at yet (PMID 843422, 2192109, 4044506, 9129559, 15863976,
15932953, 19079370, 20497746). The archive's problem is larger than this list.

One of the twenty-two was not a misfiling but a duplicate: `PMID_10548035.pdf` and the correctly named
`PMID_24670405.pdf` are the same paper differently stamped (904,112 against 904,516 bytes, Sawamoto's
tacrolimus-in-obesity paper), so it went to the Recycle Bin with its row in `recycled_log.json`, as
`PMID_24554646.pdf` did earlier the same day.

| filed as | renamed to | what the file holds |
|---|---|---|
| 433368 | 30172847 | Ventura S et al., *Citrus aurantium* and lamotrigine in rats, Food Chem Toxicol 2018 |
| 1053113 | 19077928 | Fukuoka N et al., phenytoin dose adjustment in Japanese patients, Ther Drug Monit 2009 |
| 2355513 | 42486344 | Guo HL et al., individualized perampanel dosing, Eur J Pharm Sci 2026 |
| 3239295 | 25765333 | Pressler RM et al., bumetanide for neonatal seizures (NEMO), Lancet Neurol 2015 |
| 3792943 | 27155371 | Tocchetti GN et al., intestinal MRP2, Toxicol Appl Pharmacol 2016 |
| 4007764 | 15135080 | You L, steroid hormone biotransformation, Chem Biol Interact 2004 |
| 6849748 | 23899473 | Paul KB et al., triclosan and xenobiotic nuclear receptors, Toxicol In Vitro 2013 |
| 7198732 | 1538303 | McDermott CA et al., lorazepam in critically ill neonates, J Pediatr 1992 |
| 10383540 | 15618690 | Matsubara T, drug interaction in drug development, Drug Metab Pharmacokinet 2002 |
| 10763447 | 12852705 | Singh D & Kennedy DH, gabapentin for postherpetic neuralgia, Clin Ther 2003 |
| 15012174 | 37678026 | Wang CB et al., tacrolimus dosing in lupus, Int Immunopharmacol 2023 |
| 15227289 | 35440396 | Kant S et al., immunosuppression in kidney disease, Am J Kidney Dis 2022 |
| 15533655 | 34330718 | Beers JL et al., cannabidiol to 7-OH-cannabidiol, Drug Metab Dispos 2021 |
| 15981957 | 17851036 | Snoeck E et al., intravenous levetiracetam in children, Epilepsy Res 2007 |
| 16487217 | 42762592 | Mahmoud S et al., imidazole-2-thione anticonvulsants, Eur J Med Chem 2026 |
| 17516704 | 24225327 | Verrotti A et al., eslicarbazepine acetate, Epilepsy Res 2014 |
| 21416779 | 28763744 | Mei S et al., genetic polymorphisms and valproate, Seizure 2017 |
| 22064545 | 37864491 | isavuconazole in paediatric cancer patients, J Antimicrob Chemother 2023 |
| 22606944 | 41138659 | Kaszewska M et al., cannabis-based medicines, Biomed Pharmacother 2025 |
| 24487080 | 15533655, **held** | Kosaki K et al., CYP2C19 and N-desmethylclobazam, Brain Dev 2004 |
| 31462352 | 17433926 | Birnbaum AK, antiepileptic drugs in nursing home residents, Int Rev Neurobiol 2007 |
| 38675145 | 21183127 | Chu-Shore CJ & Thiele EA, new drugs for pediatric epilepsy, Semin Pediatr Neurol 2010 |

Sixteen of the cards were on master and moved with their PDFs, each carrying a RESOLVED note naming
the displaced paper. **Five did not, and one of those is a collision that has to be settled before the
running digest batch's pull request merges**: `C:\dev\stanpumpR-digests` on `digests/working` holds
cards for the Beers, Singh, Wang, Bury and Birnbaum papers under the OLD stems (`PMID_15533655.md`,
`PMID_10763447.md`, `PMID_15012174.md`, `PMID_22064545.md`, `PMID_31462352.md`), written by run
`20261222-2025` before these renames. `cards.py` overlays the run's own paths onto master's tree, so
its `PMID_15533655.md` — the Beers paper — would overwrite the Kosaki card this commit puts there.
The run was at batch 477 of 1,730 when the renames were made and commits after every batch, so its
worktree was not touched: a `git mv` there races the run's own commit for the index lock, and a lost
race can cost a batch's card.

**Steven L. Shafer, 2026-12-23: "Let it's cards land first"**, then, on being shown what `cards.py`
actually does, **"Revert that one"** and **"Continue the run"**. So the run finishes undisturbed and the
collision is removed from the other end instead.

Renaming those five cards in the worktree was considered and is the one thing that must not be done.
`push_cards()` runs at the END of a run with every path it committed, and `_commit_on_master()` does
`git rev-parse HEAD:<path>` for each and **returns None if any is missing**, so a rename would make the
run abandon its branch commit and push nothing at all — about 1,700 cards stranded on
`digests/working`, which is exactly the failure that stranded 832 of them for five days. Editing the
cards' contents in place is safe, and the run would re-commit them, but it does not remove the
collision.

What was done instead: **the Kosaki rename was reverted**. `PMID_15533655.pdf` is gone again, Kosaki's
paper is back at `PMID_24487080.pdf` with its card at `PMID_24487080.md` (its `pmid:` still 15533655,
the paper's own, and a HELD note saying why the file's name does not match it), and Beers stays
correctly at `PMID_34330718.pdf`. Nothing now stands at `PMID_15533655.pdf`, so when the run's card
lands at `PMID_15533655.md` it overwrites nothing: it is an orphan card pointing at a file that does
not exist, which `arrivals.py` and any consistency check will show. Five cards to move after that pull
request merges, and then one PDF:

| card, as the run wrote it | move it to | the paper it is |
|---|---|---|
| `PMID_15533655.md` | `PMID_34330718.md` | Beers JL et al., cannabidiol to 7-OH-cannabidiol, Drug Metab Dispos 2021 |
| `PMID_10763447.md` | `PMID_12852705.md` | Singh D & Kennedy DH, gabapentin for postherpetic neuralgia, Clin Ther 2003 |
| `PMID_15012174.md` | `PMID_37678026.md` | Wang CB et al., tacrolimus dosing in lupus, Int Immunopharmacol 2023 |
| `PMID_22064545.md` | `PMID_37864491.md` | Bury D et al., isavuconazole in paediatric cancer, J Antimicrob Chemother 2023 |
| `PMID_31462352.md` | `PMID_17433926.md` | Birnbaum AK, antiepileptic drugs in nursing home residents, Int Rev Neurobiol 2007 |

Then, and only then, `PMID_24487080.pdf` is renamed `PMID_15533655.pdf` and `PMID_24487080.md` moves
with it, which is the last piece of this clean-up. Doing it in that order means no correct card is
ever overwritten and nothing has to be restored from a commit. PMID 15227289's paper (Kant S et al.,
Am J Kidney Dis 2022) has no card anywhere and its PDF is now `PMID_35440396.pdf`, so the next run
will queue it under that name.

The two papers still in that run's queue, PMID 15227289 and PMID 10548035, will be reported missing
when it reaches them, their files having been renamed and recycled; that is cosmetic, and the next
run queues the new names.

Two loose ends from the eighteen, neither of them damage: `_build/text/` and `_build/context/` still
hold all eighteen extracts under the OLD stems and none under the new, so the next run re-extracts the
renamed PDFs (self-healing) and eighteen orphans sit unused; and `C:\dev\stanpumpR-digests` on
`digests/working` still holds the old card names, which `cards.sync()` reconciles from `origin/master`
at the next run. Nothing will be digested twice: `cards.py` reads which stems have a card from
`origin/master`, not from the worktree.

---

## 2. Adult antiseizure models, offered to children without a word

**38 decisions across 35 papers.** This is the largest modelling cluster and the only one with a
patient-facing edge: a clinician who enters a child gets a curve, with nothing in the app or the help
page saying the model was never meant for one.

One implemented antiseizure model runs the other way and is not part of this, so the cluster is not
quite "every" model: **pentobarbital** is Helfer 2026, a paediatric intravenous model, and it is the
*adult* who is extrapolated from it (`R/drugs_pentobarbital.R`: "Both sources are paediatric. An adult
gets the allometric 70 kg values"). Ethosuximide reads the same way at a glance but does not qualify —
its implemented model is Diezi 2023 in adults, and the paediatric one its header names (Mizuno 2023)
could not be retrieved.

The cards computed the gap drug by drug, each against the implemented equation:

- **carbamazepine** — `R/drugs_carbamazepine.R:85`, Graves 1998's `CL/F = 0.0134 x weight + 3.58 L/h`,
  whose large weight-independent intercept gives 2-3x the clearance children show (0.19 L/h/kg at
  20 kg against 0.089 measured), and ~900x at a 2.6 kg neonate. Five independent cards. The file
  header names no age limit.
- **phenytoin** — Odani 1996's `weight^0.463` volume term makes V/kg *rise* as weight falls (2.41 L/kg
  at 12 kg against 0.94 at 70 kg, and 3.30 L/kg extrapolated to 6.7 kg), so paediatric loading-dose
  concentrations come out about half the observed (6.6-10.8 against 16.0 mg/L in children 2-10).
- **topiramate** — Bamgboye 2026's 20 adults scaled by `weight^0.75` gives about a third of the
  clearance measured in children under 10, and 2.6x the measured value in cooled neonates.
- **valproate** — the age term `(AGE/15)^-0.0154` moves clearance by under 5% across the whole age
  range, against a measured fall of about 8%/year through childhood.
- **levetiracetam** — `R/drugs_levetiracetam.R:163` is
  `clTotal <- 3.9 * (f * (crcl / crclRef) + (1 - f))` with `f = 0.66`, so the non-renal third is a
  fixed absolute 1.33 L/h at every body size and age (verified in the code). A neonate therefore gets
  about 6.8x the clearance per kg the literature reports. The one bullet here with an identified
  mechanism rather than only a measured gap.
- **lacosamide**, **lamotrigine**, **phenobarbital**, **tiagabine**, **everolimus** — the same shape,
  smaller factors.

The decision is one decision, not ten: **should these models refuse or warn below some age or weight,
should the help pages say they are adult models, or should paediatric sources be added?** The cards
name candidate paediatric sources for each.

A separate, related one: **lacosamide's renal term has no floor** (`CL/F x (CLCR/119)^0.311`), giving
an AUC 2.60x normal at an end-stage creatinine clearance of 5 mL/min against the label's 1.31-1.44x.

---

## 3. The antiseizure interaction table: 108 decisions

The engine is `R/antiseizureInteractions.R` with its data in `inst/extdata/antiseizureInteractions.csv`.
These are the corpus's own purpose — it was built as the database for the interaction engine — so the
cards are mostly asking what to do with evidence the table does not yet carry.

**The assumed EC50s are the sharpest finding.** I checked the table: of its applied rows, all ten
carbamazepine perpetrator rows carry `ec50 = 4` mcg/mL, all ten phenytoin rows and all nine
phenobarbital rows `10`, and three valproate rows `50`, every one of them with the basis recorded in
the data as *"assumed: lower edge of the perpetrator's reference range"*. Exactly one applied row in
the file has a measured EC50 (valproate on lamotrigine, Gidal 2003's 5.6 mcg/mL). Four papers now
supply measured in vitro induction EC50s
(carbamazepine 4.73, 5.20, 3.6-6.5 mcg/mL; phenytoin 0.93 mg/L). They are on a different scale (an
unbound in vitro medium concentration against a total plasma one), so none settles the value — but
Anderson 2002 shows the assumption biting: at a carbamazepine of 2.3 mcg/mL the engine gives 1.33x
where 1.41x was measured, and at a phenytoin of 2.3 mcg/mL it gives 1.29x where **2.15x** was
measured. **Should the assumed EC50s be re-anchored, and on which basis?**

**The pooled factors are contradicted per-inducer.** `docs/antiseizure-interactions-review.md:254-262`
already lists per-inducer asymmetry as open Assumption 2; this run supplies direct evidence on it:
- topiramate's single pooled `CL x 1.63` for carbamazepine, phenytoin and phenobarbital alike is met
  by seven papers separating them (phenytoin 2.14-2.45, carbamazepine 1.69-1.83, phenobarbital 1.42).
- phenobarbital → carbamazepine's `x 1.17` (Graves 1998) is met by four independent cohorts at
  1.30-1.44, 1.31-1.32 and 2.27.
- phenytoin → carbamazepine's `x 1.42` is 1.82 in children.

**The enzyme turnover half-life** is one number for every inducer, 86.1 h (Punyawudho 2009). Two
papers give CYP3A4 protein half-lives of 30 h and 72 h. **Reconcile, bracket, or leave?**

**A mechanism label looks wrong on the four `UGT1A4/UGT2B7` rows**, but two separate findings are
involved and they do not reach the same rows, so they are worth keeping apart:

- Tang 2024 (PMID 39322784) finds **UGT2B7 contributes almost nothing to lamotrigine metabolism at
  all** — recombinant CLint within the 0.04-0.07 "other UGTs" share, and no inhibition by a UGT2B4/7
  inhibitor. That bears on all four labels, the three induction rows (phenytoin, phenobarbital,
  carbamazepine) included, because what it disputes is that UGT2B7 is a lamotrigine pathway.
- Tang 2024 and Gardner 2025 (PMID 39904839) both assign **the valproate inhibition** to UGT2B10.
  That bears on the valproate row only, and says nothing about the inducers.

No fold change moves either way; this is a relabelling. Gardner also raises a second question — whether
a UGT2B10 phenotype should become a lamotrigine covariate, its EM-to-PM span being 2.49 to 0.82 L/h.

**Perpetrators and victims outside the group** are the recurring structural question, hit from twelve
directions. The registry's stated scope is antiseizure victims only, but the library models both drugs
of each of these pairs: carbamazepine on midazolam, risperidone, olanzapine, zolpidem, citalopram,
clozapine, quetiapine; phenytoin on theophylline, lopinavir, prednisolone, dexmedetomidine;
**carbapenems on valproate** (a 50-90% fall, clinically notorious, both drugs modelled, no row at all);
and the enzyme inducers on ethinyl estradiol, which `R/antiseizureInteractions.R:134` lists as
deliberately not modelled while Doose 2003 supplies the missing number (EE `CL/F x 1.85`).
**Does the scope widen when the differential-equation interaction engine is built?**

**Drugs with no model** — cannabidiol, stiripentol, clobazam, felbamate, rufinamide, oxcarbazepine,
brivaracetam, progabide — account for about twenty more: should their quantified interactions be
entered as `recorded` rows against victims that cannot yet be simulated?

---

## 4. `R/drugs_carbamazepine.R` contradicts itself

Three cards found this independently, so it is listed separately from §3 although it is one line of
code. The header at lines 48-50 states as a check that 200 mg twice daily averages about 6.6 mg/L at
steady state. The file's own equation gives `400 / (4.52 x 24) = 3.7 mg/L` at 70 kg.

A fourth card settles which is right and makes it more interesting than a typo: Larkin 1989's healthy
volunteers on exactly 200 mg twice daily *did* average 6.7 mg/L, and a PBPK baseline gives 6.63 mg/L —
so the header's check is correct for volunteers and the Graves maintenance population clears
carbamazepine about twice as fast. **Should the header line change, or should the library record that
monotherapy volunteers clear it at half the Graves rate?**

---

## 5. Pregnancy factors: eight candidates to move or leave

Each is a single applied constant with new evidence beside it:

| constant | applied | this run's evidence |
|---|---|---|
| `LAMOTRIGINE_PREGNANCY_CL_FACTOR` | 2.3 | 2.7 (independent cohort), 3.08-4.2 (PBPK) |
| `TOPIRAMATE_PREGNANCY_CL_FACTOR` | 1.6 | 1.12 / 1.45 / 1.75 by trimester |
| `METHADONE_PREGNANCY_CL_FACTOR` | 1.71 | 2.0 (T2) and 1.7 (T3) |
| `PHENOBARBITAL_PREGNANCY_CL_FACTOR` | 1.25 | 1.33-2.0 |
| `VALPROATE_PREGNANCY_CL_FACTOR` | 1.6 | 2.7-3.0 (n = 1) |
| tacrolimus | 1.386 | 1.56 recomputed from the same ten women |
| phenytoin pregnancy Km x 0.48 | calibrated | the only paper measuring Km in the same women found it **rising** |
| ondansetron "unchanged" | — | a simulation contradicting the clinical study it cites |

Two of these are worth separating: whether the pregnancy factors should become **trimester-dependent**
(topiramate and methadone both have the data), and the lamotrigine one, where Tomson 2003 shows
valproate **abolishes most of the pregnancy induction** while the library multiplies the two factors
together.

---

## 6. Therapeutic ranges: nine candidates

All are "record the other range or leave it": topiramate 5-20 against a paediatric 3.5-5.0 and an
adult >5 to <10; valproate 50-100 against 30-100 and a paediatric 40-100; haloperidol 1-5 ng/mL
against an older PET-era 5.6-16.9; mexiletine's lower bound 0.8 against 0.75; phenytoin's unbound
band comment, which does not hold at the 7.3% free fraction the paper measured; and efavirenz, which
has no band and a quoted 1-4 mcg/mL window.

---

## 7. The corpus's own tags are wrong on about 30 rows

`docs/literature-corpus/antiseizure/corpus.csv` was built by PubMed topic queries
(`data-raw/literatureCorpus.R`), and the cards that read the papers found the tags do not match:

- **The `autoinduction` tag is systematically wrong.** On at least seven phenobarbital rows the paper
  is about phenobarbital inducing *another* drug, which is heteroinduction; one of them concludes
  explicitly that phenobarbital shows *no* self-induction.
- **A drug tag often marks a paper where the drug is only an in-vitro inducer control** — about a
  dozen rows tagged `phenobarbital` are rat or hepatocyte studies with no phenobarbital data at all.
- **`popPK` is on three papers with no pharmacokinetics of any kind.**
- Several rows are still on `to-obtain.csv` although the PDF is archived.

One decision covers all of them: **should a mis-tagged row be corrected, re-tiered, dropped, or left
as the search record it is?** The last is defensible — the corpus is explicitly a lead list — but then
the tags should not be read as claims about content.

---

## 8. The other two tags

The 360 `[check]` and 1,052 `[source]` questions are work someone can do, not decisions, and are left
in the cards. Their shape, for planning:

- **306 want a primary source, supplement or control stream** that the archive does not hold. These
  are the queue's own feedstock; the ones that block a model belong in `papers/pending-work.csv`.
- **218 report a printed value that is internally inconsistent** — a confidence interval that does not
  contain its own estimate (four of these), a figure the table contradicts, dispersion labelled SD in
  the abstract and SE in the table. Each was confirmed on a rendered page, so they are the papers'
  misprints, not misreadings.
- **95 record that no variability was printed**, so the paper cannot supply a Bayesian prior. That is
  the standing gap `docs/bayesian-tdm-review.md` describes, now measured across this corpus.
- **230 concern units or a salt basis the paper never states** — phenytoin sodium against acid is most
  of them, an 8% difference in every comparison.

---

## 9. A nineteenth misfiling, found while carding — and it is a CHAIN

Found on 2026-12-23 while carding the immunosuppressant corpus, by reading the PDF rather than by any
check. **Nothing has been renamed**: correcting an already-filed name needs a `_build` procedure or
Steven L. Shafer's explicit go-ahead, and the go-ahead given earlier today covered the eighteen and
the twenty-four then under review, not this.

Two archived files each hold the wrong paper, and the second displaces the first:

| file | what it actually holds | where it belongs |
|---|---|---|
| `PMID_9712463.pdf` (125,600 bytes, 2 pp.) | Porta B, Perez-Ruixo JJ, Gorriz JL, et al. *Population pharmacokinetics of cyclosporine in kidney transplant patients.* Transplant Proc 1999;31(6):2246-7 | `PMID_10500561.pdf` — **which is taken** |
| `PMID_10500561.pdf` (163,276 bytes, 1 p.) | Kyhl L-EB, Rasmussen SN, Aarons L, Jensen SB. *Population pharmacokinetics of cyclosporine: influence of covariables and assessment of cyclosporine absorption in kidney, lung, heart and heart+lung transplanted patients.* Transplant Proc | `PMID_9723241.pdf` — free |

So the correction is **two renames in order**: `10500561 -> 9723241` first, then `9712463 -> 10500561`.
Doing them the other way round overwrites the Kyhl paper.

**The paper that is actually missing** is McLachlan AJ, Tett SE, *Effect of metabolic inhibitors on
cyclosporine pharmacokinetics using a population approach*, Ther Drug Monit 1998;20(4):390-5
(PMID 9712463), a tier-1 corpus paper. It is **already in `stanpumpr-queue.csv`** — and that row
reads `status: done, downloaded_at: 2026-12-16T05:44:58Z`, marked done on the strength of a file of
that name existing. No pending-work row is needed; the queue row needs reopening.

**This extends this morning's finding.** Section 1a attributed the eighteen to the antiseizure
corpus's downloads of 2026-12-15. This one is from the **immunosuppressant** corpus's downloads of
**2026-12-16**, same failure, same week — so the misnaming event was not confined to one corpus or
one day.

### A sweep of the corpus found three more, and the guard caught all three

All 433 tier-1 immunosuppressant PDFs in the archive were run through `named_content_check()`, the
guard added today, against the corpus's own metadata: **427 confirmed, 3 refused, 3 unconfirmed.**

The three refusals are proven misfilings, each caught by the rule that a paper cannot cite a year
later than its own:

| file | named as | what page 1 actually reads |
|---|---|---|
| `PMID_30851209.pdf` | Ruiz J, 2019 | J Antimicrob Chemother **2024**;79:1645-1656, doi 10.1093/jac/dkae160 |
| `PMID_20497746.pdf` | Velickovic-Radovanovic R, 2010 | a **2023** commentary, "A first small step toward personalized immunosuppression", Klemens Budde and Lio... |
| `PMID_9129559.pdf` | Ferron GM, 1997 | International Immunopharmacology **75 (2019) 105772** |

**Two of those three — 20497746 and 9129559 — are on section 1's list of eight unread guard leads**,
so that list is not a backlog of maybes: at least two of its eight are real, and the other six want
reading.

The three unconfirmed are `PMID_9712463.pdf` (the chain above), and `PMID_26829601.pdf` and
`PMID_34817826.pdf`, unread either way. **Unconfirmed is not a verdict**: `PMID_11236810.pdf` came
back unconfirmed on a first pass and is, on reading it, exactly the Garcia Sanchez paper its name
claims.

A first version of this sweep fed the guard `authors` and `journal` where it reads `surname` and
`journal_n`, which disabled two of its four tests and returned 33 unconfirmed and nothing refused.
The figures above are from the corrected run; **a sweep that silently tests less than it appears to
is worse than none**, and that is why they are given with the field names.

### The one case the guard cannot catch

**It would NOT have stopped the Porta/Kyhl chain.** Asked about `PMID_9712463.pdf` with McLachlan's
metadata it returns neither a confirmation nor a contradiction, so the file would have been filed
with a `CONTENT NOT CONFIRMED` note in the run's report — visible to a human reading that report, and
no barrier otherwise. That is the guard working as designed and is worth stating plainly, because
section 1a could be read as claiming more.

---

## What is being asked

In rough order of how much rests on it:

1. ~~**The eighteen misfilings**~~ — done on 2026-12-23 (§1): 17 renamed, one duplicate recycled,
   every card moved and annotated. Nothing here is left for Shafer except the cause, which is worth
   finding before the next download batch.
2. **Paediatric extrapolation** (§2) — warn, bound, or add paediatric sources?
3. **The assumed EC50s and the pooled per-inducer factors** (§3) — the interaction engine's own
   foundations, with direct evidence now against both.
4. **Whether the interaction engine's scope widens beyond antiseizure victims** (§3).
5. **The carbamazepine header contradiction** (§4) — one line, settled evidence.
6. **The pregnancy constants** (§5), the therapeutic ranges (§6), the corpus tags (§7).
7. **The two renames of §9**, in that order — or a `_build` procedure that does them.
8. **The three refused files of §9**, which want identifying and renaming the same way.
9. **Reopening the `stanpumpr-queue.csv` row for PMID 9712463**, marked done on 2026-12-16 and never
   obtained.
10. **Whether to sweep the other corpora** as §9 swept this one. It only reads the archive, so it is
    cheap; what it cannot do is find a misfiling whose content cites no later year.

---
