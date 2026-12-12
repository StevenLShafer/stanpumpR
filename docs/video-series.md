# The stanpumpR video series: production and scripting guide

Revised 2026-12-08 against master `f649d961`. It replaces the six-episode draft
(`stanpumpr_video_guide.md`, Google Drive, 2026-12-09 08:23 UTC), whose feature
list described the program as it stood in about October 2026. What changed and
why is in [§10](#10-what-changed-from-the-first-draft).

**The governing principle: the videos are generated from scripts in this
repository, and are regenerated, never re-recorded.** stanpumpR gains features
weekly. A video recorded by hand is stale the moment a label moves, and nobody
re-records a 15-minute take to fix one sentence. So every episode is a manifest
in the repository, the build renders audio and screen capture from it, and a
later build against a later commit produces the current video. A video carries
the commit it was built from, as the app and its API already do
(`stanpumpRBuild()$commit`). Section 5 is the pipeline; section 6 is the manual
fallback, kept only for what cannot be driven from a manifest.

---

## 1. Audience, and the three interfaces

| Interface | What it is | In the series |
|---|---|---|
| `stanpumpr.io` | The Shiny web app. Everything below is reachable from it. | Tracks 1–9 |
| The R package | `run_app()`, `run_gas_app()`, `simulateDrugsWithCovariates()`, `simulateGasesBatch()` | Episode 30 |
| The HTTP services | The Simulation API (`POST /simulate`, `GET /drugs`, `GET /health`) and the TCI API (`/tci/v1`) | Episode 30 |

### The viewer

**Physicians, and above all physicians in clinical training.** A resident, a
fellow, a registrar. Not patients, not pharmacologists, not programmers — the
programming episode exists because some of them will want it, not because the
series is for them.

That one decision settles most of the production questions below:

- **Fifteen minutes is a ceiling, not a target.** A 15-minute video gets
  watched; a 45-minute video does not. An episode may be much shorter — most
  of the mathematics track will be — but never longer: a topic that will not
  fit gets split (Shafer, 2026-12-09).
- **Every episode stands alone.** A resident does not start at episode 1 and
  work through to 30. They watch the one that matches the case they have
  tomorrow, at 22:00, on a phone, once. So: no episode may depend on having seen
  another, each re-establishes its own setup in a sentence, and cross-references
  are invitations, never prerequisites. The series is a reference library of
  thirty standalone films, not a course to complete.
- **The payoff comes early.** A viewer who is unsure whether this is worth
  fifteen minutes decides at about minute two. The counterintuitive result
  (§3.1) is stated in the cold open, not saved for the end.
- **It has to change what they do tomorrow.** A resident's time is the scarcest
  thing in the series' economics. Every episode must leave one decision made
  differently — a dose, a flow, a wait, a warning noticed.

### If a resident watches only six

Name this path in the series description, because most will take it:

1. **Episode 1** — the tour: where everything is, and why most of it is hidden.
2. **Episode 2** — plasma against effect site. Nothing else makes sense first.
3. **Episode 3** — Time until threshold: when will this patient move, breathe, wake?
4. **Episode 4** — context-sensitive recovery: why the four-hour case is not the one-hour case.
5. **Episode 13** — opioids lower MAC, and the MAC-awake trap. The safety episode.
6. **Episode 21** — emergence, done properly.
7. **Episode 30** — when not to trust the line.

Then episode 18 (low flow) for anyone running a circle, and episode 15 (TCI) for
the concept — no TCI pump is marketed in the United States, so for a US resident
that one is conceptual rather than practical, and the episode should say so in
its first thirty seconds rather than lose them at minute four.

---

## 2. The curriculum

**Thirty is an idea, not a limit** (Shafer, 2026-12-09: *"We will do as few or
as many as we need"*), and on 2026-12-11 he went further: *"There is no upper
limit on the number of videos. It is possible that my 'thirty' was a major
underestimate."* What follows is a plan to work from, not a quota: an episode
earns its place by having one thing to teach that changes what a clinician
does, and the series is finished when the things worth teaching have been
taught.

**Sixty-one, and counting.** The tracks below hold 61 episodes. The outline
circulated for comment (`videos/out/stanpumpR-video-curriculum.docx`, built by
`videos/outline/build-outline.cjs`) carries the same 61 plus a section on what they
still leave out -- sixteen candidates, most of them whole categories of the
library that the plan passes over in a sentence. The library is 394 doseable
drugs in 23 categories, of which the four anaesthesia categories are 41; Track
8 gives the other 353 five episodes. That is the gap the outline asks
colleagues to argue with, and taking in the candidates that survive would put
the series between seventy and seventy-five.

**Seven guests are named** (Shafer, 2026-12-11). None has been
approached except Henthorn, whose scripts were sent on 2026-12-11 and who has not yet replied: the names are
to be discussed, not announced.

| Episode | Guest | Standing |
|---|---|---|
| 1, the orientation tour; 2, the papers; 48, how Eger's chapter came to be | **Thomas K. Henthorn** | Scripts for 1 and 2 written and sent 2026-12-11, episode 1's draft cut rendered; awaiting his reading |
| 8, allometric scaling | **Douglas J. Eleveld** | *"I may ask Doug Eleveld"*; the propofol model is his |
| 10, the role of genetics | **Evan D. Kharasch** | Intended; the methadone model is his, with Henthorn |
| 15, buprenorphine | **Pamela Shafer** | *"Pamela (my wife) may be the other participant"* |
| 33, osmolality | **Michael Todd** | Intended |
| 36, TDM with amiodarone | **P. Timothy Pollak** | Intended; the amiodarone model is his, with Bouillon and Shafer (2000). Waits on the amiodarone TDM model, which is also what the standing hold on writing to him waits for |
| Track 14, the TCI course | **Talmage D. Egan** | Shafer, 2026-12-11: *"I think I should do the TCI videos with Talmage Egan, rather than with Tom Henthorn."* He is a co-author of Minto 1997, the model in most pumps and the paper episode 2 puts on screen, and of Kim 2017, the remifentanil model stanpumpR runs in obesity |

Each episode names the teaching scenario it loads. A scenario is a deep link,
`https://stanpumpr.io/?scenario=<id>`, which opens a fresh session with that
case already entered, and skips the startup drug menu and the welcome. There are
75 of them in 12 groups (`R/help-scenarios.R`), each with its own help page, so
most episodes need no dose typed on camera at all — which is also what makes
them reproducible (§5).

The tracks group the library for browsing; they are not a sequence. Any episode
is somebody's first.

### Track 0 — Orientation (2)

Shafer, 2026-12-10: *"The first should be a tour of where everything is in the
UI."* Everything after this assumes the viewer can find things, and no other
episode spends its minutes on the interface.

It is also the series' only two-hander so far (§7.5) and opens on four minutes
of conversation rather than on the program: *why* this exists, from the two
people who have been arguing about it since Northwestern. The question Henthorn
asks at the end — where the numbers come from, and who checked them — is handed
to an episode of its own rather than squeezed into ninety seconds. That episode
is the second one, and it answers him.

Episode 2 has no stanpumpR in it at all (Shafer, 2026-12-11: *"For episode 2,
lets just talk about papers, not stanpumpR"*). It is the conceptual floor the
rest of the series stands on: what a population pharmacokinetic paper is
actually claiming, which is a good deal less than most viewers assume. Two
estimates, not one — the typical patient, who does not exist, and the spread of
real people around him — shown in the one place they appear side by side, the
`Value` and `%CV` columns of a printed table. It is filmed entirely in
cutaways (`videos/diagrams/`), the first episode to be, and it is where NONMEM,
Sheiner and Beal are introduced. Its frame follows Fisher DM and Shafer SL,
*Fisher/Shafer NONMEM Workshop: Basic Concepts*, pp. 7–12, which Steve supplied
on 2026-12-11; the weights-and-scales picture is that course's own Example 1,
redrawn, and the remifentanil paper on screen is its Example 8.

Those two documents are Steve's own teaching material, written with Dennis
Fisher, and they are **not** archive papers: they have no PMID, they are not in
`stanpumpRPapers`, and nothing here cites them as evidence for a model. He
supplied them on 2026-12-11 from `G:\NONMEMCourse\Documents` — *NONMEM
Workshop Basic Concepts.pdf* (115 pp.) and *NONMEM Workshop Examples.pdf* — and
their copyright notice permits free distribution with acknowledgment, which is
how episode 2 uses them: as a frame and a worked example, credited on screen
and in narration. The Examples volume is the obvious spine for a fourth lecture
course if the series ever teaches people to *fit* models rather than to read
them, which is section 6's sixteenth candidate and his decision to make.

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 1 | **Introduction to stanpumpR** | Shafer and Henthorn on bringing pharmacokinetics to the point of care; then the start screen, the three regions, the tabs, the dose table's units cell, **Apply Changes**, the plot as an input, the seven sidebar panels, Settings, the link as the case | A conversation over the wordmark, which grows into the address; then the program opened from its own start screen with propofol ticked | `propofol-bolus` |
| 2 | **Where the numbers come from, and what a population model actually claims** | No program: the propofol and remifentanil papers, a parameter table's two columns, interindividual against intraindividual variability, residual error and what is hidden in it, NONMEM at UCSF, and the programs that are not NONMEM | Eleveld 2018 for propofol; Minto 1997 and Eleveld 2017 for remifentanil, the second built on the first's own volunteers | nothing — all cutaways |

### Track 1 — Reading the plot (3)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 3 | **Your first simulation, and why the effect site lags** | Dose table, **Apply Changes**, the plot's panels, plasma against effect site, time to peak effect | A 2 mg/kg propofol bolus: the plasma peaks at once, the brain a minute and a half later | `propofol-bolus` |
| 4 | **Time until threshold** | **Time until threshold** in Graph Options, Settings → Drug Thresholds, the right-hand edge labels | A rocuronium intubating dose: when will this patient twitch? | `rocuronium-recovery` |
| 5 | **Context-sensitive recovery** | Multi-row infusion schedules, the threshold line after a short and a long infusion | Four opioids, one infusion length each: why fentanyl and remifentanil part company | `context-sensitive-opioids` |

Note the vocabulary: the program says **Time until threshold**. It is not called
a decrement time or a recovery line anywhere in the UI, and a script that says
so sends the viewer looking for a control that does not exist.

### Track 2 — The patient (5)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 6 | **Age, and the patient who is not 35** | Patient Profile, the reference patient, per-drug help pages | The same propofol dose in a 25-year-old, an 85-year-old and a five-year-old | `age-and-propofol`, `child-propofol` |
| 7 | **Body size: total weight against fat-free mass** | **Adjust weight to fat-free mass**, Al-Sallami FFM, the BSA/BMI readout under Sex | A 150 kg patient dosed by total weight; then the James parabola the TCI pumps use | `obesity-fat-free-mass`, `james-lean-body-mass` |
| 8 | **Allometric scaling** (guest: **Douglas J. Eleveld**) | Why clearance scales as weight^0.75 and volume as weight^1, where the exponent comes from, and what `pkSizeFactors()` does to a published model that carries no size covariate at all — scaled anyway, anchored at the cohort the study enrolled (`docs/weight-adjustment.md`) | A child, a 150 kg adult and the reference man on one axis | `child-propofol`, `obesity-fat-free-mass` |
| 9 | **Laboratory values** | Serum creatinine, albumin, AST, pregnancy — each shown only while a drug reads it | Remifentanil in labour | `remifentanil-labour` |
| 10 | **The role of genetics** (guest: **Evan D. Kharasch**) | CYP 2D6/2C19/2C9/2B6, VKORC1, CYP4F2, race and ethnicity; and the defaults for an unentered genotype — most sensitive for VKORC1 and CYP4F2, most common for CYP2C9, and why those two rules differ | Codeine in three phenotypes; methadone in a CYP2B6 poor metabolizer; warfarin across its three | `codeine-cyp2d6`, `methadone-cyp2b6`, `warfarin-hamberg-genotype` |

Episode 6 should say plainly what the fields' appearing and disappearing means:
a field is shown only while a drug in the dose table reads it
(`relevantFields()`), so an empty Patient Profile is not a stripped-down app.

### Track 3 — Routes and formulations (5)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 11 | **Oral drugs: absorption sets the pace** | PO units, lag, the **Depot** panel under Peripheral compartments | Oral oxycodone against the intravenous curve | `oral-oxycodone`, `oral-morphine-depot` |
| 12 | **When twice the dose is not twice the drug** | Dose-dependent bioavailability | Gabapentin 600 against 1200 mg, with pregabalin as the linear control | `gabapentin-saturable-absorption`, `pregabalin-linear-absorption` |
| 13 | **Blocks and depots: regional anesthesia** | RA route, two-depot absorption, perineural infusions | A nerve block, a fast and a slow depot, and the same dose into a vein | `regional-anesthesia-absorption`, `lidocaine-intravascular-injection` |
| 14 | **Prodrugs, metabolites and the ones that only hurt** | Metabolite panels, toxic-metabolite panels (red strips), parent + metabolite sums | Codeine in three CYP2D6 phenotypes; tramadol and desmetramadol; lidocaine with MEGX | `codeine-cyp2d6`, `tramadol-oral` |
| 15 | **Buprenorphine** (guest: **Pamela Shafer**) | The sublingual route's saturable bioavailability (`oralSaturation`, form `saturable`), the patch, a partial agonist's ceiling, and the AGNP range being for opioid use disorder rather than pain (`inst/extdata/therapeuticRanges.csv`, `band_differs`) | Needs a scenario written: there is none today | — |

### Track 4 — Interactions (3)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 16 | **Propofol and an opioid: synergy on one picture** | The **Interaction** plot under Additional plots, % MEAC | TIVA: propofol with remifentanil, and what the interaction surface says about the pair | `tiva-remifentanil-propofol` |
| 17 | **Opioids lower MAC — and the MAC-awake trap** | **Include opioid – MAC interaction**, the MAC panel's agent-alone and MAC-awake lines, the warning above the plot | An opioid carrying the MAC while the agent alone sits below MAC-awake | `opioid-mac-interaction` |
| 18 | **Antiseizure interactions** | **Include antiseizure drug interactions**, the "(no interactions)" companion curve | Valproate doubling lamotrigine; stopping carbamazepine; phenytoin and valproate displacing each other | `valproate-lamotrigine-inhibition`, `carbamazepine-lamotrigine-deinduction`, `phenytoin-valproate-displacement` |

### Track 5 — Target-controlled infusion (2)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 19 | **TCI: targeting a concentration, not a rate** | Plasma and effect-site target rows, the TCI rate panel, **Suggest Dosing** | A propofol target, and what the pump does in the first three minutes | `tci-propofol` |
| 20 | **Which model is in the pump?** | The Minto/Schnider companion curves, one dose table, two models | The same targets on Eleveld and on Schnider and Minto — and why the program, not the physician, chooses the model | `tci-eleveld-vs-minto-schnider`, `eleveld-vs-minto-schnider` |

### Track 6 — Inhaled anesthesia and the ventilated patient (5)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 21 | **The circle system** | The ventilation row and its units (`L/min (FGC)`), flowmeters, the vaporizer, the gas panels in order, MAC | Sevoflurane wash-in at high then low fresh gas flow; what the dose-table rules add for you and say they added | `sevoflurane-washin` |
| 22 | **Low flow: what the circle gives back** | The **Rebreathed** line on the Ventilation panel, inspired against end-tidal agent | 2 L/min, then 1, then 0.5: the vaporizer dial stops being the inspired concentration | `low-flow-anesthesia` |
| 23 | **Carbon dioxide, oxygen and the saturation** | The CO₂ panel and its 35–50 band, Inspired oxygen, Arterial oxygen, SpO₂, **Arterial pH** | Metabolism doubles: a capnogram the ventilator did not cause | `rising-metabolism`, `diffusion-hypoxia` |
| 24 | **Physiology events** | The Physiology panel, **Time** and **Apply**, the grey ribbon, the Events panel | Cardiac output halves at 40 minutes; an endobronchial tube and its shunt; desflurane at 3,000 m | `low-cardiac-output`, `endobronchial-intubation`, `desflurane-at-altitude` |
| 25 | **Emergence, done properly** | Time until threshold on a gas, the two-step recipe | Turn the vaporizer off, raise the flow — and do not hyperventilate the patient | `emergence-sevoflurane`, `emergence-desflurane` |

Episode 19 must show **Apply**: nothing in the Physiology panel changes the plot
until it is clicked, and what it writes is an event at the time typed, 0 by
default. Physiology in stanpumpR is always events.

### Track 7 — Seeing the compartments (3)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 26 | **The Visualizer: compartments you can watch** | The **Visualizer** button under the plot, the 2D view, the 3D view (**v**), the amounts card (**a**), **Video** | A propofol bolus redistributing; a fentanyl infusion coming back out of the tissues | `visualizer-propofol-bolus`, `visualizer-fentanyl-infusion` |
| 27 | **Watching a gas fill a body** | The gas Visualizer after Mapleson, capacity as box size, the fresh gas and vented agent, the greenhouse figure | Sevoflurane wash-in; an overpressure induction; nitrous oxide in bulk | `visualizer-sevoflurane-washin`, `visualizer-nitrous-oxide` |
| 28 | **GasEngineR: the anesthesia machine, in real time** | `run_gas_app()`, the machine screen, its ▲▼ controls, the alarms, **Graphs** (**g**), companion windows (**w**), **Tile**, the teaching cases, **Open in stanpumpR** | Run a case at the machine: open the vaporizer, drop the flow, watch the capnogram — then send the case to stanpumpR as a dose table | GasEngineR teaching cases |

### Track 8 — Beyond the operating room (5)

This is the track the first draft had no room for, and it is the one that makes
the point that stanpumpR is not an anesthesia toy: 394 doseable drugs in 23
categories, of which the four anesthesia categories are 41.

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 29 | **Steady states and schedules** | `qd`/`bid`/`tid`/`qid`/`q4h`/`qam`/`qpm`/`qwk` units, days and weeks on the time axis, **Skip next dose** | Naproxen twice a day taking three days to arrive; acetaminophen 1 g four times a day | `naproxen-twice-daily`, `acetaminophen-arthritis-qid` |
| 30 | **When kinetics stop being linear** | The Michaelis-Menten engine, autoinduction | Phenytoin: three equal dose steps, three unequal steady states; carbamazepine inducing itself | `phenytoin-saturable-metabolism`, `carbamazepine-autoinduction` |
| 31 | **Anticoagulation, and plotting an INR** | The INR output, the 2–3 band, the Hamberg companion | Warfarin across CYP2C9, VKORC1 and age; fluindione and acenocoumarol beside it | `warfarin-hamberg-genotype`, `vka-fluindione-acenocoumarol` |
| 32 | **Chronic disease: the rest of the library** | Antidiabetics (weekly peptides, insulins, pumps), Parkinson disease, chemotherapy, antihypertensives, antipsychotics | Levodopa wearing off, and why the effect lags the plasma | `levodopa-wearing-off` |
| 33 | **Osmolality** (guest: **Michael Todd**) | An `osmolality` basis rather than a mass concentration: mannitol, the osmolal gap, and what the Patient Profile's baseline serum osmolality is for (`R/drugs_mannitol.R`, `MIN_OSMOLALITY`) | Needs a scenario written: there is none today | — |

### Track 9 — Judgment, provenance and programming (6)

| # | Title | Features | Anchor case | Loads |
|---|---|---|---|---|
| 34 | **Measured concentrations: updating the model** | The **Bayesian Updating** panel, the measurements grid, **Between-patient variability** (35%) and **Within-patient variability** (23%), the "(population)" companion curve | Measured INRs pulling the warfarin curve onto the patient | `warfarin-bayesian-inr` |
| 35 | **A dose schedule from the measurement** | What the Bayesian update is FOR: having fitted the individual, the program proposes the regimen that holds the target, rather than leaving the clinician to work backwards from a curve. **Waits on PR #1267** (design and phase 1), and the description here is written from its title, not from the finished feature -- rewrite it once it lands | A measured level, a fitted patient, and the schedule that follows from both | — |
| 36 | **TDM with amiodarone** (guest: **P. Timothy Pollak**) | Therapeutic drug monitoring where it is hardest: a half-life of months, an active metabolite drawn beside the parent, and a loading regimen still running when the first level returns. **Waits on the amiodarone TDM model** | Pollak's stepped loading, the label's loading, and stopping after six months | `amiodarone-pollak-regimen`, `amiodarone-label-loading`, `amiodarone-stopping` |
| 37 | **When not to trust the line** | Per-drug help pages, the study population each model came from, `inst/app-help/cautions.md`, what is deliberately not modelled | A patient outside the model's domain; a crisp curve with 33% clearance and 37% volume variability behind it | — |
| 38 | **Where stanpumpR came from** | `inst/app-help/history.md` and its **STANPUMP to stanpumpR** account, the Open TCI commentary, the investigators behind the models (`investigators.md`), how a model gets into the library at all, and the intended-use statement | Forty years from a Fortran program on a department minicomputer to a page anyone can open | — |
| 39 | **Programmatic workflows** | Windows binary or `remotes::install_github("StevenLShafer/stanpumpR")`, `simulateDrugsWithCovariates()`, `run_api()`, `simulateGasesBatch()`, the TCI API and FauxTCI | 100 virtual patients across a weight and age grid; a pump asking `/tci/v1` for its next rate | — |

Episode 38 is where the decades of teaching belong, and it exists because Shafer
asked for it by name (2026-12-11: *"There should be at least one video that
covers the text 'from STANPUMP to stanpumpR' in the documentation."*). The
paragraph describing it had been here since the first draft, pointing at an
episode number that no table row ever held — the episode was described and never
scheduled. It should be scripted last and spoken first: it is the episode that
licenses every other one.

TCI is covered six times over, which is the other half of the same request
(*"Several videos should discuss TCI"*): episodes 19 and 20 in Track 5 teach the
controls, episode 38 above carries where the algorithm came from, and the whole
of Track 14 is a four-part course on it.

### Track 10 — The mathematics (a track of its own)

Shafer, 2026-12-09: *"There should also be videos for each component of the
mathematics."* One per component, and each **opens by saying so**: this one is
about the mathematics, it is here for whoever wants it — clinicians,
investigators, students, patients — and **you do not need any of it to
understand the pharmacology**. That sentence is not a disclaimer, it is the
invitation: it tells the viewer who stops here that they have lost nothing, and
the viewer who stays what they are getting.

These episodes need no app capture at all. They are equations and graphs, which
means a different renderer — animated SVG built from the same sources the help
pages use (`kind: mathematics`), closer to the Visualizer's own path than to
Playwright's. They may be much shorter than fifteen minutes; most will be.

| Episode | Subject |
|---|---|
| M1 | **Convolution and deconvolution** (below) |
| M2 | Compartments, and what a rate constant is |
| M3 | Why the sum of exponentials, and where the coefficients come from |
| M4 | The effect site: one more compartment with no volume |
| M5 | Context-sensitive decrement, computed |
| M6 | Target-controlled infusion: the controller's arithmetic |
| M7 | Saturable elimination, and why it is not a half-life |
| M8 | Bayesian updating: the prior, the residual, and what "most probable" means |

**M1, convolution and deconvolution**, in Shafer's own terms, which are the
episode's spine:

> Convolution is how you solve linear pharmacokinetics to predict the
> concentration, given the disposition function and the input function.
> "Linear" literally means that convolution applies. Deconvolution is how the
> disposition function is estimated, given observations and a known input. It
> is simply a rearrangement of the terms of convolution.

That last sentence is the whole teaching point, and it is why the pair belongs
in one episode rather than two: the same equation read in two directions. It is
entirely synthesizable from equations and graphs — no app, no capture, no
measurement — which also makes it the natural first episode of the track.

### Tracks 12–14 — Three lecture courses

Shafer, 2026-12-09. Three sets of four, and the arrangement is different from
everything above: these teach **the science**, not the program. stanpumpR is
the engine that illustrates them — the simulations are its, the subject is not.
Fifteen-minute parts compose into the hour-long lecture each course
replaces, and each part still stands alone for a resident who wants only one.

**Track 12 — Uptake and distribution: Eger's own account (5).** Shafer,
2026-12-11: *"I also want one (or more) videos that teaches from Ted Eger's
last chapter on uptake and distribution."* The source is **Chapter 8, The
Evolution of Pharmacokinetics**, from Edmond I. Eger II's autobiography, dated
2017-07-29 — the year he died — and carrying Steve's own editorial queries to
him inline. It is in `stanpumpRPapers`; Steve also supplied it directly on
2026-12-11.

**Steve owns the copyright**, so unlike every journal figure in this series the
chapter may be quoted at length and put on the screen as itself (Shafer,
2026-12-11). And he worked through it WITH Eger six weeks before Eger died: the
bracketed `<Ted: ...>` passages are his side of that conversation, questions put
to a man who answered some of them and did not live to answer the rest.

It is a memoir, and it is also a close description of the science — both at
once, which is why it is worth teaching from. It is the story of a man building
successively less wrong models for fifty years, told by the man himself. His own correction of Mencken is the
spine of the whole track — *"science advances from initial approximations of
the truth to better approximations"*, and later, *"science is asymptotic"*.
That is episode 2's lesson arriving again with a lifetime behind it.

Nearly every section has a control in stanpumpR to demonstrate it with, which
is the second reason to build the track this way. The parts follow his
sections:

1. **Solubility is the key.** Fort Leavenworth evenings, Fortran punch cards
   and the IBM at Berkeley producing a year's work in minutes; the 1962 Papper
   conference where closed-form approximations met differential equations. Why
   solubility slows the rise of FA/FI, and his own thought experiment of a gas
   with no solubility at all, for which FA = FI even in apnoea. Demonstrated on
   nitrous oxide against sevoflurane.
2. **Ventilation, cardiac output, and the loops between them.** Why raising
   ventilation barely moves an insoluble agent; why raising cardiac output
   opposes it; why the two are nearly interchangeable in his equations. The
   negative feedback that makes spontaneous ventilation safer, the positive
   feedback that kills, the heart-brain circuit of shock, and why induction is
   faster in a child and in a rat than in a whale. The cardiac output and
   metabolism sliders.
3. **Temperature, V/Q, and one lung.** Cooling raises solubility and slows
   induction; the shunt slider and the endobronchial box; and his elegant
   argument that one-lung ventilation threatens oxygenation but rarely carbon
   dioxide, because oxygen is poorly soluble and carbon dioxide is not — the
   same reasoning, applied to the two gases stanpumpR now carries as states.
4. **The circle, overpressure and the concentration effect.** What a circle
   system must have to be one, where the fresh gas enters and why that decides
   its efficiency; overpressure read as FI/FA rather than FA/FI; and the
   concentration effect he found by trying to disprove it, with the second gas
   effect Bob Epstein called out from the floor the same afternoon. His
   adaptation, lambda' = lambda(1 - FI), is on screen.
5. **All models are wrong.** The fifth compartment that no tissue could
   account for, intertissue diffusion, and cyclopropane breaking Henry's law by
   binding haemoglobin. Saturable metabolism of halothane. Skin and membrane
   loss, measured and found negligible. Recovery against MAC-hours, and his
   argument with Steve in the margins about whether it is truly linear. Ends on
   what stanpumpR does NOT model — metabolism of the volatiles, gas-space
   expansion by nitrous oxide, intertissue diffusion — which is the chapter's
   own lesson turned on the program.

**How the chapter came to be is itself part of the track** (Shafer, 2026-12-11:
*"I was very careful to get the science correct, because I knew that Ted was
failing ... I pressed him for details that remained unclear. He and I were both
very happy with the final result. Maybe in the video(s) for that chapter Tom
and I can talk about how that chapter came to be."*). So part 1 opens as a
two-hander: Steve telling Tom how the document was made — an editor with real
command of the field pressing a dying man for the details that were still
unclear, because there would be no second chance to ask. Both were happy with
what came out. That is the provenance of every number the track then teaches
from, and it is the sort of thing no textbook ever records.

It also settles a question the scripter would otherwise have to ask. The
bracketed passages are Steve's questions, not Eger's text, and several are
disagreements Eger never answered — so one must never be quoted as Eger's own
view. But the exchange itself is some of the best material in the chapter: two
scientists arguing over whether "linear" is the right word, one of them out of
time. The chapter also closes on Eger's father's death and his own diagnosis;
how much of that belongs in a teaching film remains Steve's call, but the
making of the chapter he has now asked for by name.

Track 12 therefore has a guest: part 1 is a Shafer-and-Henthorn two-hander, and
needs Tom's approval like every other.

**Track 13 — Intravenous anesthetic pharmacokinetics and pharmacodynamics (4).**
Again the science first: volumes and clearances as constructs rather than
anatomy, the sum of exponentials, the effect site and hysteresis,
context-sensitive decrement, and the pharmacodynamics — concentration against
effect, potency, synergy. `models/covariates`, `models/effect-site`,
`models/interaction` and `models/fat-free-mass` are its documentation.

**Track 14 — Target-controlled infusion (4), with Talmage D. Egan.** Shafer,
2026-12-11: *"I think I should do the TCI videos with Talmage Egan, rather than
with Tom Henthorn."* Egan is a co-author of Minto 1997 — the model in most TCI
pumps, and the paper episode 2 puts on the screen — and of Kim 2017, the
remifentanil model stanpumpR runs above a BMI of 30, so he is in the library
twice over. All four parts are two-handers and need his approval like any other
guest. Built mostly on the three
companion reviews of 2016 — and a correction worth making before it is spoken:
they are in ***Anesthesia & Analgesia* 2016;122**, not *Anesthesiology*
(Struys et al., 56–69, the history; Absalom et al., 70–78, a mature technology;
Schnider et al., 79–85, the safety of TCI), which is what
`inst/app-help/history.md` is built from. The course draws on that page's
**STANPUMP to stanpumpR** account as well: where the algorithm came from, what
the pumps do, how a target becomes a rate, which model is in which pump, and
the safety argument. `tci`, `history`, `opentci` and `models/minto-schnider`
are the written counterparts.

Each part of each course **links to the segment of the help it teaches**
(§5.2.1), so a viewer who wants the written version lands on the paragraph
rather than the page.

### Track 11 — How stanpumpR was built (one episode)

Shafer, 2026-12-09. One episode on building the program from papers and code:
how a model gets from a PDF to a curve (the archive, the digest cards, the
seven things a drug needs); **the role of Claude Code**, said plainly rather
than implied; **adversarial audit by other LLMs** — what Gemini, ChatGPT,
Devin and CodeRabbit have each caught, and the standing rule that an external
review produces leads and never findings; and the **hardening against
malicious attack**: that a bookmark link is untrusted input, what the Drug
Library and the grids refuse, and why the Single Paper Review keeps nothing.

It is the episode that answers "should I believe any of this?" by showing the
machinery rather than asserting the conclusion.

---

## 3. The 15-minute episode blueprint

### 3.1 Every episode opens on something that is not what you expected

The series teaches science, so it has to be enjoyable, and the cheapest source
of delight is the program's own counterintuitive results. stanpumpR is unusually
rich in them, and each one is a hook that also changes what a clinician does.
Build each episode around one, state it as a question in the first thirty
seconds, and let the simulation answer it:

| Episode | The surprise |
|---|---|
| 1 | Most of the program is invisible, and that is the design: the page shows only the controls your own dose table reads. Add a ventilator and a dozen appear. |
| 3 | The plasma peaks in seconds; the brain peaks a minute and a half later. You are dosing the wrong curve. |
| 5 | Two opioids, same infusion, same target — one patient wakes in minutes, the other in hours. |
| 7 | A 150 kg patient does not get twice the dose of a 75 kg patient, and the equation the TCI pumps use bends the wrong way past a BMI of 43. |
| 10 | 1200 mg of gabapentin is not twice 600 mg. Pregabalin, beside it, is. |
| 12 | Codeine does nothing at all in about one patient in ten. |
| 14 | The agent alone is below MAC-awake while the summed MAC says 1.0. The patient may be aware. |
| 15 | Stopping carbamazepine *raises* lamotrigine — weeks later. |
| 19 | At 0.5 L/min the vaporizer dial is not the concentration the patient breathes. |
| 20 | Nitrous oxide turning off makes a patient on room air hypoxic. |
| 21 | Cardiac output halves and the end-tidal agent goes *up*. |
| 21 | An endobronchial tube's shunt is one that more oxygen does not fix. |
| 21 | Desflurane at 3,000 m: same dial, less anesthetic. |
| 27 | Three equal increases in phenytoin dose; three wildly unequal steady states. |
| 26 | Naproxen twice a day takes three days to reach the concentration it will hold. |
| 29 | Levodopa's benefit arrives after the plasma peak has gone, and wears off before the next dose. |
| — | Calcium chloride is not calcium gluconate (`calcium-salt-substitution`). |

A viewer who learns one of these per episode has learned thirty things that
change practice, which is a better promise than "a tour of the interface".

### 3.2 What every episode opens and closes with

Two fixed elements, in every episode without exception (Shafer, 2026-12-09),
and the checks enforce both:

- **A conflict-of-interest disclosure, in the opening scene.** He has none, and
  the disclosure says so rather than being left out — a series that teaches
  dosing should declare it in the first ten seconds. Episode 1: *"he has no
  conflicts of interest to declare, and nor, being a computer, have I."*
- **Thanks and an address, in the closing scene.** *"Thank you for watching"*,
  and **steven.shafer@stanford.edu** for comments and suggestions, spoken as
  words and shown on a closing card. Comments are wanted; the address is how
  the series improves.

The videos go to **YouTube** eventually, which makes both of these more
load-bearing, not less: the opening disclosure and the closing address are what
a stranger arriving from a search needs.

### 3.3 The four blocks

Roughly **1,800–2,100 spoken words** at a teaching pace. Four blocks:

1. **0:00–2:00 — The clinical question.** Open on the finished curve or the
   bedside dilemma, not a title card. State what the viewer will have built by
   minute twelve.
2. **2:00–6:00 — The build.** Either type the case live (episodes 1, 4, 7, 16:
   the viewer must see where the units go) or load the scenario and say so
   ("this link puts the case in for you"). After minute 6 of episode 1, prefer
   loading: typing a six-row infusion schedule on camera is dead air, and the
   deep link is also what makes the capture reproducible.
3. **6:00–12:00 — One variable at a time.** Change one thing, pause 2–3 s after
   the redraw, name what moved. Grid edits need **Apply Changes**; the Physiology
   panel needs **Apply**. Say so each time — it is the single most common thing a
   new user gets wrong.
4. **12:00–15:00 — The caveat and the challenge.** Open the drug's help page,
   read where the model came from, repeat that the curve is a typical prediction
   and not a measurement, and leave one 60-second exercise.

### 3.4 Keeping it enjoyable for fifteen minutes

Four devices, all cheap in a generated pipeline:

- **Give the plot the frame.** stanpumpR's plot is a card between two sidebars,
  so in the capture's page its drawing area is 22% of the frame and the curve
  — the thing a resident is meant to read — is small. Both sidebars have the
  program's own collapse arrow, so a scene that is about the plot folds them
  away with `panels: collapsed` and the drawing becomes 76% of the frame, 3.4x
  wider, measured. It is a real click on a real control, so the viewer is being
  shown something they can do themselves, and the script says so as it happens:
  a control nobody mentions is a control nobody finds. `panels: open` brings
  them back for the scenes that are about them (videos/README.md, "Giving the
  plot the frame").
- **Zoom to what is being discussed.** The plot is tall and the dose grid's
  cells are small. The capture browser is under the manifest's control, so a
  scene can apply a CSS transform to magnify a panel or a cell while the
  narration is on it, and release it afterwards — an in-browser Ken Burns, with
  no post-production and no auto-zoom tool guessing where to look.
- **Draw on the plot, not over it.** Callouts, arrows and a moving time cursor
  injected into the page as an SVG overlay stay aligned to the panel they point
  at, at any viewport, in both themes.
- **Let the narrator stop.** When the picture needs longer than the sentence —
  a simulation running, a Visualizer playing, a long redraw — the narration
  pauses and the script hands over: *"as shown here"*, *"let's watch this
  run"*, *"watch the solid line"*. A scene declares it with `watch_seconds`,
  the frame is held for at least that long, and the silence costs nothing
  because the next clip is simply delayed. Silence used deliberately reads as
  confidence; silence that happens by accident reads as a fault, which is why
  it is declared in the manifest and covered in the script (Shafer,
  2026-12-09). If the capture overruns anyway, the narration waits there too:
  §5.3.
- **Short sentences.** Synthetic narration falls apart on long subordinate
  clauses, and clinical prose is full of them. Twelve to eighteen words a
  sentence reads as confident; thirty-five reads as a machine. This is the
  single biggest lever on whether the audio sounds like a teacher.

---

## 4. Recommended LLM roles

No generative video model (Sora, Veo, Runway): they hallucinate UI and distort
the curves, and the curves are the content.

| Task | Tool | Why |
|---|---|---|
| Curriculum, manifests, narration | **Claude Code**, pointed at this repository | It reads the actual labels, units, scenario ids, drug library rows and function signatures. Every UI string in a manifest is checkable against the source, and §5.5 makes the build check them. |
| Rough-cut critique | **Gemini** | Multimodal video ingestion: upload the rendered `.mp4` and get legibility, pacing and missed-unit notes by timestamp. |
| Adversarial clinical read | **ChatGPT**, or a second Claude pass | Audits the narration for ambiguous clinical phrasing before audio is synthesized. |

Treat every external claim about the program as a lead to check against the
code, not a finding — the same rule the repository already applies to external
audits.

**Why the scripting role goes to a repository-aware agent.** The first draft of
this guide is the argument: written without the repository, it put halothane in
the gas engine, renamed Time until threshold, and sent viewers to an API
endpoint that is not hosted — three errors a viewer would hit within seconds of
following along, and none of them visible to the author. The failure mode of
this particular project is not weak prose; it is confident detail about a
program that moves weekly. An agent reading `R/`, `inst/app-help/` and
`R/help-scenarios.R` cannot invent a checkbox, and §5.5 turns that from a habit
into a build check. That is the whole of the reason, and it is narrow: it
recommends repository access, not any particular model.

What the scripting agent cannot do, and must not be trusted to do: judge whether
an episode is engaging, hear the narration's prosody, or tell whether a curve
reads clearly at tablet size. Those need a human viewing and a multimodal pass
over the rendered file — which is why the Gemini row exists and why §9 builds
episode 1 twice.

---

## 5. The pipeline: video as code

### 5.1 Where it lives

```
videos/
  README.md                     how to build one episode
  episodes/
    01-first-simulation.yaml    the manifest: scenes, narration, interactions
    ...
  build/
    build.mjs                   orchestrates: audio, capture, assembly
    capture.mjs                 Playwright driver (see 5.3)
    voice.mjs                   ElevenLabs calls + audio cache
    assemble.mjs               FFmpeg concat + .srt from the manifest
  cache/audio/<sha256>.mp3      keyed by narration text + voice id
  out/Episode_01.mp4            not committed
```

Three precedents in the repository already do most of this, and the build should
reuse them rather than invent a fourth way:

- **`tests/playwright/harness.js`** starts the app itself —
  `Rscript -e 'shiny::runApp(run_app(), port = 7400, launch.browser = FALSE)'`
  in Shiny test mode — drives it with Playwright, and has a CDP hook for
  throttling. Capture should launch the app exactly this way, so a video is
  built against the working tree and not against production.
- **`data-raw/help-scenario-visualizers.R` + `.mjs`** already generate the help
  pictures: R writes the Visualizer runs, the `.mjs` serves
  `inst/www/stanpumpR-viewer.html` over HTTP and captures it with
  puppeteer-core. Visualizer episodes (21–23) follow this path, not the app's.
- **The deploy workflows** already build a generated artifact from the installed
  commit (the help search index, `helpSearchIndexWrite()`). Video builds are the
  same kind of step.

### 5.2 The storyboard is the episode

Shafer, 2026-12-09: *"each episode should have a written audio track and a
storyboard for the video. These should be in the repository, and publicly
visible. The storyboard and accompanying text narrative will serve the same
function as the digests. It exists in this format so it can easily be
maintained as new ideas, new drugs, and new documentation is written."*

So the authored thing is a **document**, not a data file:
`videos/episodes/<nn>-<slug>.md` — Markdown, so GitHub renders it; YAML
frontmatter for what the build needs; one `##` section per scene holding what
is on screen, what the capture does, and the narration as prose. The machine
reads it (`videos/build/storyboard.mjs`); nobody generates it. That is the
digest-card arrangement exactly, and for the same reason: the readable record
is the source, and the machine-readable form is derived.

Three consequences worth stating:

- **It is editable by hand, including for jokes.** Shafer: *"I'll likely edit
  the storyboards to toss in wisecracks that I think I can get away with."*
  The narration is ordinary paragraphs; nothing about the format punishes
  rewriting a sentence. The directives are bold-labelled lines, so an edit to
  the prose cannot break the machinery.
- **It is the review surface.** A storyboard diff reads like a script, which
  is what makes a change to an episode reviewable at all. A YAML diff does not.
- **Videos are fully regenerable** as rendering improves (Shafer, the same
  day), because the storyboard outlives any renderer: the thing kept in the
  repository is the writing and the shot list, not the pixels.

### 5.2.1 Checked against the documentation

Shafer: *"It should all be directly linked to the written documentation. Just
as pull requests keep the documentation linked to the stanpumpR code, pull
requests should also be checked against the storyboards."*

Each storyboard's frontmatter names the help pages it must stay true to:

```yaml
documents:
  - quick-start
  - reading-the-plot
  - models/effect-site
  - drugs/propofol
  - scenarios/propofol-bolus
```

The checks hold every one of those to a page that exists, in the build and in
the ordinary R suite — so a page that is renamed or removed fails the suite and
names the episode. The link runs the other way too, and that is the point: a
pull request that changes one of those pages is a pull request that has to look
at the storyboard, because the episode is describing what that page says. An
episode citing nothing is a warning, not an error, since the mathematics track
may legitimately cite only `models/`.

What the checks cannot do is notice that a page's *meaning* changed while its
name stayed. That is a reviewer's job, and naming the pages in the frontmatter
is what tells the reviewer where to look.

### 5.3 The manifest the build derives

One file per episode. Narration and interaction live together so the audio's
measured duration sets the timing — nothing is hand-aligned.

```yaml
episode: 1
title: Your first simulation, and why the effect site lags
built_against: auto          # stamped from stanpumpRBuild()$commit
voice: <elevenlabs voice id>
viewport: { width: 1920, height: 1080, zoom: 1.5 }
scenes:
  - id: open
    narration: >
      A seventy kilogram man is about to receive two milligrams per kilogram
      of propofol. Watch what the brain sees.
    open: "?scenario=propofol-bolus"
    wait: idle                 # Shiny idle, never a fixed sleep
  - id: effect-site
    narration: >
      The plasma concentration peaks within seconds. The effect site peaks a
      minute and a half later, and that is the concentration that matters.
    hover: { panel: propofol, at_minutes: 1.6 }
    pause_after: 2.5
  - id: threshold
    narration: ...
    click: { label: "Time until threshold" }   # checked against the source
```

Rules the schema should enforce:

- **State by URL, not by clicking.** A scenario deep link (`?scenario=<id>`) or a
  bookmark query sets the whole case — patient, dose table, events, graph
  options — in one navigation, and a bookmark is how the app already restores a
  case. Clicking through a dose table is for the episodes that teach dose entry.
- **`wait: idle`, never a sleep.** The harness already waits on the app's own
  state rather than the clock.
- **Every `label` is a real string.** See §5.5.

### 5.4 Capture hazards particular to stanpumpR

Each of these will appear on camera if the manifest does not handle it:

- **The Working cover.** After 3 seconds of a busy session the page is covered
  with "Working. This may take a minute or more." A 52-week antiseizure case or
  a long gas run will show it. Either let it show and narrate it honestly, or
  keep the case small enough that it does not.
- **The idle warning band.** The host closes a connection after 900 seconds
  without input from the browser, and 120 seconds before that a band offers
  "Keep it open". A narrated segment that goes 13 minutes without changing an
  input will show the band. The manifest should touch an input, or the build
  should set `session_idle_seconds: 0` in the `config.yml` it launches with.
- **The startup drug menu and the weekly welcome.** A fresh session opens the
  menu; a `?scenario=` or `?help=` link skips both. Another reason to open by URL.
- **The gas dose-table rules.** Entering a ventilation row makes the app add air,
  oxygen and a ventilation rate, and say what it changed. On camera that looks
  like the app typing by itself unless the narration expects it — episode 16
  should make a feature of it.
- **Every drug in the table is drawn, at 0 too.** A table with a drug at 0 has a
  flat panel; that is deliberate, not a failure.
- **Illicit drugs are opt-in** and drawn in red; the opt-in is off by default.
- **Shiny render lag** between a click and the redraw. Capture at a fixed
  viewport and let `wait: idle` absorb it; do not trim it by hand.

**When the picture takes longer than planned**, the capture does not fail and
does not trim: it records what each scene actually took, and the narration and
the captions are laid out on that *measured* timeline rather than on the plan.
So a slow redraw moves everything after it down by the difference and the
narrator waits, instead of every later sentence arriving early. The build says
how far the film ran over, and warns if the result breaks the episode's
runtime contract. A scene that is *expected* to need the time says so with
`watch_seconds` (§3.4), so the script can cover the silence rather than leave
it bare.

### 5.5 What makes the videos un-stale

This is the part that earns the pipeline. Three checks, run in CI beside the
existing suites:

1. **Every UI string a manifest quotes must exist in the source.** A test walks
   the manifests' `label`, `panel` and control names and greps `R/` and
   `inst/www/` for each, exactly as `test-help-content.R` holds the help pages to
   the code. Rename a checkbox and the video build goes red — which is the
   signal to re-render the episode, not a nuisance.
2. **Every `?scenario=` id must be a live scenario.** `helpScenarios()` is the
   list; a removed or renamed scenario fails the check.
3. **Every numeric claim in narration is either read from the app at build time
   or tagged.** A sentence like "the brain reaches the threshold in 14.6 minutes"
   is pinned to the engine and will drift. Either compute it in the manifest
   (`value: {from: scenario, read: recoveryMinutes}`) and let the narration
   interpolate it, or mark it `volatile: true` so the build lists every such
   sentence for review. Prefer the first.

Then: **re-render on demand, not on every commit.** A full six-voice,
thirty-episode render costs real money at the TTS API. So the audio cache is
keyed by the hash of the narration text plus the voice id, and only changed
scenes re-synthesize; screen capture is cheap and always re-runs. A monthly
scheduled build against master, plus a manual build before a release, is the
right cadence. Each output is stamped with `meta.build` so a viewer can tell
which program version they are watching.

### 5.6 Build stages

1. `node videos/build/build.mjs --episode 1 --check` — validate the manifest,
   resolve `built_against`, run the §5.5 checks. (`--check` with no `--episode`
   checks every manifest; the build takes no positional arguments.)
2. Audio: for each scene, cache lookup, else ElevenLabs; record exact
   millisecond durations.
3. Capture: launch the app from the working tree, drive the scenes, record at
   1920×1080, timed to the audio durations.
4. Assemble: FFmpeg concat; `.srt` generated from the manifest's narration (so
   captions are never transcribed, and never wrong); burn in the intended-use
   strip and the build stamp.

### 5.7 The render stack, assessed

The first draft's tool list is mostly right. Where it is wrong, it is wrong by
adding a tool the pipeline does not need.

| Tool | Verdict |
|---|---|
| **Playwright** for capture | **Keep.** Not merely adequate — the repository already drives the app with it (`tests/playwright/`), so capture inherits a harness that knows how to start the app, wait on its state and throttle the network. Nothing else is a candidate. |
| **ElevenLabs** for narration | **Keep.** The API, the millisecond durations the pipeline times against, the `.pls` pronunciation dictionary and the voice licensing are all needed, and nothing else has all four. Its weakness is long sentences (§3.4). |
| **FFmpeg** for assembly | **Keep.** Concat, the caption burn-in and the intended-use strip are all it is asked to do. |
| **Remotion** | **Drop, probably.** It brings a React render pipeline to do what §3.4 does inside the capture browser for free. Reach for it only if the series wants real motion graphics — animated titles, transitions between tracks — and treat that as a separate decision from the episode pipeline. |
| **Descript** | **Keep, but only for §6.** Editing audio as text is the right tool for a hand-made take and redundant once the manifest holds the narration. |
| **OBS / OpenScreen / FocuSee** | **Keep for §6 only.** Auto-zoom recorders guess where to look; a manifest knows. |
| The Visualizer's own **Video** button | **Use it, and prefer it.** Tracks 7 and the Visualizer segments elsewhere need no screen capture at all: the Visualizer already encodes H.264 MP4 in the browser with WebCodecs, paints its own overlays and the intended-use strip onto every frame, and takes the patient's covariates only if asked. That is a cleaner, higher-fidelity path than capturing a window containing it — and one more thing that regenerates itself when the program changes. |

So the stack is: Playwright + ElevenLabs + FFmpeg for the app episodes, the
Visualizer's own exporter for the Visualizer episodes, and nothing else in the
required path.

---

## 6. The manual fallback

Keep it for the pieces a manifest genuinely cannot drive: a face-to-camera
introduction, a whiteboard derivation, or a first pass at an episode before its
manifest is written.

Audio first, then click along to playback: script in Markdown, generate the
voice in Descript or ElevenLabs, review at 1.5×, then record the screen while
listening on headphones, so there are no spoken mistakes to edit. Drop the
capture onto the timeline, trim the render lag, export with captions. Budget
1–2 hours an episode — and expect to redo it by hand the next time the UI moves,
which is the argument for §5.

---

## 7. The narrator

### 7.1 Claude Shafer

Each episode's narrator introduces himself as **Claude Shafer**. The name is the
series' own disclosure: Claude writes and speaks the narration, the
pharmacology and the judgement are Shafer's, and the viewer is told both in the
first ten seconds rather than left to wonder.

A standing opening line, varied in wording but not in content:

> "I'm Claude Shafer. The voice is synthetic; the pharmacology is Steven
> Shafer's."

Two consequences worth settling before episode 2:

- **The persona has its own voice, which is not a clone of yours** (§7.2). A
  cloned Steven Shafer voice calling itself Claude Shafer would be the one thing
  the name is meant to avoid. Where you speak in the series you appear as
  yourself, in your own voice, named — and the contrast between an English
  narrator and the American pharmacologist whose work it is makes that switch
  audible without a caption.
- **Say once, per episode, that the narrator is synthetic.** The intended-use
  strip already rides on every frame of a Visualizer video; the spoken line
  above is the audio equivalent. It is also the honest answer to a viewer who
  asks whether a real person checked this: a real person did, and his name is on
  the program.

One caution, raised once and then left to you: "Claude" is Anthropic's product
name, so a published series whose narrator carries it may read to some viewers
as an Anthropic production. If that matters, the fix is a line in the
description rather than a different name.

### 7.2 Making the voice

**The brief: British, aristocratic, warmly engaging, a little bemused. A cross
between Sir David Attenborough and John Cleese.** Received Pronunciation,
unhurried, amused by what the simulation has just done rather than impressed by
it.

This is the first draft's instinct, and it was right; an earlier pass of this
guide moved away from it and should not have. It is also, on reflection, the
correct register for this series rather than merely a pleasant one: §3.1 builds
every episode on a result that contradicts what the viewer expected, and
understatement is how that lands. *"Three equal increases in dose. Three
rather unequal steady states. Phenytoin, it turns out, has opinions."* An
enthusiastic American e-learning voice would flatten exactly the moment the
episode exists for.

Two things it must not become: arch, so that the joke outstays the teaching; or
a performance of either man's voice. **The brief is a character, not an
imitation** — generate an original voice from the description, never a clone
trained on Attenborough's or Cleese's recordings. Their voices are theirs.

1. **ElevenLabs Voice Design**, prompt approximately:

   > "An elderly, refined British male narrator in his seventies. Received
   > Pronunciation, aristocratic but warm. Hushed, curious, articulate,
   > unhurried, faintly amused. Natural-history documentary cadence. Studio
   > condenser microphone, close, dry."

   Generate three or four candidates and audition each on the same two
   paragraphs: one with a drug name and a unit in it, one with a punchline.
   Most designed voices do the first well and the second badly; pick for the
   second.
2. **A licensed Voice Library actor** — filter Accent: British, Age: Old,
   Category: Narrative & Story — if no designed candidate carries the dryness.
3. **Your own voice, as yourself**, for the cold opens, episode 38, and anywhere
   the series speaks from experience rather than from the program. A
   professional clone on 30–60 minutes of your lectures, or simply recorded.

Lock the choice before episode 2: a voice change mid-series is audible, and the
audio cache is keyed by voice id, so changing it re-synthesizes all thirty
episodes.

### 7.3 Writing for this voice

The register is a constraint on the script, not a setting on the synthesizer,
and the manifests are where it is won or lost:

- **Understate the surprise.** The result is remarkable; the narrator need not
  say so. "That is not what most of us were taught" beats "This is amazing!"
- **Let a clause land, then stop.** Short sentences (§3.4) are also what makes
  dryness possible — a pause carries the humour that an exclamation mark cannot.
- **Never at the viewer's expense.** The bemusement is directed at the
  pharmacology, which is genuinely odd, and never at the resident watching, who
  is tired and doing their best.
- **One flourish an episode, not one a minute.** Attenborough earns his wonder
  by spending it rarely.
- **Wisecracks are welcome, and Shafer's are final.** He writes: *"Humor
  throughout will be welcome. I'll likely edit the storyboards to toss in
  wisecracks that I think I can get away with."* A joke he adds to a
  storyboard stays; it is his series and his licence to spend. Do not trim one
  for pacing, and do not ask the checks to police tone.

### 7.4 Pronunciation and units

Keep a spoken-text field in the manifest separate from what is on screen, and
upload a `.pls` pronunciation dictionary:

- **Units spoken out:** write "two micrograms per kilogram per minute" in
  narration while `2 mcg/kg/min` is on screen; "six point two liters per minute"
  for `6.2 L/min`.
- **Parameters:** *k-e-zero* for `ke0` (never "kee-oh"); *vee-one* for V1;
  *M-E-A-C* or "minimum effective analgesic concentration"; *MAC* as a word;
  *tee-vah* or "total intravenous anesthesia"; *sip two D six* for `CYP2D6`;
  *F-G-C* for `L/min (FGC)`, expanded once per episode as "fresh gas
  compensation"; *S-p-O-two* and *P-a-O-two*; *end-tidal C-O-two*.
- **Drug lexicon** generated from the library rather than typed: remifentanil,
  dexmedetomidine, remimazolam, sevoflurane, desflurane, buprenorphine,
  hydromorphone, cenobamate, eslicarbazepine, lacosamide, semaglutide,
  tirzepatide, acenocoumarol, levosimendan, esketamine, suzetrigine,
  macitentan. Build the `.pls` from `drugDefaults_global.csv` so a new drug
  joins the dictionary with its row.

American spellings in the manifests and in all on-screen text, per the
repository's rule: hemoglobin, hematocrit, anesthesia, color, liter, vapor. Do
not then fight the voice over them — an RP narrator will say *heem-o-globin* and
*an-ees-THEE-zha*, and that is correct for the character. Spelling is a
repository rule about text; pronunciation belongs to the narrator.

### 7.5 Guests

Shafer, 2026-12-10, on the second narrator: *"The point is to have someone
really vested in making these fun for viewers."* That is the reason for guests,
and it is a better one than variety. An episode with two voices holds attention
because the timbre changes every half-minute and because a hard idea can arrive
as an answer rather than an assertion — but what it really buys is a colleague
who reads every line, because his name is on it.

A guest is **named the same way the narrator is**: Thomas K. Henthorn is voiced
by **Claude Henthorn**. The convention is load-bearing rather than a joke. The
disclosure lands in the credit itself, so a viewer learns both voices are
synthetic from the name on the screen and not only from the spoken line; and it
scales, which "a synthetic Tom" would not.

Each guest is a declaration in the episode's own frontmatter — `speaker`, the
real person in `for:`, a `register:` the script is written to, and the caption
name in `short:` — with the voice id in `videos/build/voice.json` under the same
key (`videos/README.md`, *Two narrators*). Captions use **surnames**: SHAFER,
HENTHORN (Shafer, 2026-12-10). It is the register the literature names them in,
and it still reads correctly when a third and fourth person sit down, where a
first name would have to be re-decided each time.

**Two gates, because a guest signs off twice.** Shafer's own description of what
he asks of a guest: *"All the person would need to do is read, edit, and approve
the script, and then view, edit, and approve the video."*

| Flag | What it records | What it releases |
|---|---|---|
| `approved: true` | They have read and approved the **script** | The voice stage will speak their lines |
| `film: true` | They have viewed and approved the **cut** | The DRAFT marker comes off the frame |

They are separate because approving a script is not approving what the cut made
of it: the camera, the pacing and the edit all happen afterwards. Most of an
episode's life is spent in the state between them, which one flag could not
express. While either is outstanding the film carries **DRAFT — NOT FOR
RELEASE** burnt into every frame, beside the intended-use strip, because a
marker that lives in a filename comes off with a rename and the risk worth
guarding against is a draft reaching a third person who takes it for the
episode. `--allow-unapproved` is how the draft gets recorded in the first place,
which is how the guest gets something to read; it has to be typed on every run
and it is not the approval.

Neither flag is Claude's to set, and being handed somebody's voice is not that
person's approval of anything. The author of the series signs off on neither
(`self: true`): he writes the one and cuts the other.

**Asked, or to ask.** Thomas K. Henthorn — episode 1, on why the program exists
(and himself an author of three of its models: methadone, PPX, and the
time-to-peak-effect method that carries every ke0 in the library). Doug Eleveld
on fat-free mass is the one Shafer named next, 2026-12-10, and the obvious one:
he wrote the propofol model the library runs on, and FFM scaling is the part of
it most users never think about.

---

## 8. Visual checklist

- [ ] **Browser zoom 125–150% at 1080p, 175%+ at 4K.** Dose-table cells, units
      and axis labels must be legible on a tablet.
- [ ] **One fixed viewport for the whole series** (1920×1080), set in the
      manifest, so panels do not reflow between episodes.
- [ ] **Open by URL**, so there is no startup menu, no welcome, and the same
      state every build.
- [ ] **Subtle cursor and click highlights**, to follow transitions between the
      dose grid, the Patient Profile and the plot.
- [ ] **Pause 2–3 s after each redraw.** The eye needs it; the manifest's
      `pause_after` is where it goes.
- [ ] **Say "Apply"** wherever a change needs it.
- [ ] **Name the panel before reading it.** With 30 drugs the plot is tall; the
      viewer needs to be told which strip is being discussed.
- [ ] **Visualizer episodes: one window per view**, or **Tile** in GasEngineR,
      and remember a companion window plays in step with its hub.
- [ ] **Flag size-covariate traps** where a model has no weight term, so a
      viewer understands when `mg` and `mg/kg` dosing do — or do not — change the
      curve.

---

## 9. Build order

Not in episode order. Build the ones whose capture is simplest first, so the
pipeline is proved before the hard episodes:

1. **Episode 2** end to end, by hand (§6) *and* as a manifest, to compare.
2. **Episodes 1, 3, 4, 5** — same shape, scenario-loaded, no new machinery.
3. **Episode 30** — mostly help pages and narration; it sets the series' voice.
4. **Track 6** — the gas engine, which needs the dose-table rules and the
   Working cover handled.
5. **Track 7** — the Visualizer, which needs the puppeteer path of §5.1.
6. **Episode 31** — terminal and API capture, a different driver again.
7. The rest, in order.

---

## 10. What changed from the first draft

| First draft | Corrected |
|---|---|
| Six episodes | Thirty, in nine tracks; the first draft's six are now tracks 1, 5 and 6 plus episodes 29–30 |
| "halothane" among the inhaled agents | The gas engine carries nitrous oxide, sevoflurane, isoflurane and desflurane (`R/gasProperties.R:81`); there is no halothane model |
| "recovery/decrement lines" | **Time until threshold** |
| "querying `stanpumpr.io/api`" | The API *documentation* is published at stanpumpr.io/api; the service is not hosted there. A video must run `run_api()` locally or a self-hosted server (`inst/apidocs/api.md`, *Base URL*) |
| "20–40% clearance variability" | The library's medians are 33% on clearance and 37% on volume, with a 23% residual — the Bayesian panel's defaults are 35% and 23% |
| Pipeline B as an option | The pipeline, with a repo layout, a manifest schema, CI checks and an audio cache (§5) |
| Nothing on the Visualizer | Track 7 |
| Nothing on physiology | Episode 19, and the ventilated patient throughout track 6 |
| Nothing on Bayesian updating | Episode 28 |
| Nothing on the blood gases | Episode 18 |
| Nothing on GasEngineR | Episode 23 |
| Nothing on the 75 teaching scenarios | Every episode loads one; it is also what makes capture reproducible |
| Nothing beyond anesthesia | Track 8; 394 doseable drugs in 23 categories, of which anesthesia is 41 |
| Voice: an "elderly, refined British male natural-history narrator" | **Kept — the first draft was right**, and an intervening pass of this guide wrongly moved away from it. Refined to the Attenborough-and-Cleese brief (§7.2), as an original designed voice rather than any real narrator's, and given a name: Claude Shafer (§7.1) |
| Remotion and Descript in the required path | Neither is needed once the storyboard holds the narration (§5.7); the Visualizer renders its own episodes |
| Nothing on what makes an episode enjoyable | §3.1 and §3.4: every episode opens on a counterintuitive result |

Three things in the first draft were right and are kept: no generative video
models; the inhaled agents are absent from the Simulation API; and the voice.

---

## 11. Open decisions

Settled, and recorded here so they are not reopened by accident:

- **The viewer is a physician in training** (§1). Not patients: a patient
  audience would need its own series, its own register and a different
  intended-use statement.
- **Fifteen minutes, every episode.** A topic that will not fit is split.
- **The narrator is Claude Shafer** (§7.1), in an original British voice to the
  Attenborough-and-Cleese brief (§7.2).

- **Every episode opens with a conflict-of-interest disclosure and closes with
  thanks and steven.shafer@stanford.edu** (§3.2), both enforced by the checks.
- **Thirty is an idea, not a limit** (§2); the series runs as long as it needs.
- **Three four-part lecture courses** teach the science itself — inhaled,
  intravenous, and TCI (tracks 12–14) — with stanpumpR as the engine, not the
  subject.
- **YouTube is the destination**, eventually (§3.2).
- **Every episode is a storyboard in the repository** (§5.2), publicly visible,
  edited by hand, and checked against the documentation it cites (§5.2.1).
- **Fifteen minutes is a ceiling**, never a target (§1).
- **There is a mathematics track** (track 10), each episode of which opens by
  saying it is about the mathematics and that the pharmacology does not require
  it; and **one episode on how stanpumpR was built** (track 11).
- **Production stops after episode 1** until Shafer has watched it (2026-12-09).
  Nothing in §2 beyond episode 1 is written until then: the curriculum is a
  plan, not a commitment, and the first film is what tells us whether the
  register, the pacing and the fifteen-minute shape are right.
- **Cost is not the constraint; Shafer's time is** (2026-12-09). Where a choice
  trades money against his attention, spend the money. In practice that means
  one paid account (§5.7) and as few decisions put to him as possible.

Still open:

1. **Thirty episodes, or six plus a reference shelf.** Given how little time the
   audience has, some of tracks 3 and 8 may be better as 4–6 minute single-point
   clips than as full episodes. The six-episode path (§1) is the series either
   way; the question is what shape the other twenty-four take.
2. **Where the manifests live**: `videos/` as above, or under `tools/` beside the
   Visualizer's build.
3. **Whether a video build runs in CI** or only on demand (§5.5 recommends on
   demand, with CI checking only that the manifests still match the program).
4. **Which designed voice candidate** Claude Shafer gets (§7.2), and whether you
   record the cold opens as yourself.
5. **Hosting and captions**: YouTube, stanpumpr.io, or both; and whether the
   `.srt` files are committed as the series' transcript. For this audience,
   captions are not optional — a resident watches on a phone with the sound off
   more often than anyone would like to admit.
6. **CME credit.** Not a production question, but the one thing that would make
   a time-poor resident choose this over sleep. Worth asking the department.
