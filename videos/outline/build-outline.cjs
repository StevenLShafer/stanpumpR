const {
  Document, Packer, Paragraph, TextRun, HeadingLevel, AlignmentType,
  Table, TableRow, TableCell, WidthType, ShadingType, BorderStyle,
  PageBreak, LevelFormat, convertInchesToTwip
} = require('docx');
const fs = require('fs');

const W = 9360;                      // US Letter less 1" margins, in DXA
const GREY = 'F2F2F2';
const CARD = '8C1515';

const P = (text, opts = {}) => new Paragraph({
  spacing: { after: opts.after === undefined ? 120 : opts.after, line: 276 },
  alignment: opts.align,
  children: [new TextRun({ text, bold: opts.bold, italics: opts.italics,
                           size: opts.size || 22, color: opts.color })]
});

const Rich = (runs, opts = {}) => new Paragraph({
  spacing: { after: opts.after === undefined ? 120 : opts.after, line: 276 },
  children: runs.map(r => new TextRun({ text: r.t, bold: r.b, italics: r.i, size: 22, color: r.c }))
});

const Bullet = text => new Paragraph({
  numbering: { reference: 'bullets', level: 0 },
  spacing: { after: 80, line: 276 },
  children: [new TextRun({ text, size: 22 })]
});

const cell = (text, { bold, shade, width, bullets } = {}) => new TableCell({
  width: { size: width, type: WidthType.DXA },
  shading: shade ? { type: ShadingType.CLEAR, fill: shade, color: 'auto' } : undefined,
  margins: { top: 80, bottom: 80, left: 110, right: 110 },
  children: (bullets || [text]).map(t => new Paragraph({
    spacing: { after: 0, line: 252 },
    children: [new TextRun({ text: t, bold, size: 19 })]
  }))
});

// # | Episode | What it teaches
const COLS = [620, 2740, 6000];
const episodeTable = rows => new Table({
  columnWidths: COLS,
  width: { size: W, type: WidthType.DXA },
  rows: [
    new TableRow({
      tableHeader: true,
      children: [
        cell('#', { bold: true, shade: GREY, width: COLS[0] }),
        cell('Episode', { bold: true, shade: GREY, width: COLS[1] }),
        cell('What it teaches, and the case it loads', { bold: true, shade: GREY, width: COLS[2] })
      ]
    }),
    ...rows.map(r => new TableRow({
      children: [
        cell(String(r[0]), { width: COLS[0] }),
        cell(r[1], { width: COLS[1], bold: !!r[3] }),
        cell(r[2], { width: COLS[2] })
      ]
    }))
  ]
});

const GCOLS = [2400, 2600, 2200, 2160];
const guestTable = rows => new Table({
  columnWidths: GCOLS,
  width: { size: W, type: WidthType.DXA },
  rows: [
    new TableRow({
      tableHeader: true,
      children: ['Episode', 'Subject', 'Proposed guest', 'Where things stand']
        .map((t, i) => cell(t, { bold: true, shade: GREY, width: GCOLS[i] }))
    }),
    ...rows.map(r => new TableRow({
      children: r.map((t, i) => cell(t, { width: GCOLS[i] }))
    }))
  ]
});

const H1 = text => new Paragraph({ text, heading: HeadingLevel.HEADING_1 });
const H2 = text => new Paragraph({ text, heading: HeadingLevel.HEADING_2 });
const Track = (name, note) => [
  new Paragraph({ text: name, heading: HeadingLevel.HEADING_2 }),
  ...(note ? [P(note, { italics: true, after: 140 })] : [])
];

const children = [];

// ---------------------------------------------------------------- title
children.push(new Paragraph({
  spacing: { after: 60 },
  children: [
    new TextRun({ text: 'stanpump', size: 56, bold: true, color: '1A1A1A' }),
    new TextRun({ text: 'R', size: 64, bold: true, color: CARD })
  ]
}));
children.push(P('The complete video curriculum', { size: 36, bold: true, after: 60 }));
children.push(P('An outline for comment · 11 December 2026', { size: 24, italics: true, after: 300 }));

children.push(H1('1. What this is'));
children.push(P(
  'A plan for a complete set of video instruction to accompany stanpumpR: what each episode ' +
  'teaches, which case it opens, and who might present it. It is circulated for comment ' +
  'before any of it is made.'));
children.push(P(
  'The audience is physicians, and residents above all. Every episode stands alone — any ' +
  'one of them is somebody’s first — and the tracks below group them for browsing rather ' +
  'than prescribe an order.'));
children.push(Rich([
  { t: 'Fifteen minutes is a ceiling, not a target.', b: true },
  { t: ' An episode is as long as its one idea needs, and most of the mathematics episodes ' +
       'will be much shorter. The build refuses an episode that runs over.' }
]));
children.push(Rich([
  { t: 'The number of episodes is open.', b: true },
  { t: ' What follows is 61. An earlier draft said thirty, which was a serious ' +
       'underestimate: section 6 sets out what thirty leaves out, and most of that list ' +
       'deserves an episode. An episode earns its place by having one thing to teach that ' +
       'changes what a clinician does; the series is finished when the things worth ' +
       'teaching have been taught.' }
]));
children.push(P('Comment is wanted on four things in particular:', { after: 80 }));
children.push(Bullet('Which episodes are missing, and which are not worth making.'));
children.push(Bullet('Which single episodes are really two, and which pairs are really one.'));
children.push(Bullet('Who should be in them — see section 3.'));
children.push(Bullet('Whether a resident with fifteen minutes would actually watch it.'));

// ---------------------------------------------------------------- guests
children.push(H1('2. How an episode is made, and what a guest is asked to do'));
children.push(P(
  'Each episode is a storyboard: a text file holding the narration, the camera moves and ' +
  'the case to load, kept in the stanpumpR repository beside the code. Every number spoken ' +
  'is resolved from the program at build time rather than typed into the script, and each ' +
  'episode declares the documentation pages it must stay true to, so that a change to the ' +
  'program is checked against the episodes that describe it. That is what keeps the series ' +
  'from quietly going stale, which is the usual fate of software videos.'));
children.push(P(
  'The narration is synthesised, and each voice is named for the person it speaks for — ' +
  '“Claude Shafer”, “Claude Henthorn”. Every episode says in its first ' +
  'minute that the voices are synthetic. Nobody is asked into a recording studio.'));
children.push(Rich([
  { t: 'A guest is asked to do two things, and the build enforces both.', b: true },
  { t: ' First, read and approve the script: no line attributed to a real person is ' +
       'spoken until they have read it. Second, view and approve the cut. Until both are ' +
       'done the film carries ' },
  { t: 'DRAFT — NOT FOR RELEASE', b: true },
  { t: ' burnt into the picture, and that is a property of the build rather than of good ' +
       'intentions. A guest may of course rewrite their own lines; that is rather the point ' +
       'of asking them.' }
]));

children.push(H1('3. The people'));
children.push(P(
  'Twelve episodes are intended as two-handers, with seven guests between them. The conversation is there because a question ' +
  'asked by somebody who has spent a career on the subject is worth more than the same ' +
  'point made by a narrator who cannot be contradicted.'));
children.push(guestTable([
  ['1. Introduction to stanpumpR; 2. Where the numbers come from; 48. How the chapter came to be', 'The interface and why any of this exists at all; what a population model actually claims; and how Eger’s last chapter was written',
   'Thomas K. Henthorn', 'Both scripts written, episode 1 rendered as a draft cut; awaiting his reading'],
  ['8. Allometric scaling', 'Why clearance scales as the three-quarter power, and what that means at the extremes of size',
   'Douglas J. Eleveld', 'Proposed. The propofol model in stanpumpR is his'],
  ['10. The role of genetics', 'Which genotypes change kinetics enough to change a dose',
   'Evan D. Kharasch', 'Intended. The methadone model is his, with Henthorn'],
  ['15. Buprenorphine', 'A partial agonist, a saturable sublingual route, and a plasma curve that parts company with the effect',
   'Pamela Shafer', 'Proposed'],
  ['33. Osmolality', 'Mannitol, the osmolal gap, and what a concentration means for an osmotic agent',
   'Michael Todd', 'Intended'],
  ['36. TDM with amiodarone', 'Therapeutic drug monitoring on a drug with a months-long half-life and an active metabolite',
   'P. Timothy Pollak', 'Intended. The amiodarone model is his, with Bouillon and Shafer (2000). Waits on the amiodarone TDM model being finished'],
  ['Track 14, all four parts', 'Target-controlled infusion: where the algorithm came from, and what a pump is allowed to do',
   'Talmage D. Egan', 'Proposed 2026-12-11. A co-author of Minto 1997, the model in most pumps, and of Kim 2017, the remifentanil model stanpumpR runs in obesity']

]));
children.push(P(
  'Only Henthorn has been approached: his scripts were sent on 11 December 2026 and he has not ' +
  'yet replied. The other names are here to be discussed, not announced.', { italics: true }));

// ---------------------------------------------------------------- curriculum
children.push(new Paragraph({ children: [new PageBreak()] }));
children.push(H1('4. The curriculum'));
children.push(P(
  'Sixty-one episodes in fifteen tracks. Each names the teaching scenario it opens: a ' +
  'scenario is a link that opens a fresh session with the case already entered, so most ' +
  'episodes need no dose typed on camera. There are 75 of them today, which is also what ' +
  'makes the films reproducible — anyone can open the exact case the episode is ' +
  'discussing. Episodes marked ▸ are two-handers (section 3).'));

children.push(...Track('Track 0 — Orientation',
  'Everything after this assumes the viewer can find things; no other episode spends its minutes on the interface.'));
children.push(episodeTable([
  [1, '▸ Introduction to stanpumpR',
   'Four minutes of conversation on bringing pharmacokinetics to the point of care, then the start screen, the three regions, the tabs, the dose table’s units cell, Apply Changes, the plot as an input, the seven sidebar panels, Settings, and the link that is the case. Loads propofol-bolus.'],
  [2, '▸ Where the numbers come from, and what a population model actually claims',
   'No stanpumpR at all: the papers themselves. The propofol model (Eleveld 2018) and the two remifentanil models (Minto 1997, and Eleveld 2017 built on the same 65 volunteers). What a population paper actually produces — a table — and the two columns beside each other: one value for the typical patient, who does not exist, and one for how far real people depart from him. Interindividual variability against intraindividual, taught on ten people and ten bathroom scales, and the uncomfortable truth that a wrong model is booked as residual error. NONMEM, written at UCSF by Lewis Sheiner and Stuart Beal, and the programs that are not NONMEM.']
]));

children.push(...Track('Track 1 — Reading the plot'));
children.push(episodeTable([
  [3, 'Your first simulation, and why the effect site lags',
   'The dose table, Apply Changes, plasma against effect site, time to peak effect. A 2 mg/kg propofol bolus: the plasma peaks at once, the brain a minute and a half later. Loads propofol-bolus.'],
  [4, 'Time until threshold',
   'The Graph Options box, Settings → Drug Thresholds, the right-hand edge labels. A rocuronium intubating dose: when will this patient twitch? Loads rocuronium-recovery.'],
  [5, 'Context-sensitive recovery',
   'Multi-row infusion schedules; the threshold line after a short and a long infusion. Four opioids, one infusion length each: why fentanyl and remifentanil part company. Loads context-sensitive-opioids.']
]));

children.push(...Track('Track 2 — The patient',
  'Two of these five are new, and both were asked for by name.'));
children.push(episodeTable([
  [6, 'Age, and the patient who is not 35',
   'The Patient Profile, the reference patient, the per-drug help pages. The same propofol dose in a 25-year-old, an 85-year-old and a five-year-old. Loads age-and-propofol, child-propofol.'],
  [7, 'Body size: total weight against fat-free mass',
   'Adjust weight to fat-free mass, the Al-Sallami fat-free mass, the BSA and BMI readout. A 150 kg patient dosed by total weight; then the James parabola the TCI pumps use, and what it does past a BMI of 43. Loads obesity-fat-free-mass, james-lean-body-mass.'],
  [8, '▸ Allometric scaling',
   'Why clearance scales as the three-quarter power of size and volume as the first, where the exponent comes from, and why a child is not a small adult. What the program does with a published model that carries no size covariate at all — it scales it anyway, anchored at the patients the study actually enrolled — and why that is more honest than leaving it fixed. With Douglas Eleveld.'],
  [9, 'Laboratory values',
   'Serum creatinine, albumin, AST, pregnancy. Each field appears only while a drug in the dose table reads it, so an empty Patient Profile is not a stripped-down program. Loads remifentanil-labour.'],
  [10, '▸ The role of genetics',
   'Which genotypes change kinetics enough to change a dose: CYP2D6 and the prodrugs, where the phenotype changes the drug rather than the dose; CYP2B6 and methadone; CYP2C9 and VKORC1 and warfarin. What the program assumes when a genotype is not entered, and why that assumption is deliberately conservative for warfarin and deliberately not for phenytoin. With Evan Kharasch. Loads codeine-cyp2d6, methadone-cyp2b6, warfarin-hamberg-genotype.']
]));

children.push(...Track('Track 3 — Routes and formulations'));
children.push(episodeTable([
  [11, 'Oral drugs: absorption sets the pace',
   'Oral units, the lag, the Depot panel. Oral oxycodone against the intravenous curve. Loads oral-oxycodone, oral-morphine-depot.'],
  [12, 'When twice the dose is not twice the drug',
   'Dose-dependent bioavailability. Gabapentin 600 against 1200 mg, with pregabalin as the linear control. Loads gabapentin-saturable-absorption, pregabalin-linear-absorption.'],
  [13, 'Blocks and depots: regional anesthesia',
   'The tissue route, two-depot absorption, perineural infusions, and the same dose into a vein by accident. Loads regional-anesthesia-absorption, lidocaine-intravascular-injection.'],
  [14, 'Prodrugs, metabolites and the ones that only hurt',
   'Metabolite panels, the red strips that mark a toxic metabolite, parent-plus-metabolite sums against a threshold. Codeine in three phenotypes; tramadol and desmetramadol; lidocaine with MEGX. Loads codeine-cyp2d6, tramadol-oral.'],
  [15, '▸ Buprenorphine',
   'A partial agonist with a ceiling; a sublingual bioavailability that falls as the dose rises, which the library models as saturable absorption; the patch; and why the plasma curve and the clinical effect part company more than for any other opioid in the library. With Pamela Shafer. Needs a scenario written for it.']
]));

children.push(...Track('Track 4 — Interactions'));
children.push(episodeTable([
  [16, 'Propofol and an opioid: synergy on one picture',
   'The Interaction plot, % MEAC. Total intravenous anesthesia with remifentanil, and what the interaction surface says about the pair. Loads tiva-remifentanil-propofol.'],
  [17, 'Opioids lower MAC — and the MAC-awake trap',
   'The opioid-MAC interaction, the MAC panel’s agent-alone and MAC-awake lines, and the warning the program puts above the plot when an opioid is carrying the anesthetic. Loads opioid-mac-interaction.'],
  [18, 'Antiseizure interactions',
   'Thirty-five published interactions, and the companion curve that shows what the drug would have done without them. Valproate doubling lamotrigine; stopping carbamazepine; phenytoin and valproate displacing each other. Loads valproate-lamotrigine-inhibition and two others.']
]));

children.push(...Track('Track 5 — Target-controlled infusion'));
children.push(episodeTable([
  [19, 'TCI: targeting a concentration, not a rate',
   'Plasma and effect-site target rows, the rate panel, Suggest Dosing. A propofol target, and what the pump does in the first three minutes. Loads tci-propofol.'],
  [20, 'Which model is in the pump?',
   'The same targets on Eleveld and on Schnider and Minto, drawn together — and why the program, not the physician, chooses the model. Loads tci-eleveld-vs-minto-schnider.']
]));

children.push(...Track('Track 6 — Inhaled anesthesia and the ventilated patient'));
children.push(episodeTable([
  [21, 'The circle system',
   'The ventilation row and its units, the flowmeters, the vaporizer, the gas panels in the order the program draws them, MAC. Sevoflurane wash-in at high then low fresh gas flow, and what the program adds to the dose table for you — and tells you it added. Loads sevoflurane-washin.'],
  [22, 'Low flow: what the circle gives back',
   'The rebreathed fraction on the Ventilation panel; inspired against end-tidal agent. Two litres a minute, then one, then half: the vaporizer dial stops being the inspired concentration. Loads low-flow-anesthesia.'],
  [23, 'Carbon dioxide, oxygen and the saturation',
   'The carbon dioxide panel and its band, inspired oxygen, arterial oxygen, saturation, arterial pH. Metabolism doubles: a capnogram the ventilator did not cause. Loads rising-metabolism, diffusion-hypoxia.'],
  [24, 'Physiology events',
   'The Physiology panel, the Time field and Apply, the grey ribbon that shows what the physiology changed, the Events panel. Cardiac output halves at forty minutes; an endobronchial tube and its shunt; desflurane at 3,000 m. Loads low-cardiac-output, endobronchial-intubation, desflurane-at-altitude.'],
  [25, 'Emergence, done properly',
   'Time until threshold on a gas, and the two-step recipe: set the ventilation for an end-tidal carbon dioxide of 35 first, then the flows. Why hyperventilating the patient at the end of the case delays emergence rather than hastening it. Loads emergence-sevoflurane, emergence-desflurane.']
]));

children.push(...Track('Track 7 — Seeing the compartments'));
children.push(episodeTable([
  [26, 'The Visualizer: compartments you can watch',
   'The 2D view, the 3D view, the amounts card, and saving a video of the run. A propofol bolus redistributing; a fentanyl infusion coming back out of the tissues. Loads visualizer-propofol-bolus, visualizer-fentanyl-infusion.'],
  [27, 'Watching a gas fill a body',
   'The gas Visualizer after Mapleson’s hydraulic analogue: capacity as the size of the vessel, partial pressure as the depth. The fresh gas, the agent vented, and the carbon dioxide equivalent of what was delivered. Loads visualizer-sevoflurane-washin, visualizer-nitrous-oxide.'],
  [28, 'GasEngineR: the anesthesia machine, in real time',
   'The machine screen with its own controls, the alarms, the graphs window, the tiled windows, the teaching cases — and the button that turns a live case into a stanpumpR dose table. Run a case at the machine: open the vaporizer, drop the flow, watch the capnogram.']
]));

children.push(...Track('Track 8 — Beyond the operating room',
  'The library is 394 doseable drugs in 23 categories, of which the four anesthesia categories are 41. This track is the one that says so.'));
children.push(episodeTable([
  [29, 'Steady states and schedules',
   'Daily, twice-daily and weekly dosing units; days and weeks on the time axis; Skip next dose. Naproxen twice a day taking three days to arrive. Loads naproxen-twice-daily, acetaminophen-arthritis-qid.'],
  [30, 'When kinetics stop being linear',
   'Saturable elimination and autoinduction. Phenytoin: three equal dose steps, three unequal steady states; carbamazepine inducing its own metabolism. Loads phenytoin-saturable-metabolism, carbamazepine-autoinduction.'],
  [31, 'Anticoagulation, and plotting an INR',
   'An output that is not a concentration at all. Warfarin across CYP2C9, VKORC1 and age; fluindione and acenocoumarol beside it. Loads warfarin-hamberg-genotype, vka-fluindione-acenocoumarol.'],
  [32, 'Chronic disease: the rest of the library',
   'Antidiabetics, Parkinson disease, chemotherapy, antihypertensives, antipsychotics. Levodopa wearing off, and why the effect lags the plasma. Loads levodopa-wearing-off.'],
  [33, '▸ Osmolality',
   'An agent whose concentration is not a mass per volume. Mannitol, the osmolal gap, what the baseline serum osmolality in the Patient Profile is for, and why the program carries some drugs on a molar basis. With Michael Todd. Needs a scenario written for it.']
]));

children.push(...Track('Track 9 — Judgment, provenance and programming'));
children.push(episodeTable([
  [34, 'Measured concentrations: updating the model',
   'The Bayesian Updating panel, the measurements grid, the two variability sliders, and the population curve left on the plot beside the fitted one. Measured INRs pulling the warfarin curve onto the patient. Loads warfarin-bayesian-inr.'],
  [35, 'A dose schedule from the measurement',
   'What the Bayesian update is for. Having fitted the individual to the measured levels, the program proposes the regimen that holds the target, rather than leaving the clinician to work backwards from a curve. Waits on the work in progress; this description is written from its title and should be rewritten once the feature lands.'],
  [36, '▸ TDM with amiodarone',
   'Therapeutic drug monitoring where it is hardest: a half-life of months, an active metabolite, and a loading regimen that is still running when the first level comes back. What one level can and cannot tell you. With Timothy Pollak. Loads amiodarone-pollak-regimen, amiodarone-label-loading, amiodarone-stopping.'],
  [37, 'When not to trust the line',
   'The population each model was fitted to, the cautions page, and what is deliberately not modelled. A patient outside the model’s domain; a crisp curve with a third of its clearance and volume unaccounted for.'],
  [38, 'Where stanpumpR came from',
   'The help page’s STANPUMP to stanpumpR account, the Open TCI commentary, the investigators behind the models, how a model gets into the library at all, and the intended-use statement. Scripted last and spoken first: it is the episode that licenses every other one.'],
  [39, 'Programmatic workflows',
   'Installing the package, simulating without the interface, the simulation API, the gas engine’s batch interface, and the TCI API a pump can ask for its next rate. A hundred virtual patients across a weight and age grid.']
]));

children.push(...Track('Track 10 — The mathematics',
  'Each of these opens by saying so: this one is about the mathematics, it is here for whoever wants it, and you do not need any of it to understand the pharmacology. That sentence is the invitation, not a disclaimer. No app capture at all — equations and graphs — and most will be well under fifteen minutes.'));
children.push(episodeTable([
  [40, 'Convolution and deconvolution',
   'Convolution is how linear pharmacokinetics is solved: the disposition function and the input function give the concentration. “Linear” literally means that convolution applies. Deconvolution estimates the disposition function from observations and a known input — the same equation read in the other direction, which is why the pair is one episode.'],
  [41, 'Compartments, and what a rate constant is', 'And what a compartment is not: it is not an organ, and V3 is not fat.'],
  [42, 'Why the sum of exponentials', 'Where the coefficients come from, and why only clearance measures a physiological process.'],
  [43, 'The effect site: one more compartment with no volume', 'Hysteresis, and the time to peak effect as the way a ke0 is carried between models.'],
  [44, 'Context-sensitive decrement, computed', 'Why it depends on how long the infusion ran, and why it is not a half-life.'],
  [45, 'Target-controlled infusion: the controller’s arithmetic', 'How a target becomes a rate, ten times a minute.'],
  [46, 'Saturable elimination, and why it is not a half-life', 'Michaelis-Menten, and why phenytoin’s steady states are unequal.'],
  [47, 'Bayesian updating: the prior, the residual, and what “most probable” means', 'Why between-patient and within-patient variability are different things, and what only their ratio decides.']
]));

children.push(...Track('Track 11 — How stanpumpR was built'));
children.push(episodeTable([
  [48, 'From a paper to a curve',
   'How a model gets from a PDF to a line on a plot: the archive of source papers, the evidence card written for each, the seven things a drug needs before it can be dosed. The role of Claude Code, said plainly rather than implied. Adversarial audit by other language models, what each has caught, and the standing rule that an external review produces leads and never findings. And the hardening: a shared link is untrusted input, and the manuscript tab keeps nothing. It answers “should I believe any of this?” by showing the machinery rather than asserting the conclusion.']
]));

children.push(new Paragraph({ children: [new PageBreak()] }));
children.push(H1('5. Three lecture courses'));
children.push(P(
  'These are arranged differently from everything above: they teach the science, not the ' +
  'program. stanpumpR supplies the pictures. Fifteen-minute parts compose into the ' +
  'hour-long lecture each course replaces, and each part still stands alone for a resident ' +
  'who wants only one.'));

children.push(...Track('Track 12 — Uptake and distribution: Eger’s own account',
  'Taught from Chapter 8, The Evolution of Pharmacokinetics, of Edmond I. Eger II’s autobiography — a memoir and a close description of the science at the same time. Steve owns the copyright and worked through the chapter with Eger six weeks before he died. Five parts, following Eger’s own sections; nearly every one has a control in stanpumpR to demonstrate it with. Part 1 opens as a conversation about how the chapter itself came to be — an editor with real command of the field pressing a dying man for the details that were still unclear, because there would be no second chance to ask.'));
children.push(episodeTable([
  [49, '▸ How the chapter came to be, and why solubility is the key',
   'Opens with Steve and Tom on the making of the chapter itself, then: Fort Leavenworth evenings, Fortran punch cards and the IBM at Berkeley producing a year’s work in minutes; the 1962 conference where closed-form approximations met differential equations. Why solubility slows the rise of alveolar towards inspired concentration, and his thought experiment of a gas with no solubility at all, for which the two are equal even in apnoea. Nitrous oxide against sevoflurane.'],
  [50, 'Ventilation, cardiac output, and the loops between them',
   'Why raising ventilation barely moves an insoluble agent and why raising cardiac output opposes it. The negative feedback that makes spontaneous ventilation safer, the positive feedback that kills, the heart-brain circuit of shock, and why induction is faster in a child than in an adult and in a rat than in a whale.'],
  [51, 'Temperature, V/Q, and one lung',
   'Cooling raises solubility and slows induction. The shunt slider and the endobronchial tube, and his argument that one-lung ventilation threatens oxygenation but rarely carbon dioxide — because oxygen is poorly soluble and carbon dioxide is not. The same reasoning applied to the two gases stanpumpR now carries as states.'],
  [52, 'The circle, overpressure and the concentration effect',
   'What a circle system must have to be one, and where the fresh gas enters. Overpressure read as inspired over alveolar rather than the other way about. And the concentration effect, which he found while trying to disprove it, with the second gas effect called out from the floor the same afternoon.'],
  [53, 'All models are wrong',
   'The fifth compartment no tissue could account for; intertissue diffusion; cyclopropane breaking Henry’s law by binding haemoglobin; saturable metabolism of halothane; skin loss, measured and found negligible. Ends on what stanpumpR does not model, which is the chapter’s own lesson turned on the program.']
]));

children.push(...Track('Track 13 — Intravenous pharmacokinetics and pharmacodynamics'));
children.push(episodeTable([
  [54, 'Volumes and clearances as constructs', 'Only clearance measures a physiological process; everything else usefully relates the dose given to the concentration measured.'],
  [55, 'The sum of exponentials', 'Where the shape of an intravenous curve comes from.'],
  [56, 'The effect site and hysteresis', 'Why the concentration that matters is never the one you measured.'],
  [57, 'Pharmacodynamics: concentration against effect', 'Potency, the steepness of the curve, and synergy.']
]));

children.push(...Track('Track 14 — Target-controlled infusion',
  'All four parts are two-handers with Talmage D. Egan, a co-author of Minto 1997 — the model in most TCI pumps, and the paper episode 2 puts on the screen — and of Kim 2017, the remifentanil model stanpumpR runs in obesity.'));
children.push(episodeTable([
  [58, 'Where the algorithm came from', 'STANPUMP to stanpumpR, and the three companion reviews of 2016.'],
  [59, 'How a target becomes a rate', 'The controller, and what it does in the first three minutes.'],
  [60, 'Which model is in which pump', 'And what follows from the answer being different in different countries.'],
  [61, 'The safety argument', 'What has to be true for a pump to be allowed to do this.']
]));

// ---------------------------------------------------------------- gaps
children.push(new Paragraph({ children: [new PageBreak()] }));
children.push(H1('6. What sixty-one episodes still leave out'));
children.push(P(
  'This is the section most worth arguing with. The library holds 394 doseable drugs in 23 ' +
  'categories. The four anesthesia categories — opioids, hypnotics and sedatives, ' +
  'inhaled anesthetics, neuromuscular blockade — are 41 of them. The plan above gives ' +
  'the other 353 drugs five episodes between them.'));
children.push(P(
  'Each of the following is a candidate episode that is not yet in the plan. Several are ' +
  'plainly worth making; one or two probably are not. That judgement is what this document ' +
  'is circulated for.', { after: 160 }));

const GAPCOLS = [3000, 6360];
children.push(new Table({
  columnWidths: GAPCOLS,
  width: { size: W, type: WidthType.DXA },
  rows: [
    new TableRow({
      tableHeader: true,
      children: ['Candidate', 'Why it may deserve an episode'].map((t, i) =>
        cell(t, { bold: true, shade: GREY, width: GAPCOLS[i] }))
    }),
    ...[
      ['Neuromuscular blockade and reversal',
       'Six relaxants and sugammadex are in the library, and the only appearance of any of them in the plan is rocuronium as an illustration of the threshold line. Reversal, and what sugammadex does to the curve, is unexamined.'],
      ['Antibiotics, and what a band means',
       'Thirty-one antibiotics, drawn against the free concentration with the shaded band set from the expected killing concentration of the common pathogens rather than from a therapeutic range. That is a genuinely different reading of the same picture, and nothing in the plan explains it.'],
      ['Therapeutic ranges: what the shaded band is',
       'The band means four different things depending on the drug — a therapeutic reference range, an effect-site target, a multiple of the minimum effective concentration, a killing concentration — and every drug’s help page says which. A viewer who assumes one meaning everywhere will misread most of the library.'],
      ['Psychiatry, and the consensus ranges',
       'Thirteen antidepressants and nine antipsychotics, whose bands come from the 2026 consensus guideline for therapeutic drug monitoring. Where the guideline’s range is for a different use than the one the band is drawn for, the program says so, which is a lesson in itself.'],
      ['Pediatrics and maturation',
       'Age below 18 is not a scaled-down adult: maturation, postmenstrual age, and the models that are chosen for a child rather than an adult. One scenario touches it; the subject is much larger.'],
      ['Pregnancy',
       'Every drug in the library carries a record of what is known about its kinetics in late pregnancy, and for most of them the honest answer is “nothing measured”. That record, and what to do with it, is a subject of its own.'],
      ['Organ failure',
       'The physiology sliders explore liver, kidney, cardiac and gastrointestinal function that no published model describes. The program is careful to say they are not covariates; that distinction deserves explaining properly.'],
      ['Local anesthetic systemic toxicity',
       'The toxic metabolites, the parent-plus-metabolite sum against a threshold, and an intravascular injection. Currently a line in episode 13.'],
      ['Chemotherapy',
       'Thirty-three drugs, body-surface-area dosing, and models chosen by the patient’s age rather than by the clinician. None of it is in the plan beyond a mention.'],
      ['Antidiabetics and insulins',
       'Thirty-four drugs including the weekly peptides and eight insulins, one of which can be given by pump. The insulins share a single effect site solved from a glucose clamp, which is an unusually clean illustration of what an effect site is.'],
      ['Vasoactive and resuscitation drugs',
       'Twenty-six drugs for the patient who is crashing, and the one place where time to peak effect matters most and is known least.'],
      ['Reading a drug’s help page',
       'Every drug has a page generated from the model that drew its curve, with the parameters at six reference patients, the source paper, and the label. It is the answer to “where did this number come from”, and nothing in the plan shows a viewer how to read one.'],
      ['Single Paper Review',
       'A whole tab of the program, in which a manuscript is checked against its own arithmetic. It is not teaching material for a resident, but it is for an investigator, and no episode mentions it.'],
      ['The Drug Library, units and thresholds',
       'Changing a drug’s units from micrograms to nanograms, editing a threshold, and what travels in the shared link when you do.'],
      ['Illicit drugs',
       'Eight research models behind an opt-in switch, drawn in red. Worth an episode on what the evidence for them is and is not, or worth deliberately leaving alone.'],
      ['A fourth lecture course: population modelling itself',
       'Episode 2 introduces what a population model claims; it does not teach anyone to build one. The Fisher/Shafer NONMEM workshop already exists in two documents, and its Examples volume is a ready-made spine — weights and scales, one and three compartment models, covariates, PD and PK-PD. Four parts, taught like Tracks 12 to 14, aimed at the resident or fellow who wants to fit rather than to read. The question is whether that audience is this series’ audience.']
    ].map(r => new TableRow({ children: r.map((t, i) => cell(t, { width: GAPCOLS[i] })) }))
  ]
}));
children.push(P(
  'Adding the ones that survive discussion would take the series to something between ' +
  'seventy and seventy-five episodes, or about eighteen hours. That is a large body of ' +
  'work, but it is produced from text files rather than from a studio, and the marginal ' +
  'cost of an episode is the writing.', { after: 160 }));

children.push(H1('7. Questions for comment'));
children.push(Bullet('Does the orientation episode belong first, or does a resident want a simulation before a tour?'));
children.push(Bullet('Is fifteen minutes right? Several of these could be eight, and a shorter film is more likely to be finished.'));
children.push(Bullet('Which of section 6’s candidates should be in, and which should be left out on purpose?'));
children.push(Bullet('Should the three lecture courses be made at all, given that they teach the science rather than the program — or are they the most valuable part of the series?'));
children.push(Bullet('Who else should be asked to appear, and on what?'));
children.push(Bullet('Is there an episode here that would change what you do on Monday? If not, that is the most useful comment of all.'));

children.push(new Paragraph({ spacing: { before: 280 }, children: [
  new TextRun({ text: 'Comments and corrections to Steven Shafer, steven.shafer@stanford.edu. ', size: 22 }),
  new TextRun({ text: 'stanpumpR is at https://stanpumpR.io', size: 22, italics: true })
] }));

// ---------------------------------------------------------------- document
const doc = new Document({
  styles: {
    default: {
      document: { run: { font: 'Calibri', size: 22 } },
      title: { run: { font: 'Calibri', size: 56, bold: true },
               paragraph: { spacing: { before: 0, after: 120 }, keepNext: true } },
      heading1: { run: { font: 'Calibri', size: 30, bold: true, color: CARD },
                  paragraph: { spacing: { before: 320, after: 140 }, keepNext: true } },
      heading2: { run: { font: 'Calibri', size: 24, bold: true, color: '333333' },
                  paragraph: { spacing: { before: 240, after: 100 }, keepNext: true } }
    }
  },
  numbering: {
    config: [{
      reference: 'bullets',
      levels: [{
        level: 0, format: LevelFormat.BULLET, text: '•',
        alignment: AlignmentType.LEFT,
        style: { paragraph: { indent: { left: 360, hanging: 240 } } }
      }]
    }]
  },
  sections: [{
    properties: {
      page: {
        size: { width: 12240, height: 15840 },
        margin: { top: 1080, right: 1440, bottom: 1080, left: 1440 }
      }
    },
    children
  }]
});

Packer.toBuffer(doc).then(buf => {
  fs.writeFileSync(process.argv[2], buf);
  console.log('wrote', process.argv[2], buf.length, 'bytes');
});
