# AmiodaroneR: design

*Written 2026-12-30 at Steven L. Shafer's request:*

> "I want to create a new routine called 'AmiodaroneR'. It will be TDM, but just for amiodarone. I'll create a link to 'AmiodaroneR.io' once the routine is written and merged. The point is to help clinicians adjust amiodarone doses during chronic therapy to balance cardiac rhythm stability against amiodarone toxicity. This has been a lifetime goal of my friend, Tim Pollak."

*Every choice that is his to make is marked `[decision]` and collected at the end. The app is built: `R/amiodaroneApp.R`, tests `tests/testthat/test-amiodarone-app.R`. It is published at https://amiodaroner.io since 2026-12-30; what was set and verified is under* Deployment.

## What it is

AmiodaroneR is therapeutic drug monitoring for long-term oral amiodarone on a page of its own: one patient, the daily doses taken, the serum levels measured, the patient's own clearance, where the level is going, and a dose schedule that brings it to the target.

**It is a fourth app of the package**, beside stanpumpR, GasEngineR and TDMEngineR:
- `run_amiodarone_app()`, in `R/amiodaroneApp.R`;
- selected by the content environment variable `STANPUMPR_APP=amiodarone` on a host that runs the repository's root `app.R` (`R/standalone-apps.R`), and by `inst/amiodarone/app.R` on one that runs the file it is pointed at;
- its page's `<title>` is `AmiodaroneR`, which is how a deployment is told from the other three.

**TDMEngineR opens the same page for a link that names amiodarone**, `?drug=amiodarone` in its address, since 2026-12-31 (`tdmEngineDrugEditions()`; `docs/tdm-engine-r.md`, *The drug link*). It is this edition, so the two cannot differ; only the address differs, and there the page served is TDMEngineR's until the server has put this one in its place.

**It is an edition of the TDMEngineR page**, not a page of its own. `tdmEngineEdition()` (`R/tdmEngineApp.R`) is a list of what differs between TDMEngineR and an app for one drug; `tdmEngineUI()` and `tdmEngineServer()` take one. TDMEngineR is the default edition, and its page is unchanged by the mechanism: it was compared byte for byte before and after. So:
- a change to the TDMEngineR page reaches AmiodaroneR, as a change to the engine reaches both;
- AmiodaroneR has no pharmacokinetics of its own. The model is the library's `amiodarone` (`R/drugs_amiodarone.R`: Pollak, Bouillon and Shafer, *Clin Pharmacol Ther* 2000;67:642-652). The update is `bayesianUpdateDrugs()`, the schedule `tdmSchedule()` and the plot `simulationPlot()`;
- a case within a year gives the same estimate here, in TDMEngineR and in stanpumpR at the same slider settings. The test holds it.

## What differs from TDMEngineR

| | TDMEngineR | AmiodaroneR |
|---|---|---|
| Drug | any of the drugs with a drawn range | amiodarone, with no control that chooses it |
| Longest case | one year | five years |
| Time units | minutes, hours, days, weeks; opens in hours | days and weeks; opens in days |
| Variability sliders start at | 35%, 35%, 23%, the library's medians | 33%, 100%, 29%, amiodarone's own |
| The plot shades | the therapeutic range (5% either side of the typical value until 2026-12-30) | the whole range, 1.0 to 2.5 mg/L |
| The plot runs | a tenth past the last entry | at least half a year past it |
| Suggest a schedule rounds to | a step taken from the dose running | 100 mg/day, half of the scored 200 mg tablet |
| Suggest a schedule draws a level | every week (an oral drug) | every four weeks |
| Examples to load | none | three |
| Under the estimate | nothing more | the clearance, what the dose settles at, and the dose for the target |

### One drug

The server reads the drug from the edition, never from an input, so nothing a browser sends can make this page run another drug. The page has no `tdmDrug` control at all.

### Five years

Amiodarone's terminal half-life is 55 days, and its patients take it for years: Pollak's cohort was followed for a mean of 24 months and as long as 92. stanpumpR's longest plot is a year, and that is the limit of its update and its schedule too (`BAYES_MAX_TIME`).

A year is not enough. The model starts with an empty body at the first dose entered, so a history must reach back far enough to hold everything a level depends on. Measured against an independent solution of Pollak's model at one constant dose:

| The history starts this long before the level | The model is this far short of steady state |
|---|---|
| 6 months | 7.6% |
| 9 months | 2.5% |
| 1 year | 0.8% |
| 2 years | 0.01% |

A patient at steady state entered with nine months of history would have every level read 2.5% low, which the update would take for a slower clearance. And a year that holds nine months of history has three months left for the schedule.

So this edition names its own longest time, five years (`AMIODARONE_APP_YEARS`):
- `bayesianUpdateDrugs(longest =)`, `tdmSchedule(longest =)` and `tdmScheduleDefaults(longest =)` take it. The argument is appended, and its default is the year, so every other caller is as it was: stanpumpR, TDMEngineR and the HTTP API still set aside a level after a year and still refuse a target held past one.
- `bayesianLongest()` holds any caller's value to `BAYES_LONGEST_LIMIT`, ten years. The value is a constant of the caller's code, never a number a user typed. The year's limit exists because a level typed at 1e12 minutes once held a worker, and a longer history must not reopen that.
- What bounds the work is unchanged: a week for a pump's target or an inhaled agent, and `MAX_SCHEDULED_DOSES` for a schedule's repeats.
- The engines needed nothing. The model is two compartments with a constant daily rate, in closed form, and five years cost what one does.
- The test compares five years of the library's model, across a hold of 500 days and two restarts, with an independent eigenvalue solution of Pollak's Table II, to one part in a million.
- **Days and weeks end on the same day, day 1,825.** The plot's lengths (`amiodaroneAppLengths()`) are whole years in days and whole weeks in weeks, and the last of each is the longest time itself, which is 260.71 weeks. Left in whole weeks, the weekly lengths ended at 260 weeks, day 1,820: a level entered for one of the last five days was fitted while the page was in days and set aside once it was in weeks, and Suggest a schedule's own default hold-to time was refused there (Devin's review of PR 1483). `tdmEngineEdition()` now refuses an edition whose lengths end anywhere but at its longest time.

The page says what to do with a longer history: enter the last years, starting at least a year before the first level.

### The sliders start at amiodarone's own values

33% between patients on clearance, 100% on the volumes and 29% within a patient. They are the re-estimate recorded in `docs/bayesian-tdm-review/amiodarone.md`: the paper's own 76 patients, every typical value fixed at Table II, a log-transformed residual, which is the form the update uses. Its log-domain SDs are 0.32 on CL1/F, 0.86 on V2/F, 0.82 on CL2/F and 0.28 on the residual.

- The volume slider carries V2/F and CL2/F together and stops at 100%, a log-domain SD of 0.83.
- The paper itself prints 31% on clearance and 58% and 56% on the two volume terms, and no residual at all.
- These are the values Shafer gave Pollak on 2026-12-09 for use with stanpumpR's sliders, 33% and 29%.
- At steady state only the clearance and the residual matter: the level is the dose over the clearance. The volume's variability acts in the first months.

### Under the estimate

Three numbers a clinician adjusting a long-term dose asks for, from the fit the page already holds (`amiodaroneAppSteadyState()`):
- this patient's clearance, and the model's for a patient of this size;
- what the dose running at the end settles at, and whether that is inside the range;
- the daily dose that settles at the target, 1.5 mg/L, and at each end of the range.

At steady state the level is the daily dose over the clearance. That is the model's own steady state, not new arithmetic, and the test holds it to the simulated level after five years on one dose.

The dose running at the end is the one the simulation runs: the rate set at the last time a row is entered for, and rows entered for one time add, which is the engine's rule for every rate (`doseLines()`). So with 400 and 300 mg/day both entered for the last day, the curve and the summary both settle at 700 mg/day's level, and the summary says the two rows were added. A second row for one day is more often a slip than a second tablet, and the note under the doses grid says to enter one row for a day. The summary read the last row alone until Devin's review of PR 1483, where it said 1.31 mg/L, inside the range, under a curve that settled at 3.06.

### Examples

- **Two years on 400 mg/day, and levels above the range.** A 72-year-old woman of 65 kg, loaded within the label's ranges and kept on the label's usual maintenance. Her levels (2.4, 3.0 and 3.1 mg/L at three months, one year and two) are those of a patient like her who clears amiodarone at 0.70 of the model's rate, rounded to one decimal; the test recomputes them. The update reads a clearance 0.77 of the model's, and Suggest a schedule holds the drug for eight weeks and then gives 200 mg/day. It is defined in `R/amiodaroneApp.R`, because no stanpumpR teaching scenario can run past a year.
- **Loading: a high level at four weeks**, stanpumpR's scenario `amiodarone-level-taper`.
- **Starting: Pollak's stepped loading, no level yet**, stanpumpR's scenario `amiodarone-pollak-regimen`.

An example's doses and levels are placed once the page's patient fields hold the example's patient, and never before. Placed at once, they were fitted to the previous patient first, a wrong estimate on the screen for the three seconds the fit takes, and then fitted again (seen in a browser). The fields answer in a fraction of a second. If they have not shown the patient within five seconds (`TDM_EXAMPLE_WAIT_MS`), the example is given up: nothing is placed, the case on the page stays, and the page says the example was not loaded. Until CodeRabbit's review of PR 1483 it was placed after the wait all the same, which is the wrong-patient fit the wait exists to prevent. Checking that change in a browser found something worse beside it: the wait was read from a debounced reactive, which is recomputed when it is next read and not when its time runs out, so every example loaded more than the wait after another was taken at once to have waited too long, and was placed before the browser had answered. The wait is now copied by an observer at the moment it runs out, and a test loads three examples with time passing between them. The kept rows are minutes, so an example is shown in whichever unit the page is in.

## What it does not do

- **It fits amiodarone's level only.** Desethylamiodarone is drawn, as the library draws it, and is not fitted. A laboratory reports both, and the update can fit a measured metabolite of a dosed parent, but the TDM page takes one drug's levels. No therapeutic range is established for it.
- **It models no effect and no toxicity.** The range is the label's and the target Pollak's. The page says to use the lowest effective dose and to watch for pulmonary, hepatic, thyroid and visual toxicity whatever the level.
- **Times are days from the first dose entered**, not calendar dates. A chart records dates.
- **Intravenous amiodarone** is another model (`R/drugs_amiodaroneIV.R`) and is not on the page.
- **Nothing is carried between this page and stanpumpR**, and a case does not survive a reload. Both are phase 3 of TDMEngineR (`docs/tdm-engine-r.md`) and will reach this page with it.
- **The HTTP API is unchanged.** `POST /tdm/v1/fit` and `/schedule` take amiodarone as they did, within a year.

## Deployment

**It is published at https://amiodaroner.io since 2026-12-30** (Pacific), a content item on Posit Connect Cloud that Steven L. Shafer created that day; *As published* below has what was set, what was verified and what was learned on the way. Nothing in the repository deploys it: the platform republishes it from `master` each night at 11:45 PM Pacific, as it does the other three apps.

It is a content item as TDMEngineR is, and `docs/deploy-without-disconnecting.md` has the traps met standing that one up. The steps, in order:

1. **Create a content item** from this repository's `master`, primary file `app.R`. Connect Cloud runs the root `app.R` whatever primary file is named.
2. **Set the content environment variable** `STANPUMPR_APP` to `amiodarone`, and press **Republish** in the same page visit. A saved variable is not applied until that button is pressed, and a scheduled publish does not carry it.
3. **Set Public access last**, on the item's own Access page. Organization access and Public access reset each other, and public access set in the creation form does not persist.
4. **Set the schedule**: Settings, Schedule, Repeat **Daily** (click the option; typing it leaves the form on Monthly), time zone **America/Los_Angeles**, At **23:45** (the field takes 24-hour time), Skip weekends off. That is fifteen minutes after TDMEngineR. An item with auto-publish off and no schedule never updates again. Leave **Automatically publish on push** off.
5. **Add the domain** `amiodaroner.io`. The certificate's validation record is `<domain>.<account-uuid>.dcv.connect.posit.cloud`, with the account's UUID, so it can be placed before the domain is added.
6. **Verify by which app answers.** The page's `<title>` must be `AmiodaroneR`. A 200 proves nothing: the wrong app returns one too, and so does Connect Cloud's own loading page on the first request to an idle item. The worker's log says `STANPUMPR_APP is "amiodarone": running run_amiodarone_app().` as it starts.

`www/robots.txt` is served by every app, so search engines may crawl the page once the item is published.

### As published, 2026-12-30

What was set, by Shafer in the dashboard, each step read back to this session as he did it:

| | |
| --- | --- |
| Source | this repository, branch `master`, primary file `app.R` |
| Variable | `STANPUMPR_APP` = `amiodarone`, added under **Advanced settings** on the publish form |
| Automatically publish on push | off |
| Access | public |
| Schedule | daily, 11:45 PM, America/Los_Angeles, weekends included; the page showed the next publish as that night |
| Domain | `amiodaroner.io`, registered at Cloudflare the same day |

Verified by which app answers, from a cloud session at 00:39 UTC on 2026-12-31: `https://amiodaroner.io/` returned 200 with `<title>AmiodaroneR</title>` on the first request, with the doses grid, the levels grid and the examples in the page, no drug list and no sign-in page; `/robots.txt` returned the repository's own file. The page was fetched, not driven: no fit or schedule was run on the published site from that session.

What was learned, none of it in Posit's guide:

- **The domain's record is entered as `@` at Cloudflare.** Posit's dialog names the routing record's host as the bare label, `amiodaroner`, for a domain that has no subdomain. Cloudflare's Name field is relative to the zone, so that label makes a record for `amiodaroner.amiodaroner.io`. The two records are a CNAME `@` to `edge.connect.posit.cloud` and a CNAME `_acme-challenge` to `amiodaroner.io.<account id>.dcv.connect.posit.cloud`, both DNS only (grey cloud).
- **"Records to remove" in Posit's dialog are Posit's own.** Cloudflare answers a CNAME at the root of a zone with the addresses it points to, so Posit's check then lists four A and four AAAA records for `@` as records to remove. They are the addresses of `edge.connect.posit.cloud` (the same four that `tdmenginer.io` resolves to), nothing at Cloudflare holds them, and nothing is to be removed: the domain's row reads Verified all the same.
- **A domain that is verified and not yet assigned answers 404**, in plain text: "Page Not Found. The page you are looking for does not exist." That is a third answer to tell apart from the two the notes already had. A private item answers 200 with Posit's sign-in page, and an idle item answers 200 with Posit's loading page; a 404 with a valid certificate means the name reaches Posit and no content item has it. It is assigned on the item's own Settings, URL.
- **A new item has no schedule.** The Schedule page opened with **Enable schedule** off and no next publish time, as the notes on GasEngineR and TDMEngineR warn. With automatic publishing off as well, the item would have stayed at the code of the day it was made.
- **The variable set on the publish form.** Shafer saw the item running as AmiodaroneR at its Posit address before the domain was assigned, which suggests that a variable added on the publish form is applied by the first publish. It was not confirmed on the worker's log, and the item was republished when the domain was assigned, so step 2's rule stands for a variable added or changed later.
- **The account holds five custom domains** with this one: `stanpumpr.io`, `gasenginer.io`, `tdmenginer.io`, `test.stanpumpr.io` and `amiodaroner.io`. Posit's guide gives a limit per plan (one, five or ten), and this session did not see which plan the account is on. If a sixth is refused, `test.stanpumpr.io` is the one to release, and `docs/audits/ui-black-box-audit-prompt.md` names it as the address to audit. Shafer chose to keep it until then (2026-12-30).
- `www.amiodaroner.io` has no record. It was not asked for, and this session could not check how the other sites answer at `www`.

## Decisions for Shafer

Each is one constant or one line, and each has the value Claude chose so that the app could be built.

1. **The sliders' starting values** `[decision]`: 33%, 100%, 29%. Since 2026-12-31 they are amiodarone's rows of the variability registry (`inst/extdata/pkVariability.csv`, marked `reestimated`), read by `tdmEnginePriors()` as every drug's page reads its own; until then they were a constant in `R/amiodaroneApp.R`. The values did not change. On 2026-12-11 he chose the fit with the paper's own error model as the one that matches the paper. Its residual is proportional plus additive (19.4% and 0.173 mg/L), which the update cannot carry, and how it should is still open in `docs/bayesian-tdm-review/amiodarone.md`. That fit's values would be about 32% on clearance, 80% to 100% on the volumes, and a residual of 23% at 1.5 mg/L (28% at 0.87 mg/L, 20% at 3).
2. **Five years** `[decision]` (`AMIODARONE_APP_YEARS`), and ten as the most any caller may ask for (`BAYES_LONGEST_LIMIT`).
3. **The schedule's defaults** `[decision]`: 100 mg/day, and a level every four weeks (`AMIODARONE_APP_DOSE_STEP`, `AMIODARONE_APP_LEVEL_DAYS`). In long-term therapy levels are drawn every few months; four weeks is half a half-life, and the form's menu changes it.
4. **The plot runs half a year ahead** `[decision]` (`AMIODARONE_APP_AHEAD_DAYS`).
5. **The intended-use statement** is the project's own, which says "perioperative patient care". This page is for long-term outpatient therapy. `[decision]`: whether this page says it differently.
6. **A dedication** `[decision]`: whether the page names Tim Pollak, beyond citing the paper, and in what words.
7. **Desethylamiodarone's levels** `[decision]`: whether the page should take them. The update supports a measured metabolite; the page would need a second levels column.
8. **Calendar dates** `[decision]`: whether doses and levels should be entered by date, with the first dose's date as day 0.
9. **A link from stanpumpR** `[decision]`: whether the amiodarone help page and the teaching scenarios point to AmiodaroneR.io once it is live.

## Found on the way, in TDMEngineR

Three were in the page AmiodaroneR shares and were at first set right for this edition only. All three have since been set right in TDMEngineR.

Two were then set right in TDMEngineR too, the same day (Steven L. Shafer, 2026-12-30: "Fix TDMEngineR's plot band and level label"; `docs/tdm-engine-r.md`, *The band and the level's unit*):
- **Its plot shaded 5% either side of the typical value**, where its own introduction says the plot shows the therapeutic range, and where stanpumpR's default is the range. It now shades the range.
- **Its levels grid asked for a level in "mcg"**, the library's code for the unit, where the unit is mcg/mL. It now names the unit its panel is titled in. AmiodaroneR keeps its own words for it, "mcg/mL".

The third was set right there later the same day (Steven L. Shafer, 2026-12-30: "Fix three TDMEngineR display and plot-length flaws"; `docs/tdm-engine-r.md`, *The year in weeks*):
- **In weeks its plot ended at day 364**, a day short of the year its daily plot and its update reach (`MAX_TIMES`: 52 weeks against 365 days). A level entered for day 365 was fitted while the page was in days and set aside, as after the end of the plot, once it was in weeks (run on 2026-12-30: three levels used in days, two in weeks). This is the flaw Devin's review found in AmiodaroneR, one day wide where AmiodaroneR's was five. In weeks TDMEngineR's plot now has one length more, the year, so both units end at day 365.

One was fixed for both, being in the code they share:
- **A time shown in another unit came back changed.** A grid drawn again sends its rows back, and the grids wrote a time with seven digits: day 100 shown in weeks returned as day 99.99997, and the last day of an AmiodaroneR case, day 1,825, as day 1,825.0001, past the end. The grids now write and read a time with stanpumpR's own pair (`minutesToDisplayTime()`, `minutesInUnit()`), of which a kept time is a fixed point. In TDMEngineR the only visible change is more digits in a time that is no whole number in the unit shown (14.28571429 weeks where it showed 14.28571).

## Reviews

**Devin Review, 2026-12-30** (of 0040536; two findings, each reproduced with its own numbers before anything was changed):
1. *Weekly display drops valid measurements.* Real, in both parts: the weekly plot ended five days before the daily one, and the schedule's default hold-to time was refused in weeks. Fixed in `amiodaroneAppLengths()`, held by the edition's own validation, and with it the time round trip above, without which the last day itself was still lost.
2. *Conflicting forecasts for same-day doses.* Real: the summary read the last row where the simulation adds the rows of one time. Fixed in `amiodaroneAppSteadyState()`.

**CodeRabbit, 2026-12-30** (of 0040536; two findings):
1. *Use the same five-year endpoint for days and weeks.* Devin's first finding again.
2. *Do not bypass `patientShown()` when the wait expires.* Right: an example whose patient the page's fields had not shown within the wait was placed all the same, and so fitted to the patient before. It is now given up, nothing placed, and the page says so. The larger defect was beside the finding, as with the external audits: on every load but a page's first the wait was taken to have run out at once (above), so the bypass was the usual path and not a slow connection's.

Tests: the blocks of `test-amiodarone-app.R` that name a review; seventeen mutations of the fixes each turn one red.
