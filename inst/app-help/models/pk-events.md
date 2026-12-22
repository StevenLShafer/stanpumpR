Most clinical events on the Events panel are annotations: they mark the time axis and change nothing. A few change the pharmacokinetics of drugs whose models have parameters for them, and one empties a compartment.

## How it works

A drug's model function returns not one parameter set but a named list of them: `default`, and optionally one per event. When the dose table is simulated, the event table is scanned for events the drug knows about; at each such event the amount of drug in each compartment is carried across unchanged (`convertState()`), the parameters are switched, and the simulation continues with the new rate constants and eigenvalues (`advanceClosedForm1.R`). Because it is the amount that carries, the plasma concentration is continuous across an event only if V1 is: where V1 changes, as it does on bypass, plasma steps instantly by the ratio of the old V1 to the new (C_after = C_before × V1_old / V1_new). Its slope changes in any case. The effect-site concentration does not step: it follows the plasma through ke0, so it is continuous across every event and only bends.

The parameter sets need not have the same number of compartments. A compartment the new set adds starts empty. Drug in a compartment the new set lacks moves to its remaining peripheral compartment, or to the central compartment if it has none, so no drug is created or lost at the event.

An event with the same name as a parameter set triggers that set until the next recognised event. Events the drug does not know about are ignored for that drug.

## The other kind of event: emptying a compartment

**Protamine** works differently. It changes no parameter at all: at its time the **central compartment is emptied** and the peripheral amount carries over, which is how Jia and colleagues represented the reversal of heparin. The arithmetic is still a linear map of the same state the paragraphs above describe (`neutralizeState()` in `R/convertState.R`), applied after the amounts have been carried across, so the system stays linear and every later dose behaves exactly as it would have.

Only a drug that **declares** the event responds to it — a `neutralization` block naming one of the drug's own parameter sets — and for every other drug Protamine is an annotation like any other. That is deliberate rather than an oversight: emptying a compartment is a mechanism only a source that modeled it can justify, so it is not offered to drugs whose papers say nothing about reversal.

## Which drugs respond

Two models, one of each kind.

### Dexmedetomidine in infants

**Dexmedetomidine in infants** (age ≤ 1 year), from Zuppa and colleagues' study of dexmedetomidine during infant cardiac surgery, has parameter sets for

| Event | Meaning |
|---|---|
| CPB Start | On cardiopulmonary bypass at 37 °C |
| CPB36, CPB35, CPB34, CPB33, CPB32, CPB31 | On bypass, cooled to that temperature; V1 scales with (temperature/37)^-1.6 |
| CPB End | Off bypass; clearance recovers with a maturation term |

Clearance on bypass falls to a small fraction of its pre-bypass value (74 against 1240 mL/min at 70 kg before scaling), and the volumes change, so an infusion continued unchanged through bypass produces a rising concentration.

The central volume changes too, so the plasma concentration jumps at each event. At **CPB Start** V1 falls from 132 to 115 L (at 70 kg; both scale the same way with the patient), so plasma jumps **up** by 132/115, about 15 per cent, the instant bypass starts. Each cooling event raises V1 by about 5 per cent per degree, and plasma steps down by 4 to 5 per cent. At **CPB End** V1 becomes 155 L: from bypass at 37 °C plasma falls by about a quarter (115/155), and from 31 °C by under 2 per cent. The effect site rides through all of these without a step. Enter the events on the Events panel (Graph Options → Additional plots → Events) with an infant patient and watch the plasma curve step and bend at each one, and the effect-site curve only bend.

### Unfractionated heparin

**Unfractionated heparin** (`heparin`, the anti-IIa model of Jia and colleagues) responds to **Protamine**, and to nothing else, by emptying its central compartment. The plotted activity falls to zero at that instant (unless a heparin bolus is given at the same moment, which the reversal does not remove) and then climbs again as heparin returns slowly from the periphery — the **heparin rebound**, about 0.04 IU/mL eight hours after bypass and still above 0.02 IU/mL at twenty-four, which is what the paper itself reports. The reversal carries no dose, and it is instantaneous and complete, so a half dose is not a half reversal. [Unfractionated heparin](help:drugs/heparin) has the whole of it. The library's other heparin model, `heparinCPB`, does **not** respond: Delavenne and colleagues model no protamine at all, using their own model only to estimate the dose it would take.

The adult dexmedetomidine model, `heparinCPB`, and every other drug in the library has only the `default` set and declares no neutralization, so it ignores every event.

## Adding event-dependent kinetics to a drug

A model function adds a parameter set for each event it recognizes and lists them in its `events` vector; the names must match the event names in `inst/extdata/eventDefaults.csv` with spaces removed. A model that empties the central compartment at an event instead of changing its parameters declares `neutralization = list(event = "<event>")`, naming the parameter set to be in force from that time (`R/drugs_heparin.R`). See [Contributing a drug or a model](help:contributing).

## Limits

Parameters step at an event; they do not ramp. Temperature on bypass is therefore entered as a sequence of CPB temperature events rather than as a continuous cooling curve, and the clearance recovery after bypass is a step followed by the model's own maturation term, not a gradual rewarming. The events are also not patient-specific: a CPB event means the same thing for every patient of a given age and weight.

Emptying a compartment is as absolute as its source made it: instantaneous, complete and independent of the protamine dose, where a clinician titrates protamine to the heparin given and an inadequate dose leaves heparin circulating. Nothing of protamine's own kinetics, its effect in excess, or any reaction to it is modeled, and the rebound drawn afterwards is the model's peripheral return and not a prediction that a particular patient will bleed.

The plasma step where V1 changes is a consequence of carrying the amounts across an instantaneous switch between parameter sets. The source study estimated separate parameters before, during and after bypass; it does not say how drug moves between them at the moment bypass starts or ends, so the size and suddenness of the step are the program's assumption rather than a measured result.
