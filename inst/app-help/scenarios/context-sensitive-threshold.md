## What to look for

Fentanyl at 2 mcg/kg/hr and remifentanil at 0.2 mcg/kg/min, both started at time zero, both stopped at six hours, on a twelve-hour plot. Neither panel is normalized, so the **time until threshold** line is available on both; each opioid's threshold is its own MEAC, 0.6 ng/mL for fentanyl and 1 ng/mL for remifentanil.

Watch the black line rather than the curves. Through the infusion it reports, at every moment, how long the effect site would take to fall to the MEAC if the infusion were stopped then. For remifentanil it reaches about thirteen minutes within the first half hour and stays there for the remaining five and a half. For fentanyl it climbs the whole way: about seven minutes at half an hour, a quarter of an hour at one hour, an hour and a half at three hours, and about six hours at six. Same patient, same rate; the only thing that changed is how long it ran.

The crossover is at about **forty-nine minutes**. Before it, fentanyl is the faster of the two to wear off; after it, fentanyl is never the faster again.

## Try next

- Stop both at one hour instead of six (edit the 360-minute rows to 60) and set *Max time* to 4 hours. Fentanyl now wears off in about a quarter of an hour, and the difference between the two opioids nearly disappears: the penalty is the infusion's length, not the molecule.
- Turn *Time until threshold* off and set **Normalize to** *Peak effect site*. The black line goes, because a threshold is a concentration and the normalized axis is not — and what you get instead is the comparison [the four-opioid scenario](scenario:context-sensitive-opioids) is built for. The two markers cannot share a plot, which is the honest shape of the trade.
- Raise fentanyl's threshold under **Settings → Drug Thresholds** from 0.6 to 1.5 ng/mL, a concentration nearer deep analgesia than its lower bound. Every reported time shortens, because you have asked a different question of the same curve.

## Background

This is the context-sensitive half-time, which Hughes, Glass and Jacobs described in 1992 for a fall of one half, generalized here from "halve" to "fall to the threshold" and shown continuously through the case rather than as one number per infusion length. Minto, Schnider and Shafer's 1997 simulations are the remifentanil half of it: a fifty per cent decrement time of a few minutes after infusions of any length up to ten hours.

[Time until threshold](help:models/recovery) explains the line and how it is computed; [TCI and the offset of drug effect](help:offset) explains where the idea came from. The companion scenario, [four opioids compared](scenario:context-sensitive-opioids), normalizes instead and so shows the shapes without the line.
