// ═══════════════════════════════════════════════════════════════
//  stanpumpR viewer — the player
//
//  Author:    Dr Charles Minto
//  Assisted by: Claude.ai (Anthropic)
//
//  Copyright (c) 2026 Charles Minto and Thomas Schnider
//
//  Permission is hereby granted, free of charge, to any person obtaining a copy
//  of this software and associated documentation files (the "Software"), to deal
//  in the Software without restriction, including without limitation the rights
//  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
//  copies of the Software, and to permit persons to whom the Software is
//  furnished to do so, subject to the following conditions:
//
//  The above copyright notice and this permission notice shall be included in all
//  copies or substantial portions of the Software.
//
//  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
//  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
//  SOFTWARE.
//
//  Plays one drug's run (a "stanpumpR-viewer" run file, version 1 or 2) in the
//  scene: the vessels, arrows and ribbon at the run's concentrations and
//  rates, at any time, by play or the slider. Nothing here computes
//  pharmacokinetics: between the run's times the concentrations are
//  interpolated linearly (where a compartment's volume changes between
//  two times, its amount, divided by the volume in force), and the rate,
//  target, mode and volumes are those in force (the value at the time
//  before).
//
//  A run arrives one of three ways:
//    - from the page that opened this one (window.open), by postMessage:
//      { type: 'stanpumpR-viewer-run', run }. On loading, this page tells
//      its opener it is ready: { type: 'stanpumpR-viewer-ready' }. If
//      stanpumpR cannot make the run it sends the reason instead:
//      { type: 'stanpumpR-viewer-error', message }. A message is taken
//      only from the opener or from this page's origin.
//    - Open run… (a .json file), or a file dropped on the page.
//    - window.STANPUMPR_VIEWER_RUN, if a page that embeds this one sets it.
//
//  Display rules, from the run's typical concentration (the drug's
//  clinical level; when the run gives none, half the run's highest Cp):
//    - heights: the clinical level stands 3 units tall (concScale = 3 /
//      level), so a clinical concentration looks the same for every drug;
//    - decimals: three significant figures at the clinical level;
//    - arrows: drawn as for a syringe of 10/3 x the level per mL (propofol,
//      level 3 mcg/mL: 10 mg/mL), so equipotent rates draw equal arrows;
//    - colour: propofol white, opioids and neuromuscular blockers a light
//      tint of their syringe-label colour, any other drug a pale blue;
//      the run's "color" field, if given, over all of these.
//
//  Flows (version 2, Claude Code for stanpumpR, 2026-11-05): every arrow is
//  read from the amounts as they change, not from clearances, so it holds
//  for any model stanpumpR runs, saturable ones included: the net flow into
//  V2 is V2 x dC2/dt, absorption is d(absorbed)/dt, and elimination is
//  d(eliminated)/dt, where eliminated is the drug given (the run's "given",
//  from time 0) less the drug in V1 + V2 + V3. Over each interval the rate
//  is the interval's own (the series are linear between the times). A run
//  whose input stanpumpR cannot account for ("inputKnown": false) draws
//  elimination as CL1 x Cp and leaves administered and eliminated blank.
// ═══════════════════════════════════════════════════════════════

// Play speeds, seconds of the run per second of play: + and - step through
// them. The first play is at PLAYER_SPEED.
const SPEEDS = [1, 2, 5, 10, 30, 60, 120, 300, 600, 1200, 1800, 3600, 7200, 21600, 43200, 86400];
const PLAYER_SPEED = 1;                  // real time, before a run
const PLAY_SECONDS = 120;                // a run first plays in at most this long
const LIVE_ASK_SECONDS = 60;             // a live run asks for more this long before its end (seconds of play)
// ... but never more than this much of the run ahead (seconds of the run): the
// host runs at most an hour ahead (GAS_LIVE_MAX_AHEAD), so at 1 s = 2 min a
// minute of play, two hours of run, asked again as soon as an hour came
// (Gemini's GasEngineR audit, G2-02)
const LIVE_ASK_RUN_SECONDS = 1800;
const LIVE_MAX_SPEED = 120;              // a live run plays at most 1 s = 2 min, which the host can run ahead of
function speedLabel(v) {
    return v === 1 ? 'Real time' : v < 60 ? `1 s = ${v} s` : v < 3600 ? `1 s = ${v / 60} min`
        : v < 86400 ? `1 s = ${v / 3600} hr` : '1 s = 1 day';
}
const BOLUS_SHOW_S = 1;                  // a bolus's label stays this long (seconds of play)
const DRUG_TINT = { opioid: '#bfe0f5', relaxant: '#f5c4c0', propofol: '#f3efe6', other: '#c7d2fe' };
const MODES = ['manual', 'plasma', 'effect'];

// What is wrong with a run, as one line, or null if the viewer can play it.
// Anything from the file that is shown in the page is a checked number or
// plain text (no <>&"'): interpolation into the cards is then safe.
function runProblem(r) {
    if (!r || typeof r !== 'object') return 'The run is not a JSON object.';
    if (r.format !== 'stanpumpR-viewer') return 'This is not a stanpumpR viewer run (format is not "stanpumpR-viewer").';
    // (version 3: a gas run whose temperature steps, with per-time capacities
    // an older viewer would ignore and draw wrongly, so it refuses one;
    // CodeRabbit on PR 1204)
    if (r.version !== 1 && r.version !== 2 && r.version !== 3) return `This viewer reads version 1, 2 and 3 runs; this one says version ${typeof r.version === 'number' ? r.version : 'not a number'}.`;
    const n = Array.isArray(r.t) ? r.t.length : 0;
    if (n < 2) return 't must be an array of at least two times.';
    for (let i = 0; i < n; i++) {
        if (!Number.isFinite(r.t[i])) return `t[${i}] is not a number.`;
        if (i && r.t[i] <= r.t[i - 1]) return `t must increase: t[${i}] is not after t[${i - 1}].`;
    }
    // An inhaled anesthetic's run (gas.js): its own compartments and flows.
    if (r.kind != null) return r.kind === 'gas' ? gasRunProblem(r, n) : 'kind must be "gas" when it is given.';
    const series = (k, required) => {
        const v = r[k];
        if (v == null) return required ? `${k} is missing.` : null;
        if (!Array.isArray(v) || v.length !== n) return `${k} must be an array as long as t (${n}).`;
        for (let i = 0; i < n; i++) if (!Number.isFinite(v[i])) return `${k}[${i}] is not a number.`;
        return null;
    };
    for (const [k, req] of [['cp', true], ['rate', true], ['ce', false], ['c2', false], ['c3', false], ['target', false],
                            ['given', false], ['absorbed', false], ['depot', false]]) {
        const p = series(k, req); if (p) return p;
    }
    if (r.c2 == null && r.c3 != null) return 'c3 is given without c2.';
    if (r.inputKnown != null && typeof r.inputKnown !== 'boolean') return 'inputKnown must be true or false.';
    if (r.eliminationLinear != null && typeof r.eliminationLinear !== 'boolean') return 'eliminationLinear must be true or false.';
    if (r.amountScale != null && !(Number.isFinite(r.amountScale) && r.amountScale > 0)) return 'amountScale must be a number above 0.';
    if (r.mode != null) {
        if (!Array.isArray(r.mode) || r.mode.length !== n) return `mode must be an array as long as t (${n}).`;
        const bad = r.mode.findIndex(m => !MODES.includes(m));
        if (bad >= 0) return `mode[${bad}] must be one of ${MODES.join(', ')}.`;
    }
    const pk = r.pk || {};
    const vols = ['v1'].concat(r.c2 != null ? ['v2'] : [], r.c3 != null ? ['v3'] : []);
    for (const k of vols) if (!(Number.isFinite(pk[k]) && pk[k] > 0)) return `pk.${k} must be a volume above 0 (L).`;
    for (const k of ['cl1'].concat(r.c2 != null ? ['cl2'] : [], r.c3 != null ? ['cl3'] : []))
        if (!(Number.isFinite(pk[k]) && pk[k] >= 0)) return `pk.${k} must be a clearance of 0 or more (L/min).`;
    // The volumes and CL1 in force at each time, for a model that switches
    // sets at a clinical event (Carbon's third UI audit, 2026-11-15, H8).
    if (r.pkAt != null) {
        if (typeof r.pkAt !== 'object' || Array.isArray(r.pkAt)) return 'pkAt must give v1 and cl1 at each time.';
        for (const k of vols.concat(['cl1'])) {
            const v = r.pkAt[k], min = k === 'cl1' ? 0 : null;
            if (!Array.isArray(v) || v.length !== n) return `pkAt.${k} must be an array as long as t (${n}).`;
            for (let i = 0; i < n; i++)
                if (!(Number.isFinite(v[i]) && (min === 0 ? v[i] >= 0 : v[i] > 0)))
                    return `pkAt.${k}[${i}] must be ${min === 0 ? 'a clearance of 0 or more (L/min)' : 'a volume above 0 (L)'}.`;
        }
    }
    if (r.typical != null && !(Number.isFinite(r.typical) && r.typical >= 0)) return 'typical must be a number of 0 or more.';
    if (r.boluses != null) {
        if (!Array.isArray(r.boluses)) return 'boluses must be an array.';
        for (const [i, b] of r.boluses.entries())
            if (!b || !Number.isFinite(b.t) || !Number.isFinite(b.amount)) return `boluses[${i}] needs a time t and an amount.`;
    }
    return runTextProblem(r);
}

// The physiology panel's numbers, every one physiologyLine() formats: the
// last five were not checked, and a string there threw in toFixed
// (Antigravity's round-6 audit, V-08).
const PHYSIOLOGY_NUMBERS = ['liver', 'renal', 'cardiac', 'gi', 'temperature', 'altitude', 'pressure', 'shunt',
    'metabolism', 'respiratoryQuotient', 'haemoglobin', 'bicarbonate', 'ieRatio', 'deadSpace'];

// The run's text and patient, checked for every kind of run: what the page
// shows of them is then a checked number or plain text.
function runTextProblem(r) {
    const u = r.units || {};
    for (const k of ['conc', 'amount', 'rate'])
        if (typeof u[k] !== 'string' || !/^[^<>&"']{1,40}$/.test(u[k]))
            return `units.${k} must be short plain text (a unit like "mcg/mL").`;
    if (r.source != null && (typeof r.source !== 'string' || !/^[^<>&"']{0,80}$/.test(r.source)))
        return 'source must be short plain text.';
    const pt = r.patient || {};
    for (const k of ['weight', 'height', 'age'])
        if (pt[k] != null && !Number.isFinite(pt[k])) return `patient.${k} must be a number.`;
    if (pt.sex != null && (typeof pt.sex !== 'string' || !/^[^<>&"']{0,40}$/.test(pt.sex))) return 'patient.sex must be short plain text.';
    // The physiology panel (2026-11-19): optional, so an older run still loads.
    const ph = r.physiology;
    if (ph != null) {
        if (typeof ph !== 'object') return 'physiology must give the panel\'s settings.';
        for (const k of PHYSIOLOGY_NUMBERS)
            if (ph[k] != null && !(Number.isFinite(ph[k]) && ph[k] >= 0)) return `physiology.${k} must be a number of 0 or more.`;
        if (ph.endobronchial != null && typeof ph.endobronchial !== 'boolean') return 'physiology.endobronchial must be true or false.';
    }
    // Physiology events (2026-11-19): the settings in force from each time,
    // optional; the first at the run's start.
    const steps = r.physiologySteps;
    if (steps != null) {
        if (!Array.isArray(steps) || steps.length > 60) return 'physiologySteps must be a list of at most 60 settings.';
        for (const s of steps) {
            if (!s || typeof s !== 'object' || !Number.isFinite(s.time)) return 'each of physiologySteps needs a time.';
            for (const k of PHYSIOLOGY_NUMBERS)
                if (s[k] != null && !(Number.isFinite(s[k]) && s[k] >= 0)) return `physiologySteps.${k} must be a number of 0 or more.`;
            if (s.endobronchial != null && typeof s.endobronchial !== 'boolean') return 'physiologySteps.endobronchial must be true or false.';
        }
        for (let i = 1; i < steps.length; i++)
            if (!(steps[i].time > steps[i - 1].time)) return 'physiologySteps must be in time order.';
    }
    return null;
}

// The physiology in force at time T: the last of the run's steps at or
// before T (physiology events), or the run's one setting.
function physiologyAt(r, T) {
    const steps = r.physiologySteps;
    if (!Array.isArray(steps) || steps.length === 0) return { index: -1, ph: r.physiology };
    let i = 0;
    while (i + 1 < steps.length && steps[i + 1].time <= T) i++;
    return { index: i, ph: steps[i] };
}

// The physiology panel the run was drawn at, one line under the title in both
// views (and so in a video, which paints the title): every control, those
// away from normal marked.  Shafer, 2026-11-19: "the status of all
// physiology sliders should appear on 2D and 3D graphs in the visualizer".
function physiologyLine(ph) {
    if (!ph) return '';
    const items = [];
    const mult = (label, x) => {
        if (x == null) return;
        const v = Math.abs(x - 1) < 1e-9 ? '×1' : '×' + (x >= 1 ? x.toFixed(2) : x.toPrecision(2)).replace(/\.?0+$/, '');
        items.push([label, v, Math.abs(x - 1) >= 1e-9]);
    };
    mult('Liver', ph.liver); mult('Kidney', ph.renal); mult('Cardiac output', ph.cardiac); mult('GI', ph.gi);
    if (ph.temperature != null) items.push(['Temperature', `${ph.temperature} °C`, ph.temperature !== 37]);
    if (ph.altitude != null) items.push(['Altitude', ph.altitude > 0 ? `${ph.altitude} m (${ph.pressure} Torr)` : 'sea level', ph.altitude > 0]);
    // The shunt fraction, percent, said only away from its state's default:
    // 50% with an endobronchial tube, 10% under anesthesia without one
    // (2026-11-28; a run made before then carries none without a tube)
    if (ph.endobronchial != null) {
        const usual = ph.endobronchial ? 50 : 10;
        const off = ph.shunt != null && ph.shunt !== usual;
        items.push(['Intubation', (ph.endobronchial ? 'endobronchial' : 'tracheal') +
            (off ? `, shunt ${ph.shunt}%` : ''), ph.endobronchial || off]);
    }
    // Metabolism and the respiratory quotient, said only away from normal
    // (×1 and 0.8), so that a run at normal has the line it had (2026-11-28)
    if (ph.metabolism != null && Math.abs(ph.metabolism - 1) >= 1e-9) mult('Metabolism', ph.metabolism);
    if (ph.respiratoryQuotient != null && Math.abs(ph.respiratoryQuotient - 0.8) >= 1e-9)
        items.push(['RQ', String(ph.respiratoryQuotient), true]);
    // Haemoglobin, bicarbonate and the I:E ratio, likewise only away from
    // normal (15 g/dL, 24 mEq/L, 1:2), so a normal run's line did not grow
    if (ph.haemoglobin != null && Math.abs(ph.haemoglobin - 15) >= 1e-9)
        items.push(['Hb', `${ph.haemoglobin} g/dL`, true]);
    if (ph.bicarbonate != null && Math.abs(ph.bicarbonate - 24) >= 1e-9)
        items.push(['Bicarbonate', `${ph.bicarbonate} mEq/L`, true]);
    // the dead space, percent of each breath, likewise (GasEngineR, 2026-12-07)
    if (ph.deadSpace != null && Math.abs(ph.deadSpace - 30) >= 1e-9)
        items.push(['Dead space', `${ph.deadSpace}%`, true]);
    if (ph.ieRatio != null && Math.abs(ph.ieRatio - 2) >= 1e-9)
        items.push(['I:E', `1:${ph.ieRatio}`, true]);
    return items.map(([k, v, off]) => `<span class="${off ? 'off' : ''}">${escapeHtml(k)} ${escapeHtml(v)}</span>`).join(' · ');
}

// Whether a setting is away from normal: the first of a run's steps is one
// when an event is at the run's start (an endobronchial tube from time 0),
// which read "(physiology events: normal)".
function physiologyOff(ph) {
    if (!ph) return false;
    return ['liver', 'renal', 'cardiac', 'gi'].some(k => ph[k] != null && Math.abs(ph[k] - 1) >= 1e-9) ||
        (ph.temperature != null && ph.temperature !== 37) || ph.altitude > 0 || ph.endobronchial === true ||
        // a shunt away from the 10% under anesthesia (2026-11-28)
        (ph.endobronchial === false && ph.shunt != null && ph.shunt !== 10) ||
        // metabolism or the respiratory quotient away from normal (2026-11-28)
        (ph.metabolism != null && Math.abs(ph.metabolism - 1) >= 1e-9) ||
        (ph.respiratoryQuotient != null && Math.abs(ph.respiratoryQuotient - 0.8) >= 1e-9) ||
        (ph.haemoglobin != null && Math.abs(ph.haemoglobin - 15) >= 1e-9) ||
        (ph.bicarbonate != null && Math.abs(ph.bicarbonate - 24) >= 1e-9) ||
        (ph.deadSpace != null && Math.abs(ph.deadSpace - 30) >= 1e-9);
    // Not the I:E ratio: it is one setting for the whole run, not an event's,
    // so a run at 1:1 whose only event is at 30 minutes read "(physiology
    // event at 0:00)" (Gemini's round-5 audit, E-04). The line still shows it.
}

// The drug's liquid colour, from the run.
function runColour(r) {
    if (typeof r.color === 'string' && /^#[0-9a-f]{6}$/i.test(r.color)) return r.color;
    if (String(r.drug).toLowerCase() === 'propofol') return DRUG_TINT.propofol;
    if (r.category === 'Opioids') return DRUG_TINT.opioid;
    if (r.category === 'Neuromuscular blockade') return DRUG_TINT.relaxant;
    return DRUG_TINT.other;
}

// The model as the readout shows it: the reference up to the first full
// stop after its year (author ..., journal year;vol:pages.), at most 70
// characters; the whole is the readout's tooltip.
function shortModel(s) {
    s = String(s || '').trim();
    const m = s.match(/^.*?\d{4}[^.]*\./);
    let short = m ? m[0] : s;
    if (short.length > 70) short = short.slice(0, 69).replace(/\s+\S*$/, '') + '…';
    return short;
}
// The run's units as the viewer writes them: µg for stanpumpR's mcg.
function microUnits(u) {
    const mu = s => s.replace(/mcg/g, 'µg');
    return { conc: mu(u.conc), amount: mu(u.amount), rate: mu(u.rate) };
}
const escapeHtml = s => String(s).replace(/[&<>"]/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' })[c]);

function hms(sec) {
    const s = Math.round(sec), h = Math.floor(s / 3600), m = Math.floor(s / 60) % 60;
    return `${h}:${String(m).padStart(2, '0')}:${String(s % 60).padStart(2, '0')}`;
}

// ── the cards in a window too small for them ───────────────────
// One rule for both views (ChatGPT, 6b52133; Shafer, 2026-11-07: the 2D view
// left both cards out where one fitted, and the 3D view none, so at 360 x 260
// the two covered each other and the scene). Graded: both cards (the
// readout, and Amounts while a shows it) while the picture keeps its room
// and they do not overlap; else one, the readout unless a has swapped Amounts
// in for it; else none. The 2D view's room is its drawing's (Flat.fits());
// the 3D view's is the scene above the cards, which they may cover to at most
// CARD_SCENE_SHARE of the height above the controls. Decided every frame,
// the cards' text changing their size, in the task that draws, so nothing is
// painted while they are measured.
// The page that hands this one its runs and hears its controls: the page that
// opened it (stanpumpR's Visualizer button, or a hub for its companions), or
// the page that shows it in a frame (GasEngineR); none for a page opened on
// its own.
function viewerHost() {
    if (window.opener) return window.opener;
    return window.parent && window.parent !== window ? window.parent : null;
}
// A page shown in a frame of another (GasEngineR's machine screen)
function embedded() {
    try { return !!window.parent && window.parent !== window; } catch (err) { return true; }
}

// A run joined from the first `keep` samples of `a` and every sample of `b`
// (Player.extend()): each series of a's length, at any depth (the partial
// pressures by compartment, the machine screen's gases), is a's first `keep`
// values then b's; a list of objects of one length in both is joined item by
// item; anything else (a scalar, the physiology steps, the capacities) is b's.
function joinRuns(a, b, keep) {
    const n = a.t.length, m = b.t.length;
    // A value sent as one number or one per time (the cardiac output,
    // R/viewerRun.R) is joined as a series either way, so the history keeps
    // its own value (CodeRabbit on PR 1207)
    const num = v => typeof v === 'number';
    const series = (x, y) => {
        const xs = num(x) ? new Array(n).fill(x) : x, ys = num(y) ? new Array(m).fill(y) : y;
        if (Array.isArray(xs) && Array.isArray(ys) && xs.length === n && ys.length === m) {
            const out = xs.slice(0, keep).concat(ys);
            return out.every(v => v === out[0]) ? out[0] : out;
        }
        return y;
    };
    const join = (x, y) => {
        if (Array.isArray(x) && Array.isArray(y)) {
            if (x.length === n && y.length === m && x.every(v => v === null || typeof v !== 'object'))
                return x.slice(0, keep).concat(y);
            if (x.length === y.length && x.every(v => v && typeof v === 'object'))
                return x.map((v, i) => join(v, y[i]));
            return y;
        }
        if (x && y && typeof x === 'object' && typeof y === 'object' && !Array.isArray(x) && !Array.isArray(y)) {
            const out = {};
            for (const k of Object.keys(y)) out[k] = !(k in x) ? y[k] : k === 'cardiacOutput' ? series(x[k], y[k]) : join(x[k], y[k]);
            return out;
        }
        return y;
    };
    return join(a, b);
}

const CARD_SCENE_SHARE = 0.5;
const CARD_GAP = 8;             // px between the two cards, side by side
const Cards = {
    level: 0,       // 0 both (as a chose), 1 one card, 2 none
    swap: false,    // at level 1: Amounts shown in the readout's place
    height: 0,      // the height of the cards shown, px
    fit(view) {
        const b = document.body, rd = document.getElementById('readout'), am = document.getElementById('amounts');
        if (!rd || !am) return;
        b.classList.remove('compact', 'nocards', 'swap');
        b.classList.add('measuring');               // both laid out, shown or not
        const hR = rd.offsetHeight, hA = am.offsetHeight;
        const rR = rd.getBoundingClientRect(), rA = am.getBoundingClientRect();
        b.classList.remove('measuring');
        const room = h => {
            if (!(h > 0)) return true;
            if (view === '2d') return Flat.fits(h);
            const bottom = Math.max(rR.bottom, rA.bottom);
            return h <= CARD_SCENE_SHARE * bottom;
        };
        const both = Player.showAmounts && hA > 0 && hR > 0;
        const apart = !both || rR.right + CARD_GAP <= rA.left;
        const fitR = room(hR), fitA = room(hA);
        let level = 0;
        if (!(apart && room(Math.max(hR, Player.showAmounts ? hA : 0)))) level = fitR || fitA ? 1 : 2;
        if (level === 0) this.swap = false;
        this.level = level;
        // At level 1: the readout, or Amounts if a chose it (or it alone fits);
        // a can swap them only where each fits alone.
        this.canSwap = level === 1 && fitR && fitA;
        const showA = level === 1 && (this.swap ? fitA : !fitR);
        b.classList.toggle('compact', level > 0);
        b.classList.toggle('nocards', level === 2);
        b.classList.toggle('swap', showA);
        this.height = level === 2 ? 0 : level === 1 ? (showA ? hA : hR) : Math.max(hR, Player.showAmounts ? hA : 0);
    }
};

// A value below this fraction of the run's highest is round-off, shown as 0.
const TINY_FRACTION = 1e-9;
// The tallest thing a drug run draws in 3D, scene units: what the camera
// still frames from as far as it goes (the orbit's maxDistance, 1500).
const HEIGHT_MAX = 1500;

// The physiology line under the title stops 10 px short of the buttons at
// the top right, measured where they are: a width reserved in CSS for the
// named buttons (Shafer, 2026-12-04) was too little in another font, and the
// line ran under "Anesthesia Machine" (CI's viewer tests). Called before
// anything measures the line (underTitle(), flat.js).
function fitPhysioLine() {
    const el = document.getElementById('physio');
    if (!el) return;
    const left = el.getBoundingClientRect().left;
    let edge = window.innerWidth;
    for (const id of ['machineWindow', 'newWindow', 'graphsWindow', 'tileWindows', 'paneView']) {
        const b = document.getElementById(id);
        if (!b || b.hidden || getComputedStyle(b).display === 'none') continue;
        const r = b.getBoundingClientRect();
        if (r.width > 0) edge = Math.min(edge, r.left);
    }
    el.style.maxWidth = Math.max(80, edge - left - 10) + 'px';
}

const VIEWER_RUN_WAIT_MS = 90000;   // how long a window waits for its run before saying so

const Player = {
    run: null, ui: null, T: 0, playing: false, last: null, speed: PLAYER_SPEED,
    // The view shown: '2d' (flat.js, the first, Shafer 2026-11-06) or '3d' (the scene).
    view: '2d',
    $: id => document.getElementById(id),

    init() {
        // Play, Pause, Stop, the time bar and the speed are the user's, so a
        // window playing in step with others tells them (companions.js).
        this.$('play').addEventListener('click', () => this.userPlay());
        this.$('pause').addEventListener('click', () => this.userPause());
        this.$('stop').addEventListener('click', () => this.userStop());
        this.$('close').addEventListener('click', () => this.close());
        // A page shown in a frame (GasEngineR's machine screen) is not a
        // window to close (Gemini's GasEngineR audit, G6-02)
        if (embedded()) this.$('close').style.display = 'none';
        this.$('viewToggle').addEventListener('click', () => this.setView(this.view === '2d' ? '3d' : '2d'));
        this.$('newWindow').addEventListener('click', () => Companions.openOther());
        // A companion window opens in the view its address names.
        const asked = new URLSearchParams(location.search).get('view');
        if (asked && Views.known(asked)) this.view = asked;
        this.setView(this.view);
        const sp = this.$('speedSlider');
        sp.max = SPEEDS.length - 1;
        sp.addEventListener('input', () => { Clock.carry(); this.setSpeed(SPEEDS[+sp.value]); Clock.announce(); });
        this.$('t').addEventListener('input', () => { this.pause(); this.seek(+this.$('t').value); View.kick(); Clock.announce(); });
        this.$('open').addEventListener('click', () => this.$('file').click());
        // Opened by stanpumpR (its address carries the click's token): the run
        // comes from the app, which has no way to save one, so there is nothing
        // to open (Devin's stress test, 2026-11-08). The viewer opened on its
        // own keeps the button, and either takes a dropped run file.
        if (new URLSearchParams(location.search).has('t')) this.$('open').style.display = 'none';
        this.$('file').addEventListener('change', e => { const f = e.target.files[0]; if (f) this.readFile(f); e.target.value = ''; });
        // A run file dropped anywhere on the page.
        window.addEventListener('dragover', e => { e.preventDefault(); document.body.classList.add('over'); });
        window.addEventListener('dragleave', () => document.body.classList.remove('over'));
        window.addEventListener('drop', e => {
            e.preventDefault(); document.body.classList.remove('over');
            const f = e.dataTransfer.files[0]; if (f) this.readFile(f);
        });
        // A run from the page that opened this one.
        window.addEventListener('message', e => {
            // Only stanpumpR's own page, on this origin, may hand this page a
            // run: a page elsewhere that opened it is an opener too.  And only
            // the page that opened this one, not another window of the origin
            // (Carbon's repository audit, 2026-11-18).
            // A page that shows this one in a frame (the real-time gas
            // simulator, GasEngineR) is its host too (viewerHost()).
            if (e.origin !== location.origin || !e.source || e.source !== viewerHost()) return;
            const d = e.data;
            if (d && (d.type === 'stanpumpR-viewer-run' || d.type === 'stanpumpR-viewer-error')) this.heard = true;
            if (d && d.type === 'stanpumpR-viewer-run') { this.load(d.run); this.hostPlace(d); }
            // A live run's continuation (Player.extend()), from the host or,
            // in a companion, from the hub that extended its own
            else if (d && d.type === 'stanpumpR-viewer-extend') { this.extend(d.run); this.hostPlace(d); }
            // A setting the host refused: the machine shows the one in force
            // again, as do the hub's companions (CodeRabbit on PR 1208)
            else if (d && d.type === 'stanpumpR-viewer-refuse' && typeof d.setting === 'string') {
                const id = Number.isFinite(d.id) ? d.id : null;
                if (typeof Machine !== 'undefined') Machine.refuse(d.setting, id);
                if (Companions.role === 'hub') Companions.post({ type: 'stanpumpR-viewer-refuse', setting: d.setting, id }, null);
            }
            else if (d && d.type === 'stanpumpR-viewer-error')
                this.message(`stanpumpR could not make this run. ${escapeHtml(String(d.message))}`, true);
        });
        this.setSpeed(PLAYER_SPEED);
        // The 3D view fits its cards to a resized window (the 2D view's draw does);
        // a further view is told.
        window.addEventListener('resize', () => {
            fitPhysioLine();
            if (this.run && this.view === '3d') Cards.fit('3d');
            const spec = Views.get(this.view);
            if (spec) spec.resize();
        });
        requestAnimationFrame(ts => this.frame(ts));
        this.empty();
        if (window.STANPUMPR_VIEWER_RUN) this.load(window.STANPUMPR_VIEWER_RUN);
        else if (window.opener) this.message('<b>Loading data</b> — this may take 30–45 seconds.');
        // A run that never comes (the first window reloaded after its run was
        // delivered, the app's page closed): said, where it promised 30-45
        // seconds for ever (Devin's round-6 audit, F-01).
        if (window.opener && !window.STANPUMPR_VIEWER_RUN)
            setTimeout(() => {
                if (!this.run && !this.heard)
                    this.message('No run arrived. Press <b>Visualizer</b> in stanpumpR again to open it.', true);
            }, VIEWER_RUN_WAIT_MS);
        else this.message('Waiting for a run from stanpumpR. You can also <b>Open run…</b> or drop a run file (.json) here.');
        // Ready, with the token in this page's address, to this origin only.
        // (or to the page showing this one in a frame: viewerHost())
        const host = viewerHost();
        if (host) {
            const token = new URLSearchParams(location.search).get('t');
            // The view shown, so that a companion reloaded after changing its
            // view is known again by its hub (Antigravity's round-6 audit, V-02).
            try { host.postMessage({ type: 'stanpumpR-viewer-ready', token, view: this.view }, location.origin); } catch (err) { /* host elsewhere */ }
        }
    },

    // Before any run: the floor and its logo only, from the starting view.
    // The vessels, arrows and ribbon have no sizes until a run gives them.
    empty() {
        for (let k = 1; k <= 3; k++) View.vessels[k].setVisible(false);
        for (const a of Object.values(View.arrows)) a.group.visible = false;
        View.ribbon.setVisible(false);
        View.bolusLabel.show(false);
        View.resetView();
        View.invalidate();
    },

    readFile(f) {
        // A companion shows its hub's run (companions.js; Devin's review of #1182).
        if (Companions.refusesRuns()) { this.note('Open a run in the first Visualizer window: this window plays in step with it.'); return; }
        f.text().then(s => {
            let r; try { r = JSON.parse(s); } catch (err) { this.message(`${escapeHtml(f.name)} is not JSON: ${escapeHtml(err.message)}`, true); return; }
            this.load(r);
        });
    },

    message(html, bad) {
        const m = this.$('message');
        this.noting = false;
        m.querySelector('.card').innerHTML = html;
        m.querySelector('.card').classList.toggle('bad', !!bad);
        m.classList.toggle('show', !!html);
    },

    load(r) {
        // Saving a video: the run being filmed stays until the save ends
        // (CodeRabbit, #688); the new one is loaded then (Video.close()).
        // A run that cannot be shown is refused at once, not queued: its
        // message waits under the video card and shows when the card closes.
        const p = runProblem(r);
        if (typeof Video !== 'undefined' && Video.busy) {
            // The later of a queued run and a refused one decides what shows:
            // a refusal after a queued run is shown again once that run loads.
            if (p) { Video.refused = `This run cannot be shown. ${p}`; this.message(Video.refused, true); return false; }
            // (the extensions queued for the run it replaces are dropped;
            // Gemini's GasEngineR audit, G8-01)
            Video.pending = r; Video.refused = null; Video.extensions = null; return true;
        }
        if (p) { this.message(`This run cannot be shown. ${p}`, true); return false; }
        this.message('');
        this.pause();
        this.run = r;
        this.gas = r.kind === 'gas';
        // With physiology events the line follows the clock (seek())
        this.physioIndex = null;
        this.$('physio').innerHTML = physiologyLine(physiologyAt(r, r.t[0]).ph);
        fitPhysioLine();
        this.units = microUnits(r.units);
        // Concentration x volume (L) x scale is the amount in units.amount.
        this.scale = r.amountScale != null ? r.amountScale : 1;
        // An inhaled anesthetic (gas.js; in 3D, gas3d.js) or a drug.
        if (this.gas) { this.gasSetup(r); View.gasSetup(r, this.ui); }
        else this.ivSetup(r);
        Flat.setRun(r, this.ui, T => this.stateAt(T));
        Trends.setRun(r);
        // Every further view (companions.js) takes the run before it is drawn.
        for (const s of Object.values(Views.extra)) s.setRun(r);
        // A further view that cannot draw this run gives way to the 2D view, before anything is drawn.
        const spec = Views.get(this.view);
        if (spec && !spec.canShow(r)) this.setView('2d');
        const slider = this.$('t');
        slider.min = r.t[0]; slider.max = r.t[r.t.length - 1]; slider.step = 'any';
        this.$('end').textContent = hms(r.t[r.t.length - 1]);
        // The first speed plays the whole run in at most PLAY_SECONDS; a live
        // run plays in real time, and starts playing (Steven L. Shafer,
        // 2026-12-07: "Now would keep running, unless the pause button is
        // pressed").
        const span = r.t[r.t.length - 1] - r.t[0];
        // a live run's speed slider ends at the fastest it plays (Gemini's
        // GasEngineR audit, G6-04), set before the speed so the slider does
        // not clamp it (CodeRabbit on PR 1249)
        this.$('speedSlider').max = r.live ? SPEEDS.indexOf(LIVE_MAX_SPEED) : SPEEDS.length - 1;
        this.setSpeed(r.live ? 1 : SPEEDS.find(v => span / v <= PLAY_SECONDS) || SPEEDS[SPEEDS.length - 1]);
        this.asked = null;
        this.seek(r.t[0]);
        if (r.live) this.play();
        View.resetView();
        // The video card, if open, describes the run now shown (CodeRabbit, #688).
        if (typeof Video !== 'undefined' && Video.card && Video.shown() && !Video.busy) Video.describe();
        // A hub's companions showed the run before this one: they close.
        Companions.runLoaded();
        return true;
    },

    // A LIVE gas run (the real-time gas simulator, GasEngineR; Steven L.
    // Shafer, 2026-12-07, step 2): the run shown is extended while it plays.
    // `more` is a gas run from time more.t[0] on, which must lie within the
    // run shown: everything from that time on is replaced by it (the user
    // changed a setting there, or the server ran further ahead). The time
    // shown, the speed, the view and the camera are kept. A live run
    // carries `live`, its scales fixed in advance ({ top: the highest
    // partial pressure it can reach, %; flow: the arrows' scale, mL/min}),
    // since a scale taken from the samples would move each time it grew.
    // Returns false, with the run unchanged, where `more` cannot be joined.
    // The time a host asks the run to be shown at, and whether paused there,
    // carried in the run's own message, so that it takes effect after the run
    // is loaded: a seek the host sent separately could reach this page first,
    // while it had no run, and be lost (CodeRabbit on PR 1212). In seconds.
    hostPlace(d) {
        if (!this.run) return;
        if (d.pause === true) this.pause();
        if (typeof d.seek === 'number' && Number.isFinite(d.seek)) this.seek(d.seek);
    },
    extend(more) {
        const r = this.run;
        if (!r || !r.live || !this.gas) { this.note('Only a live gas run is extended.'); return false; }
        if (!more || !Array.isArray(more.t) || more.t.length < 2) { this.note('An extension must have at least two times.'); return false; }
        // (a gas run only: another kind would pass its own checks and then fail
        // in the gas views; CodeRabbit on PR 1207)
        if (more.kind !== 'gas') { this.note('Only a gas run extends a gas run.'); return false; }
        // Saving a video: the run being filmed stays until the save ends, and
        // the extensions are joined then, in order (Video.close(); CodeRabbit
        // on PR 1207)
        if (typeof Video !== 'undefined' && Video.busy) { (Video.extensions = Video.extensions || []).push(more); return true; }
        const T0 = more.t[0];
        if (!(T0 >= r.t[0] && T0 <= r.t[r.t.length - 1])) { this.note('An extension must start within the run shown.'); return false; }
        const keep = r.t.findIndex(t => t >= T0);
        const joined = joinRuns(r, more, keep < 0 ? r.t.length : keep);
        // (an extension from 0 replaces the whole run, a new agent's scales
        // with it; Devin's review of PR 1208)
        joined.live = more.live && typeof more.live === 'object' ? more.live : r.live;
        const p = runProblem(joined);
        if (p) { this.note(`The extension cannot be shown. ${p}`); return false; }
        // A run the player stopped itself at its old end plays on (CodeRabbit
        // on PR 1207); one the user paused stays paused
        const T = this.T, playing = this.playing || this.stalled;
        this.stalled = false;
        this.run = joined;
        this.gasSetup(joined);
        View.gasSetup(joined, this.ui);
        Flat.setRun(joined, this.ui, t => this.stateAt(t));
        Trends.setRun(joined, true);
        for (const s of Object.values(Views.extra)) s.setRun(joined, true);
        // The hub's companions show the same run: they take the same extension
        if (Companions.role === 'hub') Companions.post({ type: 'stanpumpR-viewer-extend', run: more }, null);
        const slider = this.$('t');
        slider.max = joined.t[joined.t.length - 1];
        this.$('end').textContent = hms(joined.t[joined.t.length - 1]);
        this.physioIndex = null;
        // A run that changed may end where an earlier one was asked to go on
        // from: it is asked again (Gemini's GasEngineR audit, G2-01: after a
        // rewind the run ended where the first was, and play stopped there)
        this.asked = null;
        this.seek(Math.min(T, joined.t[joined.t.length - 1]));
        if (playing && !this.playing) this.play();
        return true;
    },

    // A live run's host is asked once for more of it, from its end, when
    // less than LIVE_ASK_SECONDS of play remain (the hub only; a companion
    // takes its hub's extensions).
    askMore(end) {
        if (Companions.role !== 'hub' || this.asked === end) return;
        if (end - this.T > Math.min(LIVE_ASK_SECONDS * Math.max(this.speed, 1), LIVE_ASK_RUN_SECONDS)) return;
        const host = viewerHost(); if (!host) return;
        this.asked = end;
        const token = new URLSearchParams(location.search).get('t');
        try { host.postMessage({ type: 'stanpumpR-viewer-more', token, time: end, speed: this.speed }, location.origin); } catch (err) { /* host gone */ }
    },

    // A drug's run's setup, from load(): the scales, the mass balance, the
    // 3D scene's vessels.
    ivSetup(r) {
        this.holdings(r);
        this.balance(r);
        // A loop, not Math.max(...r.cp), which overflows the stack on a long run.
        let maxCp = 0;
        for (const x of r.cp) if (x > maxCp) maxCp = x;
        // Round-off, not drug: a concentration below a billionth of the run's
        // highest is shown as 0 (V2 at time 0 read "4.02e-16"; Devin's stress
        // test, 2026-11-08), and so is a depot below a billionth of its own.
        let peak = maxCp, depotPeak = 0;
        for (const v of [r.ce, r.c2, r.c3]) if (v) for (const x of v) if (x > peak) peak = x;
        if (r.depot) for (const x of r.depot) if (x > depotPeak) depotPeak = x;
        // Inside an interval in which a compartment's volume changes, the
        // concentration shown is the drug it holds in the earlier volume
        // (stateAt()), which can pass every sample: at most the larger end's
        // amount in that volume, which the heights must include (a peak of
        // 5500 drawn on the scale of the samples' 1000 stood 8250 units, past
        // HEIGHT_MAX; CodeRabbit, #730).
        if (r.pkAt) for (let i = 0; i + 1 < r.t.length; i++) {
            const p0 = this.pkIn(i), p1 = this.pkIn(i + 1);
            for (const [k, a] of [['v1', this.a1], ['v2', r.c2 != null ? this.a2 : null], ['v3', r.c3 != null ? this.a3 : null]]) {
                if (!a || p0[k] === p1[k]) continue;
                const x = Math.max(a[i], a[i + 1]) / (this.scale * p0[k]);
                if (x > peak) peak = x;
            }
        }
        this.tiny = peak * TINY_FRACTION; this.depotTiny = depotPeak * TINY_FRACTION;
        // And a pump rate below a billionth of the run's largest: with the
        // effect site targeted the pump is off while the effect site rises to
        // its target, and the controller's 0 there can come as round-off
        // (5e-12 mg/min beside a loading rate of 306), which was drawn as the
        // pump running, labelled "Pump 9.41e-13 mg/min" (2026-11-20).
        // stanpumpR now sends 0 (tciDisplay() in R/tci.R); a run made before
        // that, or by anything else, is read the same way here.
        let ratePeak = 0;
        for (const x of r.rate) if (x > ratePeak) ratePeak = x;
        this.rateTiny = ratePeak * TINY_FRACTION;
        const level = r.typical > 0 ? r.typical : (maxCp > 0 ? maxCp / 2 : 1);
        // toFixed() takes 0 to 100 digits: a vanishing level would ask for more.
        const mag = Math.max(-6, Math.floor(Math.log10(level)));
        // The heights: the clinical level stands 3 units tall, but nothing the
        // run draws (a liquid, the effect site, a target) taller than
        // HEIGHT_MAX: a dose of 1e9 stood 2.4e8 units tall, past the camera's
        // far plane and beyond any view of it (Carbon's third UI audit,
        // 2026-11-15, M7). Fentanyl 3.5 mg as one bolus, about 400 times its
        // level, stands 1205 units, so no dose in use is scaled down; a run
        // that is, the readout says so.
        let high = peak;
        if (r.target) for (let i = 0; i < r.target.length; i++)
            if ((!r.mode || r.mode[i] !== 'manual') && r.target[i] > high) high = r.target[i];
        const heightsScaled = high * 3 / level > HEIGHT_MAX;
        this.ui = {
            showCe: r.ce != null, concScale: heightsScaled ? HEIGHT_MAX / high : 3 / level, units: this.units,
            drugRgb: hexRgb(runColour(r)), concDecimals: Math.max(0, 2 - mag), conc: 10 / 3 * level * this.scale,
            heightsScaled
        };
        this.n = 1 + (r.c2 != null) + (r.c3 != null);
        // Sizes compressed to SIZE_RATIO_MAX (flat.js): the readout says so in
        // 3D, if they are at any time of the run (pkAt: a model whose volumes
        // change at a clinical event).
        this.ui.notToScale = false;
        for (const p of this.pkSets()) if (displayVolumes([p.v1, r.c2 != null ? p.v2 : 0, r.c3 != null ? p.v3 : 0]).a < 1) this.ui.notToScale = true;
        View.resetGlass();
        if (View.gasShown) View.gasShow(false);   // a gas run's glasses (gas3d.js)
        View.vessels[1].setVisible(true);       // hidden before the first run (empty())
        const p0 = this.pkIn(0);
        View.setShape({ n: this.n, vc: p0.v1, v2: p0.v2, v3: p0.v3 });
    },

    // The volumes (L) and CL1 (L/min) in force at sample i: the run's pk, or,
    // for a model that switches sets at a clinical event (the infant
    // dexmedetomidine model on bypass), that sample's own (pkAt; Carbon's
    // third UI audit, 2026-11-15, H8: with one set throughout, the drug in the
    // body jumped at the event and was drawn as a burst of elimination).
    pkIn(i) {
        const r = this.run, a = r.pkAt;
        if (!a) return r.pk;
        return { v1: a.v1[i], v2: a.v2 ? a.v2[i] : r.pk.v2, v3: a.v3 ? a.v3[i] : r.pk.v3, cl1: a.cl1[i] };
    },
    // Each distinct set of volumes the run passes through.
    pkSets() {
        const r = this.run;
        if (!r.pkAt) return [r.pk];
        const seen = new Map();
        for (let i = 0; i < r.t.length; i++) {
            const p = this.pkIn(i), key = `${p.v1} ${p.v2} ${p.v3}`;
            if (!seen.has(key)) seen.set(key, p);
        }
        return [...seen.values()];
    },
    // The drug in V1, V2 and V3 at each sample: the concentration times the
    // volume in force then, so that an amount carried across a change of
    // volume stays the same amount.
    holdings(r) {
        const n = r.t.length, sc = this.scale;
        this.a1 = new Float64Array(n);
        this.a2 = r.c2 != null ? new Float64Array(n) : null;
        this.a3 = r.c3 != null ? new Float64Array(n) : null;
        for (let i = 0; i < n; i++) {
            const pk = this.pkIn(i);
            this.a1[i] = sc * r.cp[i] * pk.v1;
            if (this.a2) this.a2[i] = sc * r.c2[i] * pk.v2;
            if (this.a3) this.a3[i] = sc * r.c3[i] * pk.v3;
        }
    },

    // The amount eliminated at each time, as the mass balance gives it:
    // drug administered (the rate in force over each interval, and the
    // boluses up to that time, which the run's Cp already holds) less
    // the drug in V1, V2 and V3.
    //   A version 2 run gives the drug given from time 0 ("given", which
    //   counts what went in before a run that starts at Min time, and the
    //   drug absorbed from a depot); a version 1 run is summed here from its
    //   rate and boluses. With "inputKnown" false there is no balance.
    balance(r) {
        const n = r.t.length, b = r.boluses || [];
        if (r.inputKnown === false) { this.elim = null; return; }
        this.elim = new Float64Array(n);
        let inf = 0;
        for (let i = 0; i < n; i++) {
            if (i) inf += r.rate[i - 1] * (r.t[i] - r.t[i - 1]) / 60;
            const given = r.given != null ? r.given[i] : inf + b.reduce((s, x) => s + (x.t <= r.t[i] ? x.amount : 0), 0);
            const body = this.a1[i] + (this.a2 ? this.a2[i] : 0) + (this.a3 ? this.a3[i] : 0);
            this.elim[i] = Math.max(0, given - body);
        }
    },

    // The index i with t[i] <= T < t[i + 1] (the last interval at the end).
    index(T) {
        const t = this.run.t;
        let lo = 0, hi = t.length - 2;
        while (lo < hi) { const m = (lo + hi + 1) >> 1; if (t[m] <= T) lo = m; else hi = m - 1; }
        return lo;
    },

    // The scene's state at time T (seconds).
    stateAt(T) {
        if (this.gas) return this.gasStateAt(T);
        const r = this.run, i = this.index(T), t = r.t;
        const a = Math.min(1, Math.max(0, (T - t[i]) / (t[i + 1] - t[i])));
        const lerp = v => v == null ? null : v[i] + (v[i + 1] - v[i]) * a;
        // The value in force: the later sample once T reaches it.
        const j = T >= t[i + 1] ? i + 1 : i;
        const clean = x => x < this.tiny ? 0 : x;
        const rate = r.rate[j] < this.rateTiny ? 0 : r.rate[j], pk = this.pkIn(j), sc = this.scale;
        // A compartment's concentration. Across an interval in which its
        // volume changes (pkAt: the set switches at a clinical event, and the
        // later sample is the first in the new set), the drug it holds is
        // what is continuous, not its concentration (convertState() carries
        // the amounts): the amount is interpolated (holdings()) and the
        // concentration is that amount in the volume in force, the earlier
        // sample's until T reaches the later. Interpolated by itself, the
        // concentration moved toward the new volume's while the old volume
        // was drawn, and disagreed with the amounts card (CodeRabbit, #730).
        // Elsewhere, interpolated as it always was.
        const p0 = r.pkAt ? this.pkIn(i) : null, p1 = r.pkAt ? this.pkIn(i + 1) : null;
        const conc = (c, amt, k) => c == null ? null
            : clean(p0 && p0[k] !== p1[k] ? Math.max(0, lerp(amt)) / (sc * pk[k]) : Math.max(0, lerp(c)));
        const cp = conc(r.cp, this.a1, 'v1'), ce = r.ce != null ? clean(Math.max(0, lerp(r.ce))) : 0;
        const c2 = conc(r.c2, this.a2, 'v2'), c3 = conc(r.c3, this.a3, 'v3');
        const mode = r.mode ? r.mode[j] : 'manual', target = r.target ? r.target[j] : 0;
        // A bolus shows from its time for BOLUS_SHOW_S of play; st.t is the
        // bolus's own time while it shows, so its ring starts once.
        const win = BOLUS_SHOW_S * this.speed;
        const b = (r.boluses || []).filter(b => T >= b.t && T < b.t + win);
        const bolus = b.reduce((s, x) => s + x.amount, 0);
        // Eliminated, interpolated like the concentrations; administered is
        // then what is in the body plus what is eliminated, so the amounts
        // card always adds up.
        // The amounts are interpolated as amounts (holdings()), so that one
        // carried across a change of volume does not jump.
        const held = (c, a) => c ? Math.max(0, lerp(a)) : 0;
        const A1 = held(cp, this.a1), A2 = c2 != null ? held(c2, this.a2) : 0, A3 = c3 != null ? held(c3, this.a3) : 0;
        const elim = this.elim ? lerp(this.elim) : null;
        const depot = r.depot != null ? (d => d < this.depotTiny ? 0 : d)(Math.max(0, lerp(r.depot))) : null;
        const absorbed = r.absorbed != null ? lerp(r.absorbed) : null;
        // A series' rate of change over this interval, per minute.
        const dt = (t[i + 1] - t[i]) / 60;
        const slope = v => v == null ? 0 : (v[i + 1] - v[i]) / dt;
        return {
            t: b.length ? b[0].t : T, n: this.n, cp, ce, c2, c3,
            // The volumes in force, which the views draw.
            vol: pk,
            A1, A2, A3, elim, depot, absorbed,
            total: elim == null ? null : A1 + A2 + A3 + elim + (depot || 0),
            mode, target, bolus, rate,
            flow: {
                in: rate,
                abs: Math.max(0, slope(r.absorbed)),
                // The net flow into V2 and V3: the change in the drug each holds.
                to2: c2 != null ? slope(this.a2) : 0,
                to3: c3 != null ? slope(this.a3) : 0,
                // Without the drug given, elimination is CL1 x Cp only where it
                // is linear; a saturable drug's is not drawn (ChatGPT, ff7e2f0).
                out: this.elim ? Math.max(0, slope(this.elim))
                    : r.eliminationLinear === false ? 0 : sc * pk.cl1 * cp
            }
        };
    },

    // The last time a run may be shown: its end, or, for a live run stopped
    // for hypoxia, the stop (`live.stop`, seconds; CodeRabbit on PR 1208)
    endOf(r) {
        const end = r.t[r.t.length - 1];
        return r.live && Number.isFinite(r.live.stop) ? Math.max(r.t[0], Math.min(end, r.live.stop)) : end;
    },
    seek(T) {
        const r = this.run; if (!r) return;
        this.T = Math.min(this.endOf(r), Math.max(r.t[0], T));
        const st = this.stateAt(this.T);
        // Only the view shown is drawn (Gemini, 6b52133: the hidden 3D scene
        // was rebuilt every 2D frame); setView() draws the other on a switch.
        // Flat.draw() below keeps the state either way, for a resize.
        if (this.view === '3d') View.draw(st, this.ui);
        const slider = this.$('t');
        slider.value = this.T;
        slider.style.setProperty('--pct', `${100 * (this.T - r.t[0]) / (r.t[r.t.length - 1] - r.t[0])}%`);
        this.$('now').textContent = hms(this.T);
        const phys = physiologyAt(r, this.T);
        if (phys.index !== this.physioIndex) {
            this.physioIndex = phys.index;
            this.$('physio').innerHTML = physiologyLine(phys.ph) +
                (phys.index >= 0 ? ` <span class="step">(physiology event${phys.index > 0 || physiologyOff(phys.ph) ? ' at ' + hms(phys.ph.time) : 's: normal'})</span>` : '');
            fitPhysioLine();
        }
        // Arterial oxygen under the title with an endobronchial tube, amber
        // below 90% (Shafer, 2026-11-19); the cards do not grow. A cooled
        // patient's PaO2 is the reading at 37 °C, as the trends say (run.paO2At37;
        // Gemini's round-5 audit, S-02)
        const ox = this.$('oxygen');
        if (ox) ox.innerHTML = st.saturation != null && Number.isFinite(st.saturation)
            ? `<span class="${st.saturation < 90 ? 'off' : ''}">SaO₂ ${Math.round(st.saturation)}% · PaO₂ ${Math.round(st.paO2)} mmHg${r.paO2At37 ? ' (37 °C)' : ''}</span>`
            : '';
        this.readout(st);
        this.amounts(st);
        if (this.view === '3d') Cards.fit('3d');
        // After the cards are filled: the 2D layout measures them (Gemini,
        // 712e43a: drawn first, the first frame saw empty cards).
        // The trends take their room first, the 2D view fits what is left,
        // and the trends are drawn around the cards as they then stand.
        Trends.place(this.view);
        Flat.draw(st);
        Trends.draw(this.T);
        // A further view (Views.register, companions.js), if it is the one shown.
        const spec = Views.get(this.view);
        if (spec) spec.draw(st, this.T);
    },

    // The amounts card, bottom right (key a): administered, then in the
    // body, with V1, V2 and V3 indented under it, then eliminated.
    // "–" where the run has no such compartment.
    showAmounts: true,
    // While only one card fits, a swaps Amounts in for the readout and back;
    // while none does, it says so: the key always does something visible
    // (ChatGPT, 6b52133: at 800 x 600 it seemed to do nothing).
    toggleAmounts() {
        if (!this.run || Views.get(this.view)) return;      // a further view has no cards
        if (Cards.level === 1) {
            if (!Cards.canSwap) { this.note('Only one card fits in this window: enlarge it to see the other.'); return; }
            Cards.swap = !Cards.swap; this.refit(); return;
        }
        if (Cards.level === 2) { this.note('No room for the cards in this window: enlarge it to see them.'); return; }
        this.showAmounts = !this.showAmounts;
        this.$('amounts').classList.toggle('show', this.showAmounts);
        this.refit();
        // Shown, but no room for both: Amounts is the card shown, if it fits.
        if (this.showAmounts && Cards.level === 1) {
            if (Cards.canSwap) { Cards.swap = true; this.refit(); }
            else this.note('Only one card fits in this window: enlarge it to see the other.');
        }
    },
    // The cards fitted again, and the 2D drawing laid out around them (Gemini, 712e43a).
    refit() {
        if (this.view === '2d') { if (Flat.last) { Trends.place('2d'); Flat.draw(Flat.last); Trends.draw(this.T); } }
        else Cards.fit('3d');
    },
    // A passing note on the message card, unless it is saying something else.
    note(text) {
        const m = this.$('message');
        if (m.classList.contains('show') && !this.noting) return;
        this.message(escapeHtml(text));
        this.noting = true;
        clearTimeout(this.noteTimer);
        this.noteTimer = setTimeout(() => { if (this.noting) { this.noting = false; this.message(''); } }, 2500);
    },
    amounts(st) {
        if (this.gas) { this.gasAmounts(st); return; }
        const a = x => x == null ? '–' : x.toFixed(1), n = st.n;
        const row = (name, x, sub) => `<tr><td class="k${sub ? ' sub' : ''}">${name}</td><td>${a(x)}</td></tr>`;
        this.$('amounts').innerHTML = `
          <div class="phead">Amounts <kbd>a</kbd></div>
          <table class="amounts">
            <tr><th></th><th>${this.units.amount}</th></tr>
            ${row(st.depot != null ? 'Administered (bioavailable)' : 'Administered', st.total)}
            ${st.depot != null ? row('In depot', st.depot) : ''}
            ${row('In body', st.A1 + st.A2 + st.A3)}
            ${row('V<sub>1</sub>', st.A1, true)}
            ${row('V<sub>2</sub>', n >= 2 ? st.A2 : null, true)}
            ${row('V<sub>3</sub>', n >= 3 ? st.A3 : null, true)}
            ${row('Eliminated', st.elim)}
          </table>${this.run.inputKnown === false ? '<div class="note">stanpumpR rewrites this drug\'s input, so administered and eliminated are not shown.</div>' : ''}`;
        this.$('amounts').classList.toggle('show', this.showAmounts);
    },

    readout(st) {
        if (this.gas) { this.gasReadout(st); return; }
        const r = this.run, u = this.units, dp = this.ui.concDecimals;
        const c = x => x == null ? '–' : x.toFixed(dp);
        const name = String(r.drug).charAt(0).toUpperCase() + String(r.drug).slice(1);
        const mode = st.mode === 'effect' ? 'TCI-E target' : st.mode === 'plasma' ? 'TCI-P target' : 'Manual';
        const tgt = st.mode === 'manual' ? '' : ` <span class="tgt">${c(st.target)}</span> ${u.conc}`;
        const p = r.patient || {};
        const pat = [p.weight != null && `${p.weight} kg`, p.height != null && `${p.height} cm`,
                     p.age != null && `${p.age} y`, p.sex].filter(Boolean).join(' · ');
        this.$('readout').innerHTML =
            `<div><span class="drug">${escapeHtml(name)}</span>${r.model ? ` <span class="model" title="${escapeHtml(r.model)}">· ${escapeHtml(shortModel(r.model))}</span>` : ''}</div>` +
            `<div class="time">${hms(this.T)}</div>` +
            `<div><span class="k">${mode}</span>${tgt}</div>` +
            `<div><span class="k">Cp</span> ${c(st.cp)}` + (r.ce != null ? ` · <span class="k">Ce</span> ${c(st.ce)}` : '') +
            (st.c2 != null ? ` · <span class="k">C2</span> ${c(st.c2)}` : '') +
            (st.c3 != null ? ` · <span class="k">C3</span> ${c(st.c3)}` : '') + ` ${u.conc}</div>` +
            `<div><span class="k">Rate</span> ${st.rate.toFixed(2)} ${u.rate}` +
            (st.bolus > 0 ? ` · <span class="k">Bolus</span> ${st.bolus.toFixed(1)} ${u.amount}` : '') + `</div>` +
            (this.ui.notToScale ? `<div class="scale">Vessels not to scale: the largest is drawn ${SIZE_RATIO_MAX}× the smallest. Heights are concentration.</div>` : '') +
            (this.ui.heightsScaled && this.view === '3d' ? `<div class="scale">Heights scaled down: this run's concentrations reach over ${Math.round(HEIGHT_MAX / 3)}× the drug's typical level.</div>` : '') +
            `<div class="foot">${pat ? escapeHtml(pat) + ' · ' : ''}${escapeHtml(r.source || '')} · <kbd>h</kbd> keys</div>`;
    },

    setSpeed(v) {
        // A live run is worked out as it plays: no faster than its host can
        // run ahead (GasEngineR step 10)
        if (this.run && this.run.live && v > LIVE_MAX_SPEED) v = LIVE_MAX_SPEED;
        this.speed = v;
        this.$('speed').textContent = speedLabel(v);
        this.$('speedSlider').value = Math.max(0, SPEEDS.indexOf(v));
    },
    // dir: +1 faster, -1 slower, along SPEEDS.
    nextSpeed(dir) {
        const i = SPEEDS.indexOf(this.speed);
        this.setSpeed(SPEEDS[Math.min(SPEEDS.length - 1, Math.max(0, i + dir))]);
    },

    togglePlay() { if (this.playing) this.pause(); else this.play(); },
    // The user's own Play, Pause, Stop, play/pause key and speed keys: as
    // play() and the rest, then told to the windows playing in step with this
    // one (companions.js). The player's own pauses (a run loaded, the run's
    // end, a video being saved) are not, so a companion receiving its run
    // does not pause the others.
    userPlay() { this.play(); Clock.announce(); },
    // (the time carried forward first, so the others are sent the time the
    // wall clock has reached, not the last frame's: Gemini's round-5 audit, V-09)
    userPause() { Clock.carry(); this.pause(); Clock.announce(); },
    userStop() { this.stop(); Clock.announce(); },
    userToggle() { if (this.playing) this.userPause(); else this.userPlay(); },
    userNextSpeed(dir) { Clock.carry(); this.nextSpeed(dir); Clock.announce(); },
    play() {
        const r = this.run; if (!r || Video.busy) return;
        if (this.T >= this.endOf(r)) this.seek(r.t[0]);
        this.playing = true; View.playing = true; this.last = null;
        this.buttons();
    },
    pause() {
        // (any pause ends a stop at a live run's end; frame() sets it after)
        this.playing = false; View.playing = false; this.stalled = false;
        this.buttons();
    },
    // Show the 2D view or the 3D scene; the run, the time and the controls
    // are the same in both.
    // A further view registered by Views.register (companions.js) is shown the same way.
    setView(v) {
        if (v === '3d' && View.failed) {
            this.note('The 3D view needs WebGL, which this browser has turned off. The 2D view and the machine screen work without it.');
            if (this.view === '3d' || !this.view) v = '2d'; else return;
        }
        const left = this.view !== v ? Views.get(this.view) : null;
        if (left) left.hide();
        const changed = this.view !== v;
        this.showView(v);
        if (changed) Companions.viewChanged(v);
        const spec = Views.get(v);
        if (spec) { spec.show(); spec.resize(); }
        if (v === '3d') View.resize();
        // The performance card starts again: the two views' frames differ.
        Perf.restart();
        if (this.run) this.seek(this.T);
    },
    // The view's element, its button and the brand, for view v; drawing nothing.
    showView(v) {
        this.view = v;
        const spec = Views.get(v);
        document.getElementById('flat').style.display = v === '2d' ? 'block' : 'none';
        document.getElementById('view').style.display = v === '3d' ? 'block' : 'none';
        for (const [name, s] of Object.entries(Views.extra)) {
            const el = document.getElementById(s.element);
            if (el) el.style.display = name === v ? 'block' : 'none';
        }
        this.$('viewToggle').textContent = v === '2d' ? '3D view' : '2D view';
        // A companion showing the machine screen has no 2D/3D switch: it turned
        // the window into a 2D one with no way back (Devin's round-6 audit, F-04).
        // Nor has the machine screen in a frame (GasEngineR), whose screen it
        // is (Gemini's GasEngineR audit, G6-02).
        this.$('viewToggle').style.display = spec && (Companions.role === 'companion' || embedded()) ? 'none' : '';
        this.$('brandView').textContent = v === '2d' ? '2D' : v === '3d' ? '3D' : spec.label;
        document.body.classList.toggle('flat', v === '2d');
        document.body.classList.toggle('extra-view', !!spec);
        const other = Companions.otherView() === '3d' ? '3D' : '2D';
        this.$('newWindow').title = `Open the ${other} view in a window of its own, playing in step with this one (w)`;
        this.$('newWindow').textContent = other;
        // On the machine screen itself (GasEngineR's opening screen) the
        // machine's button would open a second copy of the screen shown, so
        // it opens the 2D view instead (Steven L. Shafer, 2026-12-10: "the
        // opening screen has a button for 'anesthesia machine'. That is
        // confusing, since it simply duplicates the display. Instead, replace
        // this with a button for '2D'"; Machine.open())
        const mb = this.$('machineWindow');
        if (mb) {
            const onMachine = v === 'machine';
            const long = mb.querySelector('.long'), short = mb.querySelector('.short');
            if (long) long.textContent = onMachine ? '2D' : 'Anesthesia Machine';
            if (short) short.textContent = onMachine ? '2D' : 'Machine';
            mb.title = onMachine ? 'Open the 2D view in a window of its own, playing in step with this one (m)'
                : 'Open the anesthesia machine screen in a window of its own, playing in step with this one (m)';
            mb.setAttribute('aria-label', onMachine ? 'Open the 2D view in a new window' : 'Open the anesthesia machine screen in a new window');
            if (typeof placeWindowButtons === 'function') placeWindowButtons();
        }
    },
    // Stop: pause and go back to the start.
    stop() {
        this.pause();
        if (this.run) { this.seek(this.run.t[0]); View.kick(); }
    },
    buttons() {
        this.$('play').classList.toggle('on', this.playing);
        this.$('pause').classList.toggle('on', !this.playing && !!this.run && this.T > this.run.t[0]);
    },
    // The X: a window the app opened closes itself; one opened any other
    // way (a file opened by hand) cannot, and says so.
    close() {
        window.close();
        setTimeout(() => { if (!window.closed) this.note('Close this window with the browser\'s own controls.'); }, 300);
    },
    frame(ts) {
        const t0 = performance.now();
        // While a video is saved its frames set the time shown, and nothing else.
        if (this.playing && this.run && !Video.busy) {
            const end = this.endOf(this.run);
            const stopped = !!(this.run.live && Number.isFinite(this.run.live.stop));
            // A live run asks its host for more before it plays past its end:
            // once a minute of play remains at the speed set (askMore())
            if (this.run.live && !stopped) this.askMore(end);
            if (Clock.shared) {
                // In step with other windows: the time from the shared anchor
                // on the wall clock, so a dropped frame skips and never lags.
                const T = Clock.now();
                if (T >= end) { this.seek(end); this.pause(); this.stalled = !!this.run.live && !stopped; } else this.seek(T);
                this.buttons();
            } else if (this.last != null) {
                const T = this.T + Math.min(0.1, (ts - this.last) / 1000) * this.speed;
                if (T >= end) { this.seek(end); this.pause(); this.stalled = !!this.run.live && !stopped; } else this.seek(T);
                this.buttons();
            }
            this.last = ts;
        } else this.last = null;
        // A further view's own animation (the machine screen's sweep runs in screen time).
        const spec = Views.get(this.view);
        if (spec) spec.frame(ts, this.playing);
        Perf.addJs(performance.now() - t0);
        requestAnimationFrame(t => this.frame(t));
    }
};
// The page a window is framed in (GasEngineR, inst/www/gas-engine.js) reads
// the time shown and seeks: a top-level const is not a property of the window
window.Player = Player;

// ── the camera keys: held, the view moving once a frame ──────────
// How far each moves the view per second held.
const VIEW_KEYS = {
    ArrowRight: 'orbitR', ArrowLeft: 'orbitL', ArrowUp: 'eyeUp', ArrowDown: 'eyeDown',
    PageUp: 'panUp', PageDown: 'panDown', i: 'zoomIn', I: 'zoomIn', o: 'zoomOut', O: 'zoomOut',
    '[': 'fovIn', ']': 'fovOut', End: 'flyIn', Home: 'flyOut'
};
const VIEW_MOVES = {
    orbitR:  dt => View.orbit(0.6 * dt),    // the eye flies right
    orbitL:  dt => View.orbit(-0.6 * dt),   // the eye flies left
    eyeUp:   dt => View.moveEye(12 * dt),
    eyeDown: dt => View.moveEye(-12 * dt),
    panUp:   dt => View.pan(12 * dt),
    panDown: dt => View.pan(-12 * dt),
    zoomIn:  dt => View.zoom(Math.pow(0.98, 12 * dt)),
    zoomOut: dt => View.zoom(Math.pow(1.02, 12 * dt)),
    fovIn:   dt => View.fov(-48 * dt),
    fovOut:  dt => View.fov(48 * dt),
    flyIn:   dt => View.fly('in', dt),
    flyOut:  dt => View.fly('out', dt)
};
const Keys = {
    held: new Map(),
    init() {
        const help = document.getElementById('help');
        help.addEventListener('click', e => { if (e.target === help) help.classList.remove('show'); });
        window.addEventListener('keydown', e => {
            if (e.ctrlKey || e.metaKey || e.altKey) return;
            // The video card is open: the keys wait (they would change the view
            // or speed it describes); Esc closes it unless it is saving.
            if (Video.shown()) { if (e.key === 'Escape' && !Video.busy) Video.close(); return; }
            // h (or ?) shows the keys; h, Esc or a click outside the card hides them.
            if (e.key === 'h' || e.key === 'H' || e.key === '?') { help.classList.toggle('show'); e.preventDefault(); return; }
            if (e.key === 'Escape') { help.classList.remove('show'); return; }
            // p: the performance card (perf.js); not listed under h.
            if (e.key === 'p' || e.key === 'P') { Perf.toggle(); return; }
            // a: the amounts card.
            if (e.key === 'a' || e.key === 'A') { Player.toggleAmounts(); return; }
            // t: the next span of time the graphs show (trends.js), the
            // keyboard's way to the 2D view's span (CodeRabbit on PR 1264)
            if ((e.key === 't' || e.key === 'T') && Player.run && Player.run.kind === 'gas') { setGraphSpan(nextGraphSpan(Player.run)); return; }
            // v: the 2D or the 3D view.
            if (e.key === 'v' || e.key === 'V') { if (!(Views.get(Player.view) && (Companions.role === 'companion' || embedded()))) Player.setView(Player.view === '2d' ? '3d' : '2d'); return; }
            // w: the other view in a window of its own, playing in step (companions.js).
            if (e.key === 'w' || e.key === 'W') { Companions.openOther(); return; }
            // + and - (= and _ on the same keys, unshifted or shifted): faster or slower play.
            if (e.key === '+' || e.key === '=') { Player.userNextSpeed(1); e.preventDefault(); return; }
            if (e.key === '-' || e.key === '_') { Player.userNextSpeed(-1); e.preventDefault(); return; }
            // space: play / pause (a focused button takes its own space press).
            if (e.key === ' ' && !(e.target && e.target.tagName === 'BUTTON')) { Player.userToggle(); e.preventDefault(); return; }
            if (e.shiftKey) return;
            // Its own keys only: a key event named "constructor" or
            // "toString" (none a keyboard sends, but any script can) found
            // Object's own members, and the next frame threw before it asked
            // for the one after, so the camera keys never worked again
            // (Carbon's fourth UI audit, 2026-11-15, L1).
            if (!Object.prototype.hasOwnProperty.call(VIEW_KEYS, e.key)) return;
            const m = VIEW_KEYS[e.key];
            e.preventDefault();          // not the slider's, nor the page's scroll
            this.held.set(e.code, m);
        });
        window.addEventListener('keyup', e => {
            const was = this.held.get(e.code);
            if (was === 'flyIn' || was === 'flyOut') View.flyEnd();
            this.held.delete(e.code);
        });
        window.addEventListener('blur', () => { this.held.clear(); View.flyEnd(); });
        let last = performance.now();
        const frame = now => {
            const t0 = performance.now();
            const dt = Math.min(0.1, (now - last) / 1000);
            last = now;
            for (const m of new Set(this.held.values())) VIEW_MOVES[m](dt);
            Perf.addJs(performance.now() - t0);
            requestAnimationFrame(frame);
        };
        requestAnimationFrame(frame);
    }
};
