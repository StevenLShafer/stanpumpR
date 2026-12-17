// ── the machine screen: what an anesthesia machine shows ────────────────
// Steven L. Shafer, 2026-12-02 (docs/visualizer-machine-screen/README.md):
// a third view of a gas run, beside the 2D and 3D views of one agent, so
// that students can relate stanpumpR's gas settings to the machine in the
// operating room. His model was the Dräger Primus Infinity Empowered used at
// Stanford, "as an illustration"; the screen is stanpumpR's own design.
//
// Every number is the run's own (run.machine, R/gasMachine.R): nothing is
// computed here but the reading of each series at the time shown. The
// capnogram alone is drawn, not simulated: a schematic breath, 10 a minute
// at the run's I:E ratio, its height the simulated end-tidal carbon dioxide.
//
// The screen is laid out at MACHINE_W × MACHINE_H and scaled as one piece to
// fill its element, so it fills whatever monitor its window is on.
const MACHINE_W = 1200, MACHINE_H = 800;
const MACHINE_COLOURS = { oxygen: '#3fb25f', nitrousOxide: '#4aa8f0', air: '#f2c14e',   // the US tank colours
                          isoflurane: '#b483dc', sevoflurane: '#f5d547', desflurane: '#5b8def' };  // the vaporizers' international colours
const MACHINE_NAMES = { nitrousOxide: 'nitrous oxide', isoflurane: 'isoflurane', sevoflurane: 'sevoflurane', desflurane: 'desflurane' };
const MACHINE_DIAL_MAX = { isoflurane: 5, sevoflurane: 8, desflurane: 18 };
const MACHINE_CAPNO = { span: 15, gap: 0.4, rate: 10, dead: 0.5, step: 0.02 };   // seconds; breaths per minute
const MACHINE_USE = { lo: 0.1, hi: 16 };                                      // the fresh gas use bar, L/min, a log scale
const MACHINE_NS = 'http://www.w3.org/2000/svg';
// The controls of a live run (the real-time gas simulator, step 3; Steven L.
// Shafer, 2026-12-07: "reactive controls that could be set by the user
// (probably with up/down arrows)"): the limits each setting is held to.
const MACHINE_FLOW_MAX = 15;            // L/min, each flowmeter
const MACHINE_VENTILATION_MAX = 30;     // L/min
// Richard Epstein's review of GasEngineR (2026-12-09): a ▲▼ held down
// repeats, and a double click goes to 0 (▼) or the setting's maximum (▲).
// What is set is shown at once and sent to the host only once the buttons
// have been left alone for MACHINE_SEND_MS, so a hold or a double click is
// one change for the engine, not one per step.
// GAS_HYPOXIA_STOP_SATURATION (R/arterialOxygen.R)
const MACHINE_HYPOXIA_STOP = 50;
// What the fresh gas use bar and its status mean, on hover (Richard Epstein,
// 2026-12-09: "Perhaps a mouse over for the Too much and too little indicator")
const MACHINE_USE_TIP = 'Fresh gas use. The gas loss is what the patient takes up from the circle: oxygen, nitrous oxide and the agent. ' +
    'The needle is the total fresh gas. Below the loss the circle empties; up to 1 L/min above it is efficient; beyond that the rest is vented to the scavenger.';
const MACHINE_STATUS_TIPS = {
    '-2': 'Too little oxygen: the oxygen in the fresh gas (the oxygen flow and 20.9% of the air) is less than the oxygen the patient takes up, whatever the total flow. The patient\'s oxygen will run down.',
    '-1': 'Too little: the fresh gas is less than the gas the patient takes up, so the circle empties and the ventilator cannot fill.',
    '0': 'Efficient: the fresh gas covers what the patient takes up, with less than 1 L/min to spare.',
    '1': 'Too much: the fresh gas is more than 1 L/min above what the patient takes up; the rest is vented to the scavenger.'
};
const MACHINE_HOLD_MS = 450, MACHINE_REPEAT_MS = 110, MACHINE_SEND_MS = 350;
// The oxygen ratio controller (Shafer, 2026-12-09: "I agree with not
// allowing 100% nitrous oxide. Machines that permitted that disappeared
// decades ago"): oxygen is at least a quarter of the oxygen and nitrous oxide
// together, as the Link-25 and Dräger's S-ORC hold it. Raising nitrous oxide
// raises oxygen with it, and lowering oxygen lowers nitrous oxide; air is not
// counted, and nitrous oxide with air is allowed ("I actually used that all
// the time"). GAS_LIVE_N2O_OXYGEN_SHARE in R/gasEngineLive.R holds the same.
const MACHINE_N2O_OXYGEN_SHARE = 0.25;
// The least oxygen for a nitrous oxide flow, and the most nitrous oxide for an
// oxygen flow, on the flowmeters' 0.1 L/min marks
function machineOxygenFloor(n2o) {
    const need = n2o * MACHINE_N2O_OXYGEN_SHARE / (1 - MACHINE_N2O_OXYGEN_SHARE);
    return Math.round(Math.ceil(need * 10 - 1e-9)) / 10;
}
function machineN2OCeiling(oxygen) {
    const most = oxygen * (1 - MACHINE_N2O_OXYGEN_SHARE) / MACHINE_N2O_OXYGEN_SHARE;
    return Math.min(MACHINE_FLOW_MAX, Math.round(Math.floor(most * 10 + 1e-9)) / 10);
}

// The next setting up (dir 1) or down (-1) from v: a flowmeter or the
// ventilation by 0.1 L/min below 1 and by 0.5 from there, a vaporizer by its
// dial's own step (1% for desflurane, 0.5% for the others); held to [0, max]
// and rounded. A step goes to the next mark, so from a setting between marks
// it goes to the nearer side's (6.2 down to 6.0, not 5.5; Gemini's GasEngineR
// audit, G1-04), and repeated steps land on the marks.
function machineStep(v, dir, kind, gas) {
    const d = kind === 'vaporizer' ? (gas === 'desflurane' ? 1 : 0.5)
        : (dir > 0 ? v < 1 - 1e-9 : v <= 1 + 1e-9) ? 0.1 : 0.5;
    const x = dir > 0 ? (Math.floor(v / d + 1e-9) + 1) * d : (Math.ceil(v / d - 1e-9) - 1) * d;
    const max = kind === 'vaporizer' ? (MACHINE_DIAL_MAX[gas] || 5)
        : kind === 'ventilation' ? MACHINE_VENTILATION_MAX : MACHINE_FLOW_MAX;
    return Math.round(Math.min(max, Math.max(0, x)) * 100) / 100;
}

// A flow in L/min to d decimals, or to two significant figures where d would
// leave fewer (at most four decimals): a 0.5 kg neonate's 0.044 L/min of
// ventilation read 0.0 beside its setting, and its loss 0.00 (Antigravity's
// round-6 audit, V-06). From 0.1 L/min (d = 2) or 1 L/min (d = 1) nothing changes.
function machineFlow(v, d) {
    if (v == null || v !== v) return '–';
    const a = Math.abs(v);
    return v.toFixed(a > 0 && a < 1 ? Math.min(4, Math.max(d, Math.ceil(-Math.log10(a)) + 1)) : d);
}
// The machine's alarms (GasEngineR step 11; Steven L. Shafer, 2026-12-07,
// who accepted alarms on the machine screen as "cheap to build and a good
// teaching hook"). The limits are Claude's, from common anesthesia-machine
// defaults, and a [decision] for him: high priority for apnea, SpO2 below 90%
// and an inspired oxygen below 18%; medium for end-tidal carbon dioxide above
// 50 or below 30 mmHg, inspired carbon dioxide above 5 mmHg and a MAC above 2.
// Each reads what the screen shows; a value it lacks raises nothing.
const MACHINE_ALARMS = [
    { key: 'apnea', level: 'high', text: 'Apnea', test: v => v.vent != null && !(v.vent > 0) },
    { key: 'spo2', level: 'high', text: 'SpO₂ low', test: v => v.spo2 < 90 },
    { key: 'fio2', level: 'high', text: 'FiO₂ low', test: v => v.fio2 < 18 },
    { key: 'etco2High', level: 'medium', text: 'etCO₂ high', test: v => v.vent > 0 && v.et > 50 },
    { key: 'etco2Low', level: 'medium', text: 'etCO₂ low', test: v => v.vent > 0 && v.et < 30 },
    { key: 'inco2', level: 'medium', text: 'inCO₂ high', test: v => v.inco2 > 5 },
    { key: 'mac', level: 'medium', text: 'MAC high', test: v => v.mac > 2 }
];
// The alarms the readings raise, high priority first
function machineAlarms(v) {
    const n = x => (typeof x === 'number' && x === x) ? x : null;
    const r = { vent: n(v.vent), spo2: n(v.spo2), fio2: n(v.fio2), et: n(v.et), inco2: n(v.inco2), mac: n(v.mac) };
    const raised = MACHINE_ALARMS.filter(a => {
        const keys = { apnea: 'vent', spo2: 'spo2', fio2: 'fio2', etco2High: 'et', etco2Low: 'et', inco2: 'inco2', mac: 'mac' };
        return r[keys[a.key]] != null && a.test(r);
    });
    return raised.filter(a => a.level === 'high').concat(raised.filter(a => a.level !== 'high'));
}

// The patient's age on the MAC tile: years, or months below a year ("Age 0" for a neonate)
function machineAge(age) {
    if (!Number.isFinite(age)) return '–';
    return age >= 1 ? String(Math.round(age)) : `${Math.round(12 * age)} mo`;
}

const Machine = {
    run: null, m: null, built: false, shown: false, T: 0,
    sweepT: 0, lastTs: null, bins: null, binsLast: null, lastBin: -1, pass: -1, etNow: 0, breathing: true,
    $: () => document.getElementById('machine'),

    // Only a run whose machine part has everything the screen reads: a
    // hand-made run file with machine: { etCO2: [...] } alone showed the M
    // button and then threw in build() (Gemini's round-5 audit, V-09).
    canShow(run) {
        const m = run && run.kind === 'gas' && run.machine, n = run && Array.isArray(run.t) ? run.t.length : 0;
        // A series has a value per time of the run, and a setting read with
        // toFixed() is a finite number or a series of them: an empty
        // temperature passed and then threw in draw() (CodeRabbit on #1189).
        // (finite: Infinity read "Infinity" on a tile; Antigravity's round-6 audit, V-08)
        const series = v => Array.isArray(v) && v.length === n && n > 0 && v.every(x => x == null || Number.isFinite(x));
        const setting = v => Array.isArray(v) ? v.length === n && n > 0 && v.every(Number.isFinite) : Number.isFinite(v);
        // flows, vaporizer settings and losses are formatted with toFixed(): no null among them
        const list = (v, k) => Array.isArray(v) && v.every(x => x && series(x[k]) && x[k].every(Number.isFinite));
        // what draw() reads beside them, each optional, never the wrong kind
        // (a string in inCO2 or spo2 threw in toFixed; the same audit, V-08)
        const optional = v => v == null || series(v);
        const flag = v => v == null || typeof v === 'boolean' || (Array.isArray(v) && v.length === n && v.every(x => typeof x === 'boolean'));
        return !!(m && series(m.etCO2) && series(m.ventilation) && Array.isArray(m.gases) &&
            m.gases.every(g => g && series(g.inspired) && series(g.expired)) &&
            list(m.flows, 'flow') && list(m.vaporizers, 'setting') && list(m.loss, 'flow') &&
            setting(m.freshGas) && setting(m.ventilationSet) && (series(m.mac) || Number.isFinite(m.mac)) &&
            setting(m.temperature) && Number.isFinite(m.surplus) &&
            (optional(m.inCO2) || Number.isFinite(m.inCO2)) && optional(m.spo2) && optional(m.paO2) &&
            (m.age == null || Number.isFinite(m.age)) && (m.ieRatio == null || Number.isFinite(m.ieRatio)) && flag(m.compensated));
    },

    // The screen's own control in the first window: the M button, top right,
    // and the m key open it in a window of its own that plays in step
    // (Companions.open, companions.js), as w does the other of 2D and 3D. The
    // button is there only for a run the screen can show; a companion window
    // opens none (viewer.css).
    init() {
        const b = document.getElementById('machineWindow');
        if (b) b.addEventListener('click', () => this.open());
        window.addEventListener('keydown', e => {
            if (e.ctrlKey || e.metaKey || e.altKey || (e.key !== 'm' && e.key !== 'M')) return;
            if (typeof Video !== 'undefined' && Video.shown()) return;      // the video card holds the keys
            this.open();
        });
    },
    open() {
        if (!this.m || typeof Companions === 'undefined' || Companions.role === 'companion') return;
        // the machine screen's own window opens the 2D view instead of a
        // second copy of itself (player.js names the button "2D" there)
        Companions.open(typeof Player !== 'undefined' && Player.view === 'machine' ? '2d' : 'machine');
    },

    setRun(run, extended) {
        this.run = run; this.m = this.canShow(run) ? run.machine : null; this.built = false;
        // The case's volatile agent, once its vaporizer has been opened: the
        // dial offers no other (Steven L. Shafer, 2026-12-10: "As soon as the
        // sevoflurane is started, the other gases disappear as choices";
        // gasLiveVolatile() in R/gasEngineLive.R)
        const vol = run && run.live && run.live.volatile;
        this.volatile = typeof vol === 'string' && this.m && this.m.vaporizers.some(v => v.gas === vol) ? vol : null;
        // A setting asked for is shown until the run that carries it arrives:
        // an extension keeps each one its run does not yet carry at the time it
        // was asked for (CodeRabbit on PR 1207), a new run none
        // (a hold on a control of the run replaced ends with it: CodeRabbit on PR 1253)
        if (!extended || !this.m) { this.release(); this.pending = {}; this.pendingAt = {}; this.queued = {}; this.coupled = {}; clearTimeout(this.sendTimer); }
        // A setting the ratio controller showed and did not send is the host's
        // to make: once nothing waits to be sent, the run says whether it did
        // (CodeRabbit on PR 1253)
        else if (!Object.keys(this.queued || {}).length) this.dropCoupled();
        // A new case's own vaporizer is on the dial, not the agent chosen on
        // the case before (Codex's GasEngineR audit, G1-02: a teaching case
        // on sevoflurane showed Des 0.0, and the next ▲ opened desflurane)
        if (!extended) this.agent = null;
        else for (const key of Object.keys(this.pending || {})) {
            const at = (this.pendingAt || {})[key] ?? this.T, want = this.pending[key];
            delete this.pending[key];
            // read at the first sample at or after the time it was asked for:
            // a run sampled on whole seconds, or a time a hair past the one
            // sent, read the sample before it, and the setting stayed pending
            // for good (Gemini's GasEngineR audit, G1-02)
            let k = this.index(at);
            const t = this.run.t;
            if (t[k.i] < at - 1e-9 && k.i + 1 < t.length) k = { i: k.i + 1, f: 0 };
            const have = this.current(key === 'ventilation' ? 'ventilation' : this.kindOf(key), key, k);
            if (Math.abs(have - want) > 1e-9) this.pending[key] = want; else if (this.pendingAt) delete this.pendingAt[key];
        }
        const b = document.getElementById('machineWindow'); if (b) b.hidden = !this.m;
        if (typeof fitPhysioLine === 'function') fitPhysioLine();
        const el = this.$(); if (el) el.replaceChildren();
        this.resetSweep();
        if (this.shown && this.m) { this.build(); this.draw(null, this.T); }
    },
    // The screen has a title line of its own, so the page's brand line (with the
    // physiology and the oxygen under it) gives way while it is shown.
    show() { this.shown = true; document.body.classList.add('machine-view'); const el = this.$(); if (el) el.classList.add('on'); if (this.m) { if (!this.built) this.build(); this.fit(); this.draw(null, this.T); } },
    hide() { this.shown = false; document.body.classList.remove('machine-view'); const el = this.$(); if (el) el.classList.remove('on'); this.lastTs = null; },
    resize() { if (this.shown && this.built) this.fit(); },

    // ── reading a series at T seconds ──
    index(T) {
        const t = this.run.t, n = t.length;
        if (!(T > t[0])) return { i: 0, f: 0 };
        if (T >= t[n - 1]) return { i: n - 1, f: 0 };
        let lo = 0, hi = n - 1;
        while (hi - lo > 1) { const mid = (lo + hi) >> 1; if (t[mid] <= T) lo = mid; else hi = mid; }
        return { i: lo, f: (T - t[lo]) / (t[hi] - t[lo]) };
    },
    // a sample missing at either end is missing, not 0, which read a gap in
    // SpO2 as a low saturation and raised its alarm (CodeRabbit on PR 1217)
    at(v, k) {
      if (!Array.isArray(v)) return v;
      const a = v[k.i];
      if (!(k.f > 0 && k.i + 1 < v.length)) return a;
      const b = v[k.i + 1];
      if (a === null || a === undefined || b === null || b === undefined) return null;
      return a + (b - a) * k.f;
    },
    step(v, k) { return Array.isArray(v) ? v[k.i] : v; },      // a setting: the one in force

    // ── the controls of a live run ──
    live() { return !!(this.run && this.run.live); },
    // A pair of buttons that step a setting down and up
    arrows(parent, kind, gas, label) {
        const box = this.html('div', 'mctl', parent);
        for (const [dir, text, word] of [[-1, '▼', 'Lower'], [1, '▲', 'Raise']]) {
            const b = this.html('button', '', box, text);
            b.type = 'button'; b.dataset.kind = kind; b.dataset.dir = dir;
            if (gas) b.dataset.gas = gas;
            b.setAttribute('aria-label', `${word} ${label}`);
            b.title = `${word} (hold to repeat; double-click for ${dir > 0 ? 'the maximum' : '0'})`;
            // A press steps at once and, held, repeats; a click from the
            // keyboard (detail 0) is one step
            b.addEventListener('pointerdown', e => {
                if (e.button !== 0) return;
                e.preventDefault();
                this.release();
                this.nudge(kind, gas, dir);
                this.holdTimer = setTimeout(() => {
                    this.holdTimer = setInterval(() => this.nudge(kind, gas, dir), MACHINE_REPEAT_MS);
                }, MACHINE_HOLD_MS);
            });
            for (const ev of ['pointerup', 'pointerleave', 'pointercancel']) b.addEventListener(ev, () => this.release());
            b.addEventListener('click', e => { if (e.detail === 0) this.nudge(kind, gas, dir); });
            b.addEventListener('dblclick', e => { e.preventDefault(); this.release(); this.extreme(kind, gas, dir); });
        }
    },
    release() {
        if (this.holdTimer != null) { clearTimeout(this.holdTimer); clearInterval(this.holdTimer); }
        this.holdTimer = null;
    },
    // The setting in force at the time shown, or the one asked for since
    current(kind, gas, k) {
        const key = kind === 'ventilation' ? 'ventilation' : gas;
        if (this.pending && key in this.pending) return this.pending[key];
        const m = this.m;
        if (kind === 'ventilation') return this.step(m.ventilationSet, k);
        if (kind === 'vaporizer') { const v = m.vaporizers.find(x => x.gas === gas); return v ? this.step(v.setting, k) : 0; }
        const f = m.flows.find(x => x.gas === gas); return f ? this.step(f.flow, k) : 0;
    },
    // A setting the host refused: no longer pending
    // (only the request it names, where it names one: a newer request for the
    // same setting stays pending; CodeRabbit on PR 1208)
    refuse(setting, id) {
        if (!this.pending || !(setting in this.pending)) return;
        if (id != null && this.pendingId && this.pendingId[setting] !== id) return;
        delete this.pending[setting];
        if (this.pendingAt) delete this.pendingAt[setting];
        if (this.shown && this.m && this.built) this.draw(null, this.T);
    },
    // The kind of control a pending setting belongs to
    kindOf(key) {
        if (key === 'ventilation') return 'ventilation';
        return this.m && this.m.vaporizers.some(v => v.gas === key) ? 'vaporizer' : 'flow';
    },
    // A step of a setting, asked of the host at the time shown
    nudge(kind, gas, dir) {
        if (!this.m || !this.live() || this.stoppedAt(this.T)) return;
        const k = this.index(this.T);
        gas = this.target(kind, gas, dir, k);
        if (kind === 'vaporizer' && !gas) return;
        const now = this.current(kind, gas, k), next = machineStep(now, dir, kind, gas);
        if (next !== now) this.set(kind, gas, next, k);
    },
    // A double click: 0, or the setting's maximum
    extreme(kind, gas, dir) {
        if (!this.m || !this.live() || this.stoppedAt(this.T)) return;
        const k = this.index(this.T);
        gas = this.target(kind, gas, dir, k);
        if (kind === 'vaporizer' && !gas) return;
        const next = machineStep(dir > 0 ? Infinity : 0, dir, kind, gas);
        if (next !== this.current(kind, gas, k)) this.set(kind, gas, next, k);
    },
    // The gas a step acts on: a vaporizer's is the agent chosen, else the
    // dial's; opening one vaporizer closes another that is open (the interlock)
    target(kind, gas, dir, k) {
        if (kind !== 'vaporizer') return gas;
        // (an agent chosen before this run is used only where the run has it;
        // CodeRabbit on PR 1207)
        const chosen = this.volatile || (this.agent && this.m.vaporizers.some(v => v.gas === this.agent) ? this.agent : null);
        gas = chosen || (this.dial && this.dial.gas);
        if (gas && dir > 0) for (const v of this.m.vaporizers)
            if (v.gas !== gas && this.current('vaporizer', v.gas, k) > 0) this.send('vaporizer', v.gas, 0);
        return gas;
    },
    // A setting, with the oxygen ratio controller: nitrous oxide raised takes
    // oxygen with it, oxygen lowered takes nitrous oxide with it. The host
    // applies the same rule (gasLiveSetUnkept()), so the setting it moves is
    // shown here and not sent.
    set(kind, gas, value, k) {
        // what the controller showed for an earlier change is worked out
        // again from this one (CodeRabbit on PR 1253: nitrous oxide raised,
        // then lowered before it was sent, left the oxygen it took up shown)
        if (kind === 'flow' && (gas === 'oxygen' || gas === 'nitrousOxide')) this.dropCoupled();
        if (kind === 'flow' && gas === 'nitrousOxide' && this.m.flows.some(f => f.gas === 'oxygen')) {
            const floor = machineOxygenFloor(value);
            if (value > 0 && this.current('flow', 'oxygen', k) < floor - 1e-9) this.showSet('oxygen', floor);
        } else if (kind === 'flow' && gas === 'oxygen' && this.m.flows.some(f => f.gas === 'nitrousOxide')) {
            const most = machineN2OCeiling(value);
            if (this.current('flow', 'nitrousOxide', k) > most + 1e-9) this.showSet('nitrousOxide', most);
        }
        this.send(kind, gas, value);
    },
    // A setting the host will make itself: shown until the run carries it.
    // Where that setting is itself waiting to be sent, it is sent at the value
    // shown, since the host cannot make it from a flow it has not been sent
    // (Devin on PR 1253: nitrous oxide raised, then oxygen lowered, reached
    // the host as the oxygen alone).
    showSet(setting, value) {
        this.pending[setting] = value;
        const queued = this.queued && this.queued[setting];
        if (queued) { queued.value = value; return; }
        (this.pendingAt = this.pendingAt || {})[setting] = this.T;
        (this.coupled = this.coupled || {})[setting] = true;
    },
    // The settings the controller showed and did not send, no longer shown
    dropCoupled() {
        for (const key of Object.keys(this.coupled || {})) {
            if (this.queued && this.queued[key]) continue;
            if (this.pending) delete this.pending[key];
            if (this.pendingAt) delete this.pendingAt[key];
        }
        this.coupled = {};
    },
    send(kind, gas, value) {
        this.requests = (this.requests || 0) + 1;
        this.changed = true;
        if (this.hint) this.hint.hidden = true;
        const setting = kind === 'ventilation' ? 'ventilation' : gas;
        this.queued = this.queued || {};
        // the time is the first step's of a hold or a double click
        const at = this.queued[setting] ? this.queued[setting].time : this.T;
        const control = { setting, kind, value, time: at, id: this.requests };
        this.pending[setting] = value;
        (this.pendingId = this.pendingId || {})[setting] = control.id;
        (this.pendingAt = this.pendingAt || {})[setting] = at;
        this.queued[setting] = control;
        clearTimeout(this.sendTimer);
        this.sendTimer = setTimeout(() => this.flush(), MACHINE_SEND_MS);
        this.draw(null, this.T);
    },
    // What was set, to the host, once the buttons are left alone
    flush() {
        clearTimeout(this.sendTimer); this.sendTimer = null;
        // not while a button is held: the hold is one change
        if (this.holdTimer != null) { this.sendTimer = setTimeout(() => this.flush(), MACHINE_SEND_MS); return; }
        const queued = Object.values(this.queued || {});
        this.queued = {};
        const host = typeof viewerHost === 'function' ? viewerHost() : null;
        const token = new URLSearchParams(location.search).get('t');
        for (const control of queued) {
            this.lastControl = control;
            if (host) try { host.postMessage({ type: 'stanpumpR-viewer-control', token, control }, location.origin); } catch (err) { /* host gone */ }
        }
    },
    // The run stopped for hypoxia at or before T seconds (`live.stop`, the
    // server's; R/gasEngineLive.R)
    stoppedAt(T) {
        const r = this.run, s = r && r.live && r.live.stop;
        return Number.isFinite(s) && T >= s - 1e-6 ? s : null;
    },

    // ── the page ──
    svg(tag, attrs, parent, text) {
        const e = document.createElementNS(MACHINE_NS, tag);
        for (const a in attrs) e.setAttribute(a, attrs[a]);
        if (text != null) e.textContent = text;
        if (parent) parent.appendChild(e);
        return e;
    },
    html(tag, cls, parent, text) {
        const e = document.createElement(tag);
        if (cls) e.className = cls;
        if (text != null) e.textContent = text;
        if (parent) parent.appendChild(e);
        return e;
    },
    chip(parent, gas, label) {
        const c = this.html('span', 'mchip', parent, this.sub(label));
        c.style.background = MACHINE_COLOURS[gas] || '#8a9cb0';
        return c;
    },
    sub: s => String(s).replace('O2', 'O₂').replace('N2O', 'N₂O'),

    build() {
        const root = this.$(), m = this.m; if (!root || !m) return;
        root.replaceChildren();
        const page = this.page = this.html('div', 'mpage', root);
        if (this.live()) page.classList.add('live');
        page.style.width = MACHINE_W + 'px'; page.style.height = MACHINE_H + 'px';
        const head = this.html('header', '', page);
        const title = this.html('div', 'mtitle', head, 'Anesthesia machine');
        this.html('span', '', title, 'stanpumpR · ' + this.describe());
        // Tile's upper-left window shows the screen without its title (Shafer,
        // 2026-12-09: "can it lose the header text?"); the alarms and the
        // clock stay, and the title is the window's own
        if (new URLSearchParams(location.search).get('tiled') === '1') title.hidden = true;
        this.alarmBox = this.html('div', 'malarms', head);
        // a new banner shows the alarms in force, not those of the one it replaced
        // (Devin's review of PR 1217: an extension rebuilt it empty)
        this.alarmsShown = null;
        this.alarmBox.setAttribute('role', 'status'); this.alarmBox.setAttribute('aria-live', 'polite');
        const clock = this.html('div', 'mclock mnum', head); this.html('span', '', clock, 'Time');
        this.clock = this.html('b', '', clock, '0:00:00');
        const main = this.html('main', '', page);
        const left = this.html('div', 'mcol', main), right = this.html('div', 'mcol', main);

        // Gases: inspired and expired, then MAC
        const gases = this.html('section', 'mcard mtop', left); this.html('h2', '', gases, 'Gases');
        const table = this.html('table', 'mgases mnum rows' + m.gases.length, gases);
        const hr = this.html('tr', '', table);
        for (const h of ['', 'Insp', 'Exp', '']) this.html('th', '', hr, h);
        this.gasCells = m.gases.map(g => {
            const tr = this.html('tr', '', table);
            this.chip(this.html('td', 'g', tr), g.gas, g.label);
            const cells = { insp: this.html('td', '', tr), exp: this.html('td', '', tr), decimals: g.gas === 'oxygen' || g.gas === 'nitrousOxide' ? 0 : 1 };
            this.html('td', 'u', tr, '%');
            return cells;
        });
        const mac = this.html('div', 'mmac', gases), mk = this.html('div', 'k', mac, 'MAC');
        this.macLabel = this.html('span', '', mk);
        this.macValue = this.html('div', 'v mnum', mac);

        // Fresh gas: a pair of Thorpe tubes for each flowmeter, the vaporizer, the total
        const fresh = this.html('section', 'mcard mfresh', left); this.html('h2', '', fresh, 'Fresh gas');
        const tubes = this.html('div', 'mtubes', fresh);
        this.tubes = m.flows.map(f => this.tubePair(tubes, f));
        this.dial = this.buildDial(tubes);
        const total = this.html('div', 'mtotal', fresh), ts = this.html('span', '', total, 'Total fresh gas');
        this.totalValue = this.html('b', 'mnum', ts); ts.append('L/min');

        // CO2: the capnogram
        const co2 = this.html('section', 'mcard mtop', right); this.html('h2', 'plain', co2, 'CO₂');
        const capno = this.html('div', 'mcapno', co2);
        this.buildCapnogram(capno);
        const big = this.html('div', 'mbig', capno);
        this.html('div', 'k', big, 'etCO₂'); this.etValue = this.html('div', 'v mnum', big); this.html('div', 'u', big, 'mmHg');
        const inco2 = this.html('div', 'minco2', big); this.html('span', '', inco2, 'inCO₂'); this.inValue = this.html('b', 'mnum', inco2);
        this.html('div', 'mnote', co2, 'Schematic: ' + MACHINE_CAPNO.rate + ' breaths per minute at the run’s I:E ratio, its height the simulated etCO₂.');

        // SpO2 and the ventilation
        const tiles = this.html('div', 'mtiles', right);
        const spo2 = this.html('section', 'mcard mtile spo2', tiles); this.html('h2', 'plain', spo2, 'SpO₂');
        const sb = this.html('div', 'body', spo2), sv = this.html('div', 'v mnum', sb);
        this.spo2Value = this.html('span', '', sv); this.html('small', '', sv, '%');
        // (a cooled patient's is the reading at 37 °C, as the trends say: run.paO2At37; Gemini's round-5 audit, S-02)
        const ss = this.html('div', 'sub', sb, 'PaO₂ '); this.paO2Value = this.html('b', '', ss); ss.append(' mmHg' + (this.run.paO2At37 ? ' (37 °C)' : ''));
        const vent = this.html('section', 'mcard mtile', tiles); this.html('h2', '', vent, 'Ventilation');
        const vb = this.html('div', 'body', vent), vv = this.html('div', 'v mnum', vb);
        this.ventValue = this.html('span', '', vv); this.html('small', '', vv, 'L/min');
        const vs = this.html('div', 'sub', vb, 'Set '); this.ventSet = this.html('b', '', vs);
        if (this.live()) this.arrows(vb, 'ventilation', null, 'the ventilation');
        if (m.ieRatio != null) { vs.append('  ·  I:E '); this.html('b', '', vs, '1:' + m.ieRatio); }

        // Fresh gas use
        const use = this.html('section', 'mcard muse', right); this.html('h2', '', use, 'Fresh gas use');
        const row = this.html('div', 'row', use), k = this.html('div', 'k', row, 'Gas loss');
        this.lossValue = this.html('b', 'mnum', k); k.append('L/min');
        this.status = this.html('div', 'mstatus', row);
        use.title = MACHINE_USE_TIP;
        this.parts = this.html('div', 'mparts', use);
        this.buildUse(use);

        this.html('footer', '', page, 'stanpumpR is an advisory simulator; it does not control drug delivery.');
        // The hypoxia stop, said on the screen itself (Richard Epstein,
        // 2026-12-09: in the panel beside it, the message was off screen)
        this.stopBox = this.html('div', 'mstopped', page);
        this.stopBox.setAttribute('role', 'alert');
        this.stopBox.hidden = true;
        this.stopText = null;
        // Where the controls are, until the first is used (Steven L. Shafer,
        // 2026-12-08: "I didn't see the arrows")
        if (this.live()) {
            this.hint = this.html('div', 'mhint', page, 'Change a setting with the ▲ ▼ beside each flowmeter, the vaporizer and the ventilation.');
            this.hint.hidden = !!this.changed;
        }
        this.built = true;
        this.fit();
    },

    // "isoflurane in air and oxygen": the agents and the carrier gases the run gives
    describe() {
        const m = this.m, any = v => Array.isArray(v) && v.some(x => x > 0);
        const agents = m.vaporizers.filter(v => any(v.setting)).map(v => MACHINE_NAMES[v.gas] || v.gas);
        const carriers = m.flows.filter(f => any(f.flow)).map(f => f.gas === 'nitrousOxide' ? 'nitrous oxide' : f.gas);
        const list = a => a.length < 2 ? a.join('') : a.slice(0, -1).join(', ') + ' and ' + a[a.length - 1];
        if (!agents.length && !carriers.length) return 'no fresh gas';
        return (agents.length ? list(agents) + (carriers.length ? ' in ' : '') : '') + list(carriers);
    },

    // The screen scaled as one piece to fill its element
    fit() {
        const root = this.$(); if (!root || !this.page) return;
        const w = root.clientWidth, h = root.clientHeight; if (!(w > 0 && h > 0)) return;
        const companion = document.body.classList.contains('companion');
        // The corner's buttons (not scaled): how far they reach in from the
        // right, and down from the top
        let corner = 0, below = 0;
        if (!companion) for (const id of ['newWindow', 'machineWindow', 'graphsWindow', 'tileWindows', 'paneView']) {
            const b = document.getElementById(id);
            if (!b || b.hidden || getComputedStyle(b).display === 'none') continue;
            const r = b.getBoundingClientRect();
            corner = Math.max(corner, w - r.left + 8); below = Math.max(below, r.bottom + 6);
        }
        let k = Math.min(w / MACHINE_W, h / MACHINE_H);
        // On a narrow window (a phone; GasEngineR step 13) the buttons would
        // take most of a header scaled that small and lie over the screen:
        // the screen is drawn below them instead
        let top = (h - MACHINE_H * k) / 2, under = false;
        if (corner > 0.4 * w && top < below) {
            under = true;
            k = Math.min(w / MACHINE_W, (h - below) / MACHINE_H);
            top = below;
            corner = 0;
        }
        // A screen that already lies below the buttons keeps its whole header
        // (Gemini's GasEngineR audit, G6-04: at 800 x 600 the title wrapped to
        // three lines beside an empty right half)
        if (top >= below) corner = 0;
        const x = (w - MACHINE_W * k) / 2;
        this.page.style.transform = `translate(${x}px, ${top}px) scale(${k})`;
        // The header keeps clear of the window's own buttons, which are not
        // scaled: Close at the left, and in the first window M and New window
        // at the right.
        const head = this.page.querySelector('header');
        // (the corner buttons measured, not a fixed 96 px: with Graphs beside
        // Anesthesia Machine and 3D they covered the clock; GasEngineR step 11)
        head.style.paddingLeft = Math.max(22, (under ? 0 : 56 - x) / k) + 'px';
        head.style.paddingRight = Math.max(22, (corner - x) / k) + 'px';
    },

    // ── dual Thorpe tubes, 0-1 and 0-10 L/min: at 1 L/min or less the low
    // tube reads the flow and the high tube is empty; above it the low tube's
    // bob is pinned at the top and the high tube reads the flow, as on the
    // older machines with two tubes (Shafer, 2026-12-02)
    tubePair(parent, f) {
        const W = 106, H = 222, top = 8, bot = 198, tw = 22, colour = MACHINE_COLOURS[f.gas];
        const div = this.html('div', 'mtube', parent);
        const s = this.svg('svg', { width: W, height: H, viewBox: `0 0 ${W} ${H}` }, div);
        const id = 'mglass-' + f.gas, defs = this.svg('defs', {}, s);
        const g = this.svg('linearGradient', { id, x1: 0, x2: 1, y1: 0, y2: 0 }, defs);
        [['0', 0.10], ['0.35', 0.03], ['1', 0.07]].forEach(([o, a]) => this.svg('stop', { offset: o, 'stop-color': '#ffffff', 'stop-opacity': a }, g));
        const specs = [{ x: 30, max: 1, ticks: [0, 0.2, 0.4, 0.6, 0.8, 1], fmt: v => v === 0 || v === 1 ? String(v) : String(v).replace(/^0/, '') },
                       { x: 80, max: 10, ticks: [0, 2, 4, 6, 8, 10], fmt: v => String(v) }];
        const parts = specs.map(t => {
            const y = v => bot - (bot - top) * v / t.max;
            for (let k = 0; k <= 10; k++) {
                const v = t.max * k / 10, major = k % 2 === 0;
                this.svg('line', { x1: t.x - (major ? 7 : 4), x2: t.x - 1, y1: y(v), y2: y(v), stroke: '#8a9cb0', 'stroke-opacity': major ? 0.7 : 0.35 }, s);
            }
            t.ticks.forEach(v => this.svg('text', { x: t.x - 10, y: y(v) + 4, 'text-anchor': 'end', 'font-size': 12, fill: '#8a9cb0' }, s, t.fmt(v)));
            this.svg('rect', { x: t.x, y: top - 2, width: tw, height: bot - top + 4, rx: 4, fill: '#0b151e', stroke: 'rgba(255,255,255,0.16)' }, s);
            const column = this.svg('rect', { x: t.x + 2, y: bot, width: tw - 4, height: 0, rx: 2, fill: colour, 'fill-opacity': 0.88 }, s);
            const bob = this.svg('rect', { x: t.x + 1, y: bot - 7, width: tw - 2, height: 7, rx: 3.5, fill: '#3a4a5a', stroke: '#0e1a24', 'stroke-width': 1 }, s);
            this.svg('rect', { x: t.x, y: top - 2, width: tw, height: bot - top + 4, rx: 4, fill: `url(#${id})` }, s);
            return { max: t.max, column, bob };
        });
        this.svg('text', { x: W / 2, y: H - 3, 'text-anchor': 'middle', 'font-size': 12.5, fill: '#8a9cb0' }, s, 'L/min');
        this.chip(div, f.gas, f.label);
        const value = this.html('div', 'val mnum', div);
        if (this.live()) this.arrows(div, 'flow', f.gas, f.label);
        return { f, parts, value, top, bot, colour, last: null };
    },
    drawTube(tube, flow) {
        if (tube.last === flow) return;
        tube.last = flow;
        tube.parts.forEach((p, i) => {
            const shown = i === 0 ? Math.min(flow, 1) : (flow > 1 ? flow : 0);
            const h = (tube.bot - tube.top) * Math.min(shown, p.max) / p.max;
            p.column.setAttribute('y', tube.bot - h); p.column.setAttribute('height', h);
            p.bob.setAttribute('y', Math.max(tube.top - 1, tube.bot - h - 7));
            p.bob.setAttribute('fill', h > 0 ? tube.colour : '#3a4a5a');
        });
        tube.value.textContent = machineFlow(flow, 2);
    },

    // ── the vaporizer: one dial, of the agent whose vaporizer is open at the
    // time shown (the one last open, or the run's first, while all are closed)
    buildDial(parent) {
        const d = this.html('div', 'mvap', parent);
        const s = this.svg('svg', { width: 112, height: 222, viewBox: '0 0 112 222' }, d);
        this.svg('text', { x: 56, y: 54, 'text-anchor': 'middle', 'font-size': 13, fill: '#8a9cb0' }, s, 'Vaporizer');
        const dial = { cx: 56, cy: 122, r: 34, a0: 135, a1: 405, gas: null, setting: null, ticks: [] };
        dial.arc = (from, to) => {
            const p = a => [dial.cx + dial.r * Math.cos(a * Math.PI / 180), dial.cy + dial.r * Math.sin(a * Math.PI / 180)];
            const [x0, y0] = p(from), [x1, y1] = p(to);
            return `M${x0},${y0} A${dial.r},${dial.r} 0 ${to - from > 180 ? 1 : 0} 1 ${x1},${y1}`;
        };
        this.svg('path', { d: dial.arc(dial.a0, dial.a1), fill: 'none', stroke: 'rgba(255,255,255,0.12)', 'stroke-width': 8, 'stroke-linecap': 'round' }, s);
        dial.fill = this.svg('path', { d: '', fill: 'none', 'stroke-width': 8, 'stroke-linecap': 'round' }, s);
        dial.knob = this.svg('circle', { r: 6, fill: '#e6edf5', stroke: '#0e1a24', 'stroke-width': 2 }, s);
        dial.scale = this.svg('g', {}, s);
        dial.chip = this.html('span', 'mchip', d);
        const v = this.html('div', 'val mnum', d); dial.value = this.html('span', '', v); this.html('small', '', v, '%');
        dial.box = d;
        if (!this.m.vaporizers.length) d.classList.add('none');
        if (this.live() && this.m.vaporizers.length) {
            this.arrows(d, 'vaporizer', null, 'the vaporizer');
            // The agent the arrows set, one vaporizer at a time as the
            // interlock on a real machine allows: a click on the agent's
            // label moves to the next agent (a row of the agents' own labels
            // did not fit the card)
            if (this.m.vaporizers.length > 1 && !this.volatile) {
                dial.chip.classList.add('pick');
                dial.chip.setAttribute('role', 'button');
                dial.chip.tabIndex = 0;
                dial.chip.title = 'Choose the agent. A case keeps the agent whose vaporizer is opened first.';
                const next = () => {
                    const vs = this.m.vaporizers, i = vs.findIndex(v => v.gas === dial.gas);
                    this.agent = vs[(i + 1) % vs.length].gas; this.draw(null, this.T);
                };
                dial.chip.addEventListener('click', next);
                // (stopped here: the window's own Space would also play or pause; Devin on PR 1207)
                dial.chip.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); e.stopPropagation(); next(); } });
            }
        }
        return dial;
    },
    drawDial(k) {
        const dial = this.dial, vs = this.m.vaporizers; if (!vs.length) return;
        let open = null;
        const setting = v => this.live() ? this.current('vaporizer', v.gas, k) : this.step(v.setting, k);
        for (const v of vs) { const s = setting(v); if (s > 0 && (!open || s > open.s)) open = { v, s }; }
        // A live run's dial shows the case's volatile, once chosen, else the
        // agent chosen on the chip, whatever is open
        if (this.live() && this.volatile) { const v = vs.find(x => x.gas === this.volatile); if (v) open = { v, s: setting(v) }; }
        else if (this.live() && this.agent) { const v = vs.find(x => x.gas === this.agent); if (v) open = { v, s: setting(v) }; }
        if (!open) {      // all closed: the one most lately open before the time shown, else the first the run opens
            let best = -1, pick = vs[0];
            for (const v of vs) { let j = k.i; while (j >= 0 && !(v.setting[j] > 0)) j--; if (j > best) { best = j; pick = v; } }
            if (best < 0) for (const v of vs) if (v.setting.some(x => x > 0)) { pick = v; break; }
            open = { v: pick, s: 0 };
        }
        const gas = open.v.gas, set = open.s;
        if (gas !== dial.gas) {
            dial.gas = gas; dial.setting = null;
            const max = dial.max = MACHINE_DIAL_MAX[gas] || 5, colour = MACHINE_COLOURS[gas] || '#8a9cb0';
            dial.fill.setAttribute('stroke', colour);
            dial.chip.textContent = open.v.label; dial.chip.style.background = colour;
            dial.scale.replaceChildren();
            const every = max > 10 ? 3 : max > 5 ? 2 : 1;
            for (let v = 0; v <= max; v += every) {
                const a = (dial.a0 + (dial.a1 - dial.a0) * v / max) * Math.PI / 180;
                this.svg('text', { x: dial.cx + (dial.r + 13) * Math.cos(a), y: dial.cy + (dial.r + 13) * Math.sin(a) + 4, 'text-anchor': 'middle', 'font-size': 12, fill: '#8a9cb0' }, dial.scale, String(v));
            }
        }
        if (set === dial.setting) return;
        dial.setting = set;
        const a = dial.a0 + (dial.a1 - dial.a0) * Math.min(set, dial.max) / dial.max;
        dial.fill.setAttribute('d', set > 0 ? dial.arc(dial.a0, a) : '');
        dial.knob.setAttribute('cx', dial.cx + dial.r * Math.cos(a * Math.PI / 180));
        dial.knob.setAttribute('cy', dial.cy + dial.r * Math.sin(a * Math.PI / 180));
        dial.value.textContent = set.toFixed(1);
    },

    // ── the capnogram ──
    // A sweep of 15 s of screen time from left to right, an erase gap ahead of
    // it: left of the gap this pass, right of it the last. The breath's shape
    // follows frames of a Primus video Shafer supplied (2026-12-02): after
    // the dead space's gas a rounded rise to a slowly rising plateau, then at
    // inspiration a near-vertical fall. Each instant is drawn at the end-tidal
    // carbon dioxide of the time then shown, so at a fast play speed the
    // breaths change height as the case moves on.
    buildCapnogram(parent) {
        const W = 452, H = 226, c = this.capno = { W, H, L: 34, R: 448, T: 10, B: 214, ymax: 50 };
        const s = c.svg = this.svg('svg', { width: W, height: H, viewBox: `0 0 ${W} ${H}` }, parent);
        c.grid = this.svg('g', {}, s);
        const style = { fill: '#b8c4d1', 'fill-opacity': 0.78, stroke: '#d6dee8', 'stroke-width': 1 };
        c.now = this.svg('path', style, s); c.last = this.svg('path', style, s);
        const ie = this.m.ieRatio > 0 ? this.m.ieRatio : 2, C = MACHINE_CAPNO;
        c.period = 60 / C.rate; c.insp = c.period / (1 + ie); c.exp = c.period - c.insp;
        const rise = u => 1 - 0.4 * Math.exp(-u / 0.2) - 0.6 * Math.exp(-u / 1.0);
        const fall = u => 0.85 * Math.exp(-u / 0.08) + 0.15 * Math.exp(-u / 0.25);
        const peak = rise(c.exp - C.dead);
        // one breath, as a share of the end-tidal value, c seconds into expiration
        c.shape = t => {
            const u = ((t + 0.8) % c.period + c.period) % c.period;
            if (u >= c.exp) return fall(u - c.exp);
            const tail = fall(c.insp + u);
            return u < C.dead ? tail : tail + (rise(u - C.dead) / peak - tail) * (1 - Math.exp(-(u - C.dead) / 0.02));
        };
        this.capnoScale(50);
    },
    capnoScale(ymax) {
        const c = this.capno; c.ymax = ymax; c.grid.replaceChildren();
        const y = v => c.B - (c.B - c.T) * v / ymax;
        for (let v = 0; v <= ymax - 10; v += ymax > 60 ? 40 : 20) {
            this.svg('line', { x1: c.L, x2: c.R, y1: y(v), y2: y(v), stroke: 'rgba(255,255,255,0.08)' }, c.grid);
            this.svg('text', { x: c.L - 8, y: y(v) + 4, 'text-anchor': 'end', 'font-size': 12.5, fill: '#8a9cb0' }, c.grid, String(v));
        }
    },
    resetSweep() {
        const n = Math.round(MACHINE_CAPNO.span / MACHINE_CAPNO.step);
        this.bins = new Float32Array(n).fill(NaN); this.binsLast = new Float32Array(n).fill(NaN);
        this.sweepT = 0; this.lastTs = null; this.lastBin = -1; this.pass = 0;
    },
    // Screen time moves on only while the run plays; each bin the sweep has
    // crossed since the last frame takes the breath's shape at its own
    // instant times the end-tidal value now shown.
    advance(dt) {
        const C = MACHINE_CAPNO, n = this.bins.length;
        const from = this.sweepT, to = from + dt;
        for (let b = Math.floor(from / C.step) + (this.lastBin < 0 ? 0 : 1); b <= Math.floor(to / C.step); b++) {
            const pass = Math.floor(b / n), j = b - pass * n;
            if (pass !== this.pass) { this.pass = pass; const swap = this.binsLast; this.binsLast = this.bins; this.bins = swap; this.bins.fill(NaN); }
            this.bins[j] = this.breathing ? this.etNow * this.capno.shape(b * C.step) : 0;
            this.lastBin = b;
        }
        this.sweepT = to;
    },
    drawCapnogram() {
        const c = this.capno, C = MACHINE_CAPNO, n = this.bins.length;
        const x = j => c.L + (c.R - c.L) * j / n, y = v => c.B - (c.B - c.T) * Math.min(v, c.ymax) / c.ymax;
        const area = (bins, a, b) => {
            let d = '', first = -1, last = -1;
            for (let j = a; j < b; j++) {
                if (bins[j] !== bins[j]) continue;      // not yet drawn
                if (first < 0) first = j;
                last = j; d += (d ? ' L' : 'M') + x(j).toFixed(1) + ',' + y(bins[j]).toFixed(1);
            }
            return first < 0 ? '' : d + ` L${x(last).toFixed(1)},${c.B} L${x(first).toFixed(1)},${c.B} Z`;
        };
        const sweep = this.lastBin < 0 ? 0 : this.lastBin - this.pass * n + 1;
        c.now.setAttribute('d', area(this.bins, 0, sweep));
        c.last.setAttribute('d', area(this.binsLast, Math.min(n, sweep + Math.round(C.gap / C.step)), n));
    },

    // ── fresh gas use: a log scale from 0.1 to 16 L/min; too little below
    // the gas loss, efficient up to 1 L/min above it, too much beyond
    buildUse(parent) {
        const u = this.use = { L: 14, R: 600, Y: 24, h: 20 };
        const s = this.svg('svg', { width: 614, height: 72, viewBox: '0 0 614 72' }, parent);
        u.x = v => u.L + (u.R - u.L) * Math.log(Math.min(Math.max(v, MACHINE_USE.lo), MACHINE_USE.hi) / MACHINE_USE.lo) / Math.log(MACHINE_USE.hi / MACHINE_USE.lo);
        this.svg('rect', { x: u.L, y: u.Y, width: u.R - u.L, height: u.h, rx: 8, fill: 'rgba(255,255,255,0.06)' }, s);
        u.little = this.svg('rect', { x: u.L, y: u.Y, width: 0, height: u.h, rx: 8, fill: '#f8857a', 'fill-opacity': 0.35 }, s);
        u.efficient = this.svg('rect', { x: u.L, y: u.Y, width: 0, height: u.h, fill: 'rgba(255,255,255,0.22)' }, s);
        u.labels = ['too little', 'efficient', 'too much'].map(t => this.svg('text', { y: u.Y - 8, 'text-anchor': 'middle', 'font-size': 14.5, fill: '#8a9cb0' }, s, t));
        [0.25, 0.5, 1, 2, 4, 8, 16].forEach(v => {
            this.svg('line', { x1: u.x(v), x2: u.x(v), y1: u.Y + u.h + 2, y2: u.Y + u.h + 7, stroke: '#5d6f82' }, s);
            this.svg('text', { x: u.x(v), y: u.Y + u.h + 21, 'text-anchor': 'middle', 'font-size': 14.5, fill: '#8a9cb0' }, s, String(v));
        });
        u.needle = this.svg('g', {}, s);
        this.svg('path', { d: `M0,${u.Y - 3} L-6,${u.Y - 13} L6,${u.Y - 13} Z`, fill: '#e6edf5' }, u.needle);
        this.svg('line', { x1: 0, x2: 0, y1: u.Y - 3, y2: u.Y + u.h + 3, stroke: '#e6edf5', 'stroke-width': 2.5 }, u.needle);
    },
    drawUse(loss, total, surplus) {
        const u = this.use, a = u.x(loss), b = u.x(loss + surplus);
        u.little.setAttribute('width', Math.max(0, a - u.L));
        u.efficient.setAttribute('x', a); u.efficient.setAttribute('width', Math.max(0, b - a));
        // a label is shown only where its part of the bar has room for it
        // and clear of the needle: in the part the needle stands in, on the wider side of it
        const nx = u.x(total);
        [[u.L, a, 62], [a, b, 62], [b, u.R, 66]].forEach(([from, to, need], i) => {
            if (nx > from - 10 && nx < to + 10) {
                if (nx - from >= to - nx) to = Math.min(to, nx - 10); else from = Math.max(from, nx + 10);
            }
            u.labels[i].setAttribute('x', (from + to) / 2);
            u.labels[i].style.display = to - from >= need ? '' : 'none';
        });
        u.needle.setAttribute('transform', `translate(${nx},0)`);
    },

    clockText(T) {
        // rounded as the time bar's own clock is (hms(), player.js), so the two read alike
        const sec = Math.max(0, Math.round(T)), h = Math.floor(sec / 3600), mm = Math.floor(sec / 60) % 60, ss = sec % 60;
        return `${h}:${String(mm).padStart(2, '0')}:${String(ss).padStart(2, '0')}`;
    },

    // ── the screen at T seconds ──
    draw(state, T) {
        this.T = T;
        if (!this.shown || !this.m) return;
        if (!this.built) this.build();
        const m = this.m, k = this.index(T), num = (v, d) => (v == null || v !== v) ? '–' : v.toFixed(d);
        this.clock.textContent = this.clockText(T);
        m.gases.forEach((g, i) => {
            const c = this.gasCells[i];
            // (a reading the run lacks is '–', not 0; Gemini's GasEngineR audit, G1-04)
            const pos = v => v == null || v !== v ? null : Math.max(0, v);
            c.insp.textContent = num(pos(this.at(g.inspired, k)), c.decimals);
            c.exp.textContent = num(pos(this.at(g.expired, k)), c.decimals);
        });
        this.macLabel.textContent = `Age ${machineAge(m.age)}  Temp ${+this.step(m.temperature, k).toFixed(1)}`;
        // two decimals, so that it moves with the expired agent (Epstein, 2026-12-09)
        this.macValue.textContent = num(this.at(m.mac, k), 2);
        // fresh gas, as set
        this.tubes.forEach(t => this.drawTube(t, this.live() ? this.current('flow', t.f.gas, k) : this.step(t.f.flow, k)));
        this.drawDial(k);
        // with the flows asked for and not yet run (Gemini's GasEngineR audit, G1-04)
        let total = this.step(m.freshGas, k);
        if (this.live()) for (const f of m.flows) total += this.current('flow', f.gas, k) - this.step(f.flow, k);
        this.totalValue.textContent = machineFlow(total, 2);
        // carbon dioxide; no breath, no end-tidal value
        const vent = this.at(m.ventilation, k), et = this.at(m.etCO2, k);
        this.breathing = vent > 0; this.etNow = et;
        this.etValue.textContent = this.breathing ? num(et, 0) : '–';
        this.inValue.textContent = num(this.at(m.inCO2, k), 0);
        const need = et > 75 ? 120 : et > 45 ? 80 : 50;
        // (and the trace on the new scale: paused, nothing else redraws it, and it
        // stood at the old scale's heights under the new grid; Gemini's round-5 audit, V-08)
        if (need !== this.capno.ymax) { this.capnoScale(need); if (this.lastBin >= 0) this.drawCapnogram(); }
        this.spo2Value.textContent = m.spo2 ? num(this.at(m.spo2, k), 0) : '–';
        this.paO2Value.textContent = m.paO2 ? num(this.at(m.paO2, k), 0) : '–';
        this.ventValue.textContent = machineFlow(vent, 1);
        this.ventSet.textContent = `${+machineFlow(this.live() ? this.current('ventilation', null, k) : this.step(m.ventilationSet, k), 2)} L/min${this.step(m.compensated, k) ? ' (FGC)' : ''}`;
        // fresh gas use
        // (from the readings shown, not the sample before them: CodeRabbit on PR 1188)
        // (summed here from its parts, so that a run saved when the total still
        // held the carbon dioxide reads as the screen now counts it: Devin's
        // review of PR 1189)
        const loss = m.loss.reduce((s, l) => s + (l.gas === 'carbonDioxide' ? 0 : this.at(l.flow, k)), 0);
        // The status by the loss the bar draws, which is never below 0: while
        // nitrous oxide is given back at low flow the pill said "Too much" with
        // the needle in the efficient part (Gemini's round-5 audit, V-07).
        const drawn = Math.max(loss, 0);
        // the oxygen the fresh gas brings, oxygen and the air's 20.9%,
        // against the oxygen taken up: below it the patient's oxygen runs
        // down whatever the total (Richard Epstein, 2026-12-09: on nitrous
        // oxide alone the pill said "Too much")
        const flowOf = gas => this.m.flows.some(f => f.gas === gas) ? (this.live() ? this.current('flow', gas, k) : this.step(this.m.flows.find(f => f.gas === gas).flow, k)) : 0;
        const o2Loss = m.loss.find(l => l.gas === 'oxygen');
        const o2Short = o2Loss && flowOf('oxygen') + 0.209 * flowOf('air') < this.at(o2Loss.flow, k) - 1e-9;
        const status = o2Short ? -2 : total > drawn + m.surplus ? 1 : total < drawn ? -1 : 0;
        this.lossValue.textContent = machineFlow(loss, 2);
        this.status.textContent = status === -2 ? 'Too little O₂' : status > 0 ? 'Too much' : status < 0 ? 'Too little' : 'Efficient';
        this.status.title = MACHINE_STATUS_TIPS[status];
        this.status.classList.toggle('little', status < 0);
        const parts = [];
        let absorbed = '';
        for (const l of m.loss) {
            const v = this.at(l.flow, k);
            if (l.gas === 'oxygen') parts.push('O₂ taken up ' + machineFlow(v, 2));
            // shown, and not part of the loss: the patient exhaled it into the circle
            else if (l.gas === 'carbonDioxide') absorbed = `CO₂ absorbed ${machineFlow(v, 2)}, not counted`;
            else if (Math.abs(v) >= 0.005) parts.push(`${MACHINE_NAMES[l.gas] || l.gas} ${v < 0 ? 'given back' : 'taken up'} ${Math.abs(v).toFixed(2)}`);
        }
        this.parts.textContent = parts.join(' · ') + (absorbed ? ` (${absorbed})` : '');
        this.drawUse(drawn, total, m.surplus);
        // the alarms the readings shown raise, and those readings in the alarm's colour
        const oxygen = m.gases.findIndex(g => g.gas === 'oxygen');
        this.drawAlarms(machineAlarms({
            vent, spo2: m.spo2 ? this.at(m.spo2, k) : null,
            fio2: oxygen >= 0 ? this.at(m.gases[oxygen].inspired, k) : null,
            et: this.breathing ? et : null, inco2: this.at(m.inCO2, k), mac: this.at(m.mac, k)
        }), oxygen);
        // Past the hypoxia stop: the screen says so, and the capnogram is
        // cleared and stays still (Richard Epstein, 2026-12-09)
        const stop = this.stoppedAt(T);
        if (stop != null) {
            const text = `The simulation stopped at ${this.clockText(stop)}: unsustainable hypoxia (SpO₂ ${MACHINE_HYPOXIA_STOP}%). ` +
                'Move the time bar back and change a setting to rescue the patient, or start a new case.';
            if (text !== this.stopText) { this.stopText = text; this.stopBox.textContent = text; }
            if (this.stopBox.hidden) { this.stopBox.hidden = false; this.resetSweep(); this.drawCapnogram(); }
            this.breathing = false;
            return;
        }
        if (!this.stopBox.hidden) this.stopBox.hidden = true;
        if (this.lastBin < 0) { this.advance(0); this.drawCapnogram(); }
    },

    drawAlarms(alarms, oxygen) {
        const shown = alarms.map(a => a.key).join(' ');
        if (shown !== this.alarmsShown) {
            this.alarmsShown = shown;
            this.alarmBox.replaceChildren();
            for (const a of alarms) this.html('span', 'a ' + a.level, this.alarmBox, a.text);
        }
        const on = key => alarms.find(a => a.key === key);
        const mark = (el, a) => { if (!el) return; el.classList.toggle('alarm-high', !!a && a.level === 'high'); el.classList.toggle('alarm-medium', !!a && a.level !== 'high'); };
        mark(this.spo2Value, on('spo2'));
        mark(this.etValue, on('etco2High') || on('etco2Low'));
        mark(this.inValue, on('inco2'));
        mark(this.macValue, on('mac'));
        mark(this.ventValue, on('apnea'));
        mark(oxygen >= 0 ? this.gasCells[oxygen].insp : null, on('fio2'));
    },

    // Every animation frame: the sweep, in screen time, while the run plays
    frame(ts, playing) {
        if (!this.shown || !this.built) { this.lastTs = null; return; }
        if (!playing || this.stoppedAt(this.T) != null) { this.lastTs = null; return; }
        const dt = this.lastTs == null ? 0 : Math.min(0.25, Math.max(0, (ts - this.lastTs) / 1000));
        this.lastTs = ts;
        if (dt > 0) { this.advance(dt); this.drawCapnogram(); }
    }
};

if (typeof window !== 'undefined') { window.Machine = Machine; window.machineAlarms = machineAlarms; }
// The Visualizer's registry of further views (the synced-windows hook)
if (typeof Views !== 'undefined' && Views.register) {
    Machine.init();
    Views.register('machine', {
        element: 'machine', label: 'Machine',
        canShow: run => Machine.canShow(run),
        setRun: (run, extended) => Machine.setRun(run, extended),
        show: () => Machine.show(), hide: () => Machine.hide(), resize: () => Machine.resize(),
        draw: (state, T) => Machine.draw(state, T),
        frame: (ts, playing) => Machine.frame(ts, playing)
    });
}
