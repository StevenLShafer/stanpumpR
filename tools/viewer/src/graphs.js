// ── the graphs: every quantity of a gas run against time, in a window of its own ──
// Steven L. Shafer, 2026-12-07, GasEngineR step 8, after Richard Epstein's
// review ("the graphs are more informative"): the graphs are given their own
// window, which plays in step with the others and is opened and closed at
// whim, so neither the machine screen nor the 2D and 3D views give up room
// to them. It serves stanpumpR's Visualizer and GasEngineR alike. Each graph
// is the run as far as it goes, with a cursor at the time shown and the
// values there beside its title; in a live run the part past the time shown,
// which the engine has already worked out ahead, is drawn fainter. Nothing is
// computed here: every series is the run's own, drawn by trends.js.
const GRAPHS_MIN_W = 300, GRAPHS_MIN_H = 120, GRAPHS_GAP = 10, GRAPHS_EDGE = 14, GRAPHS_TOP = 84;

const Graphs = {
    run: null, shown: false, T: 0, trends: null,
    $: () => document.getElementById('graphs'),

    // The graphs a run can draw: only the series it carries
    panels(r) {
        if (!r || r.kind !== 'gas' || !Array.isArray(r.t) || r.t.length < 2) return [];
        const n = r.t.length, C = TRENDS_COLOURS, out = [], m = r.machine || {};
        const U = Units.of(r);   // the pressures as the page shows them (units.js)
        const ok = v => Array.isArray(v) && v.length === n && v.every(Number.isFinite);
        const top = (...vs) => { let x = 0; for (const v of vs) for (const y of v) if (y > x) x = y; return niceTop(x > 0 ? x : 1); };
        // (escaped: the title is drawn as SVG markup, and a run file is
        // untrusted; Devin's review of PR 1217)
        const name = escapeHtml(typeof r.drug === 'string' && r.drug ? (r.drug === 'nitrousOxide' ? 'Nitrous oxide' : r.drug[0].toUpperCase() + r.drug.slice(1)) : 'Agent');
        // the agent: inspired, end-tidal and brain (the machine's end-tidal is
        // the plot's, diluted by the alveolar dead space; without the machine
        // part, the alveolar tension)
        const g = Array.isArray(m.gases) ? m.gases.find(x => x && x.gas === r.drug) : null;
        const agent = [];
        if (g && ok(g.inspired)) agent.push({ label: 'Insp', v: g.inspired, colour: C.inspired });
        else if (r.p && ok(r.p.circuit) && r.p.circuit.some(x => x > 0)) agent.push({ label: 'Insp', v: r.p.circuit, colour: C.inspired });
        if (g && ok(g.expired)) agent.push({ label: 'Exp', v: g.expired, colour: C.endTidal });
        else if (r.p && ok(r.p.lungs)) agent.push({ label: 'Alveolar', v: r.p.lungs, colour: C.endTidal });
        // the brain's own partial pressure; while the cardiac output splits the
        // vessel-rich group, the group drawn is not the brain (gasEffectSite())
        if (ok(r.brain)) agent.push({ label: 'Brain', v: r.brain, colour: C.brain });
        else if (r.p && ok(r.p.vrg)) agent.push({ label: gasEffectSite(r) ? 'Brain' : 'Vessel-rich', v: r.p.vrg, colour: C.brain });
        if (agent.length) out.push({ key: 'agent', title: name, unit: '%', decimals: 2, lo: 0, hi: top(...agent.map(x => x.v)), series: agent });
        if (ok(m.mac)) out.push({ key: 'mac', title: 'MAC', unit: '', decimals: 2, lo: 0, hi: Math.max(1, top(m.mac)),
                                  series: [{ label: '', v: m.mac, colour: C.single }] });
        const sat = ok(m.spo2) ? m.spo2 : ok(r.saturation) ? r.saturation : null;
        if (sat) {
            let least = 100; for (const x of sat) if (x < least) least = x;
            out.push({ key: 'spo2', title: 'SpO₂', unit: '%', decimals: 0, lo: Math.max(0, Math.min(80, 10 * Math.floor(least / 10))),
                       hi: 100, band: [95, 100], series: [{ label: '', v: sat, colour: C.arterial }] });   // the main plot's band
        }
        if (ok(r.alveolarO2) && ok(r.paO2)) {
            const s = [{ label: 'Alveolar', v: r.alveolarO2, colour: C.alveolar }, { label: r.paO2At37 ? 'Arterial at 37 °C' : 'Arterial', v: r.paO2, colour: C.arterial }];
            for (const x of s) x.v = U.ps(x.v);
            out.push({ key: 'oxygen', title: 'Oxygen', unit: U.pressure, decimals: U.pressureDigits,
                       lo: 0, hi: U.p(top(r.alveolarO2, r.paO2)), series: s });
        }
        const et = ok(m.etCO2) ? m.etCO2 : ok(r.etCO2) ? r.etCO2 : null;
        if (et) {
            const s = [{ label: 'End-tidal', v: et, colour: C.endTidal }];
            if (ok(r.paCO2)) s.push({ label: 'Arterial', v: r.paCO2, colour: C.arterial });
            const highest = Math.max(60, top(...s.map(x => x.v)));
            for (const x of s) x.v = U.ps(x.v);
            out.push({ key: 'co2', title: 'CO₂', unit: U.pressure, decimals: U.pressureDigits,
                       lo: 0, band: [U.p(35), U.p(50)],      // GAS_CO2_BAND
                       hi: U.p(highest), series: s });
        }
        const vent = ok(m.ventilation) ? m.ventilation : ok(r.ventilation) ? r.ventilation : null;
        if (vent) {
            const s = [{ label: 'Delivered', v: vent, colour: C.alveolar }];
            if (ok(m.ventilationSet)) s.push({ label: 'Set', v: m.ventilationSet, colour: C.single });
            out.push({ key: 'vent', title: 'Ventilation', unit: 'L/min', decimals: 1, lo: 0, hi: top(...s.map(x => x.v)), series: s });
        }
        if (ok(r.pH)) {
            let lo = 7.2, hi = 7.6; for (const x of r.pH) { lo = Math.min(lo, Math.floor(10 * x) / 10); hi = Math.max(hi, Math.ceil(10 * x) / 10); }
            out.push({ key: 'ph', title: 'Arterial pH', unit: '', decimals: 2, lo, hi, band: [7.35, 7.45],
                       series: [{ label: '', v: r.pH, colour: C.single }] });
        }
        return out;
    },
    canShow(r) { return this.panels(r).length > 0; },

    setRun(r, extended) {
        this.run = r;
        const ps = this.panels(r);
        // A live run's scales only widen as it is extended, so a graph does
        // not jump between two scales each time the minutes ahead are
        // replaced (Richard Epstein, 2026-12-09: the graphs oscillated while
        // playing); a new run starts its scales afresh
        if (extended && r && r.live && this.trends) {
            const was = {};
            for (const p of this.trends.panels) was[p.key] = p;
            for (const p of ps) {
                const q = was[p.key];
                if (q) { p.lo = Math.min(p.lo, q.lo); p.hi = Math.max(p.hi, q.hi); }
            }
        }
        this.trends = null;
        if (ps.length) { const t = Object.create(Trends); t.run = r; t.cache = {}; t.panels = ps; this.trends = t; }
        if (this.shown) this.draw(null, this.T);
    },
    show() { this.shown = true; document.body.classList.add('graphs-view'); const el = this.$(); if (el) el.classList.add('on'); this.draw(null, this.T); },
    hide() { this.shown = false; document.body.classList.remove('graphs-view'); const el = this.$(); if (el) { el.classList.remove('on'); el.innerHTML = ''; } },
    resize() { if (this.shown) this.draw(null, this.T); },

    // The window above the controls, in two columns where it is wide enough
    draw(state, T) {
        this.T = T;
        const el = this.$();
        if (!this.shown || !el) return;
        if (!this.trends) { el.innerHTML = '<p class="gnone">This run has no graphs.</p>'; return; }
        const W = el.clientWidth, H = el.clientHeight;
        if (!(W > 0 && H > 0)) return;
        const ps = this.trends.panels, n = ps.length;
        const cols = W - 2 * GRAPHS_EDGE >= 2 * GRAPHS_MIN_W + GRAPHS_GAP && n > 1 ? 2 : 1;
        const rows = Math.ceil(n / cols);
        const top = GRAPHS_TOP, w = (W - 2 * GRAPHS_EDGE - GRAPHS_GAP * (cols - 1)) / cols;
        const h = Math.max(GRAPHS_MIN_H, (H - top - GRAPHS_EDGE - GRAPHS_GAP * (rows - 1)) / rows);
        const live = !!(this.run && this.run.live), out = [];
        ps.forEach((p, i) => {
            const x = Math.round(GRAPHS_EDGE + (i % cols) * (w + GRAPHS_GAP)), y = Math.round(top + Math.floor(i / cols) * (h + GRAPHS_GAP));
            const pw = Math.round(w), ph = Math.round(h);
            out.push(this.trends.panel(p, x, y, pw, ph, T));
            if (live) {
                const st = this.trends.still(p, x, y, pw, ph, T), cx = st.X(T), t = this.run.t;
                const r = Math.min(st.px.r, st.X(t[t.length - 1]));
                if (r > cx + 1) out.push(`<rect class="ahead" x="${(cx + 1).toFixed(1)}" y="${st.px.t}" width="${(r - cx - 1).toFixed(1)}" height="${st.px.b - st.px.t}" fill="#0e1a24" fill-opacity="0.55"/>`);
            }
        });
        // rows - 1 gaps, as h is reckoned: one gap too many made the picture 10 px
        // taller than the window, and where a scroll bar takes room (Windows) it
        // came and went on alternate frames while a run played, every graph
        // drawn at two heights (Charles Minto and Devin, 2026-12-12)
        const tall = Math.max(H, Math.ceil(top + rows * h + Math.max(0, rows - 1) * GRAPHS_GAP + GRAPHS_EDGE));
        // (Richard Epstein, 2026-12-09, did not understand "the case so far,
        // and fainter, what the engine has worked out ahead")
        // The title and the spans (setGraphSpan(), trends.js) are made once and
        // kept, so a button keeps its focus and its press while the run plays
        // (Devin on PR 1264); only the graphs are drawn again
        let head = el.querySelector('.ghead'), plot = el.querySelector('.gplot');
        if (!head || !plot) {
            el.innerHTML = `<div class="ghead"><div class="gtitle">Graphs <span></span></div><div class="gspans">Time shown ` +
                [...GRAPH_SPANS, 0].map(m => `<button type="button" data-span="${m || 'whole'}">${m ? m + ' min' : 'Whole run'}</button>`).join('') +
                `</div></div><div class="gplot"></div>`;
            head = el.querySelector('.ghead'); plot = el.querySelector('.gplot');
        }
        const span = graphSpan(this.run) / 60;
        for (const b of head.querySelectorAll('button[data-span]')) b.classList.toggle('on', Number(b.getAttribute('data-span')) === span || (span === 0 && b.getAttribute('data-span') === 'whole'));
        head.querySelector('.gtitle span').textContent = live ? 'left of the cursor, the case so far; to its right, shaded, the next few minutes if nothing is changed' : 'the whole run';
        plot.innerHTML = `<svg width="${W}" height="${tall}" viewBox="0 0 ${W} ${tall}" xmlns="http://www.w3.org/2000/svg">${out.join('')}</svg>`;
    },

    // The button and the g key open the graphs in a window of their own, as
    // m does the machine screen (Companions.open, companions.js)
    init() {
        const b = document.getElementById('graphsWindow');
        if (b) b.addEventListener('click', () => this.open());
        window.addEventListener('keydown', e => {
            if (e.ctrlKey || e.metaKey || e.altKey || (e.key !== 'g' && e.key !== 'G')) return;
            if (typeof Video !== 'undefined' && Video.shown()) return;      // the video card holds the keys
            const t = e.target;
            if (t && (t.tagName === 'INPUT' || t.tagName === 'TEXTAREA' || t.isContentEditable)) return;
            this.open();
        });
    },
    open() {
        if (typeof Companions === 'undefined' || Companions.role === 'companion' || !Player.run || !this.canShow(Player.run)) return;
        Companions.open('graphs');
    },
    // The button only for a run that has graphs, beside the machine button
    button(r) {
        const b = document.getElementById('graphsWindow');
        if (!b) return;
        b.hidden = !this.canShow(r);
        if (typeof Companions !== 'undefined') Companions.showTile(r);
        placeWindowButtons();
    }
};

// The corner's buttons in a row from the right: New window, the machine
// screen where shown, then Graphs where shown, then Tile in GasEngineR. Their widths change with the
// window (the machine button's short name), so they are placed in turn.
function placeWindowButtons() {
    const order = ['newWindow', 'machineWindow', 'graphsWindow', 'tileWindows', 'paneView'];
    let right = 12;
    for (const id of order) {
        const b = document.getElementById(id);
        if (!b || b.hidden || getComputedStyle(b).display === 'none') continue;
        b.style.right = right + 'px';
        right += b.getBoundingClientRect().width + 8;
    }
    if (typeof fitPhysioLine === 'function') fitPhysioLine();
    // the machine screen's header keeps clear of them
    if (typeof Machine !== 'undefined') Machine.resize();
}
window.addEventListener('resize', () => placeWindowButtons());

if (typeof window !== 'undefined') window.Graphs = Graphs;
if (typeof Views !== 'undefined' && Views.register) {
    Graphs.init();
    Views.register('graphs', {
        element: 'graphs', label: 'Graphs',
        canShow: run => Graphs.canShow(run),
        setRun: (run, extended) => { Graphs.setRun(run, extended); Graphs.button(run); },
        show: () => Graphs.show(), hide: () => Graphs.hide(), resize: () => Graphs.resize(),
        draw: (state, T) => Graphs.draw(state, T)
    });
}
