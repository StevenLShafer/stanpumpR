// ── the trends: time against value, between the 2D view's cards ─────────
// Steven L. Shafer, 2026-11-30: the Cartesian graphs of oxygen and carbon
// dioxide "should appear where the yellow space is", the room the 2D view of
// a gas run leaves between the readout card at the bottom left and the
// amounts card at the bottom right. Each graph is the whole run, with a
// cursor at the time shown and the values there beside its title. As many as
// fit at TRENDS_MIN_PANEL_W each, in the order oxygen, carbon dioxide,
// saturation, pH; none where the room is too small. Nothing is computed
// here: every series is the run's own.
const TRENDS_MIN_PANEL_W = 240, TRENDS_MIN_H = 110;
const TRENDS_POINTS = 300;          // a curve is drawn through at most this many samples
const TRENDS_COLOURS = { inspired: '#ffd166', endTidal: '#d8cdf4', brain: '#8db8ff', alveolar: '#7fe3a6',
                         arterial: '#e0566b', single: '#e6edf5' };

const Trends = {
    run: null, panels: [], on: false, cache: {},
    $: () => document.getElementById('trends'),

    // The graphs a run can draw: only the series it carries.
    setRun(r) {
        this.run = r; this.cache = {}; this.panels = [];
        if (!r || r.kind !== 'gas') return;
        const C = TRENDS_COLOURS, has = k => Array.isArray(r[k]) && r[k].length === r.t.length;
        // the least and most of a series by a loop: Math.min(...v) passes every
        // sample as an argument, and a run of 150,000 overflowed the stack
        // (Antigravity's round-6 audit, V-08)
        const least = v => { let m = Infinity; for (const x of v) if (x < m) m = x; return m; };
        const most = v => { let m = -Infinity; for (const x of v) if (x > m) m = x; return m; };
        const top = (...vs) => { let m = 0; for (const v of vs) for (const x of v) if (x > m) m = x; return niceTop(m > 0 ? m : 1); };
        if (has('alveolarO2') && has('paO2')) {
            const s = [{ label: 'Alveolar', v: r.alveolarO2, colour: C.alveolar }, { label: r.paO2At37 ? 'Arterial at 37 °C' : 'Arterial', v: r.paO2, colour: C.arterial }];
            // (a cooled patient's arterial tension as a blood gas machine
            // reads it, at 37 °C, lies above the alveolar tension in the
            // patient, so the line says which it is)
            this.panels.push({ key: 'oxygen', title: 'Oxygen', unit: 'mmHg', decimals: 0, series: s, lo: 0,
                               hi: top(r.alveolarO2, r.paO2) });
        }
        if (has('etCO2') && has('paCO2')) {
            const s = [{ label: 'End-tidal', v: r.etCO2, colour: C.endTidal }, { label: 'Arterial', v: r.paCO2, colour: C.arterial }];
            this.panels.push({ key: 'co2', title: 'Carbon dioxide', unit: 'mmHg', decimals: 0, series: s, lo: 0,
                               hi: Math.max(60, top(r.etCO2, r.paCO2)), band: [35, 50] });   // GAS_CO2_BAND (Shafer, 2026-11-30: "Co2 is good for you"; 2026-12-02: "35-50")
        }
        if (has('saturation')) {
            const lo = Math.min(80, 10 * Math.floor(least(r.saturation) / 10));
            this.panels.push({ key: 'sao2', title: 'SaO₂', unit: '%', decimals: 0, lo: Math.max(0, lo), hi: 100, band: [95, 100],   // the main plot's saturation band
                               series: [{ label: '', v: r.saturation, colour: C.arterial }] });
        }
        if (has('pH')) {
            const lo = Math.min(7.2, Math.floor(10 * least(r.pH)) / 10), hi = Math.max(7.6, Math.ceil(10 * most(r.pH)) / 10);
            this.panels.push({ key: 'ph', title: 'Arterial pH', unit: '', decimals: 2, lo, hi, band: [7.35, 7.45],
                               series: [{ label: '', v: r.pH, colour: C.single }] });
        }
    },

    // Whether the graphs are shown: the 2D view of a run that carries them
    place(view) {
        this.on = view === '2d' && this.panels.length > 0;
        document.body.classList.toggle('trends', this.on);
        if (!this.on) { const el = this.$(); if (el) el.innerHTML = ''; }
    },

    // The value of series v at time T, between its samples
    at(v, T) {
        const t = this.run.t, i = Player.index(T);
        const a = Math.min(1, Math.max(0, (T - t[i]) / (t[i + 1] - t[i])));
        return v[i] + (v[i + 1] - v[i]) * a;
    },

    // One graph's fixed part: frame, band, ticks and curves
    still(p, x, y, w, h) {
        const key = `${p.key}:${x}:${y}:${w}:${h}`;
        if (this.cache[key]) return this.cache[key];
        const t = this.run.t, t0 = t[0], t1 = t[t.length - 1];
        const px = { l: x + 40, r: x + w - 10, t: y + 24, b: y + h - 18 };
        const X = T => px.l + (px.r - px.l) * (T - t0) / (t1 - t0);
        const Y = v => px.b - (px.b - px.t) * (Math.min(p.hi, Math.max(p.lo, v)) - p.lo) / (p.hi - p.lo);
        const out = [];
        const ink2 = '#8a9cb0', line = 'rgba(255,255,255,0.13)';
        const text = (tx, ty, s, anchor, fill, size, weight) =>
            `<text x="${tx.toFixed(1)}" y="${ty.toFixed(1)}" text-anchor="${anchor}" fill="${fill}" font-size="${size}" font-weight="${weight || 400}" font-family="system-ui, Segoe UI, sans-serif">${s}</text>`;
        if (p.band) out.push(`<rect x="${px.l}" y="${Y(p.band[1]).toFixed(1)}" width="${px.r - px.l}" height="${(Y(p.band[0]) - Y(p.band[1])).toFixed(1)}" fill="rgba(255,255,255,0.07)"/>`);
        out.push(`<rect x="${px.l}" y="${px.t}" width="${px.r - px.l}" height="${px.b - px.t}" fill="none" stroke="${line}"/>`);
        for (const v of [p.lo, (p.lo + p.hi) / 2, p.hi]) {
            const d = p.decimals > 0 || !Number.isInteger(v) ? Math.max(1, p.decimals) : 0;
            out.push(text(px.l - 5, Y(v) + 3.5, v.toFixed(p.key === 'agent' ? 2 : d), 'end', ink2, 10.5));
        }
        out.push(text(px.l, px.b + 13, hms(t0), 'start', ink2, 10.5), text(px.r, px.b + 13, hms(t1), 'end', ink2, 10.5));
        const step = Math.max(1, Math.ceil(t.length / TRENDS_POINTS));
        for (const s of p.series) {
            const pts = [];
            for (let i = 0; i < t.length; i += step) pts.push(`${X(t[i]).toFixed(1)},${Y(s.v[i]).toFixed(1)}`);
            if ((t.length - 1) % step !== 0) pts.push(`${X(t1).toFixed(1)},${Y(s.v[t.length - 1]).toFixed(1)}`);
            out.push(`<polyline points="${pts.join(' ')}" fill="none" stroke="${s.colour}" stroke-width="1.8" stroke-linejoin="round"/>`);
        }
        return (this.cache[key] = { svg: out.join(''), px, X, Y, text });
    },

    // One graph at time T: its fixed part, the cursor, and the values there
    panel(p, x, y, w, h, T) {
        const s = this.still(p, x, y, w, h), cx = s.X(T), out = [s.svg];
        out.push(`<line x1="${cx.toFixed(1)}" x2="${cx.toFixed(1)}" y1="${s.px.t}" y2="${s.px.b}" stroke="#e6edf5" stroke-opacity="0.55"/>`);
        const parts = [`<tspan fill="#e6edf5" font-weight="600">${p.title}</tspan>`];
        for (const q of p.series) {
            const v = this.at(q.v, T);
            out.push(`<circle cx="${cx.toFixed(1)}" cy="${s.Y(v).toFixed(1)}" r="3" fill="${q.colour}"/>`);
            parts.push(`<tspan fill="${q.colour}">${q.label ? q.label + ' ' : ''}${v.toFixed(p.decimals)}</tspan>`);
        }
        out.push(s.text(x + 6, y + 15, parts.join('<tspan fill="#8a9cb0"> · </tspan>') +
                 (p.unit ? `<tspan fill="#8a9cb0"> ${p.unit}</tspan>` : ''), 'start', '#8a9cb0', 12));
        return out.join('');
    },

    // After the 2D view and the cards are laid out: the room between them
    draw(T) {
        const el = this.$();
        if (!this.on || !el || !this.run) return;
        const W = window.innerWidth, H = window.innerHeight;
        const ctl = Flat.controlsTop(H), gap = 10, edge = 16;
        const box = id => { const c = document.getElementById(id), b = c ? c.getBoundingClientRect() : null; return b && b.width > 0 ? b : null; };
        const rd = box('readout'), am = box('amounts');
        if (!rd && !am) { el.innerHTML = ''; return; }
        const left = rd ? rd.right + edge : edge, right = am ? am.left - edge : W - edge;
        const top = Math.min(rd ? rd.top : ctl, am ? am.top : ctl), w = right - left, h = ctl - 8 - top;
        const n = Math.min(this.panels.length, Math.floor((w + gap) / (TRENDS_MIN_PANEL_W + gap)));
        if (n < 1 || h < TRENDS_MIN_H) { el.innerHTML = ''; return; }
        const pw = (w - gap * (n - 1)) / n, out = [];
        this.panels.slice(0, n).forEach((p, i) =>
            out.push(this.panel(p, Math.round(left + i * (pw + gap)), Math.round(top), Math.round(pw), Math.round(h), T)));
        el.innerHTML = `<svg width="${W}" height="${H}" viewBox="0 0 ${W} ${H}" xmlns="http://www.w3.org/2000/svg">${out.join('')}</svg>`;
    }
};

// A resized window: the room is taken again and both are redrawn (after the
// 2D view's own listener, which drew it in the room it had).
window.addEventListener('resize', () => {
    if (Player.view === '2d' && Flat.last) { Trends.place('2d'); Flat.draw(Flat.last); Trends.draw(Player.T); }
});
