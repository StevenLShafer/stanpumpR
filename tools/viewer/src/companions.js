// ═══════════════════════════════════════════════════════════════
//  stanpumpR viewer — windows that play in step, and further views
//
//  Written for stanpumpR by Claude Code (Anthropic), 2026-12-03, at the
//  request of Steven L. Shafer.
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
//  The use (Shafer, 2026-12-02): a whole anesthetic planned, the Visualizer
//  opened on it, and on three monitors the 2D view in the centre, the 3D view
//  on one side and an anesthesia machine screen on the other, all playing in
//  step (docs/visualizer-machine-screen/).
//
//  The window stanpumpR opened is the HUB. Its New window button (or w) opens
//  a COMPANION: this same page at ?t=<token>&companion=1&view=<view>, in a
//  window of its own the user moves to another monitor. The companion says it
//  is ready to the hub (Player.init's ready message, to its opener), the hub
//  posts it the run it is showing and its clock, and from then on every
//  Play, Pause, Stop, move of the time bar and change of speed in any window
//  is posted to the others: a companion posts to the hub, which applies it and
//  passes it on to its other companions. Each window then works out the time
//  it shows from the same anchor on the wall clock, T = T0 + speed x (now -
//  wall0), so a window that drops frames, or that the browser stops drawing
//  while it is covered or minimized, skips frames and never falls out of
//  step. A companion takes messages only from its opener and a hub only from
//  the companions it opened, both on this page's own origin (Carbon's
//  repository audit, 2026-11-18). Companions close when the hub closes or
//  reloads, which is what it does when the app sends a new run (Shafer,
//  2026-12-02: "If the 2D window closes the others can close or stay open,
//  whatever is easier"; closing is what a new run does anyway).
//
//  Views.register() adds a view beside the 2D and 3D views (the machine
//  screen, which the Gas Engine Expansion session builds as machine.js);
//  Companions.open(name) opens it in a companion window. The interface is in
//  docs/visualizer-machine-screen/README.md, "The hook for the machine view".
// ═══════════════════════════════════════════════════════════════

// ── further views ─────────────────────────────────────────────
// spec: { element (id), label, canShow(run), setRun(run), show(), hide(), resize(),
//         draw(state, T), frame(ts, playing) }
// setRun is called on every view whenever a run is loaded, before anything is
// drawn; show() can come first, with no run, in a companion that opens in its
// view before its run arrives. draw's T is the time shown, in the run's own
// seconds (run.t). resize() follows show() and every change of the window's size.
const Views = {
    extra: Object.create(null),
    register(name, spec) {
        if (!/^[a-z][a-z0-9-]*$/.test(name) || name === '2d' || name === '3d')
            throw new Error(`Views.register: "${name}" is not a name a view can have`);
        if (!spec || typeof spec.element !== 'string' || typeof spec.label !== 'string')
            throw new Error(`Views.register: the view "${name}" needs an element id and a label`);
        const none = () => {};
        this.extra[name] = {
            element: spec.element, label: spec.label,
            canShow: typeof spec.canShow === 'function' ? spec.canShow : () => true,
            setRun: spec.setRun || none,
            show: spec.show || none, hide: spec.hide || none, resize: spec.resize || none,
            draw: spec.draw || none, frame: spec.frame || none
        };
        // Registered after a run was loaded: it takes that run now.
        if (typeof Player !== 'undefined' && Player.run) this.extra[name].setRun(Player.run);
    },
    get(name) { return Object.prototype.hasOwnProperty.call(this.extra, name) ? this.extra[name] : null; },
    known(name) { return name === '2d' || name === '3d' || !!this.get(name); }
};

// ── the shared clock ──────────────────────────────────────────
// While this window has a partner (a hub with a companion open, or a
// companion), the time shown while playing is anchorT + speed x the wall
// time since anchorWall, the same anchor in every window.
const Clock = {
    shared: false,
    anchorT: 0, anchorWall: 0,
    applying: false,    // applying a partner's message: not to be posted back
    pending: null,      // a partner's state that arrived while a video was being saved
    now() { return this.anchorT + Player.speed * (Date.now() - this.anchorWall) / 1000; },
    state() { return { type: 'stanpumpR-viewer-clock', T: Player.T, wall: Date.now(), speed: Player.speed, playing: Player.playing }; },
    // The user changed the clock in this window: tell the others.
    announce() {
        if (!this.shared || this.applying || Video.busy || !Player.run) return;
        const s = this.state();
        this.anchorT = s.T; this.anchorWall = s.wall;
        Companions.post(s, null);
    },
    // A partner's clock. Every field is checked: it is another window's word.
    apply(s) {
        if (!s || !Number.isFinite(s.T) || !Number.isFinite(s.wall) || !SPEEDS.includes(s.speed) || typeof s.playing !== 'boolean') return false;
        if (!Player.run || Video.busy) { this.pending = s; return true; }
        const r = Player.run, end = r.t[r.t.length - 1];
        this.applying = true;
        try {
            if (Player.speed !== s.speed) Player.setSpeed(s.speed);
            this.anchorT = s.T; this.anchorWall = s.wall;
            if (s.playing) {
                const T = this.now();
                if (T >= end) { Player.seek(end); Player.pause(); }
                else { Player.seek(T); Player.play(); }
            } else { Player.pause(); Player.seek(s.T); }
            View.kick();
            Player.buttons();
        } finally { this.applying = false; }
        return true;
    },
    // After a video is saved: the latest state a partner sent meanwhile.
    flush() { const s = this.pending; this.pending = null; if (s) this.apply(s); }
};

// ── companion windows ─────────────────────────────────────────
const COMPANION_POLL_MS = 500;
const Companions = {
    role: 'hub',            // 'companion' in a window a hub opened
    windows: Object.create(null),   // view -> { win, token, ready }
    openerSearch: null,     // the hub's address as the companion found it
    params: new URLSearchParams(location.search),

    init() {
        this.role = this.params.get('companion') === '1' && window.opener ? 'companion' : 'hub';
        document.body.classList.toggle('companion', this.role === 'companion');
        window.addEventListener('message', e => this.onMessage(e));
        if (this.role === 'companion') {
            Clock.shared = true;
            try { this.openerSearch = window.opener.location.search; } catch (err) { this.openerSearch = null; }
            setInterval(() => this.checkHub(), COMPANION_POLL_MS);
        } else {
            // The hub going (closed, or reloaded for a new run) takes its companions with it.
            window.addEventListener('pagehide', () => this.post({ type: 'stanpumpR-viewer-closing' }, null));
            setInterval(() => this.prune(), COMPANION_POLL_MS);
        }
    },

    // The view a New window opens: the other of 2D and 3D.
    otherView() { return Player.view === '3d' ? '2d' : '3d'; },
    openOther() { this.open(this.otherView()); },

    open(view) {
        if (this.role === 'companion') { Player.note('Open new windows from the first Visualizer window.'); return; }
        if (!Views.known(view)) return;
        if (!Player.run) { Player.note('A new window shows the run shown here: there is no run yet.'); return; }
        const spec = Views.get(view);
        if (spec && !spec.canShow(Player.run)) { Player.note(`The ${spec.label} view cannot show this run.`); return; }
        if (location.origin === 'null') { Player.note('Windows that play in step need the Visualizer opened from stanpumpR.'); return; }
        const c = this.windows[view];
        if (c && !c.win.closed) { c.win.focus(); return; }
        const token = String(Date.now());
        const url = location.href.split(/[?#]/)[0] + `?t=${token}&companion=1&view=${encodeURIComponent(view)}`;
        const w = window.outerWidth || 1200, h = window.outerHeight || 800;
        const win = window.open(url, 'stanpumpRViewer-' + view,
            `width=${w},height=${h},left=${(window.screenX || 0) + 40},top=${(window.screenY || 0) + 40}`);
        if (!win || win.closed) { Player.note('The browser stopped the new window: allow pop-ups for stanpumpR to open it.'); return; }
        win.focus();
        this.windows[view] = { win, token, ready: false };
    },

    // Every window this one talks to: the hub's open companions, or the companion's hub.
    partners() {
        if (this.role === 'companion') return window.opener && !window.opener.closed ? [window.opener] : [];
        return Object.values(this.windows).filter(c => c.ready && !c.win.closed).map(c => c.win);
    },
    post(msg, except) {
        for (const w of this.partners()) if (w !== except) {
            try { w.postMessage(msg, location.origin); } catch (err) { /* a window going away */ }
        }
    },

    onMessage(e) {
        if (e.origin !== location.origin || !e.data) return;
        const d = e.data;
        if (this.role === 'companion') {
            if (e.source !== window.opener) return;
            if (d.type === 'stanpumpR-viewer-clock') Clock.apply(d);
            else if (d.type === 'stanpumpR-viewer-closing') window.close();
            return;                                  // a run comes through Player's own handler
        }
        const c = Object.values(this.windows).find(x => x.win === e.source);
        if (!c) return;
        if (d.type === 'stanpumpR-viewer-ready' && d.token === c.token && Player.run) {
            try {
                c.win.postMessage({ type: 'stanpumpR-viewer-run', run: Player.run }, location.origin);
                c.ready = true;
                if (!Clock.shared) { Clock.shared = true; Player.last = null; }
                const s = Clock.state();
                Clock.anchorT = s.T; Clock.anchorWall = s.wall;
                c.win.postMessage(s, location.origin);
            } catch (err) { /* it closed */ }
        } else if (d.type === 'stanpumpR-viewer-clock' && c.ready) {
            if (Clock.apply(d)) this.post(d, e.source);
        }
    },

    // Companion: the hub closed, or moved to another address (a new run).
    checkHub() {
        const o = window.opener;
        let gone = !o || o.closed;
        if (!gone && this.openerSearch != null) {
            try { gone = o.location.search !== this.openerSearch; } catch (err) { gone = true; }
        }
        if (gone) window.close();
    },
    // Hub: forget closed companions; alone again, the clock is its own.
    prune() {
        for (const [v, c] of Object.entries(this.windows)) if (c.win.closed) delete this.windows[v];
        if (Clock.shared && !Object.values(this.windows).some(c => c.ready)) { Clock.shared = false; Player.last = null; }
    }
};
