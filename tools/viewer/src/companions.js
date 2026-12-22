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
    pending: null,      // a partner's state that arrived while the video card was open
    lastWall: 0,        // the wall time of the latest state announced or applied here
    now() { return this.anchorT + Player.speed * (Date.now() - this.anchorWall) / 1000; },
    // The video card holds this window's clock from the moment it opens, not
    // only while it saves: a Play from another window while the card was open
    // set this one playing behind it, and the save then filmed a drawing and a
    // readout from two different times (Devin's review of #1182). What the
    // others did meanwhile is applied when the card closes (Video.close()).
    held() { return typeof Video !== 'undefined' && (Video.busy || (!!Video.card && Video.shown())); },
    state() { return { type: 'stanpumpR-viewer-clock', T: Player.T, wall: Date.now(), speed: Player.speed, playing: Player.playing }; },
    // The user changed the clock in this window: tell the others. A save
    // starting announces its pause through the card's hold (force).
    announce(force) {
        if (!this.shared || this.applying || (this.held() && !force) || !Player.run) return;
        const s = this.state();
        this.anchorT = s.T; this.anchorWall = s.wall; this.lastWall = s.wall;
        Companions.post(s, null);
    },
    // What a companion that has just become ready is told: the anchor the
    // others play from, not this window's last frame, which can lag it by a
    // frame (CodeRabbit on #1182). Paused, the time shown is exact.
    current() {
        if (Player.playing) return { type: 'stanpumpR-viewer-clock', T: this.anchorT, wall: this.anchorWall, speed: Player.speed, playing: true };
        return this.state();
    },
    // Before the user changes the speed while playing in step: the time shown
    // carried forward at the old speed, so the anchor the change announces is
    // not a frame behind (CodeRabbit on #1182).
    carry() {
        if (!this.shared || !Player.playing || !Player.run) return;
        const r = Player.run, end = r.t[r.t.length - 1];
        Player.seek(Math.min(end, this.now()));
    },
    // A partner's clock. Every field is checked: it is another window's word.
    // A state older than the latest one this window announced or applied is
    // dropped and not passed on: two changes that crossed in flight (a seek in
    // each window at once) then end at the later one in every window, as they
    // share one machine's clock (CodeRabbit on #1182). An echo of each change
    // back to its sender would do it too, and pull a dragged time bar back
    // under the pointer.
    apply(s) {
        if (!s || !Number.isFinite(s.T) || !Number.isFinite(s.wall) || !SPEEDS.includes(s.speed) || typeof s.playing !== 'boolean') return false;
        if (s.wall < this.lastWall) return false;
        if (!Player.run || this.held()) { this.pending = s; return true; }
        this.lastWall = s.wall;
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
    // When the video card closes: the latest state a partner sent meanwhile,
    // unless this window has announced a later one since (the save's pause).
    flush() { const s = this.pending; this.pending = null; if (s) this.apply(s); }
};

// ── companion windows ─────────────────────────────────────────
const COMPANION_POLL_MS = 500;
const Companions = {
    role: 'hub',            // 'companion' in a window a hub opened
    // The hub's companions: { win, token, ready, view }, view being the view
    // the window shows now, which its user can change (Devin's review of #1182).
    list: [],
    hub: null,              // a companion's hub: the window that opened it, or for a pane the page it is a frame of
    pane: false,            // a companion shown as one of the hub's four panes (Panes, below)
    openerSearch: null,     // the hub's address as the companion found it
    openerLoad: null,       // the hub's load as the companion found it (a reload is a new one)
    params: new URLSearchParams(location.search),

    // A companion's hub: the window that opened it, or, for one of the hub's
    // four panes (pane=1 in its address), the page it is a frame of.
    hubWindow() {
        if (this.params.get('companion') !== '1') return null;
        if (window.opener) return window.opener;
        if (this.params.get('pane') === '1' && window.parent && window.parent !== window) return window.parent;
        return null;
    },

    init() {
        this.hub = this.hubWindow();
        this.role = this.hub ? 'companion' : 'hub';
        this.pane = this.role === 'companion' && !window.opener;
        document.body.classList.toggle('companion', this.role === 'companion');
        document.body.classList.toggle('pane', this.pane);
        window.addEventListener('message', e => this.onMessage(e));
        const tb = document.getElementById('tileWindows');
        if (tb) tb.addEventListener('click', () => this.tile());
        const pb = document.getElementById('paneView');
        if (pb) pb.addEventListener('click', () => Panes.open());
        if (this.role === 'companion') {
            Clock.shared = true;
            try { this.openerSearch = this.hub.location.search; } catch (err) { this.openerSearch = null; }
            try { this.openerLoad = this.hub.stanpumpRViewerLoad; } catch (err) { this.openerLoad = null; }
            setInterval(() => this.checkHub(), COMPANION_POLL_MS);
            // A pane tells its hub where the pointer is, which pane enlarges
            if (this.pane) Panes.watchPointer(this.hub);
        } else {
            // This load of the hub, which a companion checks: a reload keeps the
            // address, and the closing message sent as the page went did not
            // close them (Devin's round-6 audit, F-01).
            window.stanpumpRViewerLoad = String(Date.now()) + Math.random();
            // The hub going (closed, or reloaded for a new run) takes its companions with it.
            window.addEventListener('pagehide', () => this.post({ type: 'stanpumpR-viewer-closing' }, null));
            setInterval(() => this.prune(), COMPANION_POLL_MS);
        }
    },

    // The view a New window opens: the other of 2D and 3D.
    otherView() { return Player.view === '3d' ? '2d' : '3d'; },
    openOther() { this.open(this.otherView()); },

    // place: { x, y, w, h } in screen pixels, for Tile: the window is put
    // there, opened or already open, and nothing is said of a window the
    // browser stopped (tile() says it once). slot: Tile's quarter, 1 to 4; the
    // window Tile put there keeps it whatever view it has changed to since,
    // so a second Tile moves it back rather than opening another (Devin's
    // review of PR 1235). Returns whether it is open.
    open(view, place, slot) {
        if (this.role === 'companion') { Player.note('Open new windows from the first Visualizer window.'); return false; }
        if (!Views.known(view)) return false;
        if (view === '3d' && View.failed) { Player.note('The 3D view needs WebGL, which this browser has turned off.'); return false; }
        if (!Player.run) { Player.note('A new window shows the run shown here: there is no run yet.'); return false; }
        const spec = Views.get(view);
        if (spec && !spec.canShow(Player.run)) { Player.note(`The ${spec.label} view cannot show this run.`); return false; }
        if (location.origin === 'null') { Player.note('Windows that play in step need the Visualizer opened from stanpumpR.'); return false; }
        // A companion showing that view now, whatever it opened in, is brought to the front.
        // (a window in the slot that has since changed its view is told to show
        // the slot's view again: kept as it was, Tile left a 3D window in the 2D
        // quarter and no 2D window; Gemini's GasEngineR audit, G6-03)
        // (the four panes are not windows: Tile opens its own; Panes, below)
        let c = slot && this.list.find(x => x.slot === slot && !x.pane && !x.win.closed);
        if (c && c.view !== view) {
            try { c.win.postMessage({ type: 'stanpumpR-viewer-setview', view }, location.origin); c.view = view; } catch (err) { /* it closed */ }
        }
        if (!c) c = this.list.find(x => x.view === view && !x.pane && !x.win.closed && (!slot || x.slot == null));
        if (c) { if (slot) c.slot = slot; if (place) this.place(c.win, place); c.win.focus(); return true; }
        const token = String(Date.now()) + view;
        const url = location.href.split(/[?#]/)[0] + `?t=${token}&companion=1&view=${encodeURIComponent(view)}` +
            (slot ? '&tiled=1' : '');
        const w = window.outerWidth || 1200, h = window.outerHeight || 800;
        const features = place ? `width=${place.w},height=${place.h},left=${place.x},top=${place.y}`
            : `width=${w},height=${h},left=${(window.screenX || 0) + 40},top=${(window.screenY || 0) + 40}`;
        // A name of its own: a name by view would send this address to a
        // companion that had opened in that view and since changed to another.
        const win = window.open(url, 'stanpumpRViewer-' + token, features);
        if (!win || win.closed) {
            if (!place) Player.note('The browser stopped the new window: allow pop-ups for stanpumpR to open it.');
            return false;
        }
        // The size in the features is the page's; the window's own, title bar
        // and all, is set once it is open, so that the quarters meet
        if (place) this.place(win, place);
        win.focus();
        this.list.push({ win, token, ready: false, view, slot: slot || null });
        return true;
    },
    // A window this page opened, moved and sized (a browser does this only
    // for a window a page opened; a tab it ignores)
    place(win, p) {
        // sized first: a browser holds a move inside the screen at the
        // window's size then, so a large window moved first lands short of
        // its quarter (CodeRabbit on PR 1235)
        try { win.resizeTo(p.w, p.h); win.moveTo(p.x, p.y); } catch (err) { /* refused */ }
    },

    // ── Tile (GasEngineR only; Steven L. Shafer, 2026-12-08): the four
    // windows of a live case, one to each quarter of the screen this window
    // is on: the machine screen the upper left, the 2D view the upper right,
    // the 3D view the lower left and the graphs the lower right (Shafer,
    // 2026-12-08). The machine screen is a window of its own, scaled to its
    // quarter and without its title, whose settings reach GasEngineR through
    // this window, as every companion's do; GasEngineR's tab stays as it is
    // behind the four (Shafer, 2026-12-09: a tab cannot be moved or sized by a
    // page, and the upper left "very obviously is a browser screen, which
    // deprives the 4 screen view of the desired symmetry"). A window already
    // open is moved into its quarter, so a second click puts back what was
    // moved and opens what the browser stopped. GasEngineR asks for the
    // button by its frame's address (tile=1).
    TILE_VIEWS: ['machine', '2d', '3d', 'graphs'],
    tileOffered(run) {
        if (this.role !== 'hub' || this.params.get('tile') !== '1' || !run) return false;
        const m = Views.get('machine');
        return !!(m && m.canShow(run));
    },
    showTile(run) {
        const b = document.getElementById('tileWindows');
        if (b) b.hidden = !this.tileOffered(run);
        const p = document.getElementById('paneView');
        if (p) p.hidden = !this.tileOffered(run);
        if (!this.tileOffered(run)) Panes.close();
    },
    quarters() {
        const s = window.screen;
        const L = Number.isFinite(s.availLeft) ? s.availLeft : 0, T = Number.isFinite(s.availTop) ? s.availTop : 0;
        const w = Math.floor(s.availWidth / 2), h = Math.floor(s.availHeight / 2);
        return [{ x: L, y: T, w, h }, { x: L + w, y: T, w, h }, { x: L, y: T + h, w, h }, { x: L + w, y: T + h, w, h }];
    },
    tile() {
        if (!this.tileOffered(Player.run)) return;
        const q = this.quarters();
        let stopped = 0;
        this.TILE_VIEWS.forEach((view, i) => {
            if (view === '3d' && View.failed) return;           // said by open(), and no quarter to fill
            if (!this.open(view, q[i], i + 1)) stopped++;
        });
        if (stopped) setTimeout(() => Player.note(`The browser stopped ${stopped} of the windows: allow pop-ups for this site (the icon at the right of the address bar), then click the tile button again.`), 400);
    },

    // Every window this one talks to: the hub's open companions, or the companion's hub.
    partners() {
        if (this.role === 'companion') return this.hub && !this.hub.closed ? [this.hub] : [];
        return this.list.filter(c => c.ready && !c.win.closed).map(c => c.win);
    },
    post(msg, except) {
        for (const w of this.partners()) if (w !== except) {
            try { w.postMessage(msg, location.origin); } catch (err) { /* a window going away */ }
        }
    },

    // A companion changed its view (Player.setView): its hub keeps track, so
    // that New window brings it forward for the view it shows now.
    viewChanged(view) {
        if (this.role !== 'companion' || !this.hub) return;
        try { this.hub.postMessage({ type: 'stanpumpR-viewer-view', view }, location.origin); } catch (err) { /* the hub is gone */ }
    },

    // The hub loaded a run of its own (a run file opened or dropped): its
    // companions show the run it showed before, so they close, as they do
    // when the app sends a new run (Devin's review of #1182).
    // The four panes (Panes, below) stay, and are sent the new run: they are
    // this window's own page, and a teaching case opened in GasEngineR would
    // otherwise close the view the user chose.
    runLoaded() {
        if (this.role !== 'hub' || !this.list.length) return;
        const panes = [];
        for (const c of this.list) {
            if (c.pane) { panes.push(c); continue; }
            try { c.win.postMessage({ type: 'stanpumpR-viewer-closing' }, location.origin); } catch (err) { /* gone */ }
            try { c.win.close(); } catch (err) { /* gone */ }
        }
        this.list = panes;
        if (!panes.length) { Clock.shared = false; Clock.pending = null; Player.last = null; return; }
        // after the host has placed the run (its seek, hostPlace()), so the
        // panes start from the time this window shows
        setTimeout(() => {
            if (!Player.run) return;
            for (const c of this.list) if (c.pane && c.ready)
                try { c.win.postMessage({ type: 'stanpumpR-viewer-run', run: Player.run }, location.origin); } catch (err) { /* gone */ }
            const s = Clock.state();
            Clock.anchorT = s.T; Clock.anchorWall = s.wall; Clock.lastWall = s.wall;
            this.post(s, null);
        }, 0);
    },
    // A companion shows its hub's run and opens none of its own.
    refusesRuns() { return this.role === 'companion'; },

    onMessage(e) {
        if (e.origin !== location.origin || !e.data) return;
        const d = e.data;
        if (this.role === 'companion') {
            if (e.source !== this.hub) return;
            if (d.type === 'stanpumpR-viewer-clock') Clock.apply(d);
            else if (d.type === 'stanpumpR-viewer-closing') window.close();
            else if (d.type === 'stanpumpR-viewer-setview' && typeof d.view === 'string' && Views.known(d.view)) {
                // not while the Video card holds the view: the video is of the
                // view it opened on, and changes when the card closes
                // (CodeRabbit on PR 1249)
                if (typeof Video !== 'undefined' && (Video.busy || Video.shown())) this.pendingView = d.view;
                else Player.setView(d.view);
            }
            return;                                  // a run comes through Player's own handler
        }
        const c = this.list.find(x => x.win === e.source);
        if (!c) return;
        if (d.type === 'stanpumpR-viewer-ready' && d.token === c.token && Player.run) {
            // A companion reloaded opens in its address's view, not the one it
            // had changed to (Antigravity's round-6 audit, V-02).
            if (typeof d.view === 'string' && Views.known(d.view)) c.view = d.view;
            try {
                c.win.postMessage({ type: 'stanpumpR-viewer-run', run: Player.run }, location.origin);
                c.ready = true;
                // The first companion starts the shared anchor; a later one joins it.
                if (!Clock.shared) {
                    Clock.shared = true; Player.last = null;
                    const s = Clock.state();
                    Clock.anchorT = s.T; Clock.anchorWall = s.wall; Clock.lastWall = s.wall;
                }
                c.win.postMessage(Clock.current(), location.origin);
            } catch (err) { /* it closed */ }
        } else if (d.type === 'stanpumpR-viewer-clock' && c.ready) {
            if (Clock.apply(d)) this.post(d, e.source);
        } else if (d.type === 'stanpumpR-viewer-view' && typeof d.view === 'string' && Views.known(d.view)) {
            c.view = d.view;
        } else if (d.type === 'stanpumpR-viewer-pointer' && c.pane) {
            // (out: the pointer left the pane's page, to another pane or off
            // the window; a pane it enters says so at once, and wins)
            if (d.out === true) Panes.aim(0); else Panes.pointer(c.paneSlot);
        } else if (d.type === 'stanpumpR-viewer-control' && c.ready && d.token === c.token &&
                   d.control && typeof d.control === 'object') {
            // A machine screen in a companion window: its host is this window,
            // so its settings are passed on to this window's own host, with
            // this window's token (Devin's review of PR 1207: the controls
            // changed on screen and reached nothing)
            const host = typeof viewerHost === 'function' ? viewerHost() : null;
            const token = new URLSearchParams(location.search).get('t');
            if (host) try { host.postMessage({ type: 'stanpumpR-viewer-control', token, control: d.control }, location.origin); } catch (err) { /* host gone */ }
        }
    },

    // Companion: the hub closed, or moved to another address (a new run).
    checkHub() {
        const o = this.hub;
        let gone = !o || o.closed;
        if (!gone && this.openerSearch != null) {
            try { gone = o.location.search !== this.openerSearch; } catch (err) { gone = true; }
        }
        if (!gone && this.openerLoad != null) {
            try { gone = o.stanpumpRViewerLoad !== this.openerLoad; } catch (err) { gone = true; }
        }
        if (gone) window.close();
    },
    // Hub: forget closed companions; alone again, the clock is its own.
    prune() {
        this.list = this.list.filter(c => c.pane ? c.pane.isConnected : !c.win.closed);
        if (Clock.shared && !this.list.some(c => c.ready)) { Clock.shared = false; Player.last = null; }
    }
};

// ── the four panes (GasEngineR only; Steven L. Shafer, 2026-12-13) ──────────
// "The 4 graph view is FABULOUS ... However, it is also hard to read. Is it
// possible that when the cursor moves into one of the 4 windows, it expands
// to 3/4 of the screen, overlaying the other windows. Moving to another
// windows shrinks the expanded window back to 1/4 size, and expands the open
// window. A middle position returns all 4 graphs to 1/4 views."
// Four separate windows cannot do that reliably: a browser seldom lets a page
// bring a window it did not click in front of the others. So the four views
// are panes of this one page: four frames of this page, each a companion
// (pane=1) whose hub is this window, laid out as Tile lays out the windows
// (the machine screen upper left, 2D upper right, 3D lower left, the graphs
// lower right), over the whole screen where the browser allows it. A pane
// tells this window when the pointer moves in it (watchPointer()); once the
// pointer has rested in a pane for PANE_DWELL_MS that pane grows to 3/4 of
// the screen's width and height from its own corner, over the others, whose
// uncovered strips stay in reach. The button at the centre, above every
// pane, labelled All four, returns all four to quarters when the pointer rests
// on it, and so does the pointer leaving the window (Shafer, 2026-12-21,
// "Yes, both", after he looked for a way back to quarters); the cross
// beside it, or leaving full screen, closes the panes. Tile's windows stay
// for several monitors.
const PANE_DWELL_MS = 300;
const PANE_POINTER_MS = 100;    // how often a pane says the pointer moved
const Panes = {
    el: null, expanded: null, pending: null, timer: null, wentFull: false,
    shown() { return !!this.el; },

    open() {
        if (this.el || Companions.role !== 'hub' || !Companions.tileOffered(Player.run)) return false;
        if (location.origin === 'null') { Player.note('The four panes need the Visualizer opened from GasEngineR.'); return false; }
        const el = document.createElement('div');
        el.id = 'panes';
        el.setAttribute('role', 'region');
        el.setAttribute('aria-label', 'The machine, 2D, 3D and graphs in four panes');
        const base = location.href.split(/[?#]/)[0];
        document.body.appendChild(el);
        Companions.TILE_VIEWS.forEach((view, i) => {
            const slot = i + 1;
            const token = String(Date.now()) + view + 'pane';
            const f = document.createElement('iframe');
            f.className = 'pane q' + slot;
            f.dataset.slot = String(slot);
            f.title = view === 'machine' ? 'Anesthesia machine' : view === 'graphs' ? 'Graphs' : view.toUpperCase() + ' view';
            f.src = base + `?t=${token}&companion=1&pane=1&tiled=1&view=${encodeURIComponent(view)}`;
            el.appendChild(f);
            Companions.list.push({ win: f.contentWindow, token, ready: false, view, slot: null, pane: f, paneSlot: slot });
        });
        const centre = document.createElement('div');
        centre.id = 'panesCentre';
        centre.innerHTML =
            '<button id="panesRestore" title="Rest the pointer here, or move it off the window, to return the four panes to quarters" aria-label="All four panes at a quarter of the screen">' +
            '<svg width="18" height="18" viewBox="0 0 20 20" aria-hidden="true"><rect x="2" y="2" width="7" height="7" rx="1"/><rect x="11" y="2" width="7" height="7" rx="1"/>' +
            '<rect x="2" y="11" width="7" height="7" rx="1"/><rect x="11" y="11" width="7" height="7" rx="1"/></svg><span>All four</span></button>' +
            '<button id="panesClose" title="Close the four panes" aria-label="Close the four panes">&#x2715;</button>';
        el.appendChild(centre);
        const restore = centre.querySelector('#panesRestore');
        restore.addEventListener('pointerenter', () => this.aim(0));
        restore.addEventListener('pointerleave', () => { if (this.pending === 0) this.cancel(); });
        restore.addEventListener('click', () => this.expand(null));
        centre.querySelector('#panesClose').addEventListener('click', () => this.close());
        // The pointer off the window, from the centre's buttons or a border
        // (Shafer, 2026-12-21): all four at quarters; from a pane, the pane
        // says so (watchPointer())
        el.addEventListener('mouseout', e => { if (!e.relatedTarget) this.aim(0); });
        this.el = el;
        this.expanded = null;
        // the whole screen where the browser allows it (GasEngineR's frame
        // carries allow="fullscreen"); in the frame's room otherwise
        this.wentFull = false;
        if (el.requestFullscreen) el.requestFullscreen().then(() => { this.wentFull = true; }, () => {});
        if (!this.listening) {
            this.listening = true;
            document.addEventListener('fullscreenchange', () => {
                if (this.el && this.wentFull && document.fullscreenElement !== this.el) this.close();
            });
        }
        return true;
    },

    close() {
        if (!this.el) return;
        this.cancel();
        const el = this.el;
        this.el = null; this.expanded = null;
        Companions.list = Companions.list.filter(c => !c.pane);
        if (document.fullscreenElement === el && document.exitFullscreen) document.exitFullscreen().catch(() => {});
        el.remove();
        Companions.prune();
    },

    // A pane, by its slot (1 to 4), or 0 for the centre's button: what the
    // pointer rests on enlarges (0: none) once it has rested PANE_DWELL_MS.
    pointer(slot) {
        if (!this.el || !(slot >= 1 && slot <= 4)) return;
        this.aim(slot);
    },
    aim(slot) {
        if ((slot || null) === this.expanded) { this.cancel(); return; }
        if (this.pending === slot) return;
        this.cancel();
        this.pending = slot;
        this.timer = setTimeout(() => { this.timer = null; this.pending = null; this.expand(slot || null); }, PANE_DWELL_MS);
    },
    cancel() {
        if (this.timer) clearTimeout(this.timer);
        this.timer = null; this.pending = null;
    },
    expand(slot) {
        if (!this.el) return;
        this.cancel();
        this.expanded = slot || null;
        for (const f of this.el.querySelectorAll('iframe.pane'))
            f.classList.toggle('expanded', +f.dataset.slot === this.expanded);
        this.el.classList.toggle('one', !!this.expanded);
    },

    // In a pane: the pointer moving here, said to the hub at most every PANE_POINTER_MS.
    watchPointer(hub) {
        let last = 0;
        const say = () => {
            const now = Date.now();
            if (now - last < PANE_POINTER_MS) return;
            last = now;
            try { hub.postMessage({ type: 'stanpumpR-viewer-pointer' }, location.origin); } catch (err) { /* the hub is gone */ }
        };
        document.addEventListener('pointermove', say, { passive: true });
        document.addEventListener('pointerdown', say, { passive: true });
        // The pointer leaving this page: off the window, or into another pane
        // or the hub's centre, which then says where it is
        document.addEventListener('mouseout', e => {
            if (e.relatedTarget) return;
            last = 0;
            try { hub.postMessage({ type: 'stanpumpR-viewer-pointer', out: true }, location.origin); } catch (err) { /* the hub is gone */ }
        });
    }
};
