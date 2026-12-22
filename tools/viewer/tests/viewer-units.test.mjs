// stanpumpR viewer — the units the page shows (units.js)
//
// Written for stanpumpR by Claude Code (Anthropic), 2026-12-16.
//
// Copyright (c) 2026 Charles Minto and Thomas Schnider
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
//
// Steven L. Shafer, 2026-12-16, asked for a checkbox for the units used
// outside the United States, propagating to the Gas Engine. The run carries
// a `display` block (R/internationalUnits.R, viewerDisplayUnits()) and every
// view that prints a pressure asks Units.of(run) for it.
//
// units.js is pure arithmetic with no DOM, so this suite evaluates the source
// directly in Node — no browser, so it runs everywhere `npm test` does. The
// rule it holds: a run file WITHOUT a display block reads as mmHg and g/dL,
// which is every run anyone saved before today.
//
// Run with:  cd tools/viewer/build; npm test

import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync, existsSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import path from 'node:path';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const SRC = path.resolve(HERE, '..', 'src', 'units.js');

// Evaluate units.js and hand back its Units, the way the built page sees it
const Units = new Function(readFileSync(SRC, 'utf8') + '\nreturn Units;')();

const KPA = 0.133322387415;
const si = { display: { pressure: 'kPa', pressureFactor: KPA, pressureDigits: 1,
                        haemoglobin: 'g/L', haemoglobinFactor: 10,
                        bicarbonate: 'mmol/L' } };

test('a run with no display block is the units stanpumpR has always shown', () => {
    for (const run of [undefined, null, {}, { display: null }, { display: {} },
                       { t: [0, 1], display: 'not an object' }]) {
        const u = Units.of(run);
        assert.equal(u.pressure, 'mmHg');
        assert.equal(u.haemoglobin, 'g/dL');
        assert.equal(u.bicarbonate, 'mEq/L');
        assert.equal(u.pressureDigits, 0);
        assert.equal(u.p(40), 40);
        assert.equal(u.hb(15), 15);
        assert.equal(u.pt(40), '40');
        assert.equal(u.same, true);
    }
});

test('a display block converts a pressure, a series and a reading', () => {
    const u = Units.of(si);
    assert.equal(u.pressure, 'kPa');
    assert.equal(u.pressureDigits, 1);
    assert.ok(Math.abs(u.p(40) - 40 * KPA) < 1e-12);
    assert.ok(Math.abs(u.p(40) - 5.3328955) < 1e-7);
    // a standard atmosphere, 101.325 kPa, to the part in ten million that the
    // conventional mmHg differs from an atmosphere divided by 760
    assert.ok(Math.abs(u.p(760) - 101.325) < 1e-4);
    assert.equal(u.pt(40), '5.3');
    assert.equal(u.pt(35), '4.7');
    assert.equal(u.pt(50), '6.7');
    assert.equal(u.same, false);
    // a whole series
    const v = u.ps([35, 40, 50]);
    assert.equal(v.length, 3);
    assert.ok(Math.abs(v[1] - 40 * KPA) < 1e-9);
    // the haemoglobin and the bicarbonate
    assert.equal(u.haemoglobin, 'g/L');
    assert.equal(u.hb(15), 150);
    assert.equal(u.bicarbonate, 'mmol/L');
});

test('a series with nothing to convert is handed straight back', () => {
    const u = Units.of({});
    const v = [35, 40, 50];
    assert.equal(u.ps(v), v);       // the same array, not a copy
    assert.equal(u.ps(null), null);
    assert.equal(u.ps(undefined), undefined);
});

test('a missing reading reads as a dash, never as a number', () => {
    for (const u of [Units.of({}), Units.of(si)]) {
        assert.equal(u.pt(null), '–');
        assert.equal(u.pt(undefined), '–');
        assert.equal(u.pt(NaN), '–');
        assert.equal(u.pt('40'), '–');
        // and a non-number passes through p() and hb() unchanged
        assert.equal(u.p(null), null);
        assert.equal(u.hb(null), null);
        assert.ok(Number.isNaN(u.p(NaN)));
    }
});

test('a hand-made display block cannot break a view', () => {
    // Every field is read defensively: a run file is a file the user opened,
    // so a factor of 0, a negative one, a string where a number goes or a
    // silly number of decimals each falls back rather than drawing nothing
    const bad = f => Units.of({ display: f });
    assert.equal(bad({ pressureFactor: 0 }).p(40), 40);
    assert.equal(bad({ pressureFactor: -1 }).p(40), 40);
    assert.equal(bad({ pressureFactor: 'kPa' }).p(40), 40);
    assert.equal(bad({ pressureFactor: Infinity }).p(40), 40);
    assert.equal(bad({ haemoglobinFactor: 0 }).hb(15), 15);
    assert.equal(bad({ pressureDigits: 9 }).pressureDigits, 0);
    assert.equal(bad({ pressureDigits: -1 }).pressureDigits, 0);
    assert.equal(bad({ pressureDigits: 'two' }).pressureDigits, 0);
    assert.equal(bad({ pressureDigits: 2.4 }).pressureDigits, 2);
    assert.equal(bad({ pressure: '' }).pressure, 'mmHg');
    assert.equal(bad({ pressure: 42 }).pressure, 'mmHg');
    assert.equal(bad({ haemoglobin: 0 }).haemoglobin, 'g/dL');
});

test('every view that prints a pressure takes its unit from here', () => {
    // No mmHg left anywhere else: the one exception is the capnogram's own
    // grid and the alarm limits in machine.js, which are held in mmHg
    // internally and converted only where they are printed, so that the
    // alarms keep firing at the same reading in either unit.
    const views = ['trends.js', 'graphs.js', 'machine.js', 'player.js'];
    for (const file of views) {
        const p = path.resolve(HERE, '..', 'src', file);
        if (!existsSync(p)) continue;
        const src = readFileSync(p, 'utf8');
        assert.ok(/Units\.of\(/.test(src) || /\bunits\(\)/.test(src),
                  `${file} should read its pressure unit from Units.of()`);
    }
});

test('the build includes units.js, and first', () => {
    const build = readFileSync(path.resolve(HERE, '..', 'build', 'build.mjs'), 'utf8');
    assert.ok(build.includes('units.js'), 'build.mjs should list units.js');
    const html = path.resolve(HERE, '..', 'src', 'viewer.html');
    assert.ok(readFileSync(html, 'utf8').includes('@@units.js@@'),
              'viewer.html should carry the units.js marker');
    // it defines UNITS_DEFAULT and Units, which every other file reads, so it
    // has to be concatenated before them
    const order = f => build.indexOf(f);
    for (const after of ['trends.js', 'machine.js', 'player.js'])
        assert.ok(order('units.js') < order(after),
                  `units.js should come before ${after} in the build`);
});
