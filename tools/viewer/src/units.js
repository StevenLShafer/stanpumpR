// ═══════════════════════════════════════════════════════════════
//  stanpumpR viewer — units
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
//  The units the page SHOWS, which need not be the units the run CARRIES.
//  A run keeps every partial pressure in mmHg and the haemoglobin in g/dL,
//  whatever stanpumpR is set to, so that a saved run file means the same
//  tomorrow; where "Units used outside the United States" is ticked the run
//  carries a `display` block (R/internationalUnits.R, viewerDisplayUnits())
//  and the page converts as it draws.  Every view that prints a pressure
//  takes one of these and asks it: there is no mmHg left anywhere else.
// ═══════════════════════════════════════════════════════════════

const UNITS_DEFAULT = { pressure: 'mmHg', pressureFactor: 1, pressureDigits: 0,
                        haemoglobin: 'g/dL', haemoglobinFactor: 1, bicarbonate: 'mEq/L' };

const Units = {
    // The run's display block, with everything a view needs to convert.  A run
    // from before the block, or any run file without it, reads as the units
    // stanpumpR has always shown.
    of(run) {
        const d = (run && run.display) || {};
        const num = (x, fallback) => (typeof x === 'number' && isFinite(x) && x > 0 ? x : fallback);
        const str = (x, fallback) => (typeof x === 'string' && x ? x : fallback);
        const f = num(d.pressureFactor, UNITS_DEFAULT.pressureFactor);
        const digits = (typeof d.pressureDigits === 'number' && isFinite(d.pressureDigits) &&
                        d.pressureDigits >= 0 && d.pressureDigits <= 3) ? Math.round(d.pressureDigits)
                                                                       : UNITS_DEFAULT.pressureDigits;
        const hbF = num(d.haemoglobinFactor, UNITS_DEFAULT.haemoglobinFactor);
        return {
            pressure: str(d.pressure, UNITS_DEFAULT.pressure),
            pressureDigits: digits,
            haemoglobin: str(d.haemoglobin, UNITS_DEFAULT.haemoglobin),
            bicarbonate: str(d.bicarbonate, UNITS_DEFAULT.bicarbonate),
            // one pressure, a number in, a number out (NaN and null through)
            p: x => (typeof x === 'number' && isFinite(x) ? x * f : x),
            // a whole series, cheaply where there is nothing to do
            ps: v => (f === 1 || !Array.isArray(v) ? v : v.map(x => (typeof x === 'number' && isFinite(x) ? x * f : x))),
            // a pressure written out, to the decimals its unit deserves
            pt: x => (typeof x === 'number' && isFinite(x) ? (x * f).toFixed(digits) : '–'),
            hb: x => (typeof x === 'number' && isFinite(x) ? x * hbF : x),
            // whether anything at all has to be converted
            same: f === 1 && hbF === 1
        };
    }
};
