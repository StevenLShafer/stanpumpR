---
file: NJ_buck1981-vapor-pressure_jappl-meteorol1981.pdf
pmid: null   # no PubMed record (a meteorology journal)
doi: "10.1175/1520-0450(1981)020<1527:NEFCVP>2.0.CO;2"
citation: "Buck AL. New equations for computing vapor pressure and enhancement factor. J Appl Meteorol 1981;20:1527-1532."
kind: methods
drugs: []   # the gas engine's water vapour pressure, waterVapourPressure() in R/altitude.R; no drug
source_read: "page images, all 6 PDF pages (printed 1527-1532) rendered with pypdfium2 at scale 2.0 and read; the OCR text layer was not used for any number. Equations and Tables 1-3 confirmed on the images."
digest_by: Claude Opus 5.5, 2026-12-08 (interactive scan review; the unattended batch skips OCR'd scans)
checked_against: stanpumpR master 2fc4f8f8
verification: matches
---

# Buck 1981: equations for the saturation vapour pressure of water and the enhancement factor

## Study
No subjects. A short note (NOTES section, December 1981; National Center for Atmospheric Research, Boulder).
It gives simple equations for the saturation vapour pressure of water and of ice as functions of temperature,
fitted to Wexler's 1976 and 1977 formulations, which the author treats as the most accurate standard. It also
gives equations for the enhancement factor of moist air, fitted to Hyland 1975. The equations can be inverted,
to give temperature from vapour pressure, which the Goff-Gratch formulation cannot. Units throughout: T in °C,
e and P in mb (section 2, PDF p. 2 / printed 1528).

Fitting method (PDF p. 2): a minimax fit, so the largest error over the interval is what is minimised. The
author then weighted the error by region, trading a closer fit where it matters most for larger errors at the
ends of the interval.

## Model and parameters
**Forms** (PDF p. 2 / printed 1528):
- Equation 3a, the Magnus form (Magnus 1844, as Tetens 1930 used it and Murray 1967 rearranged it):
  e = a exp(bT/(T + c)).
- Equation 3b, its inverse: T = cz/(b − z), with z = ln(e/a).
- Equations 4a and 4b, Bögel's 1979 modification with a fourth coefficient d:
  e = a exp((b − T/d)T/(T + c)).

**Wexler's equation 5a** for pure water, the standard the fits are judged against (PDF p. 2), is printed in
full: an exponential of seven terms in θ (absolute temperature, K) plus a log term. Wexler gives its
uncertainty as a few tens of ppm.

**Table 1** (PDF p. 3 / printed 1529) gives reference vapour pressures of pure water from Wexler, in mb:

| T, °C | e_w, mb | enhancement f at 1000 mb |
|---|---|---|
| 0 | 6.1121 | 1.00395 |
| 10 | 12.279 | 1.00388 |
| 20 | 23.385 | 1.004 |
| 30 | 42.452 | 1.00426 |
| 40 | 73.813 | 1.00467 |
| 50 | 123.45 | 1.00519 |

Below 0 °C the e_w values are extrapolations of equation 5a (Table 1's footnote).

**Table 2** (PDF p. 3) gives the coefficients for water. The maximum relative error is in %, with the °C at
which it falls in brackets.

| Curve | Eq. | a | b | c | d | Interval, °C | Max error, % (at °C) |
|---|---|---|---|---|---|---|---|
| e_w1 | 3 | 6.1121 | 17.502 | 240.97 | — | −20 to 50 | 0.20 (−20, +50) |
| e_w2 | 3 | 6.1121 | 17.368 | 238.88 | — | 0 to 50 | 0.05 (50) |
| e_w3 | 3 | 6.1121 | 17.966 | 247.15 | — | −40 to 0 | 0.06 (−40) |
| e_w4 | 4 | 6.1121 | 18.729 | 257.87 | 227.3 | −40 to 50 | 0.23 (−40) |
| e_w5 | 3 | 6.1121 | 17.123 | 234.95 | — | 0 to 100 | 0.15 (15, 65, 100) |
| e_w6 | 4 | 6.1121 | 18.564 | 255.57 | 254.4 | 0 to 100 | 0.03 (29, 78, 100) |
| e_wT (Tetens) | 3 | 6.1078 | 17.27 | 237.3 | — | — | 3.29 (−40) |

The table also gives four curves for ice (e_i1, e_i2, e_i3, e_iT; a = 6.1115).

```yaml
parameters:
  - {name: e_w2_a, value: 6.1121, unit: mb, source: "Table 2, PDF p. 3", note: "curve e_w2, equation 3a, 0-50 C, max error 0.05% at 50 C"}
  - {name: e_w2_b, value: 17.368, unit: "1", source: "Table 2, PDF p. 3", note: "curve e_w2"}
  - {name: e_w2_c, value: 238.88, unit: degC, source: "Table 2, PDF p. 3", note: "curve e_w2"}
  - {name: e_w1_a, value: 6.1121, unit: mb, source: "Table 2, PDF p. 3", note: "curve e_w1, -20 to 50 C, max error 0.20%; the author's recommendation for general use (PDF p. 6)"}
  - {name: e_w1_b, value: 17.502, unit: "1", source: "Table 2, PDF p. 3", note: "curve e_w1"}
  - {name: e_w1_c, value: 240.97, unit: degC, source: "Table 2, PDF p. 3", note: "curve e_w1"}
  - {name: e_w_40C, value: 73.813, unit: mb, source: "Table 1, PDF p. 3", note: "Wexler's value, pure water"}
  - {name: f_w1_A, value: 0.004, unit: "1", source: "Table 3, PDF p. 4", note: "enhancement factor f = 1.004 for P > 800 mb (f_w1), B = C = D = E = 0"}
  - {name: f_w3_A, value: 0.0007, unit: "1", source: "Table 3, PDF p. 4", note: "f_w3 = 1.0007 + 3.46e-6 P (equation 7c)"}
```

## Enhancement factor
In moist air the saturation vapour pressure is that of pure water times an enhancement factor f (equations 1
and 2). The factor is a weak function of temperature and pressure, about half a per cent at sea level
(PDF p. 3). Equation 6 is f = 1 + A + P[B + C(T + D + EP)²], with Table 3's coefficients (PDF p. 4 / printed 1530):
- f_w1 is the constant 1.004, for pressures above 800 mb.
- f_w2 is the constant 1.0034, usable from sea level to 200 mb.
- f_w3 is 1.0007 + 3.46 × 10⁻⁶ P.
- f_w4 and f_w5 add terms in temperature.

## Recommendations
These are in section 6 (PDF pp. 5-6 / printed 1531-1532). For general use the author recommends e_w1, e_i2,
f_w3 and f_i3, and he prints them combined as equation 8. Where accuracy matters more, he recommends e_w4,
e_i3, f_w4 and f_i4. Where computation must be simple, he recommends f_1 or f_2. He warns that the
coefficients were truncated as far as the fit allowed, and should not be truncated further.

## Pharmacodynamics and end points
None: a physical-chemistry note.

## Covariates
None. Temperature, and pressure for the enhancement factor.

## Caveats
- **The fit was judged against Wexler's formulation, not against measurements.** Wexler's own uncertainty is a
  few tens of ppm for water, so the curves' 0.05-0.2% errors dominate.
- **Fig. 1 plots each curve's error over −40 to 50 °C** (PDF p. 4). Read off the figure, between 28 and 38 °C
  e_w2's error is about −0.02 to −0.03%, and e_w1's runs from about −0.05% at 28 °C to about 0 near 37 °C.
- **The archived copy is a scan with an OCR text layer.** Every number above was read on the page images.

## Used by stanpumpR
The context file lists no locations, because the paper had not yet been filed when the repository cited it.
The repository cites it at:
- `R/altitude.R:231-266`, `BUCK_WATER_VAPOUR` and `waterVapourPressure()`. These use equation 3a with curve
  e_w2, scaled so that 37 °C is exactly 47 Torr. `R/altitude.R:68` and `:323` quote it.
- `tests/testthat/test-gas-metabolism.R:266-281`, which pins the coefficients, Table 1's values and the scaled
  pressures.
- `docs/gas-engine-mathematics.tex:1007-1019` and `docs/gas-engine-physiology.tex:1215-1220`, which state the
  equation.
- `docs/gas-engine-expansion-mathematics.md:54-57` and `:245`, the planning draft.
- `docs/gas-engine-expansion.md:179` and `:228`.

## Verification against stanpumpR
All numbers checked on the page images and recomputed with Python. Wexler's equation 5a was evaluated as printed.

- **The coefficients** (`R/altitude.R:251`, `c(a = 6.1121, b = 17.368, c = 238.88)`): these are Table 2's
  e_w2 exactly. **matches**
- **"0 to 50 C with a largest relative error of 0.05%"** (`R/altitude.R:235-236`): Table 2 says 0.05 (50).
  **matches**
- **"e_w1 (17.502, 240.97; -20 to 50 C, 0.20%) for general use"** (`R/altitude.R:240-241`): Table 2 and
  section 6 agree. Section 6 also recommends e_w4 where greater accuracy is wanted, which the code does not
  mention. **matches**
- **"e_w2 is the closer over the slider's 28 to 38 C"** (`R/altitude.R:241-242`):
  - (derived, against equation 5a) Over 28-38 °C, e_w2's largest error is 0.030% (at 32 °C) and e_w1's is
    0.047% (at 28 °C), so e_w2 is the closer by the paper's own minimax measure.
  - From about 33 °C upward e_w1 is the closer pointwise: +0.008% at 37 °C against e_w2's −0.025%.
  - After the scaling to 47 Torr at 37 °C only the shape of the curve matters. At 28 °C the two scaled curves
    differ by about 0.05%, far below anything the engine shows.
  - **matches**
- **"about 1.004 at one atmosphere"**, the enhancement factor not applied (`R/altitude.R:243-245`): f_w1 is
  1.004 (Table 3), and Table 1's f at 1000 mb is 1.0039-1.0047 over 0-40 °C. **matches**
- **"47.09 Torr at 37 C"** (`R/altitude.R:245`; the test at `test-gas-metabolism.R:276`): (derived) e_w2 at
  37 °C is 62.777 mb, which is 47.087 Torr. Wexler gives 47.099 Torr. **matches**
- **Table 1's values in the test** (`test-gas-metabolism.R:278`, 23.385, 42.452 and 73.813 mb at 20, 30 and
  40 °C): Table 1 prints exactly these. (Derived) e_w2 reproduces them within 0.006, 0.03 and 0.015%.
  **matches**
- **The scaled values, 28.3, 35.6 and 49.6 Torr at 28, 32 and 38 °C** (`R/altitude.R:259`, the test's
  28.304, 35.608 and 49.623, both LaTeX documents): (derived) 47 × e_w2(T)/e_w2(37) gives 28.30, 35.61 and
  49.62. **matches**
- **The planning draft, `docs/gas-engine-expansion-mathematics.md:54-57`: discrepancy.**
  - It displays an equation with coefficients 18.678, 234.5 and 257.14, scaled by 47/47.103. That equation is
    **not in this paper**: no row of Table 2 has those coefficients, and e_w4, the nearest form, has 18.729,
    257.87 and 227.3.
  - The draft's next sentence says the build used e_w2 instead. Its line 245 says the displayed equation is
    superseded.
  - The leftover number is wrong for e_w2: the draft says "scaled by 0.9978", but e_w2 needs 47/47.087 =
    0.99815, as `test-gas-metabolism.R:275` says ("the scaling is 0.2%").
  - The code is unaffected.
- **`docs/gas-engine-expansion.md:228`**: it says Buck 1981 "is not yet in the archive". It was filed on
  2026-12-07 as this card's PDF, so the sentence is now stale.
- Both documentation lines are corrected in the pull request that lands this card (#1226).
