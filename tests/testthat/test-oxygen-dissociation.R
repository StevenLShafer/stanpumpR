# The oxygen dissociation curve of Dash, Korman and Bassingthwaighte 2016, at
# the blood's own pH, carbon dioxide and temperature, Dash's dissolved
# oxygen, and the arterial oxygen as read in vivo and at 37 C (the seventh
# piece of the gas engine expansion, docs/gas-engine-expansion.md;
# R/arterialOxygen.R).

test_that("P50 is Dash's: 26.8 mmHg at standard, lower cold, alkaline or with less carbon dioxide", {
  expect_equal(oxygenP50(), 26.8)
  # The mathematics' section 8.2: 20.6 at 32 C and 16.8 at 28 C
  expect_equal(oxygenP50(temperature = 32), 20.58, tolerance = 1e-3)
  expect_equal(oxygenP50(temperature = 28), 16.76, tolerance = 1e-3)
  # Equation 9d, term by term at 32 C
  expect_equal(oxygenP50(temperature = 32), 26.8 + 1.435 * -5 + 0.04163 * 25 + 6.86e-4 * -125)
  # Equation 9a: the red cell's pH, 0.795 of the plasma's change
  x <- 0.795 * (7.2 - 7.4)
  expect_equal(oxygenP50(pH = 7.2), 26.8 - 25.535 * x + 10.646 * x^2 - 1.764 * x^3)
  expect_gt(oxygenP50(pH = 7.2), 26.8)
  expect_lt(oxygenP50(pH = 7.6), 26.8)
  # Equation 9b
  expect_equal(oxygenP50(pco2 = 60), 26.8 + 0.1273 * 20 + 1.083e-4 * 400)
  # Equation 10: the three multiply
  expect_equal(oxygenP50(7.2, 60, 32),
               oxygenP50(pH = 7.2) * oxygenP50(pco2 = 60) * oxygenP50(temperature = 32) / 26.8^2)
  # The fixed-acid Bohr coefficient, about -0.33 in plasma terms (section 8.2)
  bohr <- (log10(oxygenP50(pH = 7.45)) - log10(oxygenP50(pH = 7.35))) / 0.1
  expect_equal(bohr, -0.33, tolerance = 0.03)
})

test_that("the saturation is Dash's Hill curve, and Severinghaus's at standard conditions", {
  expect_equal(oxygenSaturation(26.8), 0.5)
  expect_equal(oxygenSaturation(0), 0)
  expect_equal(oxygenSaturation(-5), 0)
  # Equation 11's exponent and equation 6
  n <- 2.82 - 1.20 * 10^(-40 / 29.25)
  expect_equal(oxygenSaturation(40), (40 / 26.8)^n / (1 + (40 / 26.8)^n))
  # Dash's standard arterial point: 97.2% at 100 mmHg (2010, Table 1)
  expect_equal(oxygenSaturation(100), 0.972, tolerance = 5e-3)
  # The engine's curve until 2026-11-29, within 0.003 over the whole range
  p <- c(5, 10, 20, 26.8, 40, 60, 80, 100, 150, 300, 600)
  expect_lt(max(abs(oxygenSaturation(p) - oxygenSaturationSeveringhaus(p))), 0.003)
  # Cold, alkaline blood holds more at the same tension
  expect_gt(oxygenSaturation(40, temperature = 32), oxygenSaturation(40))
  expect_gt(oxygenSaturation(40, pH = 7.6), oxygenSaturation(40))
  expect_lt(oxygenSaturation(40, pH = 7.2, pco2 = 60), oxygenSaturation(40))
  # Monotonic at any condition
  for (t in c(28, 37)) for (h in c(7.1, 7.7))
    expect_true(all(diff(oxygenSaturation(seq(1, 700, by = 3), h, 40, t)) > 0))
})

test_that("the dissolved oxygen is Dash and Bassingthwaighte's", {
  # 0.81 of blood is water at a haematocrit of 45%; 1.46e-6 M/mmHg; 22.256
  # L/mol: their 0.26 mL/dL at 100 mmHg
  expect_equal(oxygenDissolved(), 0.81 * (1.37e-6 / 0.94) * 22.256 * 100, tolerance = 2e-3)
  expect_equal(100 * oxygenDissolved(), 0.26, tolerance = 0.02)
  # More plasma, more water; colder, more soluble
  expect_gt(oxygenDissolved(7), oxygenDissolved(15))
  expect_gt(oxygenDissolved(15, 32), oxygenDissolved(15, 37))
  expect_equal(oxygenDissolved(15, 32) / oxygenDissolved(15, 37),
               (1.37 + 0.0137 * 5 + 0.00058 * 25) / 1.37)
  # Content: 1.34 mL/g on the haemoglobin (Shafer, 2026-11-28, point 8) and
  # the dissolved
  expect_equal(oxygenContent(100), 1.34 * 15 * oxygenSaturation(100) + oxygenDissolved() * 100)
  expect_equal(oxygenContent(100), 19.88, tolerance = 1e-3)
})

test_that("a content is turned back into its tension, on the blood's own curve", {
  for (case in list(list(7.4, 40, 37), list(7.2, 60, 37), list(7.55, 25, 32), list(7.6, 20, 28)))
    for (hb in c(7, 15)) {
      p <- c(20, 45, 80, 150, 500)
      content <- oxygenContent(p, hb, case[[1]], case[[2]], case[[3]])
      back <- oxygenTensionOfContent(content, hb, upper = 800, pH = case[[1]],
                                     pco2 = case[[2]], temperature = case[[3]])
      expect_equal(back, p, tolerance = 1e-7)
    }
  expect_equal(oxygenTensionOfContent(0), 0)
  expect_equal(oxygenTensionOfContent(-1), 0)
})

test_that("the arterial oxygen is in vivo, and as a blood gas machine reads it at 37 C", {
  alveolar <- 110 / (GAS_ALVEOLAR_TORR / 100)
  warm <- arterialOxygen(alveolar, shunt = 0.1, Qco = 5, VO2 = 0.245)
  # At 37 C the two are one
  expect_equal(warm$PaO2at37, warm$PaO2)
  expect_equal(names(warm), c("PAO2", "PaO2", "SaO2", "PaO2at37", "arterial"))
  # Cooled to 32 C, alpha-stat: the blood reads pH 7.4 and 40 mmHg at 37 C,
  # 7.474 and 32.1 in vivo
  cold <- arterialOxygen(alveolar, shunt = 0.1, Qco = 5, VO2 = 0.245 * 2^-0.5,
                         pH = 7.4 + 0.0147 * 5, pco2 = 40 / 10^(0.019 * 5), temperature = 32,
                         pH37 = 7.4, pco237 = 40)
  # Warmed in the machine the same blood, with the same content, reads a
  # higher tension
  expect_gt(cold$PaO2at37, cold$PaO2 + 10)
  expect_equal(oxygenContent(cold$PaO2at37, 15, 7.4, 40, 37),
               oxygenContent(cold$PaO2, 15, 7.4 + 0.0147 * 5, 40 / 10^(0.019 * 5), 32),
               tolerance = 1e-8)
  # Without a shunt the arterial is the alveolar in vivo, at any temperature
  none <- arterialOxygen(alveolar, shunt = 0, Qco = 5, VO2 = 0.245, temperature = 32,
                         pH = 7.47, pco2 = 32, pH37 = 7.4, pco237 = 40)
  expect_identical(none$PaO2, none$PAO2)
  expect_gt(none$PaO2at37, none$PaO2)
  # Acidosis lowers the saturation a tension carries
  acid <- arterialOxygen(alveolar, shunt = 0.1, Qco = 5, VO2 = 0.245, pH = 7.2, pco2 = 60)
  expect_lt(acid$SaO2, warm$SaO2)
})

test_that("a run reads the curve at its own carbon dioxide, pH and temperature", {
  d <- data.frame(Drug = c("oxygen", "air", "ventilation"), Time = 0, Dose = c(0, 6, 6))
  run <- function(...) simulateGases(d, weight = 70, height = 170, age = 35, sex = "male",
                                     maximum = 60, ...)
  sim <- run()
  a <- gasArterialOxygen(sim)
  co2 <- gasCarbonDioxide(sim)
  n <- nrow(a)
  expect_equal(a$PaO2at37, a$PaO2)
  expect_equal(a$SaO2[n], 100 * oxygenSaturation(a$PaO2[n], co2$pH[n], co2$PaCO2[n], 37))
  # More bicarbonate, more alkaline, more held at the same content: a lower
  # tension, and no gas moved
  more <- run(bicarbonate = 32)
  # (since the venous oxygen store, 2026-12-02, the pH moves the oxygen the
  # blood takes from the lungs while it is changing, and through the summed
  # uptake every gas a very little: no longer to the last digit)
  for (g in names(sim$state)) expect_equal(more$state[[g]], sim$state[[g]], tolerance = 1e-3)
  expect_lt(gasArterialOxygen(more)$PaO2[n], a$PaO2[n])
  # Cooled: lower in vivo than as read at 37 C
  cold <- gasArterialOxygen(run(temperature = 32))
  expect_gt(cold$PaO2at37[n], cold$PaO2[n] + 15)
  # GasMan's mode has no carbon dioxide state: the standard curve
  asStated <- run(volumeConversion = FALSE, shunt = 0.1)
  b <- gasArterialOxygen(asStated)
  expect_equal(b$SaO2[n], 100 * oxygenSaturation(b$PaO2[n]))
})
