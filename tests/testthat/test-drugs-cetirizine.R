# Cetirizine (R/modelSelection.R's cetirizine group): Pitsiu 2004 for children
# (R/drugs_cetirizinePitsiu.R) and, for adults, a model derived from the FDA
# review of intravenous cetirizine (R/drugs_cetirizineFDA.R).
events <- data.frame(Time = numeric(0), Event = character(0))
expm <- function(M) {
  e <- eigen(M)
  Re(e$vectors %*% diag(exp(e$values), nrow(M)) %*% solve(e$vectors))
}
# absorption, central, peripheral; per minute; amounts in mg
cetirizineSystem <- function(d) {
  k10 <- d$cl1 / d$v1; k12 <- d$cl2 / d$v1; k21 <- if (d$cl2 > 0) d$cl2 / d$v2 else 0
  matrix(c(-d$ka_PO, 0, 0,
           d$ka_PO, -(k10 + k12), k21,
           0, k12, -k21), 3, byrow = TRUE)
}

test_that("the adult model reproduces the five numbers it was derived from", {
  d <- cetirizineFDA(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  src <- CETIRIZINE_FDA_SOURCE
  M <- cetirizineSystem(d)
  ngml <- function(x) x[2] / d$v1 * 1000
  # 10 mg over 1.25 min, read at 0.03 h
  inj <- src$injection * 60
  Mi <- rbind(cbind(M, c(0, src$dose / inj, 0)), 0)
  x <- expm(Mi * inj) %*% c(0, 0, 0, 1)
  x <- expm(M * (src$ivTmax * 60 - inj)) %*% x[1:3]
  expect_equal(ngml(x), src$ivCmax, tolerance = 0.002)
  expect_equal(src$dose / (d$cl1 * 60) * 1000, src$ivAuc, tolerance = 0.001)
  expect_equal(src$dose * d$bioavailability_PO / (d$cl1 * 60) * 1000, src$oralAuc,
               tolerance = 0.001)
  t <- 1:360
  oral <- vapply(t, function(s) ngml(expm(M * s) %*% c(src$dose * d$bioavailability_PO, 0, 0)), 0)
  expect_equal(max(oral), src$oralCmax, tolerance = 0.002)
  expect_equal(t[which.max(oral)] / 60, src$oralTmax, tolerance = 0.02)
  beta <- min(abs(eigen(M[2:3, 2:3])$values))
  expect_equal(log(2) / beta / 60, src$halfLife, tolerance = 0.001)
  # checks not used in the derivation: Vss 0.48 L/kg against the old label's 0.45
  expect_equal((d$v1 + d$v2) / 70, 0.48, tolerance = 0.01)
})

test_that("the engine draws the adult model's oral and intravenous curves exactly", {
  d <- getDrugPK("cetirizine", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  M <- cetirizineSystem(d)
  for (u in c("mg PO", "mg")) {
    r <- simulateDrugsWithCovariates(data.frame(Drug = "cetirizine", Time = 0, Dose = 10, Units = u),
                                     events, 70, 170, 35, "male", 24 * 60, FALSE, adjustToFFM = FALSE)
    w <- r$cetirizine$wide
    x0 <- if (u == "mg") c(0, 10, 0) else c(10 * d$bioavailability_PO, 0, 0)
    t <- w$Time[w$Time > 0]
    ref <- vapply(t, function(s) (expm(M * s) %*% x0)[2] / d$v1 * 1000, 0)
    expect_lt(max(abs(w$Plasma[w$Time > 0] - ref)) / max(ref), 1e-6)
  }
})

test_that("10 mg once daily: no accumulation, the label's 311 ng/mL peak", {
  r <- simulateDrugsWithCovariates(data.frame(Drug = "cetirizine", Time = 0, Dose = 10,
                                              Units = "mg PO qd"),
                                   events, 70, 170, 35, "male", 10 * 1440, FALSE,
                                   adjustToFFM = FALSE)
  w <- r$cetirizine$wide
  peak <- max(w$Plasma[w$Time >= 9 * 1440])
  expect_equal(round(peak), 338)
  expect_lt(abs(peak / 311 - 1), 0.10)
})

test_that("Pitsiu 2004: Table 5's typical values", {
  tab <- data.frame(age = c(0.5, 2, 6, 7, 12),
                    clM = c(0.83, 1.01, 1.49, 1.61, 2.21),
                    clF = c(0.65, 0.83, 1.31, 1.43, 2.03),
                    v = c(4.71, 6.84, 12.5, 13.9, 21.0),
                    tM = c(3.9, 4.7, 5.8, 6.0, 6.6),
                    tF = c(5.0, 5.7, 6.6, 6.7, 7.2))
  for (i in seq_len(nrow(tab))) {
    m <- cetirizinePitsiu(20, 110, tab$age[i], "male")$PK$default
    f <- cetirizinePitsiu(20, 110, tab$age[i], "female")$PK$default
    expect_equal(round(m$cl1 * 60, 2), tab$clM[i])
    expect_equal(round(f$cl1 * 60, 2), tab$clF[i])
    expect_equal(m$v1, tab$v[i], tolerance = 0.005)
    expect_equal(round(log(2) * m$v1 / (m$cl1 * 60), 1), tab$tM[i])
    expect_equal(round(log(2) * f$v1 / (f$cl1 * 60), 1), tab$tF[i])
    expect_equal(m$ka_PO * 60, 2.14 + m$cl1 / m$v1 * 60, tolerance = 1e-12)
  }
  # age is the size covariate: weight and the switch change nothing
  expect_equal(cetirizinePitsiu(10, 90, 4, "male")$PK, cetirizinePitsiu(30, 120, 4, "male", FALSE)$PK)
  expect_gt(cetirizinePitsiu(3, 50, 0, "female")$PK$default$cl1, 0)
})

test_that("the group: Pitsiu to 15 years, the adult model from 15, and it says so", {
  expect_identical(selectModel("cetirizine", 0.2, 6)$model, "cetirizinePitsiu")
  expect_identical(selectModel("cetirizine", 7, 25)$model, "cetirizinePitsiu")
  expect_identical(selectModel("cetirizine", 15, 50)$model, "cetirizinePitsiu")
  # at the tie, a child heavier than Pitsiu's heaviest (53 kg) is nearer the adults
  expect_identical(selectModel("cetirizine", 15, 55)$model, "cetirizineFDA")
  expect_identical(selectModel("cetirizine", 16, 60)$model, "cetirizineFDA")
  expect_identical(selectModel("cetirizine", 40, 70)$model, "cetirizineFDA")
  child <- cetirizine(25, 125, 7, "female")
  expect_identical(child$modelChosen, "cetirizinePitsiu")
  expect_equal(child$PK, cetirizinePitsiu(25, 125, 7, "female")$PK)
  expect_match(child$reference, "chose Pitsiu 2004", fixed = TRUE)
  adult <- cetirizine(70, 170, 35, "male", adjustToFFM = FALSE)
  expect_identical(adult$modelChosen, "cetirizineFDA")
  expect_equal(adult$PK, cetirizineFDA(70, 170, 35, "male", adjustToFFM = FALSE)$PK)
})

test_that("body size: the adult model's values at the reference man, scaled with the switch on", {
  off <- cetirizineFDA(100, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(off$cl1 * 60, 3.713)
  expect_equal(c(off$v1, off$v2), c(8.33, 25.41))
  ref <- cetirizineFDA(70, 170, 35, "male")$PK$default
  expect_equal(ref$cl1 * 60, 3.713, tolerance = 1e-9)
  small <- cetirizineFDA(50, 160, 35, "female")$PK$default
  expect_lt(small$v1, ref$v1)
  expect_lt(small$cl1, ref$cl1)
})
