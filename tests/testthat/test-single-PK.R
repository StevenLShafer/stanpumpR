test_that("getDrugPK passes smoke tests and can generate a plot", {
  maximum <- 60
  plotRecovery <- FALSE

  doseTable <- data.frame(
    Drug = c("remifentanil", "remifentanil", "remifentanil"),
    Time = c(0, 0, 30),
    Dose = c(60, 0.15, 0),
    Units = c("mcg", "mcg/kg/min", "mcg/kg/min")
  )

  eventTable <- data.frame(Time = double(), Event = character())

  PK <- getDrugPK(
    drug = "remifentanil",
    weight = 70,
    height = 170,
    age = 50,
    sex = "male",
    getDrugDefaults("remifentanil")
  )

  output <- simCpCe(doseTable, eventTable, PK, maximum, plotRecovery)
  results <- output["results"][["results"]]
  cpce <- results[results$Site == "Plasma" | results$Site == "Effect Site", ]

  g <- ggplot2::ggplot(cpce, ggplot2::aes(x=Time, y=Y, group=Site, color=Site)) +
    ggplot2::geom_line() +
    ggplot2::xlab('Time (minutes)') +
    ggplot2::ylab('Concentration (ng/ml)')
  expect_no_error(print(g))
})
