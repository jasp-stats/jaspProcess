context("Library: Presumed Media Influence")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

# This linear mediation model has the same path estimates as two OLS
# regressions. Replay the seeded row indices, then compute the bias-corrected
# percentile intervals on the normal-quantile scale used by lavaan.
mediaInfluenceIntervals <- function(data, draws) {
  paths <- function(d) {
    direct <- unname(lm.fit(cbind(1, d[, 3], d[, 2]), d[, 1])$coefficients)
    condition <- unname(lm.fit(cbind(1, d[, 3]), d[, 2])$coefficients[2])
    c(direct = direct[2], mediator = direct[3], condition = condition,
      indirect = direct[3] * condition)
  }

  expect_equal(nrow(draws), 1000L)
  expect_identical(as.integer(attr(draws, "seed")), 265508662L)
  withr::local_preserve_seed()
  set.seed(attr(draws, "seed"), sample.kind = "Rejection")
  samples <- replicate(nrow(draws), paths(data[sample.int(nrow(data), replace = TRUE), ]))
  keep <- !seq_len(nrow(draws)) %in% attr(draws, "error.idx")
  expect_identical(keep, complete.cases(draws))
  samples <- samples[, keep, drop = FALSE]
  expect_lt(max(abs(t(samples[1:3, ]) - draws[keep, 1:3])), 1e-5)

  estimate <- paths(data)
  z <- qnorm(seq_len(sum(keep)) / (sum(keep) + 1))
  vapply(names(estimate), function(path) {
    values <- samples[path, ]
    bias <- qnorm(mean(values < estimate[path]))
    approx(z, sort(values), xout = 2 * bias + qnorm(c(.025, .975)))$y
  }, numeric(2))
}

test_that("ClassicProcess results match", {

  # Keep the actual fit so the independent check can omit precisely the
  # bootstrap replicates that failed to converge on this platform.
  bootstrap <- jaspProcess:::.procBootstrap
  observed <- new.env()
  testthat::local_mocked_bindings(.procBootstrap = function(fittedModel, samples) {
    fit <- bootstrap(fittedModel, samples)
    observed$draws <- fit@boot$coef
    observed$data <- fit@Data@X[[1L]]
    fit
  }, .package = "jaspProcess")

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Presumed Media Influence.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspProcess::ClassicProcess(
          data = NULL,
          version = "0.97.1",
          bootstrapCiType = "percentileBiasCorrected",
          covariates = ~ MediaInfluence,
          dependent = ~ Intention,
          errorCalculationMethod = "bootstrap",
          factors = ~ Condition,
          independentCovariancesForAllModels = FALSE,
          meanCenteredModeration = FALSE,
          moderationProbes = list(list(value = "16"), list(value = "50"), list(value = "84")),
          moderationProbesMeanSD = list(list(value = "-1"), list(value = "0"), list(value = "1")),
          processModels = list(list(independentCovariances = FALSE, name = "Model 1", processRelationships = list(list(processDependent = list(types = "unknown", value = "Intention"), processIndependent = list(types = "unknown", value = "Condition"), processType = "mediators", processVariable = list(types = "unknown", value = "MediaInfluence"), value = "#")), totalEffects = FALSE)),
          rSquared = FALSE))

  ci <- mediaInfluenceIntervals(observed$data, observed$draws)

  table <- results[["results"]][["modelSummaryTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(850.056505378458, 864.11742715532, 0, "Model 1", 123, 4, -420.028252689229
    ))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Front", ci[1, "direct"], ci[2, "direct"], 0.254354190854381,
     "Condition", "Intention", "", "<unicode>", "", 0.314121438529206,
     0.252683538228636, 1.00661164014663, "Front", 0.00162376506658038,
     0.541710877338703, 0.241335464318033, "Condition", "MediaInfluence",
     "Intention", "<unicode>", "<unicode>", 0.0571954301900535, 0.126897488658069,
     1.90181434534392))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(ci[1, "direct"], ci[2, "direct"], 0.254354190854381, "ConditionFront",
     "<unicode>", 0.314121438529206, "Intention", 0.252683538228636,
     1.00661164014663, ci[1, "mediator"], ci[2, "mediator"], 0.506448483428324,
     "MediaInfluence", "<unicode>", 1.26843535008803e-07, "Intention",
     0.0958574759154692, 5.28334883212374, ci[1, "condition"], ci[2, "condition"],
     0.476525198938992, "ConditionFront", "<unicode>", 0.0415039592549182,
     "MediaInfluence", 0.233767264478372, 2.03845991868156))

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_conceptual-path-plot")

})

