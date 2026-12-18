# General integration tests for Classic Process analysis

test_that("Error handling works - observations", {
  options <- getOptionsClassical()
  options$covariates <- list("contGamma", "debNaN")
  options$factors <- list()
  options$processModels <- list(getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "moderators", processVariable = "debNaN"))))
  set.seed(1)
  # The form already refuses a covariate without numeric values, before the analysis checks the observations
  expect_error(jaspTools::runAnalysis("ClassicProcess", "debug.csv", options), "Minimum number of numeric values")

  options$covariates <- list("contGamma")
  options$factors <- list("debNaN")
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  expect_identical(results[["status"]], "validationError", label = "Observations check")
})

test_that("Error handling works - variance", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "debSame")
  options$factors <- list()
  options$processModels <- list(getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "moderators", processVariable = "debSame"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  expect_identical(results[["status"]], "validationError", label = "Variance check")
})

test_that("Error handling works - infinity", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "debInf")
  options$factors <- list()
  options$processModels <- list(getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "moderators", processVariable = "debInf"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  expect_identical(results[["status"]], "validationError", label = "Infinity check")
})

test_that("Error handling works - covariance", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("debCollin1", "debCollin2")
  options$processModels <- list(getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "debCollin1",
              processType = "moderators", processVariable = "debCollin2"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  expect_identical(results[["status"]], "validationError", label = "Covariance check")
})

get_fac_df <- function() {
  df <- data.frame(
    contNormal = rnorm(100),
    contcor1 = rnorm(100),
    facThree = cut(rnorm(100), breaks = 3, labels = c("A", "B", "C")),
    facTwo = sample(c("D", "E"), 100, replace = TRUE)
  )
  return(df)
}

test_that("Factors with more than two levels work", {
  set.seed(1)
  df <- get_fac_df()

  options <- getOptionsClassical()
  options$covariates <- list("contcor1")
  options$factors <- list("facThree")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "facThree", processType = "moderators",
                                                                      processVariable = "contcor1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "factors-with-more-than-two-levels-work-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "factors-with-more-than-two-levels-work-model-1-covariances")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "factors-with-more-than-two-levels-work-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "factors-with-more-than-two-levels-work-model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "factors-with-more-than-two-levels-work-model-1-total-effects")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-facThree")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-facThree")
})

test_that("Interactions between three-level and two-level factors work", {
  set.seed(1)
  df <- get_fac_df()

  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contcor1")
  options$factors <- list("facTwo", "facThree")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "facThree", processType = "moderators",
                                                                      processVariable = "facTwo"))))

  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "interactions-between-three-level-and-two-level-factors-work-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "interactions-between-three-level-and-two-level-factors-work-model-1-covariances")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-three-level-and-two-factors-work-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-three-level-and-two-factors-work-model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-three-level-and-two-factors-work-model-1-total-effects")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-facThree-int-facTwo")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-facThree-int-facTwo")
})

test_that("Interactions between two-level and three-level factors work", {
  set.seed(1)
  df <- get_fac_df()
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contcor1")
  options$factors <- list("facTwo", "facThree")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "facTwo", processType = "moderators",
                                                                      processVariable = "facThree"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "interactions-between-two-level-and-three-level-factors-work-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-two-level-and-three-level-factors-work-model-1-covariances")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-two-level-and-three-factors-work-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-two-level-and-three-factors-work-model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "interactions-between-two-level-and-three-factors-work-model-1-total-effects")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-facTwo-int-facThree")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-facTwo-int-facThree")
})

test_that("Moderated moderation with three-level factor works", {
  set.seed(1)
  df <- get_fac_df()
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contcor1")
  options$factors <- list("facTwo", "facThree")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "facTwo", processType = "moderators",
                                                                      processVariable = "facThree"), list(processDependent = "contNormal",
                                                                      processIndependent = "facThree", processType = "moderators",
                                                                      processVariable = "contcor1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "moderated-moderation-with-three-level-factor-works-model-summary")

	snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
	table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-moderation-with-three-level-factor-works-model-1-covariances")

	snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
	table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-moderation-with-three-level-factor-works-model-1-mediation-effects")

	snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
	table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-moderation-with-three-level-factor-works-model-1-path-coefficients")

	snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
	table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-moderation-with-three-level-factor-works-model-1-total-effects")

	plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-mod-mod-facThree")

	plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-mod-mod-facThree")
})

checkTables <- function(results1, results2) {
  table1 <- results1[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]][["data"]]
  table2 <- results2[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]][["data"]]
  expect_equal(table1, table2)

  table1 <- results1[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  table2 <- results2[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  expect_equal(table1, table2)

  table1 <- results1[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  table2 <- results2[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  expect_equal(table1, table2)

  table1 <- results1[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]][["data"]]
  table2 <- results2[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]][["data"]]
  expect_equal(table1, table2)
}

test_that("Mean-centering works", {
  N <- 100

  set.seed(1)
  df <- data.frame(x = rnorm(N, 1, 2), y = rnorm(N), w = rnorm(N, 3, 4))

  options <- getOptionsClassical()
  options$dependent <- "y"
  options$covariates <- list("x", "w")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- TRUE

  options$processModels <- list(getProcessModel(list(list(processDependent = "y",
                                                                      processIndependent = "x", processType = "moderators",
                                                                      processVariable = "w"))))
  set.seed(1)
  results1 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  df$x <- scale(df$x, scale = FALSE)
  df$w <- scale(df$w, scale = FALSE)

  options$meanCenteredModeration <- FALSE

  set.seed(1)
  results2 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  checkTables(results1, results2)
})

test_that("Mean-centering works - missing values/listwise", {
  N <- 100

  set.seed(1)
  df <- data.frame(x = rnorm(N, 1, 2), y = rnorm(N), w = rnorm(N, 3, 4))

  df$x[1:10] <- NA
  df$y[11:20] <- NA
  df$w[21:30] <- NA

  options <- getOptionsClassical()
  options$dependent <- "y"
  options$covariates <- list("x", "w")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- TRUE
  options$naAction <- "listwise"

  options$processModels <- list(getProcessModel(list(list(processDependent = "y",
                                                                      processIndependent = "x", processType = "moderators",
                                                                      processVariable = "w"))))
  set.seed(1)
  results1 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  df$x[complete.cases(df)] <- scale(df$x[complete.cases(df)], scale = FALSE)
  df$w[complete.cases(df)] <- scale(df$w[complete.cases(df)], scale = FALSE)

  options$meanCenteredModeration <- FALSE

  set.seed(1)
  results2 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  checkTables(results1, results2)
})

test_that("Mean-centering works - missing values/fiml", {
  N <- 100

  set.seed(1)
  df <- data.frame(x = rnorm(N, 1, 2), y = rnorm(N), w = rnorm(N, 3, 4))

  df$x[1:10] <- NA
  df$y[11:20] <- NA
  df$w[21:30] <- NA

  options <- getOptionsClassical()
  options$dependent <- "y"
  options$covariates <- list("x", "w")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- TRUE

  options$processModels <- list(getProcessModel(list(list(processDependent = "y",
                                                                      processIndependent = "x", processType = "moderators",
                                                                      processVariable = "w"))))
  set.seed(1)
  results1 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  df$x <- scale(df$x, scale = FALSE)
  df$w <- scale(df$w, scale = FALSE)

  options$meanCenteredModeration <- FALSE

  set.seed(1)
  results2 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  checkTables(results1, results2)
})

test_that("Mean-centering works - moderated moderation", {
  N <- 100

  set.seed(1)
  df <- data.frame(x = rnorm(N, 1, 2), y = rnorm(N), w = rnorm(N, 3, 4), z = rnorm(N, 3, 4))

  options <- getOptionsClassical()
  options$dependent <- "y"
  options$covariates <- list("x", "w")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- TRUE

  options$processModels <- list(getProcessModel(list(list(processDependent = "y",
                                                                      processIndependent = "x", processType = "moderators",
                                                                      processVariable = "w"))))
  set.seed(1)
  results1 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  df$x <- scale(df$x, scale = FALSE)
  df$w <- scale(df$w, scale = FALSE)
  df$z <- scale(df$z, scale = FALSE)

  options$meanCenteredModeration <- FALSE

  set.seed(1)
  results2 <- jaspTools::runAnalysis("ClassicProcess", df, options)

  checkTables(results1, results2)
})

test_that("Bootstrapping works", {
  options <- getOptionsClassical()
  options$errorCalculationMethod <- "bootstrap"
  options$bootstrapSamples <- 500
  options$bootstrapCiType <- "percentileBiasCorrected"
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contNormal",
                                                                                                            processIndependent = "contGamma", processType = "moderators",
                                                                                                            processVariable = "contcor1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "bootstrapping-works-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-model-1-covariances")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-model-1-total-effects")
})

test_that("Bootstrapping works (percentile interval)", {
  options <- getOptionsClassical()
  options$errorCalculationMethod <- "bootstrap"
  options$bootstrapSamples <- 500
  options$bootstrapCiType <- "percentile"
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contNormal",
                                                                                                            processIndependent = "contGamma", processType = "moderators",
                                                                                                            processVariable = "contcor1"))))

  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "bootstrapping-works-percentile-interval-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-percentile-interval-model-1-covariances")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-percentile-interval-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-percentile-interval-model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "bootstrapping-works-percentile-interval-model-1-total-effects")
})

test_that("Set seed makes bootstrapped estimates and local tests reproducible", {
  options <- getOptionsClassical()
  options$errorCalculationMethod <- "bootstrap"
  options$bootstrapSamples <- 500
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contNormal",
                                                                                                            processIndependent = "contGamma", processType = "moderators",
                                                                                                            processVariable = "contcor1"))))
  options$processModels[[1]]$localTests <- TRUE
  options$processModels[[1]]$localTestBootstrap <- TRUE
  options$processModels[[1]]$localTestBootstrapSamples <- 500

  # Run with a different global RNG state each time; only the analysis seed can make the results agree
  getBootstrapTables <- function(globalSeed) {
    set.seed(globalSeed)
    results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
    list(
      pathCoefficients = results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]],
      localTests       = results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]][["data"]]
    )
  }

  # Without the seed option both tables follow the global RNG state (so the check below is not vacuous)
  options$setSeed <- FALSE
  unseeded1 <- getBootstrapTables(1)
  unseeded2 <- getBootstrapTables(2)
  expect_false(identical(unseeded1$pathCoefficients, unseeded2$pathCoefficients))
  expect_false(identical(unseeded1$localTests, unseeded2$localTests))

  options$setSeed <- TRUE
  options$seed <- 123
  expect_identical(getBootstrapTables(1), getBootstrapTables(2))
})

test_that("Missing values work", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "debMiss1", "debMiss30", "debMiss80")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "debMiss80",
                                                                      processIndependent = "debMiss1", processType = "mediators",
                                                                      processVariable = "contGamma"), list(processDependent = "debMiss80",
                                                                                                            processIndependent = "debMiss1", processType = "moderators",
                                                                                                            processVariable = "debMiss30"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "missing-values-work-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "missing-values-work-model-1-covariances",
	                            relativeOverrides = c(pvalue = 1e-3))

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "missing-values-work-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "missing-values-work-model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "missing-values-work-model-1-total-effects")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-missing")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-missing")
})

test_that("Not implemented Hayes models error message work", {
  modelNumber <- 20
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(), name = "Model 1"),
                                getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contNormal",
                                                                                                           processIndependent = "contGamma", processType = "moderators",
                                                                                                           processVariable = "contcor1")), name = "Model 2"))
  options$processModels[[1]]$inputType <- "inputModelNumber"
  options$processModels[[1]]$modelNumber <- modelNumber
  options$processModels[[1]]$localTests <- TRUE
  options$processModels[[2]]$localTests <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  refMsg <- jaspProcess:::.procHayesModelMsg("Model 1", modelNumber)

  msg <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)

  msg <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)

  snapshotTableNode <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 2"]][["collection"]][["localTestContainer_Model 2_localTestTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "not-implemented-hayes-models-error-message-work-model-2-local-test")

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "not-implemented-hayes-models-error-message-work-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 2"]][["collection"]][["parEstContainer_Model 2_covariancesTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "not-implemented-hayes-models-error-message-work-model-2-covariances")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 2"]][["collection"]][["parEstContainer_Model 2_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "not-implemented-hayes-models-error-message-work-model-2-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 2"]][["collection"]][["parEstContainer_Model 2_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "not-implemented-hayes-models-error-message-work-model-2-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 2"]][["collection"]][["parEstContainer_Model 2_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "not-implemented-hayes-models-error-message-work-model-2-total-effects")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 2"]][["collection"]][["pathPlotContainer_Model 2_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-error-hayes")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 2"]][["collection"]][["pathPlotContainer_Model 2_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-error-hayes")
})

test_that("No implied conditional independencies error message works", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"))))
  options$processModels[[1]]$localTests <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  refMsg <- jaspProcess:::.procNoImpliedTestsMsg()

  msg <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)


  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "no-implied-conditional-independencies-error-message-works")
})

test_that("Invalid test type error message works", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contNormal",
                                                                                                            processIndependent = "contGamma", processType = "moderators",
                                                                                                            processVariable = "facGender"))))
  options$processModels[[1]]$localTests <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  refMsg <- jaspProcess:::.procLocalTestLinearMsg()

  msg <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)


  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "invalid-test-type-error-message-works")
})

test_that("Local tests work for factors with loess test type", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contNormal",
                                                                                                            processIndependent = "contGamma", processType = "moderators",
                                                                                                            processVariable = "facGender"))))
  options$processModels[[1]]$localTests <- TRUE
  options$processModels[[1]]$localTestType <- "cis.loess"
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]]
  table <- snapshotTableNode[["data"]]
  expectClassicalProcessTable(snapshotTableNode, "local-tests-work-for-factors-with-loess-test-type")
})

test_that("Path plots for empty moderator model works", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$processModels <- list(getProcessModel(list()))
  options$processModels[[1]]$inputType <- "inputModelNumber"
  options$processModels[[1]]$modelNumber <- 91
  options$processModels[[1]]$modelNumberIndependent <- list(value = "contGamma")
  options$processModels[[1]]$modelNumberMediators <- list(value = "debCollin1")
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-empty-mod")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-empty-mod")
})

test_that("Path plot for multiple dependent variables work", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$covariates <- append(options$covariates, "debMiss1")
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contcor1",
                                                                                                            processIndependent = "facGender", processType = "mediators",
                                                                                                            processVariable = "debCollin1"), list(processDependent = "debMiss1",
                                                                                                                                                  processIndependent = "contGamma", processType = "mediators",
                                                                                                                                                  processVariable = "debCollin1"))))

  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-multi-dep")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-multi-dep")
})

test_that("R-squared table matches", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$covariates <- append(options$covariates, "debMiss1")
  options$rSquared <- TRUE

  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contcor1",
                                                                                                            processIndependent = "facGender", processType = "mediators",
                                                                                                            processVariable = "debCollin1"), list(processDependent = "debMiss1",
                                                                                                                                                  processIndependent = "contGamma", processType = "mediators",
                                                                                                                                                  processVariable = "debCollin1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["rSquaredTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "r-squared")
})

test_that("Path coefficients table with intercepts matches", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$covariates <- append(options$covariates, "debMiss1")
  options$rSquared <- TRUE

  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debCollin1"), list(processDependent = "contcor1",
                                                                                                            processIndependent = "facGender", processType = "mediators",
                                                                                                            processVariable = "debCollin1"), list(processDependent = "debMiss1",
                                                                                                                                                  processIndependent = "contGamma", processType = "mediators",
                                                                                                                                                  processVariable = "debCollin1"))))
  options$processModels[[1]]$intercepts <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "path-coefficients-table-with-intercepts",
	                            relativeOverrides = c(est = 8e-4, z = 8e-4))
})

test_that("Directed acyclic graph error message works", {
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$processModels <- list(getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "mediators", processVariable = "debCollin1"),
          list(processDependent = "contGamma", processIndependent = "debCollin1",
              processType = "directs", processVariable = ""))),
          getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "mediators", processVariable = "debCollin1")), name = "Model 2"))
  options$processModels[[1]]$localTests <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  refMsg <- jaspProcess:::.procDagMsg()

  msg <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)

  msg <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)

  msg <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]][["error"]][["errorMessage"]]
  expect_equal(msg, refMsg)
})

test_that("Incomplete Hayes configuration works", {
  modelNumber <- 5
  options <- getOptionsClassical()
  options$standardizedModelEstimates <- FALSE
  options$processModels <- list(getProcessModel(list()))
  options$processModels[[1]]$inputType <- "inputModelNumber"
  options$processModels[[1]]$modelNumber <- 5
  options$processModels[[1]]$localTests <- TRUE
  options$processModels[[1]]$modelNumberIndependent <- list(value = "contGamma")
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "conceptual-path-plot-incomplete")

	plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-incomplete")
})

test_that("Moderated mediation index works - no mediation", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1", "contcor2", "debMiss1")
  options$standardizedModelEstimates <- TRUE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "moderators",
                                                                      processVariable = "contcor1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]][["data"]]
  testthat::expect_length(table, 0)
})

test_that("Moderated mediation index works - one mediator", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1", "contcor2", "debMiss1")
  options$standardizedModelEstimates <- TRUE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "contcor1"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor1", processType = "moderators",
                                                                      processVariable = "contcor2"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-mediation-index-works-one-mediator")
})

test_that("Moderated mediation index works - two mediators", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1", "contcor2", "debMiss1")
  options$standardizedModelEstimates <- TRUE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "contcor1"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor1", processType = "moderators",
                                                                      processVariable = "contcor2"), list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "debMiss1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-mediation-index-works-two-mediators")
})

test_that("Moderated mediation index omitted - moderated moderation", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1", "contcor2", "debMiss1")
  options$standardizedModelEstimates <- TRUE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "contcor1"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor1", processType = "moderators",
                                                                      processVariable = "contcor2"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor2", processType = "moderators",
                                                                      processVariable = "debMiss1"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]][["data"]]
  testthat::expect_length(table, 0)
})

test_that("Moderated mediation index omitted - double moderation", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1", "contcor2", "debMiss1")
  options$standardizedModelEstimates <- TRUE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "contGamma", processType = "mediators",
                                                                      processVariable = "contcor1"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor1", processType = "moderators",
                                                                      processVariable = "contcor2"), list(processDependent = "contcor1",
                                                                      processIndependent = "contGamma", processType = "moderators",
                                                                      processVariable = "contcor2"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)
  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]][["data"]]
  testthat::expect_length(table, 0)
})

test_that("Moderated mediation index works - three-level factor moderator", {
  set.seed(1)
  df <- get_fac_df()
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contcor1")
  options$factors <- list("facTwo", "facThree")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "facTwo", processType = "mediators",
                                                                      processVariable = "contcor1"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor1", processType = "moderators",
                                                                      processVariable = "facThree"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-mediation-index-works-three-level-factor-moderator")
})

test_that("Moderated mediation index works - three-level factor independent", {
  set.seed(1)
  df <- get_fac_df()
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contcor1")
  options$factors <- list("facTwo", "facThree")
  options$standardizedModelEstimates <- FALSE
  options$meanCenteredModeration <- FALSE
  options$moderatedMediationIndex <- TRUE
  options$processModels <- list(getProcessModel(list(list(processDependent = "contNormal",
                                                                      processIndependent = "facThree", processType = "mediators",
                                                                      processVariable = "contcor1"), list(processDependent = "contNormal",
                                                                      processIndependent = "contcor1", processType = "moderators",
                                                                      processVariable = "facTwo"))))
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_modMedIndTable"]]
  table <- snapshotTableNode[["data"]]
	expectClassicalProcessTable(snapshotTableNode, "moderated-mediation-index-works-three-level-factor-independent")
})

test_that("Covariates do not change the node colours of the other variables in path plots", {
  # TODO run on CI once jaspSyntax keeps the variables of a Hayes configuration. Its headless form
  # empties the variable lists in inst/qml/common/InputModelNumber.qml (nested AvailableVariablesList
  # with a source), so the model is fitted without X, M and the covariates.
  skip_on_ci()
  # The palette is interpolated, so the colour of each node type depends on the
  # number of node types; covariates get a fixed colour outside the palette
  nodeFills <- function(results, plot) {
    plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][[paste0("pathPlotContainer_Model 1_", plot)]][["data"]]
    built <- ggplot2::ggplot_build(results[["state"]][["figures"]][[plotName]][["obj"]])
    # Layer 1 draws the node tiles and layer 3 the node labels, both in node order
    fills <- setNames(built$data[[1]]$fill, built$data[[3]]$label)
    return(fills[names(fills) != ""]) # drop invisible helper nodes
  }
  runModel7 <- function(covariates) {
    options <- getOptionsClassical()
    options$useColorPalette <- TRUE
    options$pathPlotsLabelLength <- 10 # full labels (the form's maximum), so that nodes can be matched across plots
    options$processModels <- list(getProcessModel(list()))
    options$processModels[[1]]$inputType <- "inputModelNumber"
    options$processModels[[1]]$modelNumber <- 7
    options$processModels[[1]]$modelNumberIndependent <- "contGamma"
    options$processModels[[1]]$modelNumberMediators <- list("debCollin1")
    options$processModels[[1]]$modelNumberModeratorW <- "contcor1"
    options$processModels[[1]]$modelNumberCovariates <- covariates
    set.seed(1)
    return(jaspTools::runAnalysis("ClassicProcess", "debug.csv", options))
  }
  resultsNoCov <- runModel7(list())
  resultsCov   <- runModel7(list("contcor2"))

  # The conceptual plot leaves covariates out
  conceptFills <- nodeFills(resultsCov, "conceptPathPlot")
  expect_identical(conceptFills, nodeFills(resultsNoCov, "conceptPathPlot"))

  # In the statistical plot, only the covariate node is added, in its own colour
  statFillsNoCov <- nodeFills(resultsNoCov, "statPathPlot")
  statFillsCov   <- nodeFills(resultsCov, "statPathPlot")
  expect_identical(statFillsCov[names(statFillsNoCov)], statFillsNoCov)
  expect_identical(unname(statFillsCov["contcor2"]), "#D9D9D9")
  expect_false("#D9D9D9" %in% conceptFills)
})

test_that("Statistical path plot with covariates works", {
  # TODO run on CI once jaspSyntax keeps the variables of a Hayes configuration. Its headless form
  # empties the variable lists in inst/qml/common/InputModelNumber.qml (nested AvailableVariablesList
  # with a source), so the model is fitted without X, M and the covariates.
  skip_on_ci()
  # Covariates sit in a row below the model, and their variances and covariances
  # are not drawn, even with those plot options on
  options <- getOptionsClassical()
  options$covariates <- list("contcor1", "contcor2", "debMiss1")
  options$statisticalPathPlotsParameterEstimates <- TRUE
  options$processModels <- list(getProcessModel(list()))
  options$processModels[[1]]$inputType <- "inputModelNumber"
  options$processModels[[1]]$modelNumber <- 4
  options$processModels[[1]]$modelNumberIndependent <- "contcor2"
  options$processModels[[1]]$modelNumberMediators <- list("contcor1")
  options$processModels[[1]]$modelNumberCovariates <- list("debMiss1", "facGender")
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "statistical-path-plot-covariates")
})

test_that("Residual plots work", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1")
  options$factors <- list()
  processModel <- getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "mediators", processVariable = "contcor1")))
  processModel$residualVsFittedPlot <- TRUE
  processModel$residualQqPlot <- TRUE
  options$processModels <- list(processModel)
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  modelPlots <- results[["results"]][["residualPlotContainer"]][["collection"]][["residualPlotContainer_Model 1"]][["collection"]]
  # One container per dependent variable: the outcome and the mediator
  expect_setequal(sapply(modelPlots, `[[`, "title"), c("contNormal", "contcor1"))

  outcomePlots <- modelPlots[[which(sapply(modelPlots, `[[`, "title") == "contNormal")]][["collection"]]
  plotName <- outcomePlots[[grep("residualVsFittedPlot$", names(outcomePlots))]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-vs-predicted-contNormal")

  plotName <- outcomePlots[[grep("residualQqPlot$", names(outcomePlots))]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-qq-plot-contNormal")
})

test_that("Residual Q-Q plot with confidence band works", {
  options <- getOptionsClassical()
  options$dependent <- "contNormal"
  options$covariates <- list("contGamma", "contcor1")
  options$factors <- list()
  processModel <- getProcessModel(list(
          list(processDependent = "contNormal", processIndependent = "contGamma",
              processType = "mediators", processVariable = "contcor1")))
  processModel$residualQqPlot <- TRUE
  processModel$qqPlotCi <- TRUE
  processModel$qqPlotCiLevel <- 0.9
  options$processModels <- list(processModel)
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", "debug.csv", options)

  modelPlots <- results[["results"]][["residualPlotContainer"]][["collection"]][["residualPlotContainer_Model 1"]][["collection"]]
  outcomePlots <- modelPlots[[which(sapply(modelPlots, `[[`, "title") == "contNormal")]][["collection"]]
  plotName <- outcomePlots[[grep("residualQqPlot$", names(outcomePlots))]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-qq-plot-ci-contNormal")
})

test_that("Not implemented Hayes model shows its error message when all models fail", {
  # Hayes configuration 19 is accepted by the form (1 to 92) but not implemented,
  # so no model can be fitted and the analysis should stop with that model's message
  set.seed(1)
  df <- data.frame(x = rnorm(50), w = rnorm(50), m = rnorm(50), y = rnorm(50))

  options <- getOptionsClassical()
  options$dependent <- "y"
  options$covariates <- list("x", "w", "m")
  options$factors <- list()
  options$processModels <- list(getProcessModel(list()))
  options$processModels[[1]]$inputType <- "inputModelNumber"
  options$processModels[[1]]$modelNumber <- 19
  options$processModels[[1]]$modelNumberIndependent <- "x"
  options$processModels[[1]]$modelNumberMediators <- list("m")
  options$processModels[[1]]$modelNumberModeratorW <- "w"
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], "Model 1: Hayes configuration 19 not implemented")

  # with two failing models, the first model's message is shown
  options$processModels[[2]] <- options$processModels[[1]]
  options$processModels[[2]]$name <- "Model 2"
  options$processModels[[2]]$modelNumber <- 20
  set.seed(1)
  results <- jaspTools::runAnalysis("ClassicProcess", df, options)

  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], "Model 1: Hayes configuration 19 not implemented")
})
