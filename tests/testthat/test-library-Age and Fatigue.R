context("Library: Age and Fatigue")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("ClassicProcess results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Age and Fatigue.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspProcess::ClassicProcess(
          data = NULL,
          version = "0.97.1",
          bootstrapCiType = "percentileBiasCorrected",
          covariates = ~ Age + AudAttention + HearImpair + Memory + MoodDisturb,
          dependent = ~ Fatigue,
          errorCalculationMethod = "bootstrap",
          independentCovariancesForAllModels = FALSE,
          meanCenteredModeration = FALSE,
          moderationProbes = list(list(value = "16"), list(value = "50"), list(value = "84")),
          moderationProbesMeanSD = list(list(value = "-1"), list(value = "0"), list(value = "1")),
          parameterLabels = TRUE,
          processModels = list(list(independentCovariances = FALSE, localTests = TRUE, name = "Model 1", processRelationships = list(list(processDependent = list(types = "unknown", value = "Fatigue"), processIndependent = list(types = "unknown", value = "Age"), processType = "mediators", processVariable = list(types = "unknown", value = "AudAttention"), value = "#"), list(processDependent = list(types = "unknown", value = "Fatigue"), processIndependent = list(types = "unknown", value = "Age"), processType = "mediators", processVariable = list(types = "unknown", value = "HearImpair"), value = "#2"), list(processDependent = list(types = "unknown", value = "Fatigue"), processIndependent = list(types = "unknown", value = "Age"), processType = "mediators", processVariable = list(types = "unknown", value = "Memory"), value = "#3"), list(processDependent = list(types = "unknown", value = "Fatigue"), processIndependent = list(types = "unknown", value = "Age"), processType = "moderators", processVariable = list(types = "unknown", value = "MoodDisturb"), value = "#4")), statisticalPathPlot = TRUE)),
          rSquared = FALSE))

  snapshotTableNode <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-1-local-test")

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-1-path-coefficients")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-1-total-effects")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_conceptual-path-plot")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_statistical-path-plot")

})

