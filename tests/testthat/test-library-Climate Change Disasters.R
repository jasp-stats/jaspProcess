context("Library: Climate Change Disasters")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("ClassicProcess (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Climate Change Disasters.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspProcess::ClassicProcess(
          data = NULL,
          version = "0.97.1",
          bootstrapCiType = "percentileBiasCorrected",
          covariates = ~ Skepticism,
          dependent = ~ Justification,
          factors = ~ Framing,
          independentCovariancesForAllModels = FALSE,
          meanCenteredModeration = FALSE,
          moderationProbes = list(list(value = "16"), list(value = "50"), list(value = "84")),
          moderationProbesMeanSD = list(list(value = "-1"), list(value = "0"), list(value = "1")),
          processModels = list(list(independentCovariances = FALSE, name = "Model 1", processRelationships = list(list(processDependent = list(types = "unknown", value = "Justification"), processIndependent = list(types = "unknown", value = "Framing"), processType = "moderators", processVariable = list(types = "unknown", value = "Skepticism"), value = "#")), statisticalPathPlot = TRUE, totalEffects = FALSE)),
          rSquared = FALSE))

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-model-1-path-coefficients")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_conceptual-path-plot")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_statistical-path-plot")

})

test_that("ClassicProcess (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Climate Change Disasters.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspProcess::ClassicProcess(
          data = NULL,
          version = "0.97.1",
          bootstrapCiType = "percentileBiasCorrected",
          covariates = ~ Justification + Skepticism,
          dependent = ~ DonationAttitude,
          factors = ~ Framing,
          independentCovariancesForAllModels = FALSE,
          meanCenteredModeration = FALSE,
          moderationProbes = list(list(value = "16"), list(value = "50"), list(value = "84")),
          moderationProbesMeanSD = list(list(value = "-1"), list(value = "0"), list(value = "1")),
          processModels = list(list(independentCovariances = FALSE, name = "Model 1", processRelationships = list(list(processDependent = list(types = "unknown", value = "DonationAttitude"), processIndependent = list(types = "unknown", value = "Framing"), processType = "mediators", processVariable = list(types = "unknown", value = "Justification"), value = "#"), list(processDependent = list(types = "unknown", value = "Justification"), processIndependent = list(types = "unknown", value = "Framing"), processType = "moderators", processVariable = list(types = "unknown", value = "Skepticism"), value = "#2"), list(processDependent = list(types = "unknown", value = "DonationAttitude"), processIndependent = list(types = "unknown", value = "Framing"), processType = "moderators", processVariable = list(types = "unknown", value = "Skepticism"), value = "#3")), statisticalPathPlot = TRUE, totalEffects = FALSE)),
          rSquared = FALSE))

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-model-summary")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-model-1-mediation-effects")

  snapshotTableNode <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-model-1-path-coefficients")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_conceptual-path-plot")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_statistical-path-plot")

})

