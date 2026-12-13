context("Library: Imagery and Memory")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("BayesianProcess results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Imagery and Memory.jasp")
  loadImageryBackend()
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspProcess::BayesianProcess(
          data = NULL,
          version = "0.97.1",
          covariates = ~ Imagery,
          dependent = ~ WordsRecall,
          factors = ~ Treatment,
          hayesNumber = TRUE,
          moderationProbes = list(list(value = "16"), list(value = "50"), list(value = "84")),
          moderationProbesMeanSD = list(list(value = "-1"), list(value = "0"), list(value = "1")),
          pathPlotsLegendLabels = FALSE,
          processModels = list(list(name = "Model 1", processRelationships = list(list(processDependent = list(types = "unknown", value = "WordsRecall"), processIndependent = list(types = "unknown", value = "Treatment"), processType = "mediators", processVariable = list(types = "unknown", value = "Imagery"), value = "#")), statisticalPathPlot = TRUE)),
          setSeed = TRUE,
          statisticalPathPlotsParameterEstimates = TRUE))

  table <- results[["results"]][["modelSummaryTable"]][["data"]]
  jaspTools::expect_equal_tables(lapply(table, `[`, c("Model", "modelNumber")), list("Model 1", 4))
  testthat::expect_equal(vapply(table, `[[`, numeric(1L), "N"), 368L)

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_conceptual-path-plot")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_statistical-path-plot")

})

