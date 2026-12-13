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
  # The three labels are posterior means. Check each label against its own
  # path before allowing for sampling variation in the plot comparison.
  paths <- results$results$parEstContainer$collection[["parEstContainer_Model 1"]]$collection
  rows <- paths[["parEstContainer_Model 1_pathCoefficientsTable"]]$data
  estimates <- do.call(rbind, lapply(rows, as.data.frame))
  keys <- paste(estimates$lhs, estimates$rhs)
  orderInPlot <- c("Treatment1 WordsRecall", "Treatment1 Imagery", "Imagery WordsRecall")
  expect_setequal(keys, orderInPlot)
  estimates <- estimates[match(orderInPlot, keys), ]
  edges <- ggplot2::ggplot_build(testPlot)$data[[2]]
  labels <- unique(edges[c("group", "label")])
  expect_equal(labels$label, round(estimates$mean, 3), tolerance = 0)

  # Compare each estimate to the archived rounded value using three
  # estimated Monte Carlo standard errors plus the half-unit of rounding.
  reference <- c(0.072, 3.644, 0.580)
  mcse <- estimates$sd / sqrt(estimates$bulkEss)
  expect_true(all(abs(estimates$mean - reference) <= 3 * mcse + 0.0005))
  # Only the label layer changed (relative differences 0.00303 on Windows
  # and 0.00095 on Ubuntu). Keep both the SVG and its structural reference.
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_statistical-path-plot", tolerance = 0.004)

})

