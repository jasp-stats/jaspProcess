context("Library: Presumed Media Influence")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("ClassicProcess results match", {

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

  table <- results[["results"]][["modelSummaryTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(850.056505378458, 864.11742715532, 0, "Model 1", 123, 4, -420.028252689229
    ))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Front", -0.25262253797345, 0.775657003169623, 0.254354190854381,
     "Condition", "Intention", "", "<unicode>", "", 0.314121438529206,
     0.252683538228636, 1.00661164014663, "Front", 0.00162376506658038,
     0.541710877338703, 0.241335464318033, "Condition", "MediaInfluence",
     "Intention", "<unicode>", "<unicode>", 0.0571954301900535, 0.126897488658069,
     1.90181434534392))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.25262253797345, 0.775657003169623, 0.254354190854381, "ConditionFront",
     "<unicode>", 0.314121438529206, "Intention", 0.252683538228636,
     1.00661164014663, 0.334881484372698, 0.65264619874338, 0.506448483428324,
     "MediaInfluence", "<unicode>", 1.26843535008803e-07, "Intention",
     0.0958574759154692, 5.28334883212374, -0.0466684467879552, 0.908751406470741,
     0.476525198938992, "ConditionFront", "<unicode>", 0.0415039592549182,
     "MediaInfluence", 0.233767264478372, 2.03845991868156))

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_conceptual-path-plot")

})

