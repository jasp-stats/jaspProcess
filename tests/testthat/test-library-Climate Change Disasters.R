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

  table <- results[["results"]][["modelSummaryTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(515.36080433212, 528.768236866024, 0, "Model 1", 211, 1, -253.68040216606
    ))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Climate", 16, -0.530171876579395, 0.0490148019510644, -0.240578537314165,
     "Framing", "Justification", "<unicode>", 0.10347560925882, 0.147754418728867,
     -1.6282324372013, "Climate", 50, -0.22546716667483, 0.22715202425999,
     0.000842428792579564, "Framing", "Justification", "<unicode>",
     0.994178773026338, 0.115466201038647, 0.00729589078883437, "Climate",
     84, 0.191482495286046, 0.775886226726093, 0.483684361006069,
     "Framing", "Justification", "<unicode>", 0.00117720692043255,
     0.149085324028847, 3.2443459083369))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.985519778492608, -0.139426539087043, -0.562473158789825, "FramingClimate",
     "<unicode>", 0.00916269200156994, "Justification", 0.215844078278846,
     -2.60592351328339, 0.031061263103416, 0.179102776153608, 0.105082019628512,
     "Skepticism", "<unicode>", 0.00539548498386377, "Justification",
     0.0377663860708474, 2.78242189844124, 0.0938908209474105, 0.308477455897164,
     0.201184138422287, "FramingClimate:Skepticism", "<unicode>",
     0.000237756319069415, "Justification", 0.0547424944137713, 3.67509994889229
    ))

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

  table <- results[["results"]][["modelSummaryTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1111.7717311326, 1141.93845433389, 0, "Model 1", 211, 8, -546.885865566301
    ))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Climate", 16, -0.167246832848169, 0.535636266961635, 0.184194717056733,
     "Framing", "DonationAttitude", "", "<unicode>", "", 0.304307207580902,
     0.179310208083938, 1.0272405515837, "Climate", 50, -0.0708307215672697,
     0.475035442566647, 0.202102360499689, "Framing", "DonationAttitude",
     "", "<unicode>", "", 0.146690665453107, 0.139254131310483, 1.45132039242037,
     "Climate", 84, -0.123165359927528, 0.599000654698729, 0.2379176473856,
     "Framing", "DonationAttitude", "", "<unicode>", "", 0.196557884470666,
     0.184229409397981, 1.29142056180422, "Climate", 16, -0.048077988873745,
     0.492035540386998, 0.221978775756626, "Framing", "Justification",
     "DonationAttitude", "<unicode>", "<unicode>", 0.107172492792656,
     0.13778659544795, 1.61103317078824, "Climate", 50, -0.20959034685509,
     0.208035750055835, -0.000777298399627164, "Framing", "Justification",
     "DonationAttitude", "<unicode>", "<unicode>", 0.994178774280773,
     0.106539227303437, -0.00729588921659176, "Climate", 84, -0.727154386702985,
     -0.165424506721284, -0.446289446712135, "Framing", "Justification",
     "DonationAttitude", "<unicode>", "<unicode>", 0.00184351741509148,
     0.143301071961668, -3.11434827808905))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.358028390045041, 0.678664108310624, 0.160317859132792, "FramingClimate",
     "<unicode>", 0.544387417576131, "DonationAttitude", 0.26446723167695,
     0.606191769453775, -1.0854145117451, -0.759960210662076, -0.92268736120359,
     "Justification", "<unicode>", 0, "DonationAttitude", 0.0830255820132843,
     -11.1132898900481, -0.133464340723601, 0.0483220661889154, -0.0425711372673428,
     "Skepticism", "<unicode>", 0.358630759836666, "DonationAttitude",
     0.0463749355463734, -0.917977281602323, -0.118551655491815,
     0.148397727896741, 0.0149230362024631, "FramingClimate:Skepticism",
     "<unicode>", 0.826547006081401, "DonationAttitude", 0.06810058386129,
     0.219132279876763, -0.98551977849261, -0.13942653908704, -0.562473158789825,
     "FramingClimate", "<unicode>", 0.00916269200157038, "Justification",
     0.215844078278847, -2.60592351328337, 0.0310612631034159, 0.179102776153608,
     0.105082019628512, "Skepticism", "<unicode>", 0.00539548498386377,
     "Justification", 0.0377663860708475, 2.78242189844123, 0.0938908209474101,
     0.308477455897165, 0.201184138422287, "FramingClimate:Skepticism",
     "<unicode>", 0.000237756319069415, "Justification", 0.0547424944137715,
     3.67509994889227))

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_conceptual-path-plot")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_statistical-path-plot")

})

