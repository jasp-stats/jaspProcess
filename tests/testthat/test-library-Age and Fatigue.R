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

  table <- results[["results"]][["localTestContainer"]][["collection"]][["localTestContainer_Model 1"]][["collection"]][["localTestContainer_Model 1_localTestTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.408000296915992, -0.194249520041679, "", -0.304518999409674,
     "Age", "<unicode>", "", 1.15986600494335e-06, "MoodDisturb",
     -0.493686116102935, -0.293846522688059, "", -0.397241670292944,
     "Memory", "<unicode>", "", 1.83911127798994e-11, "MoodDisturb",
     0.0119693063992991, 0.243021769268296, "Age", 0.129219334391261,
     "Memory", "<unicode>", "<unicode>", 0.216047563347653, "AudAttention",
     -0.386188649659181, -0.169026289047574, "Age", -0.280873889297353,
     "Memory", "<unicode>", "<unicode>", 1.13820749687103e-05, "HearImpair",
     -0.048270517657248, 0.18507512869351, "", 0.0693433117445103,
     "MoodDisturb", "<unicode>", "", 1, "AudAttention", 0.11077994059044,
     0.333786380174946, "", 0.225077489466971, "MoodDisturb", "<unicode>",
     "", 0.000967707700165843, "HearImpair", -0.209824875433915,
     0.0229885150544505, "Age", -0.094698787798094, "AudAttention",
     "<unicode>", "<unicode>", 0.80198693225705, "HearImpair"))

  table <- results[["results"]][["modelSummaryTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(3006.46945555649, 3053.72172039769, 9, "Model 1", 280, 5, -1490.23472777824
    ))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_mediationEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(16, -0.205974364818567, 0.0166780422986299, -0.0968709240555722,
     "(c1 <unicode> c3 <unicode> <unicode>0.867)", "Age", "Fatigue",
     "", "<unicode>", "", 0.147786858319698, 0.0669278610828551,
     -1.44739309591335, 50, -0.187420259610878, 0.00966620563318424,
     -0.0935021500422809, "(c1 <unicode> c3 <unicode> <unicode>0.27)",
     "Age", "Fatigue", "", "<unicode>", "", 0.0803697455691301, 0.0534742680107253,
     -1.74854473975272, 84, -0.217755115256811, 0.0735211793953976,
     -0.0864316746006492, "(c1 <unicode> c3 <unicode> 0.983)", "Age",
     "Fatigue", "", "<unicode>", "", 0.203344299841973, 0.067945096809537,
     -1.27208111635978, "", -0.0371200090077098, 0.0230066019289583,
     -0.00649079240308355, "a1 <unicode> b1", "Age", "AudAttention",
     "Fatigue", "<unicode>", "<unicode>", 0.648228455637714, 0.0142271854112536,
     -0.456224630203342, "", 0.0265518294434773, 0.104049056261783,
     0.055502223886472, "a2 <unicode> b2", "Age", "HearImpair", "Fatigue",
     "<unicode>", "<unicode>", 0.00160940768619966, 0.0175963123046976,
     3.15419634099441, "", -0.0630165963929872, 0.0103609184435133,
     -0.0261849990199781, "a3 <unicode> b3", "Age", "Memory", "Fatigue",
     "<unicode>", "<unicode>", 0.153827397699303, 0.0183607253558542,
     -1.42614186054633))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_pathCoefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.183708732157328, 0.0144201398289121, -0.0919785839056164, "c1",
     "Age", "<unicode>", 0.0738508871398651, "Fatigue", 0.051455512015713,
     -1.78753607344397, -0.0724015311649223, 0.125687247120877, 0.0219206195647174,
     "b1", "AudAttention", "<unicode>", 0.646952892940773, "Fatigue",
     0.047861680468723, 0.457999371314225, 0.138859391432502, 0.334329881600853,
     0.234888348197263, "b2", "HearImpair", "<unicode>", 5.95830264904507e-07,
     "Fatigue", 0.0470476409103935, 4.99256378538999, -0.424286741614041,
     -0.188971814299016, -0.30102613756946, "b3", "Memory", "<unicode>",
     5.38677991102077e-11, "Fatigue", 0.045889291875503, -6.55983401064763,
     0.212728548354818, 0.430389336351175, 0.320541227854643, "c2",
     "MoodDisturb", "<unicode>", 3.12307957273106e-11, "Fatigue",
     0.0482695721582688, 6.64064779367913, -0.0865807900393132, 0.0954997760775827,
     0.00564283754320162, "c3", "Age:MoodDisturb", "<unicode>", 0.904770047339695,
     "Fatigue", 0.0471659953175721, 0.11963783452905, -0.399040736211576,
     -0.197552031519199, -0.296104422775115, "a1", "Age", "<unicode>",
     2.13249577551977e-07, "AudAttention", 0.0570814634270842, -5.18740069012699,
     0.110873095415328, 0.35455688005522, 0.236291941735059, "a2",
     "Age", "<unicode>", 4.71849225680554e-05, "HearImpair", 0.0580691127199676,
     4.06915020166664, -0.0356133524395784, 0.200953811250566, 0.0869857987462501,
     "a3", "Age", "<unicode>", 0.143991019646952, "Memory", 0.0595349078527104,
     1.46108899608031))

  table <- results[["results"]][["parEstContainer"]][["collection"]][["parEstContainer_Model 1"]][["collection"]][["parEstContainer_Model 1_totalEffectsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(16, -0.191646486688571, 0.0615831283293663, -0.0740444915921618,
     "(c1 <unicode> c3 <unicode> <unicode>0.867) <unicode> a1 <unicode> b1 <unicode> a2 <unicode> b2 <unicode> a3 <unicode> b3",
     "Total", "Age", "Fatigue", "<unicode>", 0.277433619312777, 0.0681744931185788,
     -1.08610256131092, 50, -0.174719724839936, 0.0447007844608967,
     -0.0706757175788705, "(c1 <unicode> c3 <unicode> <unicode>0.27) <unicode> a1 <unicode> b1 <unicode> a2 <unicode> b2 <unicode> a3 <unicode> b3",
     "Total", "Age", "Fatigue", "<unicode>", 0.199004398702896, 0.0550265414334944,
     -1.28439323529519, 84, -0.207486307379622, 0.0935485849846527,
     -0.0636052421372388, "(c1 <unicode> c3 <unicode> 0.983) <unicode> a1 <unicode> b1 <unicode> a2 <unicode> b2 <unicode> a3 <unicode> b3",
     "Total", "Age", "Fatigue", "<unicode>", 0.357831823648078, 0.0691733988127413,
     -0.919504364812607, "", -0.0446178660905636, 0.0910206356310787,
     0.0228264324634104, "a1 <unicode> b1 <unicode> a2 <unicode> b2 <unicode> a3 <unicode> b3",
     "Total indirect", "Age", "Fatigue", "<unicode>", 0.433434716717618,
     0.0291403371127333, 0.783327673084332))

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_conceptPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_conceptual-path-plot")

  plotName <- results[["results"]][["pathPlotContainer"]][["collection"]][["pathPlotContainer_Model 1"]][["collection"]][["pathPlotContainer_Model 1_statPathPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_statistical-path-plot")

})

