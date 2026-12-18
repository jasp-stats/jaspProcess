# Unit tests for Classic Process analysis

installJaspProcessForUnitTests()
localPlainColumnNames()

# Helper functions --------------------------------------------------------

create_graph_from_edgeList <- function(edgeList) {
  graph <- igraph::graph_from_edgelist(edgeList)
  igraph::E(graph)$source <- edgeList[,1]
  igraph::E(graph)$target <- edgeList[,2]
  graph <- jaspProcess:::.procGraphAddAttributes(graph)
  return(graph)
}

createDummyGraphModelModeratedMediation <- function() {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "contGamma__contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelModeratedModeration <- function() {
  edgeList <- matrix(c(
    "contGamma", "contNormal",
    "contcor1", "contNormal",
    "contcor2", "contNormal",
    "contGamma__contcor1", "contNormal",
    "contGamma__contcor2", "contNormal",
    "contcor1__contcor2", "contNormal",
    "contGamma__contcor1__contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelDoubleModeratedModeration <- function() {
  edgeList <- matrix(c(
    "contGamma", "contNormal",
    "contcor1", "contNormal",
    "contcor2", "contNormal",
    "debCollin1", "contNormal",
    "contGamma__contcor1", "contNormal",
    "contGamma__contcor2", "contNormal",
    "contGamma__debCollin1", "contNormal",
    "contcor1__contcor2", "contNormal",
    "contcor1__debCollin1", "contNormal",
    "contGamma__contcor1__contcor2", "contNormal",
    "contGamma__contcor1__debCollin1", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelTwoModeratedModerators <- function() {
  edgeList <- matrix(c(
    "contGamma", "contNormal",
    "contcor1", "contNormal",
    "contcor2", "contNormal",
    "debCollin1", "contNormal",
    "debCollin2", "contNormal",
    "contGamma__contcor1", "contNormal",
    "contGamma__contcor2", "contNormal",
    "contGamma__debCollin1", "contNormal",
    "contGamma__debCollin2", "contNormal",
    "contcor1__contcor2", "contNormal",
    "debCollin1__debCollin2", "contNormal",
    "contGamma__contcor1__contcor2", "contNormal",
    "contGamma__debCollin1__debCollin2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelTwoParallelMediators <- function() {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contGamma", "contcor2",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelTwoSerialMediators <- function(connected = FALSE, sparse = FALSE) {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contcor2",
                       "contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)

  if (connected) {
    edgeList <- rbind(edgeList, c("contGamma", "contcor2"))
  }

  if (!sparse) {
    edgeList <- rbind(edgeList, c("contcor1", "contNormal"))
  }

  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelThreeParallelMediators <- function() {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contGamma", "contcor2",
                       "contGamma", "debCollin1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "debCollin1", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

createDummyGraphModelThreeSerialMediators <- function() {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contcor2",
                       "contcor2", "debCollin1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "debCollin1", "contNormal"
  ), ncol = 2, byrow = TRUE)
  return(create_graph_from_edgeList(edgeList))
}

# Unit tests --------------------------------------------------------------

test_that("Test that .procModelIsComplete works", {
  mockModelComplete <- list(
    inputType = "inputVariables",
    processRelationships = list(list(processDependent = "contNormal",
                                     processIndependent = "contGamma", processType = "mediators",
                                     processVariable = "contcor1"))
  )
  mockModelNotComplete <- mockModelComplete
  mockModelNotComplete[["processRelationships"]][[1]][["processVariable"]] <- ""

  mockModelEmpty <- mockModelComplete
  mockModelEmpty[["processRelationships"]] <- list()

  mockModelCompleteDirect <- list(
    inputType = "inputVariables",
    processRelationships = list(list(processDependent = "contNormal",
                                     processIndependent = "contGamma", processType = "directs",
                                     processVariable = ""))
  )

  expect_true(jaspProcess:::.procModelIsComplete(mockModelComplete))
  expect_true(jaspProcess:::.procModelIsComplete(mockModelCompleteDirect))
  expect_false(jaspProcess:::.procModelIsComplete(mockModelNotComplete))
  expect_false(jaspProcess:::.procModelIsComplete(mockModelEmpty))
})

test_that("Test that .procIsReady works", {
  optsEmptyDependent <- list(
    dependent = ""
  )

  optsEmptyCovariatesFactors <- list(
    dependent = "contNormal",
    covariates = list(),
    factors = list()
  )

  optsEmptyModels <- list(
    dependent = "contNormal",
    covariates = list("contGamma"),
    factors = list(),
    processModels = list()
  )

  optsReady <- list(
    dependent = "contNormal",
    covariates = list("contGamma"),
    factors = list(),
    processModels = list(list(
      inputType = "inputVariables",
      processRelationships = list(list(processDependent = "contNormal",
                                       processIndependent = "contGamma", processType = "mediators",
                                       processVariable = "contcor1"))
    ))
  )

  expect_false(jaspProcess:::.procIsReady(optsEmptyDependent))
  expect_false(jaspProcess:::.procIsReady(optsEmptyCovariatesFactors))
  expect_false(jaspProcess:::.procIsReady(optsEmptyModels))
  expect_true(jaspProcess:::.procIsReady(optsReady))
})

test_that("Test that .procProcessRelationshipsToGraph works - mediation", {
  processRelationships <- list(list(processDependent = "contNormal",
                                    processIndependent = "contGamma", processType = "mediators",
                                    processVariable = "contcor1"))

  graph <- jaspProcess:::.procProcessRelationshipsToGraph(processRelationships)

  expect_true(igraph::is_igraph(graph))
  expect_true(igraph::is_dag(graph))
  expect_equal(igraph::V(graph)$name, c("contGamma", "contNormal", "contcor1"))
  expect_equal(igraph::E(graph)$source, c("contGamma", "contGamma", "contcor1"))
  expect_equal(igraph::E(graph)$target, c("contNormal", "contcor1", "contNormal"))
})

test_that("Test that .procProcessRelationshipsToGraph works - moderation", {
  processRelationships <- list(list(processDependent = "contNormal",
                                    processIndependent = "contGamma", processType = "moderators",
                                    processVariable = "contcor1"))

  graph <- jaspProcess:::.procProcessRelationshipsToGraph(processRelationships)

  expect_true(igraph::is_igraph(graph))
  expect_true(igraph::is_dag(graph))
  expect_equal(igraph::V(graph)$name, c("contGamma", "contNormal", "contcor1", "contGamma__contcor1"))
  expect_equal(igraph::E(graph)$source, c("contGamma", "contcor1", "contGamma__contcor1"))
  expect_equal(igraph::E(graph)$target, c("contNormal", "contNormal", "contNormal"))
})

test_that("Test that .procProcessRelationshipsToGraph works - moderated moderation", {
  processRelationships <- list(list(processDependent = "contNormal",
                                    processIndependent = "contGamma", processType = "moderators",
                                    processVariable = "contcor1"),
                               list(processDependent = "contNormal",
                                    processIndependent = "contcor1", processType = "moderators",
                                    processVariable = "contcor2"))

  graph <- jaspProcess:::.procProcessRelationshipsToGraph(processRelationships)

  expect_true(igraph::is_igraph(graph))
  expect_true(igraph::is_dag(graph))
  expect_equal(igraph::V(graph)$name, c("contGamma", "contNormal", "contcor1", "contGamma__contcor1", "contcor2", "contGamma__contcor2", "contGamma__contcor1__contcor2", "contcor1__contcor2"))
  expect_equal(igraph::E(graph)$source, c("contGamma", "contcor1", "contGamma__contcor1", "contcor2", "contGamma__contcor2", "contGamma__contcor1__contcor2", "contcor1__contcor2"))
  expect_equal(igraph::E(graph)$target, c("contNormal", "contNormal", "contNormal", "contNormal", "contNormal", "contNormal", "contNormal"))
})

test_that("Test that .procProcessRelationshipsToGraph works - direct", {
  processRelationships <- list(list(processDependent = "contNormal",
                                    processIndependent = "contGamma", processType = "directs",
                                    processVariable = ""))

  graph <- jaspProcess:::.procProcessRelationshipsToGraph(processRelationships)

  expect_true(igraph::is_igraph(graph))
  expect_true(igraph::is_dag(graph))
  expect_equal(igraph::V(graph)$name, c("contGamma", "contNormal"))
  expect_equal(igraph::E(graph)$source, c("contGamma"))
  expect_equal(igraph::E(graph)$target, c("contNormal"))
})

test_that("Test that .procProcessRelationshipsToGraph works - confounder", {
  processRelationships <- list(list(processDependent = "contNormal",
                                    processIndependent = "contGamma", processType = "confounders",
                                    processVariable = "contcor1"))

  graph <- jaspProcess:::.procProcessRelationshipsToGraph(processRelationships)

  expect_true(igraph::is_igraph(graph))
  expect_true(igraph::is_dag(graph))
  expect_equal(igraph::V(graph)$name, c("contGamma", "contNormal", "contcor1"))
  expect_equal(igraph::E(graph)$source, c("contGamma", "contcor1", "contcor1"))
  expect_equal(igraph::E(graph)$target, c("contNormal", "contGamma", "contNormal"))
})

test_that("Test that .procGraphAddAttributes works", {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "contGamma__contcor2", "contNormal"
                       ), ncol = 2, byrow = TRUE)
  graph <- igraph::graph_from_edgelist(edgeList)
  igraph::E(graph)$source <- edgeList[,1]
  igraph::E(graph)$target <- edgeList[,2]
  graph <- jaspProcess:::.procGraphAddAttributes(graph)
  expect_equal(igraph::V(graph)$isInt, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(igraph::V(graph)$intVars, strsplit(unique(as.vector(t(edgeList))), "__"))
  expect_equal(igraph::V(graph)$intLength, c(1, 1, 1, 1, 2))
  expect_true(all(!igraph::V(graph)$isNestedInt))
  expect_equal(igraph::V(graph)$isHigherOrderInt, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(igraph::V(graph)$isDep, c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(igraph::V(graph)$isExo, c(TRUE, FALSE, FALSE, TRUE, TRUE))
  expect_equal(igraph::V(graph)$isMed, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(igraph::V(graph)$isPartOfInt, c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(igraph::V(graph)$isTreat, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(igraph::E(graph)$isMod, c(TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(igraph::E(graph)$modVars, c("contcor2", NA, NA, NA, NA))
})

test_that("Test that .procGraphAddAttributes works - moderated moderation", {
  edgeList <- matrix(c(
    "contGamma", "contNormal",
    "contcor1", "contNormal",
    "contcor2", "contNormal",
    "contGamma__contcor1", "contNormal",
    "contGamma__contcor2", "contNormal",
    "contcor1__contcor2", "contNormal",
    "contGamma__contcor1__contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graph <- igraph::graph_from_edgelist(edgeList)
  igraph::E(graph)$source <- edgeList[,1]
  igraph::E(graph)$target <- edgeList[,2]
  graph <- jaspProcess:::.procGraphAddAttributes(graph)
  expect_equal(igraph::V(graph)$isInt, c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(igraph::V(graph)$intVars, strsplit(unique(as.vector(t(edgeList))), ":|__"))
  expect_equal(igraph::V(graph)$intLength, c(1, 1, 1, 1, 2, 2, 2, 3))
  expect_equal(igraph::V(graph)$isNestedInt, c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(igraph::V(graph)$isHigherOrderInt, c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(igraph::E(graph)$modVars, list(c("contcor1", "contcor2"), c("contcor2"), as.character(NA), as.character(NA), as.character(NA), as.character(NA), as.character(NA)))
})

test_that("Test that .procEncodePath works", {
  pathDecodedW <- list(processDependent = "Y",
                      processIndependent = "X", processType = "moderators",
                      processVariable = "W")

  pathEncodedW <- list(processDependent = "JaspProcess_Dependent_Encoded",
                       processIndependent = "JaspProcess_Independent_Encoded", processType = "moderators",
                       processVariable = "JaspProcess_ModeratorW_Encoded")

  pathDecodedZ <- list(processDependent = "Y",
                       processIndependent = "X", processType = "moderators",
                       processVariable = "Z")

  pathEncodedZ <- list(processDependent = "JaspProcess_Dependent_Encoded",
                       processIndependent = "JaspProcess_Independent_Encoded", processType = "moderators",
                       processVariable = "JaspProcess_ModeratorZ_Encoded")

  pathDecodedM <- list(processDependent = "Y",
                       processIndependent = "X", processType = "mediators",
                       processVariable = "M")

  pathEncodedM <- list(processDependent = "JaspProcess_Dependent_Encoded",
                       processIndependent = "JaspProcess_Independent_Encoded", processType = "mediators",
                       processVariable = "JaspProcess_Mediator_Encoded")

  pathDecodedM1 <- list(processDependent = "Y",
                       processIndependent = "X", processType = "mediators",
                       processVariable = "M1")

  pathEncodedM1 <- list(processDependent = "JaspProcess_Dependent_Encoded",
                       processIndependent = "JaspProcess_Independent_Encoded", processType = "mediators",
                       processVariable = "JaspProcess_Mediator_Encoded1")

  pathDecodedConfounder <- list(processDependent = "Y",
                       processIndependent = "X", processType = "confounders",
                       processVariable = "M")

  pathEncodedConfounder <- list(processDependent = "JaspProcess_Dependent_Encoded",
                       processIndependent = "JaspProcess_Independent_Encoded", processType = "confounders",
                       processVariable = "JaspProcess_Mediator_Encoded")

  pathDecodedDirect <- list(processDependent = "Y",
                       processIndependent = "X", processType = "directs",
                       processVariable = "")

  pathEncodedDirect <-list(processDependent = "JaspProcess_Dependent_Encoded",
                           processIndependent = "JaspProcess_Independent_Encoded", processType = "directs",
                           processVariable = "")

  expect_equal(jaspProcess:::.procEncodePath(pathDecodedW), pathEncodedW)
  expect_equal(jaspProcess:::.procEncodePath(pathDecodedZ), pathEncodedZ)
  expect_equal(jaspProcess:::.procEncodePath(pathDecodedM), pathEncodedM)
  expect_equal(jaspProcess:::.procEncodePath(pathDecodedM1), pathEncodedM1)
  expect_equal(jaspProcess:::.procEncodePath(pathDecodedConfounder), pathEncodedConfounder)
  expect_equal(jaspProcess:::.procEncodePath(pathDecodedDirect), pathEncodedDirect)
})

test_that("Test that .procEncodeProcessRelationships works", {
  processRelationshipsDecoded <- list(list(processDependent = "Y",
                                           processIndependent = "X", processType = "mediators",
                                           processVariable = "M"),
                                      list(processDependent = "Y",
                                           processIndependent = "X", processType = "moderators",
                                           processVariable = "W"))

  processRelationshipsEncoded <- list(list(processDependent = "JaspProcess_Dependent_Encoded",
                                           processIndependent = "JaspProcess_Independent_Encoded", processType = "mediators",
                                           processVariable = "JaspProcess_Mediator_Encoded"),
                                      list(processDependent = "JaspProcess_Dependent_Encoded",
                                           processIndependent = "JaspProcess_Independent_Encoded", processType = "moderators",
                                           processVariable = "JaspProcess_ModeratorW_Encoded"))

  expect_equal(
    jaspProcess:::.procEncodeProcessRelationships(processRelationshipsDecoded),
    processRelationshipsEncoded
  )
})

test_that("Test that .procReplaceDummyVars works", {
  varsOneMed <- c("JaspProcess_Independent_Encoded", "JaspProcess_Dependent_Encoded",
            "JaspProcess_Mediator_Encoded",
            "JaspProcess_ModeratorW_Encoded", "JaspProcess_ModeratorZ_Encoded")

  varsTwoMed <- c("JaspProcess_Independent_Encoded", "JaspProcess_Dependent_Encoded",
                  "JaspProcess_Mediator_Encoded1", "JaspProcess_Mediator_Encoded2",
                  "JaspProcess_ModeratorW_Encoded", "JaspProcess_ModeratorZ_Encoded")

  modelOptions <-  list(
    modelNumberIndependent = "contGamma",
    modelNumberMediators = list("contcor1", "contcor2"),
    modelNumberModeratorW ="debCollin1",
    modelNumberModeratorZ = "debCollin2"
  )

  globalDependent <- "contNormal"

  expect_equal(
    jaspProcess:::.procReplaceDummyVars(varsOneMed, modelOptions, globalDependent),
    c("contGamma", "contNormal", "contcor1", "debCollin1", "debCollin2")
  )
  expect_equal(
    jaspProcess:::.procReplaceDummyVars(varsTwoMed, modelOptions, globalDependent),
    c("contGamma", "contNormal", "contcor1", "contcor2", "debCollin1", "debCollin2")
  )
})

test_that("Test that .procModelGraphInputModelNumber works", {
  edgeList <- matrix(c("JaspProcess_Independent_Encoded", "JaspProcess_Dependent_Encoded",
                       "JaspProcess_Independent_Encoded", "JaspProcess_Mediator_Encoded",
                       "JaspProcess_Mediator_Encoded", "JaspProcess_Dependent_Encoded",
                       "JaspProcess_ModeratorW_Encoded", "JaspProcess_Dependent_Encoded",
                       "JaspProcess_Independent_Encoded__JaspProcess_ModeratorW_Encoded", "JaspProcess_Dependent_Encoded"
  ), ncol = 2, byrow = TRUE)
  graph <- igraph::graph_from_edgelist(edgeList)
  igraph::E(graph)$source <- edgeList[,1]
  igraph::E(graph)$target <- edgeList[,2]

  modelOptions <-  list(
    modelNumberIndependent = "contGamma",
    modelNumberMediators = "contcor1",
    modelNumberModeratorW = "contcor2",
    modelNumberModeratorZ = ""
  )

  globalDependent <- "contNormal"
  graph <- jaspProcess:::.procGraphAddAttributes(graph)
  graph <- jaspProcess:::.procModelGraphInputModelNumber(graph, modelOptions, globalDependent)
  expect_equal(igraph::V(graph)$name, c("contGamma", "contNormal", "contcor1", "contcor2", "contGamma__contcor2"))
})

test_that("Test that .procGraphAddParNamesSingleModel works", {
  graph <- createDummyGraphModelModeratedMediation()
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  expect_equal(igraph::E(graph)$parSymbol, c("c", "a", "b", "c", "c"))
  expect_equal(igraph::E(graph)$parIndex, c(1, 1, 1, 2, 3))
  expect_equal(igraph::E(graph)$parName, c("c1", "a1", "b1", "c2", "c3"))
})

test_that("Test that .procCombVars works", {
  graph <- igraph::make_empty_graph()

  vars <- c("contGamma", "contNormal", "contcor1")

  combVars <- jaspProcess:::.procCombVars(vars)

  expect_equal(unique(combVars), vars)
  expect_true(length(combVars) == 6)
})

test_that("Test that .procResCovGraphSingleModel works", {
  graph <- createDummyGraphModelModeratedMediation()
  opts <- list(independentCovariances = TRUE, mediatorCovariances = TRUE, dependentCovariances = TRUE)

  resCovGraph <- jaspProcess:::.procResCovGraphSingleModel(graph, opts)

  expect_contains(igraph::V(resCovGraph)$name, igraph::V(graph)$name[-length(graph)])
  expect_contains(igraph::E(resCovGraph)$source, igraph::V(graph)$name[-length(graph)][c(1, 1, 2:4)])
  expect_contains(igraph::E(resCovGraph)$target, igraph::V(graph)$name[-length(graph)][c(2, 1, 2:4)])
})

test_that("Test that .procRegSyntax works", {
  graph <- createDummyGraphModelModeratedMediation()
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  syntax <- jaspProcess:::.procRegSyntax(graph)
  expect_equal(syntax, "contNormal ~ c1*contGamma + b1*contcor1 + c2*contcor2 + c3*contGamma__contcor2\ncontcor1 ~ a1*contGamma")
})

test_that("Test that .procMedEffectsSyntaxModPars works - no contrasts", {
  graph <- createDummyGraphModelModeratedMediation()
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))

  pathEdge <- igraph::E(graph)["contGamma" %--% "contNormal"]
  sourceNode <- "contGamma"

  modPars <- jaspProcess:::.procMedEffectsSyntaxModPars(pathEdge, sourceNode, list(), graph)
  expect_equal(modPars, list("c3*contcor2"))
})

test_that("Test that .procMedEffectsSyntaxModPars works - with contrasts", {
  edgeList <- matrix(c("contGammaA", "contNormal",
                       "contGammaB", "contNormal",
                       "contGammaA", "contcor1",
                       "contGammaB", "contcor1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "contGammaA__contcor2", "contNormal",
                       "contGammaB__contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graph <- create_graph_from_edgeList(edgeList)
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))
  contrasts <- list(contGamma = matrix(c(0, 1, 0, 0, 0, 1), 3, 2, dimnames = list(NULL, c("A", "B"))))
  contrFacVars <- jaspProcess:::.procContrFacVars(contrasts)
  pathEdge <- igraph::E(graph)["contGammaA" %--% "contNormal"]
  sourceNode <- "contGammaA"

  modPars <- jaspProcess:::.procMedEffectsSyntaxModPars(pathEdge, sourceNode, contrFacVars, graph)
  expect_equal(modPars, list("c4*contcor2"))
})

test_that("Test that .procMedEffectsSyntaxGetLhs works - no contrasts", {
  graph <- createDummyGraphModelModeratedMediation()
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))
  contrasts <- list()
  path <- c(contGamma = 1, contNormal = 2)
  lhs <- jaspProcess:::.procMedEffectsSyntaxGetLhs(path, graph, modProbes, contrasts)
  expect_equal(lhs, c("contGamma__contNormal.contcor2__2.5", "contGamma__contNormal.contcor2__50", "contGamma__contNormal.contcor2__97.5"))
})

test_that("Test that .procMedEffectsSyntaxGetLhs works - with contrasts", {
  edgeList <- matrix(c("contGammaA", "contNormal",
                       "contGammaB", "contNormal",
                       "contGammaA", "contcor1",
                       "contGammaB", "contcor1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "contGammaA__contcor2", "contNormal",
                       "contGammaB__contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graph <- create_graph_from_edgeList(edgeList)
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))
  contrasts <- list(contGamma = matrix(c(0, 1, 0, 0, 0, 1), 3, 2, dimnames = list(NULL, c("A", "B"))))
  path <- c(contGammaA = 1, contNormal = 2)
  lhs <- jaspProcess:::.procMedEffectsSyntaxGetLhs(path, graph, modProbes, contrasts)
  expect_equal(lhs, c("contGamma__contNormal.contGamma__A.contcor2__2.5",
                      "contGamma__contNormal.contGamma__B.contcor2__2.5",
                      "contGamma__contNormal.contGamma__A.contcor2__50",
                      "contGamma__contNormal.contGamma__B.contcor2__50",
                      "contGamma__contNormal.contGamma__A.contcor2__97.5",
                      "contGamma__contNormal.contGamma__B.contcor2__97.5"))
})

test_that("Test that .procMedEffectsSyntaxGetRhs works - no contrasts", {
  graph <- createDummyGraphModelModeratedMediation()
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))
  contrasts <- list()
  path <- c(contGamma = 1, contNormal = 2)
  rhs <- jaspProcess:::.procMedEffectsSyntaxGetRhs(path, graph, modProbes, contrasts)
  expect_equal(rhs, c("(c1 + c3*0.1)", "(c1 + c3*0.5)", "(c1 + c3*0.9)"))
})

test_that("Test that .procMedEffectsSyntaxGetRhs works - with contrasts", {
  edgeList <- matrix(c("contGammaA", "contNormal",
                       "contGammaB", "contNormal",
                       "contGammaA", "contcor1",
                       "contGammaB", "contcor1",
                       "contcor1", "contNormal",
                       "contcor2", "contNormal",
                       "contGammaA__contcor2", "contNormal",
                       "contGammaB__contcor2", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graph <- create_graph_from_edgeList(edgeList)
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))
  contrasts <- list(contGamma = matrix(c(0, 1, 0, 0, 0, 1), 3, 2, dimnames = list(NULL, c("A", "B"))))
  path <- c(contGammaA = 1, contNormal = 2)
  rhs <- jaspProcess:::.procMedEffectsSyntaxGetRhs(path, graph, modProbes, contrasts)
  expect_equal(rhs, c("(c1 + c4*0.1)", "(c2 + c5*0.1)", "(c1 + c4*0.5)",
                      "(c2 + c5*0.5)", "(c1 + c4*0.9)", "(c2 + c5*0.9)"))
})

test_that("Test that .procMedEffectsSyntax works", {
  graph <- createDummyGraphModelModeratedMediation()
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(graph)
  modProbes <- list(contcor2 = c("2.5%" = 0.1, "50%" = 0.5, "97.5%" = 0.9))
  contrasts <- list()

  syntax <- jaspProcess:::.procMedEffectsSyntax(graph, modProbes, contrasts)
  expect_equal(syntax, "contGamma__contNormal.contcor2__2.5 := (c1 + c3*0.1)\ncontGamma__contNormal.contcor2__50 := (c1 + c3*0.5)\ncontGamma__contNormal.contcor2__97.5 := (c1 + c3*0.9)\ncontGamma__contcor1__contNormal := a1*b1\ntot.contGamma__contNormal.contcor2__2.5 := (c1 + c3*0.1) + a1*b1\ntot.contGamma__contNormal.contcor2__50 := (c1 + c3*0.5) + a1*b1\ntot.contGamma__contNormal.contcor2__97.5 := (c1 + c3*0.9) + a1*b1\ntotInd.contGamma__contNormal := a1*b1")
})

test_that("Test that .procResCovSyntax works", {
  graph <- createDummyGraphModelModeratedMediation()

  syntax <- jaspProcess:::.procResCovSyntax(graph)

  expect_equal(syntax, "contGamma ~~ contNormal\ncontGamma ~~ contcor1\ncontcor1 ~~ contNormal\ncontcor2 ~~ contNormal\ncontGamma__contcor2 ~~ contNormal")
})

test_that("Test that .procCheckFitModel works", {
  graphFit <- createDummyGraphModelModeratedMediation()
  graphNotFit <- createDummyGraphModelModeratedMediation()
  igraph::E(graphNotFit)$source[1] <- jaspProcess:::.procVarEncoding()[["X"]]

  expect_true(jaspProcess:::.procCheckFitModel(graphFit))
  expect_false(jaspProcess:::.procCheckFitModel(graphNotFit))
})

test_that("Test that .procIsModelNumberGraph works", {
  graph <- createDummyGraphModelModeratedMediation()
  modelNumberTrue <- 5
  modelNumberFalse <- 6
  modelOptions <-  list(
    modelNumberIndependent = "contGamma",
    modelNumberMediators = "contcor1",
    modelNumberModeratorW = "contcor2",
    modelNumberModeratorZ = ""
  )
  globalDependent <- "contNormal"

  expect_true(jaspProcess:::.procIsModelNumberGraph(modelNumberTrue, graph, modelOptions, globalDependent))
  expect_false(jaspProcess:::.procIsModelNumberGraph(modelNumberFalse, graph, modelOptions, globalDependent))
})

test_that("Test that .procRecognizeModelNumber works", {
  graph_5_14 <- createDummyGraphModelModeratedMediation()
  graph_3 <- createDummyGraphModelModeratedModeration()

  expect_equal(jaspProcess:::.procRecognizeModelNumber(graph_5_14), c(5, 14))
  expect_equal(jaspProcess:::.procRecognizeModelNumber(graph_3), 3)
})

test_that("Test that .procEffectsTablesGetConditionalLabels works", {
  paths <- list(
    list("contGamma", c("contcor1", "25"), c("contcor2", "25")),
    list("contGamma", c("contcor1", "50"), c("contcor2", "50"))
  )

  mods <- c("contcor1", "contcor2")

  labels <- list(contcor1 = c("25", "50"), contcor2 = c("25", "50"))

  expect_equal(jaspProcess:::.procEffectsTablesGetConditionalLabels(paths, mods), labels)
})

test_that("Test that .procMainGraphLayoutPosHelper works", {
  expect_equal(jaspProcess:::.procMainGraphLayoutPosHelper(1), 1)
  expect_equal(jaspProcess:::.procMainGraphLayoutPosHelper(1:2), c(1, -1))
  expect_equal(jaspProcess:::.procMainGraphLayoutPosHelper(1:3), c(2, 1, -1))
})

test_that("Test that .procMainGraphLayout works", {
  graph <- createDummyGraphModelModeratedMediation()

  graphWithLayout <- jaspProcess:::.procMainGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 1, NA), c(1, 1, 3)))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, NA), c(2, 3)))
})

test_that("Test that .procMedGraphLayout works - Simple mediation", {
  graph <- createDummyGraphModelModeratedMediation()

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 2, 1, NA), c(1, 1, 1, 2)))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, 1, NA), c(2, 1, 2)))
})

test_that("Test that .procMedGraphLayout works - Two parallel mediators", {
  graph <- createDummyGraphModelTwoParallelMediators()

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 2, 1), c(1, 1, 2)))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, 1, -1), c(2, 1, 1)))
})

test_that("Test that .procMedGraphLayout works - Three parallel mediators", {
  graph <- createDummyGraphModelThreeParallelMediators()

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 2, 1), c(1, 1, 3)))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, 2, 1, -1), c(2, 1, 1, 1)))
})

test_that("Test that .procMedGraphLayout works - Two serial mediators", {
  graph <- createDummyGraphModelTwoSerialMediators()

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, c(0, 3, 1, 2))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, -1, 1), c(2, 1, 1)))
})

test_that("Test that .procMedGraphLayout works - Two fully connected serial mediators", {
  graph <- createDummyGraphModelTwoSerialMediators(connected = TRUE)

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, c(0, 3, 1, 2))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, -1), c(2, 2)))
})

test_that("Test that .procMedGraphLayout works - Two sparsely connected serial mediators", {
  graph <- createDummyGraphModelTwoSerialMediators(sparse = TRUE)

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, c(0, 3, 1, 2))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, 1), c(2, 2)))
})

test_that("Test that .procMedGraphLayout works - Three serial mediators", {
  graph <- createDummyGraphModelThreeSerialMediators()

  graphWithLayout <- jaspProcess:::.procMedGraphLayout(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, c(0, 4, 1, 2, 3))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, -1, 1, 2), c(2, 1, 1, 1)))
})

test_that("Test that .procGraphLayoutConceptual works - Moderated mediation", {
  graph <-  createDummyGraphModelModeratedMediation()

  graphWithLayout <- jaspProcess:::.procGraphLayoutConceptual(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, c(0, 2, 1, 1, NA, 1))
  expect_equal(igraph::V(graphWithLayout)$posY, c(0, 0, 1, -1, NA, 0))
})

test_that("Test that .procGraphLayoutConceptual works - Moderated moderation", {
  graph <-  createDummyGraphModelModeratedModeration()

  graphWithLayout <- jaspProcess:::.procGraphLayoutConceptual(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 1, 0.5, 1.5, NA, 0.5), c(1, 1, 1, 1, 4, 2)))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, 1, 0.5, NA, 0, 0.5), c(2, 1, 1, 4, 1, 1)))
})

test_that("Test that .procGraphLayoutConceptual works - Double moderated moderation", succeed(
  message = "Needs to be implemented"
))

test_that("Test that .procGraphLayoutConceptual works - Two moderated moderators", {
  graph <-  createDummyGraphModelTwoModeratedModerators()

  graphWithLayout <- jaspProcess:::.procGraphLayoutConceptual(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 1, 0.5, 1.5, 0.5, 1.5, NA, 0.5), c(1, 1, 1, 1, 1, 1, 8, 4)))
  expect_equal(igraph::V(graphWithLayout)$posY, rep(c(0, 1, 0.5, -1, -0.5, NA, 0, 0.5, 0, -0.5), c(2, 1, 1, 1, 1, 8, 1, 1, 1, 1)))
})

test_that("Test that .procGraphLayoutStatistical works - Moderated mediation", {
  graph <-  createDummyGraphModelModeratedMediation()

  graphWithLayout <- jaspProcess:::.procGraphLayoutStatistical(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, c(0, 2, 1, 1, 1))
  expect_equal(igraph::V(graphWithLayout)$posY, c(0, 0, 1, 2, 3))
})

test_that("Test that .procGraphLayoutStatistical works - Moderated moderation", {
  graph <-  createDummyGraphModelModeratedModeration()

  graphWithLayout <- jaspProcess:::.procGraphLayoutStatistical(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 1, 0.5), c(1, 1, 6)))
  expect_equal(igraph::V(graphWithLayout)$posY, c(0, 0:6))
})

test_that("Test that .procGraphLayoutStatistical works - Double moderated moderation", succeed(
  message = "Needs to be implemented"
))

test_that("Test that .procGraphLayoutStatistical works - Two moderated moderators", {
  graph <-  createDummyGraphModelTwoModeratedModerators()

  graphWithLayout <- jaspProcess:::.procGraphLayoutStatistical(graph)

  expect_equal(igraph::V(graphWithLayout)$posX, rep(c(0, 1, 0.5), c(1, 1, 12)))
  expect_equal(igraph::V(graphWithLayout)$posY, c(0, 0 , 1, 2, -1, -2, 3, 4, -3, -4, 5, -5, 6, -6))
})

# SD probe labels ---------------------------------------------------------

test_that("Test that .procSDProbeLabels produces lavaan-safe labels", {
  labels <- jaspProcess:::.procSDProbeLabels(c(-2, -1, 0, 1, 2))
  expect_equal(labels, c("Mean_minus_2SD", "Mean_minus_1SD", "Mean", "Mean_plus_1SD", "Mean_plus_2SD"))
})

test_that("Test that .procSDProbeLabels handles decimal SD values", {
  labels <- jaspProcess:::.procSDProbeLabels(c(-1.5, 0, 1.5))
  expect_equal(labels, c("Mean_minus_1p5SD", "Mean", "Mean_plus_1p5SD"))
})

test_that("Test that .procEffectsTablesGetConditionalLabels converts SD labels for display", {
  # Simulate a path with SD probe labels as they'd appear after lavaan parsing
  paths <- list(
    list(c("X", "Y"), c("W", "Mean_minus_1SD")),
    list(c("X", "Y"), c("W", "Mean")),
    list(c("X", "Y"), c("W", "Mean_plus_1p5SD"))
  )
  mods <- "W"
  result <- jaspProcess:::.procEffectsTablesGetConditionalLabels(paths, mods)
  expect_equal(result[["W"]], c("Mean-1SD", "Mean", "Mean+1.5SD"))
})

# Safe factor levels ------------------------------------------------------
# Factor dummy variables are named <factor><level> and later parsed as R/lavaan
# code, so level labels with spaces or other special characters used to crash
# the analysis. See jasp-stats/jasp-issues#3597.

test_that("Test that .procSafeFactorLevels makes special characters in factor levels name-safe", {
  dataset <- data.frame(
    X = c("control", "emotion regulation", "self-help", "v2.0 test"),
    stringsAsFactors = FALSE
  )
  result <- jaspProcess:::.procSafeFactorLevels(dataset, list(factors = list("X")))
  expect_equal(levels(result[["X"]]), c("control", "emotion.regulation", "self.help", "v2.0.test"))
})

test_that("Test that .procSafeFactorLevels leaves valid and numeric levels unchanged", {
  dataset <- data.frame(
    fac = c("control", "experimental", "m", "f"),
    num = c("1", "2", "3", "10"),
    stringsAsFactors = FALSE
  )
  result <- jaspProcess:::.procSafeFactorLevels(dataset, list(factors = list("fac", "num")))
  expect_equal(levels(result[["fac"]]), c("control", "experimental", "f", "m"))
  expect_equal(levels(result[["num"]]), c("1", "10", "2", "3"))
})

test_that("Test that .procSafeFactorLevels keeps colliding levels distinct", {
  dataset <- data.frame(X = c("a b", "a-b"), stringsAsFactors = FALSE)
  result <- jaspProcess:::.procSafeFactorLevels(dataset, list(factors = list("X")))
  expect_equal(levels(result[["X"]]), c("a.b", "a.b_1"))
})

test_that("Test that .procSafeFactorLevels only relabels declared factor columns", {
  dataset <- data.frame(X = c("a b", "c d"), Z = c("e f", "g h"), stringsAsFactors = FALSE)
  result <- jaspProcess:::.procSafeFactorLevels(dataset, list(factors = list("X")))
  expect_equal(levels(result[["X"]]), c("a.b", "c.d"))
  expect_identical(result[["Z"]], c("e f", "g h"))
})

test_that("Test that .procCheckFactorLevels rejects levels that clash with the interaction separator", {
  dataset <- data.frame(
    ok    = c("ctrl", "treat_A", "_treat", "a b"),
    dbl   = c("ctrl", "treat__A", "treat__B", "ctrl"),
    trail = c("ctrl", "treat_", "ctrl", "ctrl"),
    space = c("ctrl", "treat _", "ctrl", "ctrl"),
    stringsAsFactors = FALSE
  )
  expect_silent(jaspProcess:::.procCheckFactorLevels(dataset, "ok"))
  expect_error(jaspProcess:::.procCheckFactorLevels(dataset, c("ok", "dbl")), "treat__A, treat__B", class = "validationError")
  expect_error(jaspProcess:::.procCheckFactorLevels(dataset, "trail"), "treat_\\.", class = "validationError")
  # Also after the name-safe relabelling ("treat _" -> "treat._" ends with "_")
  expect_error(jaspProcess:::.procCheckFactorLevels(dataset, "space"), "treat _", class = "validationError")
})

# Covariates in the Hayes configuration input ------------------------------

createDummyGraphModelMediationCovariates <- function() {
  # Simple mediation (X = contGamma, M = contcor1, Y = contNormal) with two covariates
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graph <- create_graph_from_edgeList(edgeList)
  return(jaspProcess:::.procGraphAddCovariates(graph, c("contcor2", "debCollin1")))
}

test_that("Test that .procGraphAddCovariates works", {
  graph <- createDummyGraphModelMediationCovariates()
  edges <- paste(igraph::E(graph)$source, igraph::E(graph)$target, sep = "->")

  # Covariates enter the mediator and outcome equations, but not the equation of X
  expect_setequal(edges, c(
    "contGamma->contNormal", "contGamma->contcor1", "contcor1->contNormal",
    "contcor2->contNormal", "contcor2->contcor1", "debCollin1->contNormal", "debCollin1->contcor1"
  ))
  expect_equal(igraph::V(graph)[isCov]$name, c("contcor2", "debCollin1"))
  # Covariates are exogenous but they are not treatment variables
  expect_true(all(igraph::V(graph)[isCov]$isExo))
  expect_equal(igraph::V(graph)[isTreat]$name, "contGamma")
  expect_equal(igraph::V(graph)[isMed]$name, "contcor1")
})

test_that("Test that .procGraphAddCovariates works - no covariates", {
  graph <- createDummyGraphModelModeratedMediation()
  expect_identical(jaspProcess:::.procGraphAddCovariates(graph, character(0)), graph)
  expect_false(any(igraph::V(graph)$isCov))
})

test_that("Test that .procGraphAddCovariates works - moderated mediation", {
  graph <- jaspProcess:::.procGraphAddCovariates(createDummyGraphModelModeratedMediation(), "debCollin1")

  # No edges into moderators or interaction terms
  expect_setequal(igraph::E(graph)[.from("debCollin1")]$target, c("contNormal", "contcor1"))
  # Moderation structure is unchanged
  expect_true(igraph::E(graph)[source == "contGamma" & target == "contNormal"]$isMod)
  expect_equal(igraph::V(graph)[isTreat]$name, "contGamma")
})

test_that("Test that .procGraphAddCovariates rejects covariates that are already in the model", {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graph <- create_graph_from_edgeList(edgeList)

  # X, a mediator, or Y as a covariate
  for (v in c("contGamma", "contcor1", "contNormal")) {
    expect_error(jaspProcess:::.procGraphAddCovariates(graph, c("contcor2", v)), paste0("Remove ", v, " from the covariates"))
  }
  # A moderator as a covariate
  expect_error(jaspProcess:::.procGraphAddCovariates(createDummyGraphModelModeratedMediation(), "contcor2"), "Remove contcor2 from the covariates")
})

test_that("Test that .procModelGraphSingleModel adds covariates for Hayes configurations", {
  modelOptions <- list(
    inputType = "inputModelNumber",
    modelNumber = 4,
    modelNumberIndependent = "contGamma",
    modelNumberMediators = list("contcor1"),
    modelNumberModeratorW = "",
    modelNumberModeratorZ = "",
    modelNumberCovariates = list("contcor2")
  )
  graph <- jaspProcess:::.procModelGraphSingleModel(modelOptions, globalDependent = "contNormal")

  expect_setequal(igraph::E(graph)[.from("contcor2")]$target, c("contNormal", "contcor1"))
  expect_equal(igraph::V(graph)[isCov]$name, "contcor2")

  # Analyses saved before the option existed have no covariates
  modelOptions[["modelNumberCovariates"]] <- NULL
  graph <- jaspProcess:::.procModelGraphSingleModel(modelOptions, globalDependent = "contNormal")

  expect_false(any(igraph::V(graph)$isCov))
  expect_equal(igraph::ecount(graph), 3)
})

test_that("Test that .procModelGraphSingleModel does not encode covariate names twice", {
  # The analysis form sends the variables of a model encoded, older JASP versions sent the plain names
  testthat::local_mocked_bindings(
    encodeColNames = function(x, ...) paste0("enc_", x),
    decodeColNames = function(x, ...) sub("^enc_", "", x),
    .package = "jaspProcess"
  )
  modelOptions <- list(
    inputType = "inputModelNumber",
    modelNumber = 4,
    modelNumberIndependent = "enc_contGamma",
    modelNumberMediators = list("enc_contcor1"),
    modelNumberModeratorW = "",
    modelNumberModeratorZ = "",
    modelNumberCovariates = list("enc_contcor2", "facGender")
  )
  graph <- jaspProcess:::.procModelGraphSingleModel(modelOptions, globalDependent = "enc_contNormal")

  expect_setequal(igraph::V(graph)[isCov]$name, c("enc_contcor2", "enc_facGender"))
})

test_that("Test that .procGraphAddParNamesSingleModel works - covariates", {
  graph <- jaspProcess:::.procGraphAddParNamesSingleModel(createDummyGraphModelMediationCovariates())
  # Covariate paths: f into the mediator, g into the outcome
  expect_equal(igraph::E(graph)$parSymbol, c("c", "a", "b", "g", "f", "g", "f"))
  expect_equal(igraph::E(graph)$parName, c("c1", "a1", "b1", "g1", "f1", "g2", "f2"))
})

test_that("Test that .procRecognizeModelNumber ignores covariates", {
  edgeList <- matrix(c("contGamma", "contNormal",
                       "contGamma", "contcor1",
                       "contcor1", "contNormal"
  ), ncol = 2, byrow = TRUE)
  graphMediation <- create_graph_from_edgeList(edgeList)

  expect_equal(
    jaspProcess:::.procRecognizeModelNumber(createDummyGraphModelMediationCovariates()),
    jaspProcess:::.procRecognizeModelNumber(graphMediation)
  )
  expect_true(4 %in% jaspProcess:::.procRecognizeModelNumber(createDummyGraphModelMediationCovariates()))

  graph_5_14 <- jaspProcess:::.procGraphAddCovariates(createDummyGraphModelModeratedMediation(), "debCollin1")
  expect_equal(jaspProcess:::.procRecognizeModelNumber(graph_5_14), c(5, 14))
})

test_that("Test that .procGraphLayoutStatistical places covariates in a row below the diagram", {
  graph <- jaspProcess:::.procGraphLayoutStatistical(createDummyGraphModelMediationCovariates())
  covNodes <- igraph::V(graph)[isCov]

  # X is at (0, 0), M at (1, 1) and Y at (2, 0): the covariates are centred below them
  expect_equal(covNodes$posX, c(0.5, 1.5))
  expect_equal(covNodes$posY, c(-1, -1))
  expect_false(anyNA(igraph::V(graph)$posY))
})

test_that("Test that covariate paths do not run through nodes in the statistical path plot", {
  # Covariates used to be stacked below X, so that their paths ran through the
  # covariates above them and through mediators (in model 6, C -> Y lay on top of C -> M2 -> Y)
  meds <- c("contcor1", "contcor2", "contExpon")
  covs <- c("debMiss1", "debMiss30", "debMiss80", "contBinom")
  halfSize <- jaspProcess:::.procPathPlotNodeSize() / 2
  nTested <- 0

  for (model in jaspProcess:::.procHardCodedModelNumbers()) {
    # Number of mediators and covariates: up to two covariates, or four with one mediator
    for (k in list(c(1, 4), c(2, 2), c(3, 2))) {
      modelOptions <- list(
        inputType = "inputModelNumber", modelNumber = model, modelNumberIndependent = "contGamma",
        modelNumberMediators = as.list(meds[seq_len(k[1])]), modelNumberModeratorW = "contWide",
        modelNumberModeratorZ = "contNarrow", modelNumberCovariates = as.list(covs[seq_len(k[2])])
      )
      graph <- jaspProcess:::.procGraphLayoutStatistical(
        jaspProcess:::.procModelGraphSingleModel(modelOptions, globalDependent = "contNormal")
      )
      V <- igraph::V(graph)
      E <- igraph::E(graph)

      # Skip models that need more mediators than given (placeholders remain)
      if (!all(V[!isInt]$name %in% c("contGamma", meds, "contWide", "contNarrow", covs, "contNormal"))) next

      pos <- cbind(V$posX, V$posY)
      rownames(pos) <- V$name
      # Skip models whose own nodes are drawn on the same spot (some models with
      # three mediators, independent of covariates)
      if (anyDuplicated(pos[!V$isCov & !is.na(pos[, 1]), , drop = FALSE]) > 0) next

      config <- sprintf("Model %d with %d mediator(s) and %d covariate(s)", model, k[1], k[2])
      for (e in which(E$source %in% V$name[V$isCov])) {
        isOther <- !(V$name %in% c(E$source[e], E$target[e])) & !is.na(pos[, 1])
        hits <- jaspProcess:::.procSegmentHitsBox(
          pos[E$source[e], 1], pos[E$source[e], 2], pos[E$target[e], 1], pos[E$target[e], 2],
          pos[isOther, 1], pos[isOther, 2], halfSize
        )
        expect_false(any(hits), label = sprintf("%s: path %s -> %s runs through %s",
          config, E$source[e], E$target[e], paste(V$name[isOther][hits], collapse = ", ")))
      }

      # Covariates keep a full step away from all other nodes
      drawn <- pos[!is.na(pos[, 1]), , drop = FALSE]
      gap <- pmax(abs(outer(drawn[, 1], drawn[, 1], "-")), abs(outer(drawn[, 2], drawn[, 2], "-")))
      diag(gap) <- Inf
      expect_true(all(gap[rownames(drawn) %in% V$name[V$isCov], ] >= 1), label = sprintf("%s: covariates keep their distance", config))

      nTested <- nTested + 1
    }
  }
  expect_gt(nTested, 100)
})

test_that("Test that .procSegmentHitsBox works", {
  hits <- function(x1, y1, x2, y2, boxX, boxY) jaspProcess:::.procSegmentHitsBox(x1, y1, x2, y2, boxX, boxY, halfSize = 0.25)
  # Through the centre, and through a corner
  expect_true(hits(0, 0, 2, 0, 1, 0))
  expect_true(hits(0, 0, 2, 2, 1.2, 0.8))
  # Passing above the box, and ending before it
  expect_false(hits(0, 0, 2, 0, 1, 0.5))
  expect_false(hits(0, 0, 0.5, 0, 1, 0))
  # Vertical segments (parallel to two sides of the box)
  expect_true(hits(1, -2, 1, 2, 1, 0))
  expect_false(hits(1.5, -2, 1.5, 2, 1, 0))
  # Vectorised over boxes
  expect_equal(hits(0, 0, 2, 0, c(1, 1, 3), c(0, 1, 0)), c(TRUE, FALSE, FALSE))
})

test_that("Test that .procSegmentsCross works", {
  cross <- function(a, b) jaspProcess:::.procSegmentsCross(a[1], a[2], a[3], a[4], b[1], b[2], b[3], b[4])
  expect_true(cross(c(0, 0, 2, 2), c(0, 2, 2, 0)))
  # Paths into the same node do not cross
  expect_false(cross(c(0, 0, 1, 1), c(2, 0, 1, 1)))
  # Parallel paths, and paths that would only cross when extended
  expect_false(cross(c(0, 0, 2, 0), c(0, 1, 2, 1)))
  expect_false(cross(c(0, 0, 1, 1), c(3, 0, 2, 1)))
})

test_that("Test that .procResCovGraphWithoutCovariates works", {
  resCovGraph <- jaspProcess:::.procResCovGraphSingleModel(
    createDummyGraphModelMediationCovariates(),
    list(independentCovariances = TRUE, mediatorCovariances = TRUE, dependentCovariances = TRUE)
  )
  covariates <- c("contcor2", "debCollin1")
  # With independent covariances, the covariates covary with X and with each other
  expect_true(any(igraph::as_edgelist(resCovGraph) %in% covariates))

  edges <- igraph::as_edgelist(jaspProcess:::.procResCovGraphWithoutCovariates(resCovGraph, covariates))
  expect_false(any(edges %in% covariates))
  # The (residual) variances of X, M and Y are kept
  expect_setequal(paste(edges[, 1], edges[, 2]), c("contGamma contGamma", "contcor1 contcor1", "contNormal contNormal"))

  # Without covariates, nothing changes
  expect_identical(jaspProcess:::.procResCovGraphWithoutCovariates(resCovGraph, character(0)), resCovGraph)
})

test_that("Test that .procResiduals works", {
  set.seed(1)
  dat <- data.frame(x = rnorm(100), w = rnorm(100))
  dat$m <- 0.5 * dat$x + rnorm(100)
  dat$y <- 0.3 * dat$x + 0.4 * dat$m + 0.2 * dat$w + 0.3 * dat$x * dat$w + rnorm(100)
  lmM <- lm(m ~ x, dat)
  lmY <- lm(y ~ x + m + w + x:w, dat)

  # With and without a mean structure (intercepts), and with an interaction term
  for (meanstructure in c(TRUE, FALSE)) {
    fit <- lavaan::sem("m ~ x\ny ~ x + m + w + x:w", data = dat, fixed.x = TRUE, meanstructure = meanstructure)
    res <- jaspProcess:::.procResiduals(fit)

    expect_named(res, c("m", "y"))
    expect_equal(res[["m"]][["predicted"]], unname(fitted(lmM)))
    expect_equal(res[["y"]][["predicted"]], unname(fitted(lmY)))
    expect_equal(res[["y"]][["residual"]], unname(residuals(lmY)))
    # Standardized by the ML estimate of the residual variance
    expect_equal(res[["y"]][["standardized"]], unname(residuals(lmY)) / sqrt(mean(residuals(lmY)^2)))
  }
})

test_that("Test that .procGetAllModelsDependencies works", {
  options <- list(processModels = list(list(name = "Model 1"), list(name = "Model 2")))
  deps    <- jaspProcess:::.procGetAllModelsDependencies(options)

  expect_identical(deps, c(jaspProcess:::.procGetSingleModelsDependencies("1"), jaspProcess:::.procGetSingleModelsDependencies("2")))
  # Requesting output for a single model must not update the output that combines all models
  outputOptions <- c("residualVsFittedPlot", "residualQqPlot", "qqPlotCi", "qqPlotCiLevel", "conceptualPathPlot",
                     "statisticalPathPlot", "pathCoefficients", "mediationEffects", "totalEffects", "residualCovariances", "localTests")
  expect_false(any(vapply(deps, function(dep) dep[3] %in% outputOptions, logical(1))))
  expect_length(jaspProcess:::.procGetAllModelsDependencies(list(processModels = list())), 0)
})

test_that("Test that .procGetDependencies includes the bootstrap options", {
  # The fitted models depend on these, so changing one must refit (e.g., more bootstrap replications)
  deps <- jaspProcess:::.procGetDependencies()
  expect_true(all(c("errorCalculationMethod", "bootstrapSamples", "bootstrapCiType", "seed", "setSeed") %in% deps))
})

test_that("Test that .procBootstrappedCiFootnote works", {
  footnote <- jaspProcess:::.procBootstrappedCiFootnote("percentile")
  expect_equal(
    footnote,
    "Confidence intervals are percentile bootstrapped. Standard errors, <em>z</em>-values and <em>p</em>-values are not bootstrapped."
  )
  expect_false(grepl("delta method", footnote))
})

test_that("Bootstrap footnotes count the rows used by lavaan", {
  draws <- matrix(1, nrow = 5, ncol = 2)
  notes <- character()
  table <- list(addFootnote = function(text) notes <<- c(notes, text))
  options <- list(errorCalculationMethod = "bootstrap", bootstrapSamples = 5L)
  loadNamespace("lavaan")
  fit <- methods::new("lavaan", boot = list(coef = draws))
  jaspProcess:::.procBootstrapSamplesFootnote(table, fit, options)
  expect_length(notes, 0L)

  attr(fit@boot$coef, "error.idx") <- c(2L, 4L)
  jaspProcess:::.procBootstrapSamplesFootnote(table, fit, options)
  expect_equal(notes, jaspProcess:::.procBootstrapFailedSamplesFootnote(3L))
})
