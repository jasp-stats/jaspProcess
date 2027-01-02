#
# Copyright (C) 2023 University of Amsterdam and Netherlands eScience Center
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# Main function ----
ClassicProcessInternal <- function(jaspResults, dataset = NULL, options) {
  # Set title
  jaspResults$title <- gettext("Process Analysis")
  # Check if all models are ready to compute something
  ready <- .procIsReady(options)
  if (!ready) {
    # create empty summary table
    .procModelSummaryTable(jaspResults, options, NULL)
    return()
  }
  # Check for errors in dataset
  .procErrorHandling(dataset, options)
  # Create a container for each model
  modelsContainer <- .procContainerModels(jaspResults, options)

  if (ready) {
    # Transform input for each model into a graph for further processing
    .procModelGraph(jaspResults, options)
    # Add factor dummy variables manually to dataset
    # because lavaan does not do it automatically;
    # also add three-way interaction variables manually to dataset 
    # because lavaan does not allow threeway interaction regression terms
    dataset <- .procAddFactorDummyIntVars(jaspResults, dataset, options)
    # Add parameter names to graph of each model
    .procGraphAddParNames(jaspResults, options)
    # Compute quantiles at which to probe moderators for each model
    .procModProbes(jaspResults, dataset, options)
    # Add undirected graph for variances and covariances
    .procResCovGraph(jaspResults, options)
    # Create lavaan syntax for each model from graph
    .procModelSyntax(jaspResults, options)
    # Fit lavaan models based on syntax and dataset and update models container
    modelsContainer <- .procComputeResults(jaspResults, dataset, options)
    # Check if all models failed; if so, set error on main results
    .procCheckAllModelsFailed(jaspResults, options, modelsContainer)
    if (jaspResults$getError()) return()
    # Add parameter estimates from fitted models to graphs
    .procGraphAddEstimates(modelsContainer, options)
    # Create container for path plots for each model
    pathPlotContainer <- .procContainerPathPlots(jaspResults, options)
    # Create path plots for each model and add to container
    .procPathPlots(pathPlotContainer, options, modelsContainer)
    # Create table with model fit indices (AIC, ...)
    .procModelSummaryTable(jaspResults, options, modelsContainer)
    # Create R² table if requested
    .procRsquared(jaspResults, options, modelsContainer)
    # Create container for parameter estimates for each model
    parEstContainer <- .procContainerParameterEstimates(jaspResults, options, modelsContainer)
    # Create tables for parameter estimates
    .procParameterEstimateTables(parEstContainer, options, modelsContainer)
    # Create container for local test results for each model
    localTestContainer <- .procContainerLocalTests(jaspResults, options)
    # Create tables with local test results
    .procLocalTestTables(localTestContainer, dataset, options, modelsContainer)
    # Create residual plots for each dependent variable of each model if requested
    .procResidualPlots(jaspResults, options, modelsContainer)
    # Create html output with lavaan syntax for each model
    .procPlotSyntax(jaspResults, options, modelsContainer)
  }

  return()
}

# Helper function for generic dependencies of all models
.procGetDependencies <- function() {
  return(c(
    "dependent", "covariates", "factors", "naAction", "emulation", "estimator",
    "meanCenteredModeration", "standardizedModelEstimates", "errorCalculationMethod", "bootstrapSamples",
    "bootstrapCiType", "mcmcBurnin", "mcmcSamples", "mcmcChains", "seed", "setSeed", "nuPriorMu",
    "nuPriorSigma", "betaPriorMu", "betaPriorSigma", "psiPriorAlpha",
    "psiPriorBeta", "rhoPriorAlpha", "rhoPriorBeta", "moderationProbes",
    "moderationProbeType", "moderationProbesMeanSD"
  ))
}

# Init functions ----
.procModelIsComplete <- function(mod) {
  if (mod[["inputType"]] == "inputVariables") {
    if (length(mod[["processRelationships"]]) == 0)
      return(FALSE)

    rowsComplete <- sapply(mod[["processRelationships"]], function(row) {
      row[["processIndependent"]] != "" && row[["processDependent"]] != "" &&
        row[["processType"]] != "" && (
          (row[["processType"]] == "directs" && row[["processVariable"]] == "") ||
          (row[["processType"]] != "directs" && row[["processVariable"]] != "")
        )
    })

    return(all(rowsComplete))
  }

  return(TRUE)
}

.procIsReady <- function(options) {
  if (options[["dependent"]] == "" || (length(options[["covariates"]]) == 0 && length(options[["factors"]]) == 0))
    return(FALSE)

  if (length(options[["processModels"]]) == 0)
    return(FALSE)

  modelsComplete <- sapply(options[["processModels"]], .procModelIsComplete)

  return(all(modelsComplete))
}

.procContainerModels <- function(jaspResults, options) {
  if(is.null(jaspResults[["modelsContainer"]])) {
    modelsContainer <- createJaspContainer()
  } else {
    modelsContainer <- jaspResults[["modelsContainer"]]
  }

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]
    if (is.null(modelsContainer[[modelName]])) {
      container <- createJaspContainer(title = modelName)
      container$dependOn(
        options = .procGetDependencies(),
        nestedOptions = .procGetSingleModelsDependencies(as.character(i))[-1] # omit model name
      )
      modelsContainer[[modelName]] <- container
      # Tables that combine all models only depend on the options of the models they were created for (see
      # .procGetAllModelsDependencies), so a model that was added has to be included by recreating them
      jaspResults[["modelSummaryTable"]] <- NULL
      jaspResults[["rSquaredTable"]]     <- NULL
    }
  }

  jaspResults[["modelsContainer"]] <- modelsContainer

  return(modelsContainer)
}

.procModelGraph <- function(jaspResults, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    # We need to regenerate the model graph everytime because it gets
    # modified in a later step
    graph <- try(.procModelGraphSingleModel(options[["processModels"]][[i]], globalDependent = options[["dependent"]]))
    state <- createJaspState(object = graph)
    modelsContainer[[modelName]][["graph"]] <- state
  }
}

.procModelGraphSingleModel <- function(modelOptions, globalDependent, options) {
  processRelationships <- switch(modelOptions[["inputType"]],
    inputVariables = modelOptions[["processRelationships"]],
    # Insert function for plotting conceptual hard-coded Hayes model, in case
    # no estimation takes place yet (because of not having filled in all necessary
    # variables)
    inputModelNumber = .procGetHardCodedModel(modelOptions[["modelNumber"]], length(modelOptions[["modelNumberMediators"]]))
  )
  ## TODO: Models involving moderated moderation 19,20,69,71,73

  graph <- .procProcessRelationshipsToGraph(processRelationships, modelOptions[["inputType"]] == "inputVariables")

  if (modelOptions[["inputType"]] == "inputModelNumber") {
    graph <- .procModelGraphInputModelNumber(graph, modelOptions, globalDependent)
    covariates <- unlist(modelOptions[["modelNumberCovariates"]])
    if (length(covariates) > 0)
      graph <- .procGraphAddCovariates(graph, .procEncodeColNames(covariates))
  }

  if (!igraph::is_dag(graph)) stop(.procDagMsg())

  return(graph)
}

.procGraphAddCovariates <- function(graph, covariates) {
  # Covariates (statistical controls) are regressed into every mediator and
  # outcome equation, but not into the equation of X, as in the default of the
  # PROCESS macro. They are stored as a graph attribute, so that later steps can
  # keep them out of the focal effects (see `isCov` in .procGraphAddAttributes)
  if (length(covariates) == 0) return(graph)

  # Endogenous variables that are not interaction terms: mediators and outcome
  targets <- igraph::V(graph)[!isExo & !isInt]$name

  # A covariate must be a separate variable: as X, M or Y it would be regressed on
  # itself or duplicate a focal path, and as W or Z it would duplicate the
  # moderator's paths. The dialog prevents this, but R syntax does not.
  inModel <- covariates[covariates %in% igraph::V(graph)$name]
  if (length(inModel) > 0)
    stop(gettextf("Covariates must not also be the independent variable, a mediator, a moderator, or the dependent variable. Remove %s from the covariates.", paste(inModel, collapse = ", ")), call. = FALSE)

  graph <- igraph::add_vertices(graph, length(covariates), name = covariates)

  edgeSources <- rep(covariates, each = length(targets))
  edgeTargets <- rep(targets, times = length(covariates))
  graph <- igraph::add_edges(graph,
    edges = as.vector(rbind(edgeSources, edgeTargets)),
    source = edgeSources,
    target = edgeTargets
  )

  igraph::graph_attr(graph, "covariates") <- covariates

  return(.procGraphAddAttributes(graph))
}

.procProcessRelationshipsToGraph <- function(processRelationships, inputVariables = TRUE) {
  graph <- igraph::make_empty_graph()
  
  for (path in processRelationships) {
    dependent       <- path[["processDependent"  ]]
    independent     <- path[["processIndependent"]]
    type            <- path[["processType"       ]]
    processVariable <- path[["processVariable"   ]]

    # Encode variable names if the model is defined through the "Paths" dialog
    if (inputVariables) {
      dependent       <- .procEncodeColNames(dependent)
      independent     <- .procEncodeColNames(independent)
      processVariable <- .procEncodeColNames(processVariable)
    }

    # Add vertices for independent and dependent var
    verticesToAdd <- c(independent, dependent)
    # Add edge from independent to dependent
    edgesToAdd <- verticesToAdd

    if (type != "directs") {
      # Add vertice for processVariable
      verticesToAdd <- c(verticesToAdd, processVariable)
      # Add edge from processVariable to dependent
      edgesToAdd <- c(edgesToAdd, processVariable, dependent)
    }
    # Only add vertices that are not in graph yet
    verticesToAdd <- verticesToAdd[!verticesToAdd %in% igraph::V(graph)$name]

    # Add vertices with name attribute
    graph <- igraph::add_vertices(graph, length(verticesToAdd), name = verticesToAdd)
    # Add edges with source and target attribute
    graph <- igraph::add_edges(graph,
      edges = edgesToAdd,
      # Add source and target for each edge for simple querying
      source = edgesToAdd[seq(1, length(edgesToAdd), 2)], # Odd indices
      target = edgesToAdd[seq(2, length(edgesToAdd), 2)] # Even indices
    )

    if (type == "mediators") {
      # Add edges from independent to processVariable
      graph <- igraph::add_edges(graph,
        edges = c(independent, processVariable),
        source = independent,
        target = processVariable
      )
    }
    
    if (type == "confounders") {
      # Add extra edge from processVariable to independent
      graph <- igraph::add_edges(graph, edges = c(processVariable, independent), source = processVariable, target = independent)
    }

    if (type == "moderators") {
      # This routine adds three-way interactions (moderated moderation)
      # which are not available in standard lavaan syntax. These interactions
      # are represented as separate variables which are products of the three interacting variables.
      # The names of these variables are the interacting variable names separated by
      # double underscores, e.g.: var1__var2__var3
      # EDIT: Two-way interactions are now also added as product variables, e.g., var1__var2 because this is necessary
      # mean-centering before entering the analysis and specifying the covariance structure

      # Get all existing interaction terms
      sourceVars <- igraph::E(graph)[.to(dependent)]$source
      isInt <- grepl("__", sourceVars)
      if (any(isInt)) {
        # Split interaction terms
        varsSplit <- strsplit(sourceVars, "__")
        for (v in varsSplit[isInt]) {
          # If the second term of the interaction is the independent of current path
          # this indicates a three-way interaction with the independent variable
          if (v[length(v)] == independent) {
            # Create three-way interaction variable name: independent x moderator1 x moderator2
            interVarThree <- paste0(paste(v, collapse = "__"), "__", processVariable)
            # Also add a two-way interaction moderator1 x moderator2,
            # otherwise model might be underspecified
            interVarTwo <- paste0(v[1], "__", processVariable)
            # Add vertices and edges for interaction terms if not in graph yet
            intVerticesToAdd <- c(interVarTwo, interVarThree)[!c(interVarTwo, interVarThree) %in% igraph::V(graph)$name]

            graph <- igraph::add_vertices(graph, length(intVerticesToAdd), name = intVerticesToAdd)
            graph <- igraph::add_edges(graph,
                edges = c(interVarTwo, dependent, interVarThree, dependent),
                source = c(interVarTwo, interVarThree),
                target = c(dependent, dependent)
              )
          }
        }
      }
      # Add regular interaction independent x moderator var to regress on dependent var
      interVar <- paste0(independent, "__", processVariable)

      # Add vertices and edges for two-way interaction
      if (!interVar %in% igraph::V(graph)$name) {
        graph <- igraph::add_vertices(graph, 1, name = interVar)
      }
      graph <- igraph::add_edges(graph,
        edges = c(interVar, dependent),
        source = interVar, target = dependent
      )
    }
  }

  return(.procGraphAddAttributes(igraph::simplify(graph, edge.attr.comb = "first")))
}

.procGraphAddAttributes <- function(graph) {
  # Is node an interaction term
  igraph::V(graph)$isInt <- grepl("__", igraph::V(graph)$name)
  # Which are the node interaction vars
  igraph::V(graph)$intVars <- strsplit(igraph::V(graph)$name, "__")
  # How many interaction vars are there
  igraph::V(graph)$intLength <- sapply(igraph::V(graph)$intVars, length)
  # Is nested interaction term (fully included in higher-order interaction)
  igraph::V(graph)$isNestedInt <- igraph::V(graph)$isInt & sapply(igraph::V(graph)$intVars, function(vars1) {
    return(any(sapply(igraph::V(graph)$intVars, function(vars2) {
      # If interaction is fully included in higher-order interaction
      return(length(vars1) < length(vars2) && all(vars1 %in% vars2))
    })))
  })
  # Is not not nested interaction term
  igraph::V(graph)$isHigherOrderInt <- igraph::V(graph)$isInt & !igraph::V(graph)$isNestedInt
  # Is global dependent
  igraph::V(graph)$isDep <- igraph::degree(graph, mode = "out") == 0
  # Is exogenous
  igraph::V(graph)$isExo <- igraph::degree(graph, mode = "in") == 0
  # Is mediator
  igraph::V(graph)$isMed <- !igraph::V(graph)$isDep & !igraph::V(graph)$isExo
  # Is part of interaction term
  igraph::V(graph)$isPartOfInt <- sapply(igraph::V(graph)$name, function(v) {
    # Is node name part of any interaction term
    any(sapply(igraph::V(graph)$intVars, function(vars) v %in% vars[-1]))
  })
  # Is part of threeway interaction term
  igraph::V(graph)$isPartOfThreewayInt <- sapply(igraph::V(graph)$name, function(v) {
    any(sapply(igraph::V(graph)$intVars, function(vars) length(vars) > 2))
  })
  # Is covariate (statistical control, see .procGraphAddCovariates)
  igraph::V(graph)$isCov <- igraph::V(graph)$name %in% igraph::graph_attr(graph, "covariates")
  # Is treatment variable (i.e., X): When exo, not int, not part of int, and not a covariate
  igraph::V(graph)$isTreat <- igraph::V(graph)$isExo & !igraph::V(graph)$isInt & !igraph::V(graph)$isPartOfInt & !igraph::V(graph)$isCov
  # Is edge moderated
  igraph::E(graph)$isMod <- FALSE

  # Which are moderation variables for each edge; NA if none
  igraph::E(graph)$modVars <- NA

  for (i in 1:length(igraph::E(graph))) {
    sourceNode <- igraph::V(graph)[igraph::E(graph)$source[i]]

    if (sourceNode$isInt) {
      sourceNodeIntVars <- unlist(sourceNode$intVars)

      for (v in sourceNodeIntVars) {
        # Set all edges from var interacting with sourceNode to target as isMod
        igraph::E(graph)[source == v & target == igraph::E(graph)$target[i]]$isMod <- TRUE

        validV <- sourceNodeIntVars[sourceNodeIntVars != v]
        validV <- validV[paste(v, validV, sep = "__") %in% igraph::V(graph)$name]

        # Store unique moderating variables
        if (length(validV) > 0) {
          if (any(is.na(igraph::E(graph)[source == v & target == igraph::E(graph)$target[i]]$modVars))) {
            igraph::E(graph)[source == v & target == igraph::E(graph)$target[i]]$modVars <- validV
          } else {
            igraph::E(graph)[source == v & target == igraph::E(graph)$target[i]]$modVars <- list(
              unique(c(
                igraph::E(graph)[source == v & target == igraph::E(graph)$target[i]]$modVars[[1]],
                validV
              ))
            )
          }
        }
      }
    }
  }
  
  return(graph)
}

.procVarEncoding <- function() {
  # Encoding for dummy variables
  return(list(
    Y = "JaspProcess_Dependent_Encoded",
    X = "JaspProcess_Independent_Encoded",
    W = "JaspProcess_ModeratorW_Encoded",
    Z = "JaspProcess_ModeratorZ_Encoded",
    M = "JaspProcess_Mediator_Encoded"
  ))
}

.procEncodePath <- function(path) {
  # Encode all variables in a path
  return(lapply(path, function(v) {
    if (v %in% c("mediators", "moderators", "confounders", "directs", ""))
      return(v)
    if (grepl("M", v))
      return(gsub("M", .procVarEncoding()[["M"]], v))
    return(.procVarEncoding()[[v]])
  }))
}

.procEncodeProcessRelationships <- function(processRelationships) {
  # Encode all paths
  return(lapply(processRelationships, .procEncodePath))
}

.procEncodeColNames <- function(varNames) {
  # The analysis form sends the variables picked in a model's rows encoded (older JASP versions sent the plain names).
  # Encoding an encoded name again would also encode any column whose name occurs in it, e.g. a column "Encoded".
  if (length(varNames) == 0)
    return(varNames)

  isEncoded <- varNames != "" & decodeColNames(varNames, strict = TRUE) != varNames
  varNames[!isEncoded] <- encodeColNames(varNames[!isEncoded])
  return(varNames)
}

.procDecodeVarNames <- function(varNames) {
  # Decode a vector of var names
  encoding <- .procVarEncoding()
  for (nm in names(encoding)) {
    varNames <- gsub(encoding[[nm]], nm, varNames)
  }
  return(varNames)
}

.procReplaceDummyVars <- function(vars, modelOptions, globalDependent) {
  # Get encoding
  encoding <- .procVarEncoding()

  independent <- unlist(modelOptions[["modelNumberIndependent"]])
  mediators   <- unlist(modelOptions[["modelNumberMediators"  ]])
  modW        <- unlist(modelOptions[["modelNumberModeratorW" ]])
  modZ        <- unlist(modelOptions[["modelNumberModeratorZ" ]])

  # Apply the JASP coding to X, W, Z, and M if the user has specified the variables and 'vars' still contains the dummy version
  if (independent != "" && encoding$X %in% vars) {
    # Apply JASP encoding:
    jaspCodedX <- .procEncodeColNames(independent)
    # Sub the JASP-coded name into 'vars':
    vars       <- gsub(encoding$X, jaspCodedX, vars)
  }

  if (all(modW != "") && encoding$W %in% vars) {
    jaspCodedW <- .procEncodeColNames(modW)
    vars       <- gsub(encoding$W, jaspCodedW, vars)
  }

  if (all(modZ != "") && encoding$Z %in% vars) {
    jaspCodedZ <- .procEncodeColNames(modZ)
    vars       <- gsub(encoding$Z, jaspCodedZ, vars)
  }

  if (length(mediators) > 0 && any(grepl(encoding$M, vars))) {
    jaspCodedM <- .procEncodeColNames(mediators)

    ## Find the mediators in 'vars':
    meds <- grep(paste0("^", encoding$M, "\\d?$"), vars, value = TRUE)

    ### Which mediator index?
    medIdx <- stringr::str_extract(meds, "[0-9]")
    medIdx <- as.integer(medIdx[!is.na(medIdx)])

    if (length(medIdx) > 0) {
      for (i in seq_along(medIdx)) {
        if (length(mediators) >= medIdx[i])
          vars <- gsub(meds[i], jaspCodedM[medIdx[i]], vars)
      }
    } else { # If mediator has no index still replace
      for (i in seq_along(meds))
        vars <- gsub(meds[i], jaspCodedM[i], vars)
    }
  }

  # Apply the JASP encoding to Y if 'vars' still contains the dummy version:
  if(encoding$Y %in% vars)
    vars[vars %in% encoding$Y] <- globalDependent

  return(vars)
}

.procModelGraphInputModelNumber <- function(graph, modelOptions, globalDependent) {
  # Replace dummy vars in graph attributes
  igraph::V(graph)$name   <- .procReplaceDummyVars(igraph::V(graph)$name,   modelOptions = modelOptions, globalDependent = globalDependent)
  igraph::E(graph)$source <- .procReplaceDummyVars(igraph::E(graph)$source, modelOptions = modelOptions, globalDependent = globalDependent)
  igraph::E(graph)$target <- .procReplaceDummyVars(igraph::E(graph)$target, modelOptions = modelOptions, globalDependent = globalDependent)
  
  if (!is.null(igraph::E(graph)$modVars))
    igraph::E(graph)$modVars <- sapply(igraph::E(graph)$modVars,
                                       function(x) {
                                         if (all(!is.na(x)))
                                           .procReplaceDummyVars(x, modelOptions = modelOptions, globalDependent = globalDependent)
                                       }
                                ) # Returns a list!
  
  igraph::V(graph)$intVars <- sapply(igraph::V(graph)$intVars, .procReplaceDummyVars, modelOptions = modelOptions, globalDependent = globalDependent)

  if (any(igraph::V(graph)$isInt)) {
    igraph::V(graph)[isInt]$name <- unlist(sapply(igraph::V(graph)[isInt]$intVars, paste, collapse = "__"))
  }
  
  return(graph)
}

.procSafeFactorLevels <- function(dataset, options) {
  # Make factor level labels safe to embed in constructed variable names.
  # Factor dummy variables are named <factor><level> (via model.matrix and
  # paste0(factor, levels)), and those names are later parsed as code: as R
  # expressions in .procMeanCenter (str2lang) and as lavaan model syntax. A
  # level label containing a space or other character that is invalid inside a
  # name (e.g. "emotion regulation", "self-help") therefore breaks parsing.
  # See jasp-stats/jasp-issues#3597.
  #
  # Only characters that are invalid *within* a name are replaced; the level is
  # always prefixed by the (already safe) factor name, so a leading digit is
  # fine and purely numeric levels ("1", "2", ...) are left untouched. This is a
  # positional 1:1 relabel, so contrasts, level ordering and all estimates are
  # unchanged; only labels with special characters change (e.g.
  # "emotion regulation" -> "emotion.regulation"). make.unique guards against the
  # rare case of two distinct levels collapsing to the same safe label.
  for (f in unlist(options[["factors"]])) {
    if (is.null(dataset[[f]])) next
    dataset[[f]] <- as.factor(dataset[[f]])
    safeLevels <- .procSafeLevelLabels(levels(dataset[[f]]))
    levels(dataset[[f]]) <- make.unique(safeLevels, sep = "_")
  }
  return(dataset)
}

.procSafeLevelLabels <- function(levels) {
  # Replace runs of characters that are invalid within a name (see .procSafeFactorLevels)
  return(gsub("[^A-Za-z0-9._]+", ".", levels))
}

.procCheckFactorLevels <- function(dataset, factors) {
  # "__" separates the terms of interaction variables (e.g. <X>__<W>), and
  # factor dummy variables are named <factor><level>. A level label that
  # contains "__" or ends with "_" (also after .procSafeLevelLabels) is
  # therefore split at the wrong place when the interaction and centering
  # variables are built, which crashes the analysis. Stop early with a clear
  # message instead.
  for (f in factors) {
    levs <- levels(as.factor(dataset[[f]]))
    badLevels <- levs[grepl("__|_$", .procSafeLevelLabels(levs))]
    if (length(badLevels) > 0) {
      .quitAnalysis(gettextf(
        "Levels of the categorical variable %1$s must not contain two consecutive underscores (__) or end with an underscore (_), because __ separates the variables in interaction terms. Please rename these levels: %2$s.",
        f, paste(badLevels, collapse = ", ")
      ))
    }
  }
}

.procAddFactorDummyIntVars <- function(jaspResults, dataset, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]

  # Make factor level labels safe before they are glued into dummy variable
  # names and parsed as R/lavaan code (jasp-stats/jasp-issues#3597)
  dataset <- .procSafeFactorLevels(dataset, options)

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]
    graph <- modelsContainer[[modelName]][["graph"]]$object

    # Do not add dummy and interaction vars ONLY if model is not fitted
    # We need these vars for local tests etc later
    if (!.procCheckFitModel(graph)) next

    # Get all predictor vars
    sourceVars <- unique(igraph::E(graph)$source)

    # Create new (dummy-coded) variables for two and three-way interactions (moderated moderation)
    for (v in igraph::V(graph)[intLength >= 2]$intVars) {
      # Compute factor dummy variables involved in interaction
      varFormula <- formula(paste("~", paste(v, collapse = "*")))
      # Create model matrix but keep missing values in place because it needs to be merged with dataset later
      varDummyMat <- model.matrix(varFormula, data = model.frame(dataset, na.action = NULL))
      # Rename col names to match syntax
      colnames(varDummyMat) <- gsub(":", "__", colnames(varDummyMat))
      # Add interaction variables to dataset
      dataset <- cbind(dataset, varDummyMat[, -1])
      # Remove old interaction term
      sourceVars <- sourceVars[sourceVars != paste(v, collapse = "__")]
    }

    # Convert regression variables to formula
    sourceFormula <- formula(paste("~", paste(sourceVars, collapse = "+")))

    # Create dummy variables for factors, again keep missing values in place
    sourceDummyMat <- model.matrix(sourceFormula, data = model.frame(dataset, na.action = NULL))
    
    # Add dummy variables to dataset
    dataset <- cbind(dataset, sourceDummyMat)

    # Get dummy coding for contrasts
    contrasts <- attr(sourceDummyMat, "contrasts")

    contrastList <- list()

    for (f in names(contrasts)) {
      contrastList[[f]] <- do.call(contrasts[[f]], list(levels(as.factor(dataset[[f]]))))
    }

    # We need to make a new graph, otherwise igraph messes up the order of nodes
    facGraph <- igraph::make_empty_graph()

    # Decode names to match with graph node names (FIXME)
    names(contrastList) <- names(contrastList)
    
    # Split terms of predictor vars
    sourcVarsSplit <- strsplit(unique(igraph::E(graph)$source), "__")

    # Covariates are carried over to the new graph under their dummy-coded names
    covariates <- igraph::graph_attr(graph, "covariates")
    facCovariates <- character(0)

    # Replace dummy-coded variables in graph
    # Goes through all source variables and replaces them with dummy coded variable names
    # if necessary
    for (vars in sourcVarsSplit) {
      # Concatenate variable with factor levels from contrast list to get dummy variable name
      contr <- lapply(vars, function(v) {
        if (v %in% names(contrastList)) {
          return(paste0(v, colnames(contrastList[[v]])))
        } else {
          return(v)
        }
      })
  
      # Concatenate source var and interaction terms in dummy coded variable
      contr <- .doCallPaste(contr, sep = "__")
      sourceName <- paste(vars, collapse = "__")

      if (sourceName %in% covariates)
        facCovariates <- c(facCovariates, contr)
      

      # Add nodes for source variables not in graph
      contrNotInGraph <- contr[!contr %in% igraph::V(facGraph)$name]

      if (length(contrNotInGraph) > 0) {
        facGraph <- igraph::add_vertices(facGraph, length(contrNotInGraph), name = contrNotInGraph)
      }

      # Get target variable
      target <- igraph::E(graph)[.from(sourceName)]$target

      # Add nodes for targets not in graph
      targetNotInGraph <- target[!target %in% igraph::V(facGraph)$name]

      if (length(targetNotInGraph) > 0) {
        facGraph <- igraph::add_vertices(facGraph, length(targetNotInGraph), name = targetNotInGraph)
      }

      # Add edges between source and target variables
      for (t in target) {
        facGraph <- igraph::add_edges(facGraph,
          edges = as.vector(rbind(contr, t)),
          source = contr,
          target = t
        )
      }
    }

    if (length(facCovariates) > 0)
      igraph::graph_attr(facGraph, "covariates") <- facCovariates

    # Add attributes to graph
    facGraph <- .procGraphAddAttributes(facGraph)

    modelsContainer[[modelName]][["contrasts"]] <- createJaspState(contrastList)
    modelsContainer[[modelName]][["graph"]]$object <- facGraph
  }

  return(dataset)
}

.procGraphAddParNames <- function(jaspResults, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    graph <- modelsContainer[[modelName]][["graph"]]$object
    
    if (!.procCheckGraph(graph)) next

    graph <- .procGraphAddParNamesSingleModel(graph)
    modelsContainer[[modelName]][["graph"]]$object <- graph
  }
}

.procGraphAddParNamesSingleModel <- function(graph) {
  igraph::E(graph)$parSymbol <- ifelse(
    # If source is covariate -> f into a mediator, g into the global dependent
    # (as in the processR package), so that covariate paths are not read as a or c paths
    igraph::V(graph)[igraph::E(graph)$source]$isCov, ifelse(igraph::V(graph)[igraph::E(graph)$target]$isDep, "g", "f"),
    # Else If source is mediator and target is global dependent -> b
    ifelse(igraph::V(graph)[igraph::E(graph)$source]$isMed & igraph::V(graph)[igraph::E(graph)$target]$isDep, "b",
      # Else If source is mediator and target is not global dependent (i.e., other mediator) -> d
      ifelse(igraph::V(graph)[igraph::E(graph)$source]$isMed & !igraph::V(graph)[igraph::E(graph)$target]$isDep, "d",
        # Else If source is exogenous and target is mediator -> a
        ifelse(igraph::V(graph)[igraph::E(graph)$source]$isExo & igraph::V(graph)[igraph::E(graph)$target]$isMed, "a",
          # Else -> c
          "c")
      )
    )
  )
  # Get occurence of each symbol
  parSymbolTable <- table(igraph::E(graph)$parSymbol)
  # Enumerate each symbol as parIndex
  for (nm in names(parSymbolTable)) {
    igraph::E(graph)[parSymbol == nm]$parIndex <- 1:parSymbolTable[nm]
  }
  # Combine parSymbol and parIndex as parName
  igraph::E(graph)$parName <- paste0(igraph::E(graph)$parSymbol, igraph::E(graph)$parIndex)

  return(graph)
}

.procErrorHandling <- function(dataset, options) {
  dependent <- unlist(options[["dependent"]])
  covariates <- unlist(options[["covariates"]])
  factors <- unlist(options[["factors"]])

  .hasErrors(dataset, "run",
    type = c('observations', 'variance', 'infinity'),
    observations.target = c(
      dependent,
      covariates,
      factors
    ),
    observations.amount = '< 2',
    variance.target = c(
      dependent,
      covariates
    ),
    infinity.target = c(
      dependent,
      covariates
    ),
    exitAnalysisIfErrors = TRUE
  )
  contVariables <- c(dependent, covariates)
  if (length(covariates) > 1) {
    .hasErrors(dataset, "run",
      type = "varCovData",
      varCovData.target = contVariables,
      varCovData.corFun = stats::cov,
      varCovData.corArgs = list(use = "complete.obs"),
      exitAnalysisIfErrors = TRUE
    )
  }

  # Check that dependent variabels are continuous
  checkPath <- function(path, options) {
    return(path[["processDependent"]] %in% options[["factors"]] || 
      (path[["processIndependent"]] %in% options[["factors"]] && path[["processType"]] == "confounders"))
  }

  for (mod in options[["processModels"]]) {
    if (mod[["inputType"]] == "inputVariables") {
      for (path in mod[["processRelationships"]]) {
        if (checkPath(path, options)) {
          .quitAnalysis(gettext("Dependent variables must be continuous."))
        }
      }
    }
  }

  .procCheckFactorLevels(dataset, factors)
}

.procModelCompleteCases <- function(graph, dataset, options) {
  # Rows that lavaan uses for this model. With listwise deletion, these are the
  # cases that are complete on the model's own (dummy-coded) variables only.
  # Missing values in variables of other models, or in variables that are only
  # listed in the variable boxes, must not restrict this model's sample:
  # otherwise its moderators are centered and probed on a smaller sample than
  # the one lavaan fits, and the excluded rows enter the fit uncentered.
  if (is.null(options$naAction) || options$naAction != "listwise") {
    return(!logical(nrow(dataset)))
  }
  modelVars <- intersect(igraph::V(graph)$name, names(dataset))
  return(complete.cases(dataset[, modelVars, drop = FALSE]))
}

.procMeanCenter <- function(graph, dataset, options) {
  # Center interacting variables
  if (options$meanCenteredModeration) {
    # Only use complete cases for standardization with listwise deletion
    # Otherwise data entered into lavaan is not actually standardized
    isComplete <- .procModelCompleteCases(graph, dataset, options)

    for (v in unique(unlist(igraph::V(graph)[intLength > 1]$intVars))) {
      # Only center continuous variables
      if (v %in% options[["covariates"]]) {
        dataset[[v]][isComplete] <- scale(dataset[[v]][isComplete], center = TRUE, scale = FALSE)
      }
    }

    # Recalculate two- and three-way interaction variables with centered terms
    for (v in grep("__", names(dataset), value = TRUE)) {
      vSplit <- strsplit(v, "__")[[1]]
      vCentered <- eval(str2lang(paste(vSplit, collapse = "*")), envir = dataset)
      dataset[[v]] <- vCentered
    }
  }

  return(dataset)
}

# Create lavaan-safe labels for SD-based probes
.procSDProbeLabels <- function(sdVals) {
  vapply(sdVals, function(v) {
    if (v == 0) return("Mean")
    label <- as.character(abs(v))
    label <- gsub("\\.", "p", label) # decimal point -> p
    if (v < 0) paste0("Mean_minus_", label, "SD")
    else paste0("Mean_plus_", label, "SD")
  }, character(1))
}

.procModProbes <- function(jaspResults, dataset, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    graph <- modelsContainer[[modelName]][["graph"]]$object

    if (!.procCheckGraph(graph) || !.procCheckFitModel(graph)) next

    if (is.null(modelsContainer[[modelName]][["modProbes"]])) {
      modProbes <- .procModProbesSingleModel(modelsContainer[[modelName]], dataset, options)
      state <- createJaspState(object = modProbes)
      modelsContainer[[modelName]][["modProbes"]] <- state
    }
  }
}

.procModProbesSingleModel <- function(container, dataset, options) {
  probeType <- options[["moderationProbeType"]]

  graph <- container[["graph"]]$object
  # Get list of moderators
  modVars <- unique(unlist(lapply(igraph::V(graph)$intVars, function(vars) vars[-1])))

  contrasts <- container[["contrasts"]]$object

  # Mean-center data set before quantile computation
  dataset <- .procMeanCenter(container[["graph"]]$object, dataset, options)

  # If listwise missing value deletion, only use the model's complete cases for quantiles
  isComplete <- .procModelCompleteCases(graph, dataset, options)

  modProbes <- lapply(modVars, function(nms) {
    # Is moderator factor
    matchFac <- sapply(options[["factors"]], grepl, x = nms)

    if (length(matchFac) > 0 && any(matchFac)) { # If is factor
      whichFac <- unlist(options[["factors"]])[matchFac]
      conMat <- contrasts[[whichFac]]
      colIdx <- which(paste0(whichFac, colnames(conMat)) == nms)
      row.names(conMat) <- as.character(conMat[, colIdx])
      # Return matrix with dummy coding for each factor
      return(conMat[, colIdx])
    }

    vComplete <- dataset[[nms]][isComplete]

    if (probeType == "meanSD") {
      sdVals <- sapply(options[["moderationProbesMeanSD"]], function(row) row[["probeSD"]])
      m  <- mean(vComplete, na.rm = TRUE)
      s  <- sd(vComplete, na.rm = TRUE)
      probes <- m + sdVals * s
      names(probes) <- .procSDProbeLabels(sdVals)
      return(probes)
    }

    # Default: percentile-based probing
    probeVals <- sapply(options[["moderationProbes"]], function(row) row[["probePercentile"]])/100
    # If not factor return quantiles of continuous moderator
    return(quantile(vComplete, probs = probeVals, na.rm = TRUE))
  })
  
  names(modProbes) <- modVars
  return(modProbes)
}

.procResCovGraph <- function(jaspResults, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    if (
      !.procCheckGraph(modelsContainer[[modelName]][["graph"]]$object)
    ) next

    if (is.null(modelsContainer[[modelName]][["resCovGraph"]])) {
      resCovGraph <- .procResCovGraphSingleModel(modelsContainer[[modelName]][["graph"]]$object, modelOptions)
      state <- createJaspState(object = resCovGraph)
      modelsContainer[[modelName]][["resCovGraph"]] <- state
    }
  }
}

.procCombVars <- function(vars) {
  if (length(vars) > 1) return(as.vector(combn(vars, 2)))
  return(c(vars, vars))
}

.procResCovGraphAddEdges <- function(graph, edgesToAdd) {
  vars <- unique(edgesToAdd)
  varsNotInGraph <- vars[!vars %in% igraph::V(graph)$name]
  graph <- igraph::add_vertices(graph, length(varsNotInGraph), name = varsNotInGraph)
  graph <- igraph::add_edges(graph,
    edges = edgesToAdd,
    source = edgesToAdd[seq(1, length(edgesToAdd), 2)],
    target = edgesToAdd[seq(2, length(edgesToAdd), 2)]
  )
  return(graph)
}

.procResCovGraphSingleModel <- function(graph, modelOptions) {
  # Create new graph for covariances because we don't care about direction
  resCovGraph <- igraph::make_empty_graph(directed = FALSE)

  # Get all exogenous vars that are not interaction terms
  exoVars <- igraph::V(graph)[isExo]$name

  if (modelOptions[["independentCovariances"]]) {
    # Add vertices and edges for all combinations
    resCovGraph <- .procResCovGraphAddEdges(resCovGraph, c(rbind(exoVars, exoVars), .procCombVars(exoVars)))
    
    # Add error covariances between mediators and interactions with mediators
    # Create edge list between mediator and interacting variables (unique moderators + interaction variable names)
    if (any(igraph::V(graph)$isMed)) {
      medErrorVars <- Reduce(rbind, lapply(igraph::V(graph)[isMed]$name, function(med) {
        # Get variables interacting with mediator
        medIntVars <- igraph::V(graph)[intLength > 1 & sapply(igraph::V(graph)$intVars, function(vars) med %in% vars)]$intVars
        if (length(medIntVars) == 0) return(NULL)
        uniqueMedIntVars <- unique(unlist(medIntVars))
        # Create interaction variable names
        medIntVarsCollapsed <- sapply(medIntVars, paste, collapse = "__")
        return(cbind(med, c(medIntVarsCollapsed, uniqueMedIntVars)))
      }))

      # If any covariances
      if (is.matrix(medErrorVars) && ncol(medErrorVars) > 1) {
        # Remove self edges
        medErrorVars <- medErrorVars[medErrorVars[, 1] != medErrorVars[, 2], , drop = FALSE]
        # Flatten to vector
        medErrorVarsFlat <- as.vector(t(medErrorVars))
        resCovGraph <- .procResCovGraphAddEdges(resCovGraph, medErrorVarsFlat)
      }
    }
  }

  # Get all mediator vars that are not interaction terms
  medVars <- igraph::V(graph)[isMed & !isInt]$name

  if (length(medVars) > 0) {
    if (modelOptions[["mediatorCovariances"]]) {
      # Add vertices and edges for all combinations
      resCovGraph <- .procResCovGraphAddEdges(resCovGraph, .procCombVars(medVars))
    }

    resCovGraph <- .procResCovGraphAddEdges(resCovGraph, rbind(medVars, medVars))
  }

  # Add vertices and edges for dependent vars
  depVars <- igraph::V(graph)[isDep]$name

  if (modelOptions[["dependentCovariances"]]) {
    # Add vertices and edges for all combinations
    resCovGraph <- .procResCovGraphAddEdges(resCovGraph, .procCombVars(depVars))
  }
  
  resCovGraph <- .procResCovGraphAddEdges(resCovGraph, rbind(depVars, depVars))
  
  # Remove edges that are in graph from resCovGraph
  return(igraph::difference(resCovGraph, igraph::as.undirected(graph)))
}

.procModelSyntax <- function(jaspResults, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]

  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    if (
      !.procCheckGraph(modelsContainer[[modelName]][["graph"]]$object)
    ) next

    if (is.null(modelsContainer[[modelName]][["syntax"]])) {
      syntax <- .procModelSyntaxSingleModel(modelsContainer[[modelName]], options)
      state <- createJaspState(object = syntax)
      modelsContainer[[modelName]][["syntax"]] <- state
    }
  }
}

.procModelSyntaxSingleModel <- function(container, options) {
  graph <- container[["graph"]]$object
  
  doFit <- .procCheckFitModel(graph)

  regSyntax <- .procRegSyntax(graph)
  
  medEffectSyntax <- ""
  resCovSyntax <- ""

  if (doFit) {
    medEffectSyntax <- .procMedEffectsSyntax(graph,
      container[["modProbes"]]$object,
      container[["contrasts"]]$object
    )
    
    resCovSyntax <- .procResCovSyntax(container[["resCovGraph"]]$object)
  }

  headerJasp <- "
  # -------------------------------------------
  # Conditional process model generated by JASP
  # -------------------------------------------
  "

  headerResCov <- "
  # Residual covariances"

  headerMedEffects <- "
  # Mediation, indirect, and total effects"

  return(paste(
    headerJasp,
    regSyntax,
    headerResCov,
    resCovSyntax,
    headerMedEffects,
    medEffectSyntax,
    sep = "\n")
  )
}

.procRegSyntax <- function(graph) {
  # Concatenate graph to regression equations
  # e.g., target ~ source1 + source2 + ...
  uniqueTargets <- unique(igraph::E(graph)$target)
  regLines <- sapply(uniqueTargets, function(e) {
    rhs <- paste(
      igraph::E(graph)[.to(e)]$parName,
      igraph::E(graph)[.to(e)]$source,
      sep = "*", collapse = " + "
    )
    return(paste(e, rhs, sep = " ~ "))
  })
  return(paste(regLines, collapse = "\n"))
}

.procMedEffectsSyntaxMergeFacMods <- function(mods, contrFacVars, modOut, sep) {
  # Concatenates the dummy variables of factor moderators so they are not combined with each other as other moderators
  if (length(contrFacVars) > 0) {
    # Check if moderator is part of which contrast, returns NA if not
    modInWhichContr <- sapply(mods, function(v) {
      whichContr <- which(sapply(contrFacVars, function(contr) v %in% contr))
      if (length(whichContr) == 0) return(NA)
      return(whichContr)
    })
    # Replace dummy variables of factor moderators with concatenated variables
    for (i in unique(na.omit(modInWhichContr))) {
      # Which dummy variables should be replaced
      modOutInContr <- which(!is.na(modInWhichContr) & modInWhichContr == i)
      # Replace dummy variables
      modOut[[modOutInContr[1]]] <- .doCallPaste(Filter(Negate(is.null), modOut[modOutInContr]), sep = sep)
      # If more than two factor levels remove variables for additional levels
      if (length(modOutInContr) > 1) {
        modOut <- modOut[-modOutInContr[-1]]
      }
    }
  }
  return(modOut)
}

.procMedEffectsSyntaxModPars <- function(pathEdge, sourceNode, contrFacVars, graph) {
  # Get moderator parameters for two-way interactions
  modPars <- lapply(pathEdge$modVars[[1]], function(v) {
    # Get edge for two way interaction between X and M
    twoWayEdge <- igraph::E(graph)[paste(sourceNode, v, sep = "__") %--% pathEdge$target]$parName

    # Concatenate two way edge parName with moderator
    return(paste(twoWayEdge, v, sep = "*"))
  })
  
  # Concatenate dummy variables for factor moderators
  modPars <- .procMedEffectsSyntaxMergeFacMods(pathEdge$modVars[[1]], contrFacVars, modPars, sep = " + ")
  
  # Get name of potential three-way interaction
  threeWayInt <- paste(c(pathEdge$source, pathEdge$modVars[[1]]), collapse = "__")

  if (length(pathEdge$modVars[[1]]) > 1 && threeWayInt %in% igraph::E(graph)$source) { # If three-way int
    # Get edge of three way interaction X x M1 x M2
    threeWayEdge <- igraph::E(graph)[threeWayInt %--% pathEdge$target]
    # Combine three way int parName with moderator
    threeWayModPars <- paste(
      threeWayEdge$parName,
      paste(pathEdge$modVars[[1]], collapse = "*"),
      sep = "*"
    )
    # Add to previous moderator terms
    modPars <- append(modPars, threeWayModPars)
  }
  return(modPars)
}

.procContrFacVars <- function(contrasts) {
  # Concatenate factor names with levels
  return(lapply(names(contrasts), function(contr) paste0(contr, colnames(contrasts[[contr]]))))
}

.procMedEffectsReplaceFactorLevels <- function(path, contrasts) {
  # Get factor names with level names
  contrFacVars <- .procContrFacVars(contrasts)
  # Is source node a factor with contrast
  sourceInContrFacVars <- sapply(contrFacVars, function(v) names(path)[1] %in% v)

  if (any(sourceInContrFacVars)) {
    # Replace factor in lhs with factor with level names appended
    facContr <- names(contrasts)[sourceInContrFacVars]
    facContrLevels <- paste(facContr, colnames(contrasts[[facContr]]), sep = "__")
    lhs <- paste(c(facContr, names(path)[-1]), collapse = "__")
    lhs <- apply(expand.grid(lhs, facContrLevels), 1, paste, collapse = ".")
  } else {
    # Just concatenate path vars to lhs
    lhs <- paste(names(path), collapse = "__")
  }

  return(lhs)
}

.procGetModsOnPath <- function(path, graph) {
  # Get unique moderators on path
  return(unique(na.omit(unlist(sapply(2:length(path), function(i) {
    return(igraph::E(graph)[names(path)[i-1] %--% names(path)[i]]$modVars)
  })))))
}

.procMedEffectsSyntaxGetLhs <- function(path, graph, modProbes, contrasts) {
  lhs <- .procMedEffectsReplaceFactorLevels(path, contrasts)
  
  # Get moderators on path
  modsOnPath <- .procGetModsOnPath(path, graph)

  if (!is.null(modsOnPath) && length(modsOnPath) > 0) { # If path is moderated
    # Get combinations of moderators
    modsOnPathWithProbes <- lapply(modsOnPath, function(v) {
      return(apply(
        expand.grid(v, gsub("\\%", "", names(modProbes[[v]]))), # Remove `%` from quantile name strings
        1, paste, collapse = "__"
      ))
    })
    
    # Concatenate dummy variables for factor moderators
    modsOnPathWithProbes <- .procMedEffectsSyntaxMergeFacMods(modsOnPath, .procContrFacVars(contrasts), modsOnPathWithProbes, sep = ".")
    
    # Add moderator combinations to left hand side
    lhs <- apply(expand.grid(lhs, apply(expand.grid(modsOnPathWithProbes), 1, paste, collapse = ".")), 1, paste, collapse = ".")
  }

  return(lhs)
}

.procMedEffectsSyntaxGetRhs <- function(path, graph, modProbes, contrasts) {
  # Get factor names with level names
  contrFacVars <- .procContrFacVars(contrasts)
  # Is source node a factor with contrast
  sourceInContrFacVars <- sapply(contrFacVars, function(v) names(path)[1] %in% v)
  
  if (any(sourceInContrFacVars)) {
    sourceFacVars <- contrFacVars[[which(sourceInContrFacVars)]]
  } else {
    sourceFacVars <- numeric(0)
  }

  rhs <- c()
  uniqueMods <- c()

  # Right hand side of lavaan syntax
  for (i in 2:length(path)) {
    # Get edge from path[-1] to path[i]
    if (any(sourceInContrFacVars) && names(path)[i-1] %in% sourceFacVars) {
      # Get all vars with factor levels as source nodes
      sourceNode <- sourceFacVars
    } else {
      # Just get previous node as source node
      sourceNode <- names(path)[i-1]
    }

    # Edge from previous node to current node
    pathEdge <- igraph::E(graph)[sourceNode %--% names(path)[i]]

    modVars <- unlist(pathEdge$modVars)

    # If no moderators on edge, return only parName
    if(any(is.na(modVars))) {
      pathEdgeRhs <- pathEdge$parName

      if (length(rhs) > 0) {
        # Multiply effects on indirect paths
        rhs <- paste(rhs, pathEdgeRhs, sep = "*")
      } else {
        rhs <- pathEdgeRhs
      }
    } else {
      # Get pars from moderators
      modPars <- .procMedEffectsSyntaxModPars(pathEdge, sourceNode, contrFacVars, graph)

      # Get sum of moderator terms
      modPars <- .doCallPaste(modPars, sep = " + ")

      # If indirect path add parentheses
      if (i > 1) {
        pathEdgeRhs <- paste0("(", pathEdge$parName, " + ", unlist(modPars), ")")
      } else {
        pathEdgeRhs <- paste(pathEdge$parName, unlist(modPars), sep = " + ")
      }

      if (length(rhs) > 0) {
        # Get all possible combinations with new moderators
        if (all(!modVars %in% uniqueMods)) {
          rhs <- apply(expand.grid(rhs, pathEdgeRhs), 1, paste, collapse = "*")
        } else {
          rhs <- paste(rhs, pathEdgeRhs, sep = "*")
        }
      } else {
        rhs <- pathEdgeRhs
      }
      uniqueMods <- unique(c(uniqueMods, modVars))
    }
  }

  modProbes <- modProbes[uniqueMods]

  # Substitute moderator variables with probe values
  rhsProbes <- c()

  if (any(sourceInContrFacVars) && length(modProbes) > 0) {
    # Identify which modProbes are factor dummies
    modIdx <- sapply(names(modProbes), function(nm) {
      idx <- which(sapply(contrFacVars, function(fac) nm %in% fac))

      if (length(idx) == 0) return(FALSE)

      return(idx)
    })
    # Remove non-factor moderators that have index zero
    facModIdx <- modIdx[modIdx > 0]

    facProbeList <- list()
    facGroups <- list()
    if (any(facModIdx)) {
      # Group factor dummies by factor (with >2 levels)
      facGroups <- contrFacVars[unique(facModIdx)]
      names(facGroups) <- as.character(unique(facModIdx))
      # Concatenate levels of the same factor
      facProbeList <- lapply(facGroups, function(grp) {
        probes <- Reduce(cbind, modProbes[grp])

        if (is.null(dim(probes))) return(probes)

        return(apply(probes, 1, paste, collapse = "_"))
      })
    }
    # Now, collect all non-factor moderators
    nonFacMods <- names(modProbes)[modIdx == 0]
    nonFacProbeList <- modProbes[nonFacMods]
    # Combine all for expansion
    expandList <- c(facProbeList, nonFacProbeList)
    modGrid <- expand.grid(expandList, stringsAsFactors = FALSE)
    # Assign column names for substitution
    colNames <- c(names(facProbeList), nonFacMods)
    colnames(modGrid) <- colNames

    # Split concatenated factor columns back into original dummy columns
    if (length(facProbeList) > 0) {
      for (k in 1:length(facProbeList)) {
        facCol <- names(facProbeList)[k]
        # Get the original dummy variable names for this factor
        origDummies <- facGroups[[facCol]]
        if (length(origDummies) == 1) {
          splitVals <- matrix(modGrid[[facCol]], ncol = 1)
        } else {
          # Split the concatenated string into separate columns
          splitVals <- do.call(rbind, strsplit(modGrid[[facCol]], "_", fixed = TRUE))
          # If only one dummy, keep as vector
        }
        
        # Assign columns with original dummy names
        for (d in 1:length(origDummies)) {
          modGrid[[origDummies[d]]] <- splitVals[, d]
        }
        # Remove the concatenated column
        modGrid[[facCol]] <- NULL
      }
    }

    for (j in 1:nrow(modGrid)) { # Probe combinations
      for (i in 1:length(rhs)) { # Path edges
        rowRhs <- rhs[i]
        # Replace factor dummies as a group
        for (p in 1:ncol(modGrid)) {
          rowRhs <- gsub(colnames(modGrid)[p], format(modGrid[j, p], digits = 3), rowRhs)
        }
        rhsProbes <- c(rhsProbes, rowRhs)
      }
    }
  } else {
    # Default: iterate over rhs first, then probes
    for (i in 1:length(rhs)) { # Path edges
      modInPath <- sapply(names(modProbes), function(v) grepl(v, rhs[i]))
      if (any(modInPath)) {
        modGrid <- expand.grid(modProbes[modInPath])
        for (j in 1:nrow(modGrid)) { # Probe combinations
          rowRhs <- rhs[i]
          for (p in 1:ncol(modGrid)) { # Moderator vars
            rowRhs <- gsub(colnames(modGrid)[p], format(modGrid[j, p], digits = 3), rowRhs)
          }
          rhsProbes <- c(rhsProbes, rowRhs)
        }
      } else {
        rhsProbes <- c(rhsProbes, rhs[i])
      }
    }
  }

  return(rhsProbes)
}

.procMedEffectsSyntaxSinglePath <- function(path, graph, modProbes, contrasts) {
  # Right hand side of lavaan syntax
  rhs <- .procMedEffectsSyntaxGetRhs(path, graph, modProbes, contrasts)

  # Left hand side of lavaan syntax
  lhs <- .procMedEffectsSyntaxGetLhs(path, graph, modProbes, contrasts)

  # Encode column names because they will be split at '.'
  return(list(lhs = lhs, rhs = rhs))
}

.procAppendFactorLevel <- function(source, contrasts) {
  # Get factor names with level names
  contrFacVars <- .procContrFacVars(contrasts)
  # Is source node a factor with contrast
  sourceInContrFacVars <- sapply(contrFacVars, function(v) source %in% v)
  # Return source if not a factor
  if (!any(sourceInContrFacVars)) return(source)
  # Return factor__level
  facContr <- names(contrasts)[sourceInContrFacVars]
  facContrLevels <- colnames(contrasts[[facContr]])
  facLevelIdx <- which(paste0(facContr, facContrLevels) == source)
  facContrLevel <- paste(facContr, facContrLevels[facLevelIdx], sep = "__")
  return(facContrLevel)
}

.procModMedIndEffectsSyntaxGetLhs <- function(path, graph, modProbes, contrasts) {
  lhs <- .procMedEffectsReplaceFactorLevels(path, contrasts)
  
  # Get moderators on path
  modsOnPath <- .procGetModsOnPath(path, graph)

  if (!is.null(modsOnPath) && length(modsOnPath) > 0) { # If path is moderated
    # Append levels of factors with __
    modsOnPath <- sapply(modsOnPath, .procAppendFactorLevel, contrast = contrasts)
    
    # Add moderator combinations to left hand side
    lhs <- apply(expand.grid(lhs, apply(expand.grid(modsOnPath), 1, paste, collapse = ".")), 1, paste, collapse = ".")
  }

  return(lhs)
}

.procModMedIndEffectsSyntaxGetRhs <- function(path, graph, modProbes, contrasts) {
  # Get factor names with level names
  contrFacVars <- .procContrFacVars(contrasts)
  # Is source node a factor with contrast
  sourceInContrFacVars <- sapply(contrFacVars, function(v) names(path)[1] %in% v)
  
  if (any(sourceInContrFacVars)) {
    sourceFacVars <- contrFacVars[[which(sourceInContrFacVars)]]
  } else {
    sourceFacVars <- numeric(0)
  }

  # Right hand side of lavaan syntax
  rhs <- lapply(2:length(path), function(i) {
    # Get edge from path[-1] to path[i]
    if (any(sourceInContrFacVars) && names(path)[i-1] %in% sourceFacVars) {
      # Get all vars with factor levels as source nodes
      sourceNode <- sourceFacVars
    } else {
      # Just get previous node as source node
      sourceNode <- names(path)[i-1]
    }

    # Edge from previous node to current node
    pathEdge <- igraph::E(graph)[sourceNode %--% names(path)[i]]

    # If no moderators on edge, return only parName
    if(any(is.na(unlist(pathEdge$modVars)))) return(pathEdge$parName)

    # Get pars from moderators
    modPars <- lapply(pathEdge$modVars[[1]], function(v) {
      # Get edge for two way interaction between X and M
      twoWayEdge <- igraph::E(graph)[paste(sourceNode, v, sep = "__") %--% pathEdge$target]$parName
      return(twoWayEdge)
    })

    return(modPars)
  })
  # If indirect paths, multiply their steps
  rhs <- .doCallPaste(rhs, sep = "*")

  return(rhs)
}

.procModMedIndEffectsSyntaxSinglePath <- function(path, graph, modProbes, contrasts) {
  # Right hand side of lavaan syntax
  rhs <- .procModMedIndEffectsSyntaxGetRhs(path, graph, modProbes, contrasts)

  # Left hand side of lavaan syntax
  lhs <- .procModMedIndEffectsSyntaxGetLhs(path, graph, modProbes, contrasts)

  # Encode column names because they will be split at '.'
  return(list(lhs = lhs, rhs = rhs))
}

.procRemoveDuplicateLabels <- function(condEffects) {
  # Remove duplicate conditional effect labels
  # Get unique valid conditional effect labels
  filteredConditionialEffects <- unique(unlist(Filter(function(x) !is.null(x) & all(x != ""), condEffects)))
  # If no conditional effects return NULL
  if (is.null(filteredConditionialEffects)) return(NULL)
  # Split conditional effect labels
  filteredConditionialEffectsSplit <- strsplit(filteredConditionialEffects, "\\.")
  # Check which labels are fully included in other labels
  isDuplicate <- sapply(1:length(filteredConditionialEffectsSplit), function(i) {
    # Iterate over all other split labels
    return(any(sapply(filteredConditionialEffectsSplit[-i], function(path) {
      # Check if all split chunks of label i are included in the split label
      return(all(filteredConditionialEffectsSplit[[i]] %in% path))
    })))
  })
  return(filteredConditionialEffects[!isDuplicate])
}

.procModMedIndIsValid <- function(paths, graph) {
  isValid <- sapply(paths, function(path) {
    return(
      # If any node on path is mediator
      any(sapply(path, function(v) igraph::V(graph)[v]$isMed)) &&
      # Nodes on path must not be part of threeway interactions (no moderated moderation)
      !any(sapply(path, function(v) igraph::V(graph)[v]$isPartOfThreewayInt)) &&
      # A mediator must only be on path once
      !any(sapply(2:length(path), function(i) {
        any(sapply(igraph::E(graph)[names(path)[i-1] %--% names(path)[i]]$modVars, function(v) {
          sum(sapply(2:length(path), function(i) v %in% igraph::E(graph)[names(path)[i-1] %--% names(path)[i]]$modVars)) > 1
        }))
      })) &&
      # If any edge on path is moderated
      any(sapply(2:length(path), function(i) igraph::E(graph)[names(path)[i-1] %--% names(path)[i]]$isMod))
    )
  })

  return(isValid)
}

.procMedEffectsSyntax <- function(graph, modProbes, contrasts, standardize = FALSE) {
  allMedEffects <- list()
  allTotEffects <- list()
  allTotIndEffects <- list()
  allModMedIndEffects <- list()

  # Check if any treatment vars, otherwise take first exo
  if (sum(igraph::V(graph)$isTreat) > 0) {
    trtVars <- igraph::V(graph)[isTreat]$name
  } else {
    trtVars <- igraph::V(graph)[isExo]$name[1]
  }
  # Iterate over all combinations of treatment and dependent variables
  for (trt in trtVars) {
    for (dep in igraph::V(graph)[isDep]$name) {
      # Get all simple paths from X to Y
      medPaths <- igraph::all_simple_paths(graph,
        from = trt,
        to = dep,
        mode = "out"
      )
      # Get lhs and rhs plus moderator names for each path
      medEffects <- lapply(
        medPaths,
        .procMedEffectsSyntaxSinglePath,
        graph = graph,
        modProbes = modProbes,
        contrasts = contrasts
      )
      medPathLengthsSorted <- sort.int(sapply(medPaths, length), index.return = TRUE)
      medPaths <- medPaths[medPathLengthsSorted$ix]
      # Sort effects according to path length to preserve order
      medEffects <- medEffects[medPathLengthsSorted$ix]
      # All rhs effects
      totRhs <- lapply(medEffects, function(path) path$rhs)
      # Add rhs effects
      totEffects <- .doCallPaste(totRhs, sep = " + ")
      # Get conditional effect labels from lhs of each path
      totEffectsConditional <- lapply(medEffects, function(path) {
        # Split lhs and remove first middle part of chunk, then paste together again
        return(sapply(strsplit(path$lhs, "\\."), function(path) {
          # Split first chunk
          pathSplit <- strsplit(path[1], "__")[[1]]
          # Only use first and last node of path for total effects
          paste(c(paste(pathSplit[c(1, length(pathSplit))], collapse = "__"), path[-1]), collapse = ".")
        }))
      })
      # Remove duplicate labels
      totEffectsConditionalUnique <- .procRemoveDuplicateLabels(totEffectsConditional)
      # Append __std to effect labels to indicate standardized effects
      if (standardize) {
        medEffects <- lapply(medEffects, function(path) list(lhs = paste0(path$lhs, "__std"), rhs = path$rhs))
        totEffectsConditionalUnique <- paste0(totEffectsConditionalUnique, "__std")
      }
      # Concatenate rhs and lhs effects
      medEffectsLabeled <- unlist(lapply(medEffects, function(path) paste(path$lhs, path$rhs, sep = " := ")))
      # Concatenate total effects
      totEffectsLabeled <- paste(
        paste0("tot.", totEffectsConditionalUnique), totEffects, sep = " := "
      )
      
      allMedEffects <- c(allMedEffects, medEffectsLabeled)
      allTotEffects <- c(allTotEffects, totEffectsLabeled)

      # Indirect paths have more than two nodes
      isIndirect <- medPathLengthsSorted$x > 2

      if (any(isIndirect)) {
        totIndEffectsConditionalUnique <- .procRemoveDuplicateLabels(totEffectsConditional[isIndirect])
        
        if (standardize) {
          totIndEffectsConditionalUnique <- paste0(totIndEffectsConditionalUnique, "__std")
        }

        # Add rhs indirect effects
        totIndEffects <- .doCallPaste(totRhs[isIndirect], sep = " + ")
        # Concatenate indirect effects
        totIndEffectsLabeled <- paste(
          paste0("totInd.", totIndEffectsConditionalUnique), totIndEffects, sep = " := "
        )

        allTotIndEffects <- c(allTotIndEffects, totIndEffectsLabeled)

        # Which path is valid for moderated mediation index
        # Excludes paths with multiple moderations from same moderator and moderated moderation
        medPathIsValid <- .procModMedIndIsValid(medPaths, graph)

        modMedIndEffects <- lapply(
          medPaths[medPathIsValid],
          .procModMedIndEffectsSyntaxSinglePath,
          graph = graph,
          modProbes = modProbes,
          contrasts = contrasts
        )

        if (standardize) {
          modMedIndEffects <- lapply(modMedIndEffects, function(path) list(lhs = paste0(path$lhs, "__std"), rhs = path$rhs))
        }

        modMedIndEffectsLabeled <- sapply(modMedIndEffects, function(path) paste(paste0("modMedIndex.", path$lhs), path$rhs, sep = " := "))

        allModMedIndEffects <- c(allModMedIndEffects, modMedIndEffectsLabeled)
      }
    }
  }
  
  allEffects <- c(allMedEffects, allTotEffects)

  # Only return total effects when no indirect path
  if (length(allTotIndEffects) > 0) {
    allEffects <- c(allEffects, allTotIndEffects)
  }

  if (length(allModMedIndEffects) > 0) {
    allEffects <- c(allEffects, allModMedIndEffects)
  }

  # Remove duplicated effects (can occur for factors with more than two levels)
  return(paste(allEffects[!duplicated(allMedEffects)], collapse = "\n"))
}

.procResCovSyntax <- function(graph) {
  # Concatenate covariances: source ~~ target
  return(paste(igraph::E(graph)$source, igraph::E(graph)$target, sep = " ~~ ", collapse = "\n"))
}

# Results functions ----
.procCheckFitModelVars <- function(vars) {
  # Check if vector of var names contains encoded X, W, Z, or M (not Y!!)
  encoding <- .procVarEncoding()
  return(!any(unlist(encoding) %in% vars) && !any(grepl(encoding[["M"]], vars)))
}

.procCheckGraph <- function(graph) {
  return(igraph::is.igraph(graph))
}

.procCheckFitModel <- function(graph) {
  if (!.procCheckGraph(graph)) return(FALSE)
  allSourcesValid <- .procCheckFitModelVars(igraph::E(graph)$source)
  allTargetsValid <- .procCheckFitModelVars(igraph::E(graph)$target)
  return(allSourcesValid && allTargetsValid)
}

.procStandardizedEstimates <- function(fittedModel, options) {
  # Gets standardized estimates with appropriate interaction terms
  # Note that we don't use lavaan::standardizedSolution: 
  # Its interaction terms are not standardized the way users might expect because
  # the standardization is applied to the product of the interacting variables 
  # instead of the variables before the product

  # Get unstandardized coefficients
  parTbl <- lavaan::parameterTable(fittedModel)

  # Get implied covariance matrix to calc standaridized interaction coeffcients
  covImplied <- lavaan::lavInspect(fittedModel, "implied")$cov

  # Get implied standard deviations of variables
  sdImplied <- sqrt(diag(covImplied))

  # Split lhs and rhs labels
  rhsSplit <- strsplit(parTbl$rhs, ":|__")
  lhsSplit <- strsplit(parTbl$lhs, "\\.")

  estStd <- parTbl$est
  
  for (i in 1:length(estStd)) {
    # If estimate is not defined effect
    if (parTbl$op[i] != ":=") {
      # Divide by implied SD of lhs variables
      estStd[i] <- estStd[i] / sdImplied[parTbl$lhs[i]]

      # If is not intercept
      if (parTbl$op[i] != "~1") {
        # Multiply by implied SDs of rhs variables
        for (v in rhsSplit[[i]]) {
          # Don't standardize by SDs of factors as this leads to uninterpretable coefficients
          # Instead the coefficients are partially standardized
          if (!any(sapply(options[["factors"]], grepl, x = v))) {
            estStd[i] <- estStd[i] * sdImplied[v]
          }
        }
      }
    # If effect is defined by other estimates
    } else {
      # Get lhs and rhs labels for defined effects
      if (lhsSplit[[i]][1] %in% c("tot", "totInd", "modMedIndex")) {
        lhsSplit2 <- strsplit(lhsSplit[[i]][2], "__")[[1]]
      } else {
        lhsSplit2 <- strsplit(lhsSplit[[i]][1], "__")[[1]]
      }
      
      # Divide by implied SD of lhs variables
      estStd[i] <- estStd[i] / sdImplied[lhsSplit2[length(lhsSplit2)]]

      # Don't standardize for factors
      if (!any(sapply(options[["factors"]], grepl, x = lhsSplit2[1]))) {
        # Multiply by implied SDs of rhs variables
        estStd[i] <- estStd[i] * sdImplied[lhsSplit2[1]]
      }
    }
  }

  return(estStd)
}

.procBootstrap <- function(fittedModel, samples) {
  coef_with_callback <- function(lav_object) {
    # Progress bar is ticked every time coef() is evaluated, which happens once on the main object:
    # https://github.com/yrosseel/lavaan/blob/77a568a574e4113245e2f6aff1d7c3120a26dd90/R/lav_bootstrap.R#L107
    # and then every time on a successful bootstrap:
    # https://github.com/yrosseel/lavaan/blob/77a568a574e4113245e2f6aff1d7c3120a26dd90/R/lav_bootstrap.R#L375
    # i.e., samples + 1 times
    progressbarTick()
    return(lavaan::coef(lav_object))
  }
  startProgressbar(samples + 1)
  
  bootResult <- lavaan::bootstrapLavaan(object = fittedModel, R = samples, FUN = coef_with_callback)
  
  # Add the bootstrap samples to the fit object
  fittedModel@boot       <- list(coef = bootResult)
  fittedModel@Options$se <- "bootstrap"
  
  return(fittedModel)
}

.procCheckImpliedVarianceRatios <- function(fittedModel) {
  impliedVariances <- diag(fittedModel@implied[["cov"]][[1]])

  return(any(outer(impliedVariances, impliedVariances, FUN = "/") > 1000))
}

.procCheckImpliedVarianceMagnitudes <- function(fittedModel) {
  impliedVariances <- diag(fittedModel@implied[["cov"]][[1]])

  return(any(impliedVariances > 1000000))
}

.procResultsFitModel <- function(container, dataset, options, modelOptions) {
  # Check if graph has error message
  if (!.procCheckGraph(container[["graph"]]$object) && jaspBase::isTryError(container[["graph"]]$object)) {
    return(jaspBase::.extractErrorMessage(container[["graph"]]$object))
  }

  # Should model be fitted?
  doFit <- .procCheckFitModel(container[["graph"]]$object)

  if (!doFit) {
    dataset <- NULL
  } else {
    dataset <- .procMeanCenter(container[["graph"]]$object, dataset, options)
  }

  fittedModel <- try(lavaan::sem(
    model           = container[["syntax"]]$object,
    data            = dataset,
    se              = ifelse(options$errorCalculationMethod == "bootstrap", "standard", options$errorCalculationMethod),
    mimic           = options$emulation,
    estimator       = options$estimator,
    missing         = options$naAction,
    fixed.x         = !modelOptions$independentCovariances,
    auto.cov.y      = FALSE,
    meanstructure   = modelOptions$intercepts,
    do.fit          = doFit
  ))

  if (jaspBase::isTryError(fittedModel)) {
    return(.procEstimationMsg())
  }

  if (doFit && !lavaan::lavInspect(fittedModel, "converged")) {
    return(.procConvergenceMsg())
  }

  if (doFit && is.null(tryCatch(lavaan::vcov(fittedModel), error = function(e) NULL))) {
    checkImpliedVarianceRatios <- .procCheckImpliedVarianceRatios(fittedModel)
    checkImpliedVarianceMagnitudes <- .procCheckImpliedVarianceMagnitudes(fittedModel)
    return(.procNotIdentifiedMsg(
      impliedVarianceRatios = checkImpliedVarianceRatios,
      impliedVarianceMagnitudes = checkImpliedVarianceMagnitudes
    ))
  }

  if (doFit) {
    if (options$errorCalculationMethod == "bootstrap") {
      # Seed per model, so a model's bootstrap does not depend on which other models were (re)fitted in this run
      jaspBase::.setSeedJASP(options)
      fittedModel <- .procBootstrap(fittedModel, options$bootstrapSamples)
    }
  }

  return(fittedModel)
}

.procGetSingleModelsDependencies <- function(modelIdx) {
  return(list(
    c("processModels", modelIdx, "name"),
    c("processModels", modelIdx, "inputType"),
    c("processModels", modelIdx, "processRelationships"),
    c("processModels", modelIdx, "modelNumber"),
    c("processModels", modelIdx, "modelNumberIndependent"),
    c("processModels", modelIdx, "modelNumberMediators"),
    c("processModels", modelIdx, "modelNumberModeratorW"),
    c("processModels", modelIdx, "modelNumberModeratorZ"),
    c("processModels", modelIdx, "modelNumberCovariates"),
    c("processModels", modelIdx, "independentCovariances"),
    c("processModels", modelIdx, "mediatorCovariances"),
    c("processModels", modelIdx, "dependentCovariances"),
    c("processModels", modelIdx, "intercepts")
  ))
}

# Dependencies of output that combines all models: only the options that change a fitted model,
# so that requesting output for a single model (e.g., a plot) does not update it
.procGetAllModelsDependencies <- function(options) {
  return(unlist(lapply(seq_along(options[["processModels"]]), function(i) .procGetSingleModelsDependencies(as.character(i))), recursive = FALSE))
}

.procComputeResults <- function(jaspResults, dataset, options) {
  modelsContainer <- jaspResults[["modelsContainer"]]
  nModels <- length(options[["processModels"]])

  for (i in 1:nModels) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    if (is.null(modelsContainer[[modelName]][["fittedModel"]])) {
      if (modelOptions[["inputType"]] == "inputModelNumber" && !modelOptions[["modelNumber"]] %in% .procHardCodedModelNumbers()) {
        fittedModel <- .procHayesModelMsg(modelName, modelOptions[["modelNumber"]])
      } else {
        fittedModel <- .procResultsFitModel(
          modelsContainer[[modelName]],
          dataset,
          options,
          modelOptions
        )
      }
      state <- createJaspState(object = fittedModel)
      modelsContainer[[modelName]][["fittedModel"]] <- state
    }
  }

  return(modelsContainer)
}

.procGraphAddEstimatesSingleModel <- function(graph, fittedModel, type = "effects") {
  parTbl <- lavaan::parameterTable(fittedModel)
  if (type == "effects") {
    est <- parTbl[parTbl$op == "~", ]
  } else {
    est <- parTbl[parTbl$op == "~~", ]
  }

  igraph::E(graph)$parEst <- NA
  
  for (i in 1:nrow(est)) {
    if (all(c(est$rhs[i], est$lhs[i]) %in% igraph::V(graph)$name)) {
      igraph::E(graph)[est$rhs[i] %--% est$lhs[i]]$parEst <- est$est[i]
    }
  }

  return(graph)
}

.procGraphAddEstimates <- function(modelsContainer, options) {
  nModels <- length(options[["processModels"]])

  for (i in 1:nModels) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]

    if (
      !is.null(modelsContainer[[modelName]][["fittedModel"]]) &&
      !is.null(modelsContainer[[modelName]][["graph"]]) &&
      inherits(modelsContainer[[modelName]][["fittedModel"]]$object, "lavaan") &&
      .procCheckGraph(modelsContainer[[modelName]][["graph"]]$object)
    ) {
      fittedModel <- modelsContainer[[modelName]][["fittedModel"]]$object
      modelsContainer[[modelName]][["graph"]]$object <- .procGraphAddEstimatesSingleModel(modelsContainer[[modelName]][["graph"]]$object, fittedModel)
      modelsContainer[[modelName]][["resCovGraph"]]$object <- .procGraphAddEstimatesSingleModel(modelsContainer[[modelName]][["resCovGraph"]]$object, fittedModel, type = "variances")
    }
  }
}

# Output functions ----

.procIsModelNumberGraph <- function(modelNumber, graph, modelOptions, globalDependent) {
  # Create regList from hard-coded model
  modelNumberGraph <- try(
    .procProcessRelationshipsToGraph(
      .procGetHardCodedModel(modelNumber, length(modelOptions[["modelNumberMediators"]])),
      inputVariables = FALSE
    )
  )

  if (!igraph::is.igraph(modelNumberGraph)) return(FALSE)

  # Replace dummy variables in regList
  modelNumberGraph <- .procModelGraphInputModelNumber(modelNumberGraph, modelOptions, globalDependent)
  
  # Check if user graph and hard-coded graph are isomorphic
  # (same number of edges and vertices and edge connectivity)
  isIdentical <- igraph::is_isomorphic_to(modelNumberGraph, graph)

  return(isIdentical)
}

.procRecognizeModelNumber <- function(graph) {
  # Covariates do not define the Hayes configuration, so leave them out
  if (any(igraph::V(graph)$isCov)) {
    graph <- igraph::delete_vertices(graph, igraph::V(graph)[isCov])
    graph <- igraph::delete_graph_attr(graph, "covariates")
    graph <- .procGraphAddAttributes(graph)
  }
  # Get global dependent variable
  globalDependent <- igraph::V(graph)[isDep]$name
  # Get mediator terms
  mediators   <- igraph::V(graph)[isMed]$name
  # Get moderator terms by splitting interaction terms
  moderators  <- unique(unlist(sapply(igraph::V(graph)[isInt]$intVars, function(v) v[length(v)])))
  # First moderator is W
  modW        <- if (length(moderators) > 0)  moderators[1] else ""
  # Second moderator is Z
  modZ        <- if (length(moderators) > 1)  moderators[2] else ""
  # First treatment term is independent, take first exo if no treatment
  if (sum(igraph::V(graph)$isTreat) > 0) {
    independent <- igraph::V(graph)[isTreat]$name[1]
  } else {
    independent <- igraph::V(graph)[isExo]$name[1]
  }
  
  # Create model options dummy object
  modelOptions <- list(
    modelNumberIndependent = independent,
    modelNumberMediators = mediators,
    modelNumberModeratorW = modW,
    modelNumberModeratorZ = modZ
  )

  # Check which hard-coded model matches user model
  modelMatch <- sapply(.procHardCodedModelNumbers(), .procIsModelNumberGraph, graph = graph, modelOptions = modelOptions, globalDependent = globalDependent)
  
  # If no match swap W and Z and check again
  if (!any(modelMatch)) {
    modelOptions[["modelNumberModeratorW"]][["value"]] <- modZ
    modelOptions[["modelNumberModeratorZ"]][["value"]] <- modW

    modelMatch <- sapply(.procHardCodedModelNumbers(), .procIsModelNumberGraph, graph = graph, modelOptions = modelOptions, globalDependent = globalDependent)
  }

  return(.procHardCodedModelNumbers()[modelMatch])
}

.procAddHayesModelColumn <- function(tbl, options) {
  if (options[["hayesNumber"]]) {
    tbl$addColumnInfo(name = "modelNumber", title = gettext("Hayes number"), type = "integer")
    tbl$addFootnote(
      message = gettext("Model configuration number defined by Hayes (2022)."),
      colNames = "modelNumber"
    )
  }
}

.procModeledVariables <- function(fit) {
  # Variables whose distribution enters the likelihood. With independent covariances
  # (fixed.x = FALSE, the default) the likelihood also includes the exogenous
  # variables (X, moderators, covariates, interaction terms); otherwise it is
  # conditional on them, as in a regression.
  what <- if (fit@Options[["fixed.x"]]) "ov.nox" else "ov"
  return(sort(lavaan::lavNames(fit, what)))
}

.procModelsShareData <- function(fits) {
  # Information criteria and log-likelihoods are only comparable between models
  # of the same data: the same modeled variables and the same cases. Models with
  # different predictors or covariates qualify only without independent covariances.
  modeledVars <- lapply(fits, .procModeledVariables)
  caseIdx     <- lapply(fits, lavaan::lavInspect, what = "case.idx")
  return(all(sapply(modeledVars, identical, modeledVars[[1]])) && all(sapply(caseIdx, identical, caseIdx[[1]])))
}

.procModelSummaryTable <- function(jaspResults, options, modelsContainer, errors) {
  if (!is.null(jaspResults[["modelSummaryTable"]])) return()

  modelNumbers <- lapply(options[["processModels"]], function(mod) {
    graph <- modelsContainer[[mod[["name"]]]][["graph"]]$object
    if (!igraph::is.igraph(graph)) return(NULL)
    return(.procRecognizeModelNumber(graph))
  })

  modelNumberIsValid <- !sapply(modelNumbers, is.null)

  modelNames <- sapply(options[["processModels"]], function(mod) mod[["name"]])

  procResults <- lapply(options[["processModels"]], function(mod) modelsContainer[[mod[["name"]]]][["fittedModel"]]$object)

  if (length(procResults) == 0) return()

  # Remove invalid models
  resultIsValid <- sapply(procResults, function(mod) inherits(mod, "lavaan") && mod@Options[["do.fit"]])
  procResults <- procResults[resultIsValid]

  tableRowIsValid <- modelNumberIsValid & resultIsValid

  summaryTable <- createJaspTable(title = gettext("Model summary"), rowNames = modelNames[tableRowIsValid])
  summaryTable$dependOn(
    options = c(.procGetDependencies(), "aicWeights", "bicWeights", "naAction", "hayesNumber"),
    nestedOptions = .procGetAllModelsDependencies(options)
  )
  summaryTable$position <- 0

  if (options[["naAction"]] == "fiml" && !options[["estimator"]] %in% c("default", "ml")) {
    summaryTable$setError(.procFimlMsg())
  }

  summaryTable$addColumnInfo(name = "Model",        title = "",                         type = "string" )
  .procAddHayesModelColumn(summaryTable, options)
  summaryTable$addColumnInfo(name = "AIC",          title = gettext("AIC"),             type = "number" )
  if (options[["aicWeights"]]) {
    summaryTable$addColumnInfo(name = "wAIC",       title = gettext("AIC weight"),      type = "number")
  }
  summaryTable$addColumnInfo(name = "BIC",          title = gettext("BIC"),             type = "number" )
  if (options[["bicWeights"]]) {
    summaryTable$addColumnInfo(name = "wBIC",       title = gettext("BIC weight"),      type = "number")
  }
  summaryTable$addColumnInfo(name = "logLik",       title = gettext("Log-likelihood"),  type = "number" )
  summaryTable$addColumnInfo(name = "N",            title = gettext("n"),               type = "integer")
  summaryTable$addColumnInfo(name = "Df",           title = gettext("df"),              type = "integer")

  jaspResults[["modelSummaryTable"]] <- summaryTable

  summaryTable[["Model"]]       <- modelNames[tableRowIsValid]
  summaryTable[["modelNumber"]] <- modelNumbers[tableRowIsValid]

  converged <- sapply(procResults, function(mod) mod@Fit@converged)

  if (any(!converged)) {
    summaryTable$addFootnote(
      message = .procConvergenceMsg(),
      symbol = "\u2020",
      colNames = "Model",
      rowNames = modelNames[tableRowIsValid & !converged]
    )
  }

  if (length(procResults) == 0) {
    summaryTable$addFootnote(message = .procModelIncompleteMsg())
    return()
  }

  summaryTable[["N"]] <- sapply(procResults, lavaan::lavInspect, what = "nobs")

  if (any(converged)) {
    aic <- sapply(procResults[converged], AIC)
    bic <- sapply(procResults[converged], BIC)
    df  <- sapply(procResults[converged], lavaan::fitMeasures, fit.measures = "df")

    summaryTable[["AIC"]][converged]      <- aic
    summaryTable[["BIC"]][converged]      <- bic
    summaryTable[["logLik"]][converged]   <- sapply(procResults[converged], lavaan::logLik)
    summaryTable[["Df"]][converged]       <- df

    if (options[["aicWeights"]]) {
      summaryTable[["wAIC"]][converged] <- .computeWeights(aic)
    }
    if (options[["bicWeights"]]) {
      summaryTable[["wBIC"]][converged] <- .computeWeights(bic)
    }

    if (sum(converged) > 1 && !.procModelsShareData(procResults[converged])) {
      summaryTable$addFootnote(message = .procIncomparableModelsMsg())
    }
  }
  if (options$estimator %in% c("dwls", "gls", "wls", "uls")) {
    summaryTable$addFootnote(message = .procInformationCriteriaMsg())
  }
}

.procContainerParameterEstimates <- function(jaspResults, options, modelsContainer) {
  if (!is.null(jaspResults[["parEstContainer"]])) {
    parEstContainer <- jaspResults[["parEstContainer"]]
  } else {
    parEstContainer <- createJaspContainer("Parameter estimates")
    parEstContainer$dependOn(.procGetDependencies())

    jaspResults[["parEstContainer"]] <- parEstContainer
  }

  validModel <- sapply(options[["processModels"]], function(mod) !is.null(modelsContainer[[mod[["name"]]]][["fittedModel"]]$object))

  if (any(validModel) && is.null(parEstContainer[["warning"]])) {
    warningHtml <- createJaspHtml(text = .procCausalAssumptionsMsg())
    warningHtml$position <- 0
    warningHtml$dependOn(nestedOptions = .procGetAllModelsDependencies(options))
    parEstContainer[["warning"]] <- warningHtml
  }

  return(parEstContainer)
}

.procContainerPathPlots <- function(jaspResults, options) {
  if (!is.null(jaspResults[["pathPlotContainer"]])) {
    pathPlotContainer <- jaspResults[["pathPlotContainer"]]
  } else {
    pathPlotContainer <- createJaspContainer("Path plots")
    pathPlotContainer$dependOn(.procGetDependencies())

    jaspResults[["pathPlotContainer"]] <- pathPlotContainer
  }

  return(pathPlotContainer)
}

.procSetContainerError <- function(container, procResult) {
  if (is.character(procResult)) {
    container$setError(procResult)
  } else if (jaspBase:::isTryError(procResult)) {
    container$setError(jaspBase::.extractErrorMessage(procResult))
  } else if (!inherits(procResult, "lavaan")) {
    container$setError(.procEstimationMsg())
  }
}

.procParameterEstimateTables <- function(container, options, modelsContainer) {
  if (is.null(modelsContainer)) return()
  
  procResults <- lapply(options[["processModels"]], function(mod) modelsContainer[[mod[["name"]]]][["fittedModel"]]$object)
  modelNames <- sapply(options[["processModels"]], function(mod) mod[["name"]])

  for (i in 1:length(procResults)) {
    if (is.null(container[[modelNames[i]]])) {
      modelContainer <- createJaspContainer(title = modelNames[i])
      modelContainer$dependOn(
        options = c("parameterLabels", "ciLevel"),
        nestedOptions = .procGetSingleModelsDependencies(as.character(i))
      )
      container[[modelNames[i]]] <- modelContainer
    } else {
      modelContainer <- container[[modelNames[i]]]
    }

    .procSetContainerError(modelContainer, procResults[[i]])

    if (options[["processModels"]][[i]][["pathCoefficients"]])
      .procPathCoefficientsTable(modelContainer, options, procResults[[i]], i)

    if (options[["processModels"]][[i]][["mediationEffects"]])
      .procPathMediationEffectsTable(modelContainer, options, procResults[[i]], i)

    if (options[["moderatedMediationIndex"]]) {
      .procPathModeratedMediationIndexTable(modelContainer, options, procResults[[i]], i)
    }

    if (options[["processModels"]][[i]][["totalEffects"]])
      .procPathTotalEffectsTable(modelContainer, options, procResults[[i]], i)

    if (options[["processModels"]][[i]][["residualCovariances"]])
      .procCovariancesTable(modelContainer, options, procResults[[i]], i)
  }
}

.procIsValidModel <- function(container, procResults) {
  return(inherits(procResults, "lavaan") && !container$getError() && procResults@Options[["do.fit"]])
}

.procCoefficientsTable <- function(tbl, options, coefs) {
  tbl$addColumnInfo(name = "est",      title = gettext("Estimate"),   type = "number", format = "sf:4;dp:3")
  tbl$addColumnInfo(name = "se",       title = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
  tbl$addColumnInfo(name = "z",        title = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
  tbl$addColumnInfo(name = "pvalue",   title = gettext("p"),          type = "number", format = "dp:3;p:.001")
  tbl$addColumnInfo(name = "ci.lower", title = gettext("Lower"),      type = "number", format = "sf:4;dp:3",
                    overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  tbl$addColumnInfo(name = "ci.upper", title = gettext("Upper"),      type = "number", format = "sf:4;dp:3",
                    overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  
  tbl[["est"]]      <- coefs$est
  tbl[["se"]]       <- coefs$se
  tbl[["z"]]        <- coefs$z
  tbl[["pvalue"]]   <- coefs$pvalue
  tbl[["ci.lower"]] <- coefs$ci.lower
  tbl[["ci.upper"]] <- coefs$ci.upper
  
  if (options$standardizedModelEstimates && "est.std" %in% names(coefs)) {
    tbl$addColumnInfo(name = "est.std", title = gettext("Std. Estimate"), type = "number", format = "sf:4;dp:3")
    tbl[["est.std"]] <- coefs$est.std
    
    # Set row names to assign footnotes to cells
    for (i in 1:nrow(coefs)) {
      tbl$setRowName(i, coefs$rowId[i])
    }

    rowHasFac <- sapply(coefs$rowId, function(v) any(sapply(options[["factors"]], grepl, x = v)))

    if (any(rowHasFac)) {
      tbl$addFootnote(
        message = .procPartialStandardizedFootnote(),
        colNames = "est.std",
        rowNames = coefs$rowId[rowHasFac]
      )
    }
  }

  if (options$meanCenteredModeration) {
    tbl$addFootnote(.procMeanCenteredModeratorsFootnote())
  }

  if (options$errorCalculationMethod == "bootstrap") {
    txt <- switch(options[["bootstrapCiType"]],
      percentileBiasCorrected = gettext("bias-corrected percentile"),
      percentile = gettext("percentile"),
      gettext("normal theory")
    )
    tbl$addFootnote(.procBootstrappedCiFootnote(txt))
  }
}

.procGetBootstrapCiType <- function(options) {
  return(switch(options[["bootstrapCiType"]],
    percentileBiasCorrected = "bca.simple",
    percentile = "perc",
    "norm"
  ))
}

.procBootstrapSamplesFootnote <- function(tbl, procResults, options) {
  if (options$errorCalculationMethod != "bootstrap") return()

  # lavaan retains failed fits as rows and excludes error.idx from the CI.
  draws <- procResults@boot$coef
  successful <- nrow(draws) - length(attr(draws, "error.idx"))
  if (successful < options$bootstrapSamples)
    tbl$addFootnote(.procBootstrapFailedSamplesFootnote(successful))
}

.procPathCoefficientsTable <- function(container, options, procResults, modelIdx) {
  if (!is.null(container[["pathCoefficientsTable"]])) return()

  pathCoefTable <- createJaspTable(title = gettext("Path coefficients"))
  pathCoefTable$dependOn(
    nestedOptions = list(c("processModels", as.character(modelIdx), "pathCoefficients"),
                         c("processModels", as.character(modelIdx), "intercepts"))
  )
  pathCoefTable$position <- 1
  container[["pathCoefficientsTable"]] <- pathCoefTable

  if (!.procIsValidModel(container, procResults)) return()

  bootstrapCiType <- .procGetBootstrapCiType(options)

  pathCoefs <- lavaan::parameterEstimates(procResults, boot.ci.type = bootstrapCiType,
                                          level = options$ciLevel)

  if (options$standardizedModelEstimates) {
    pathCoefs["rowId"] <- pathCoefs$rhs
    pathCoefs["est.std"] <- .procStandardizedEstimates(procResults, options)
  }

  if (!procResults@Fit@converged) {
    pathCoefTable$addFootnote(.procConvergenceMsg())
  }

  .procBootstrapSamplesFootnote(pathCoefTable, procResults, options)
  
  # select paths from parameter estimates
  operators <- if(options[["processModels"]][[modelIdx]][["intercepts"]]) c("~1", "~") else "~"
  pathCoefs <- pathCoefs[pathCoefs$op %in% operators & !is.na(pathCoefs$z),]
  pathCoefs[which(pathCoefs$op == "~1"), "rhs"] <- "(Intercept)"
  pathCoefs <- pathCoefs[order(pathCoefs$op, decreasing = TRUE),]

  pathCoefTable$addColumnInfo(name = "lhs", title = "", type = "string")
  pathCoefTable$addColumnInfo(name = "op",  title = "", type = "string")
  pathCoefTable$addColumnInfo(name = "rhs", title = "", type = "string")

  pathCoefTable[["lhs"]] <- gsub("__", ":", pathCoefs$rhs)
  pathCoefTable[["op"]]  <- rep("\u2192", nrow(pathCoefs))
  pathCoefTable[["rhs"]] <- gsub("__", ":", pathCoefs$lhs)

  if (options$parameterLabels) {
    pathCoefTable$addColumnInfo(name = "label", title = gettext("Label"), type = "string")
    pathCoefTable[["label"]] <- pathCoefs$label
  }

  .procCoefficientsTable(pathCoefTable, options, pathCoefs)
}

.procEffectsTablesGetConditionalLabels <- function(paths, mods) {
  modProbes <- list()

  for (path in paths) {
    # If path is not conditional, add empty string to all mods
    if (length(path) == 1) {
      for (mod in mods) {
        modProbes[[mod]] <- c(modProbes[[mod]], "")
      }
    }
    pathMods <- sapply(path[-1], function(row) row[1])

    for (condEff in path[-1]) {
      modProbes[[condEff[1]]] <- c(modProbes[[condEff[1]]], condEff[2])

      for (condEff in mods[!mods %in% pathMods]) {
        modProbes[[condEff]] <- c(modProbes[[condEff]], "")
      }
    }
  }

  # Convert lavaan-safe SD probe labels to display labels
  modProbes <- lapply(modProbes, function(labels) {
    labels <- gsub("_minus_", "-", labels, fixed = TRUE)
    labels <- gsub("_plus_", "+", labels, fixed = TRUE)
    # Convert e.g. "1p5SD" back to "1.5SD" (only p between digits)
    labels <- gsub("(\\d)p(\\d)", "\\1.\\2", labels)
    return(labels)
  })

  return(modProbes)
}

.procPathIndirectHelper <- function(tbl, labelSplit, effects) {
  # Get paths from label of mediation effect
  paths <- lapply(labelSplit, function(path) path[[1]])

  # Get path lengths
  pathLengths <- sapply(paths, length)

  # Sort paths to incresaing length
  lengthSortIdx <- sort(pathLengths, index.return = TRUE)$ix
  effects <- effects[lengthSortIdx, ]

  # Add a column for each step of longest path
  for (i in 1:max(pathLengths)) {
    # If path has step add var name otherwise empty
    effect <- sapply(paths[lengthSortIdx], function(path) ifelse(length(path) >= i, path[i], ""))

    # Add operator columns
    if (i > 1) {
      # Add operator for non-empty path steps otherwise empty
      op <- ifelse(effect == "", "", "\u2192")
      tbl$addColumnInfo(name = paste0("op_", i), title = "", type = "string")
      tbl[[paste0("op_", i)]] <- op
    }

    tbl$addColumnInfo(name = paste0("lhs_", i), title = "", type = "string")
    tbl[[paste0("lhs_", i)]] <- effect
  }

  return(lengthSortIdx)
}

.procPathMediationEffectsTableHelper <- function(tbl, medEffects) {
  labelSplit <- lapply(strsplit(medEffects$lhs, "\\."), strsplit, split = "__")

  # Only use label splits of length > 1 to omit total effects
  labelSplit <- labelSplit[sapply(labelSplit, function(path) length(path[[1]])) > 1]

  medLengthSortIdx <- .procPathIndirectHelper(tbl, labelSplit, medEffects)
  medEffects <- medEffects[medLengthSortIdx, ]

  uniqueMods <- unique(unlist(lapply(labelSplit, function(path) lapply(path[-1], function(row) row[1]))))

  modProbes <- .procEffectsTablesGetConditionalLabels(labelSplit[medLengthSortIdx], uniqueMods)

  for (mod in uniqueMods) {
    tbl$addColumnInfo(name = mod, title = mod, type = "string", combine = FALSE)
    tbl[[mod]] <- modProbes[[mod]]
  }

  return(medEffects)
}

.procPathMediationEffectsTable <- function(container, options, procResults, modelIdx) {
  if (!is.null(container[["mediationEffectsTable"]])) return()

  medEffectsTable <- createJaspTable(title = gettext("Direct and indirect effects"))
  medEffectsTable$dependOn(
    options = c("moderationProbes", "moderationProbeType", "moderationProbesMeanSD"),
    nestedOptions = list(c("processModels", as.character(modelIdx), "mediationEffects"))
  )
  medEffectsTable$position <- 2
  container[["mediationEffectsTable"]] <- medEffectsTable

  if (!.procIsValidModel(container, procResults)) return()

  bootstrapCiType <- .procGetBootstrapCiType(options)

  pathCoefs <- lavaan::parameterEstimates(procResults, boot.ci.type = bootstrapCiType,
                                          level = options$ciLevel)

  if (options$standardizedModelEstimates) {
    pathCoefs["rowId"] <- pathCoefs$lhs
    pathCoefs["est.std"] <- .procStandardizedEstimates(procResults, options)
  }

  if (!procResults@Fit@converged) {
    medEffectsTable$addFootnote(.procConvergenceMsg())
  }

  .procBootstrapSamplesFootnote(medEffectsTable, procResults, options)
  
  medEffects <- pathCoefs[pathCoefs$op == ":=",]

  medEffects <- .procPathMediationEffectsTableHelper(medEffectsTable, medEffects)

  # Add column with parameter labels
  if (options$parameterLabels) {
    medEffectsTable <- .procEffectsTablesParameterLabels(medEffectsTable, medEffects)
  }

  .procCoefficientsTable(medEffectsTable, options, medEffects)
}

.procPathModMedIndEffectsTableHelper <- function(tbl, medEffects) {
  labelSplit <- lapply(strsplit(medEffects$lhs, "\\."), strsplit, split = "__")
  
  isModMedIndEffect <- sapply(labelSplit, function(path) length(path[[1]]) == 1 && all(path[[1]] == "modMedIndex"))
  
  # Filter for moderated mediation index and omit 'modMedIndex' prefix
  labelSplit <- lapply(labelSplit[isModMedIndEffect], function(path) path[-1])

  modMedIndEffects <- medEffects[isModMedIndEffect, ]

  if (nrow(modMedIndEffects) == 0) return(modMedIndEffects)

  medLengthSortIdx <- .procPathIndirectHelper(tbl, labelSplit, modMedIndEffects)
  modMedIndEffects <- modMedIndEffects[medLengthSortIdx, ]

  mods <- lapply(labelSplit, function(path) lapply(path[-1], function(row) row[1]))

  uniqueMods <- unique(unlist(mods))

  modProbes <- .procEffectsTablesGetConditionalLabels(labelSplit[medLengthSortIdx], uniqueMods)

  for (mod in uniqueMods) {
    tbl$addColumnInfo(name = mod, title = mod, type = "string", combine = FALSE)
    isMod <- ifelse(sapply(mods, function(modVars) mod %in% modVars), "X", "")
    probes <- modProbes[[mod]]
    tbl[[mod]] <- ifelse(is.na(probes), isMod, probes)
  }

  return(modMedIndEffects)
}

.procPathModeratedMediationIndexTable <- function(container, options, procResults, modelIdx) {
  if (!is.null(container[["modMedIndTable"]])) return()

  modMedIndTable <- createJaspTable(title = gettext("Moderated mediation index"))
  modMedIndTable$dependOn(
    options = "moderatedMediationIndex"
  )
  modMedIndTable$position <- 2.5
  container[["modMedIndTable"]] <- modMedIndTable

  if (!.procIsValidModel(container, procResults)) return()

  bootstrapCiType <- .procGetBootstrapCiType(options)

  pathCoefs <- lavaan::parameterEstimates(procResults, boot.ci.type = bootstrapCiType,
                                          level = options$ciLevel)

  if (options$standardizedModelEstimates) {
    pathCoefs["rowId"] <- pathCoefs$lhs
    pathCoefs["est.std"] <- .procStandardizedEstimates(procResults, options)
  }

  if (!procResults@Fit@converged) {
    modMedIndTable$addFootnote(.procConvergenceMsg())
  }

  .procBootstrapSamplesFootnote(modMedIndTable, procResults, options)
  
  medEffects <- pathCoefs[pathCoefs$op == ":=",]

  modMedIndEffects <- .procPathModMedIndEffectsTableHelper(modMedIndTable, medEffects)

  # Add column with parameter labels
  if (options$parameterLabels) {
    modMedIndTable <- .procEffectsTablesParameterLabels(modMedIndTable, modMedIndEffects)
  }

  if (nrow(modMedIndEffects) > 0) {
    .procCoefficientsTable(modMedIndTable, options, modMedIndEffects)
  } else {
    modMedIndTable$addFootnote(procNoModMedIndexFootnote())
  }
}

.procPathTotalEffectsTableHelper <- function(tbl, medEffects) {
  labelSplit <- lapply(strsplit(medEffects$lhs, "\\."), strsplit, split = "__")

  # Only use label splits of length == 1 to get total effects
  isTotEffect <- sapply(labelSplit, function(path) length(path[[1]]) == 1 && all(path[[1]] %in% c("tot", "totInd")))
  labelSplit <- labelSplit[isTotEffect]

  # Get paths from label of mediation effect
  totEffectLabels <- sapply(labelSplit, function(path) path[[1]])
  totEffects <- medEffects[isTotEffect, ]

  tbl$addColumnInfo(name = "lbl", title = "", type = "string", combine = TRUE)
  tbl[["lbl"]] <- ifelse(totEffectLabels == "tot", gettext("Total"), gettext("Total indirect"))

  tbl$addColumnInfo(name = "lhs_1", title = "", type = "string")
  tbl[["lhs_1"]] <- lapply(labelSplit, function(path) path[[2]][1])
  tbl$addColumnInfo(name = "op", title = "", type = "string")
  tbl[["op"]] <- rep_len("\u2192", length(totEffectLabels))
  tbl$addColumnInfo(name = "lhs_2", title = "", type = "string")
  tbl[["lhs_2"]] <- lapply(labelSplit, function(path) path[[2]][2])

  uniqueMods <- unique(unlist(lapply(labelSplit, function(path) lapply(path[-c(1:2)], function(row) row[1]))))

  modProbes <- .procEffectsTablesGetConditionalLabels(lapply(labelSplit, function(path) path[-2]), uniqueMods)

  for (mod in uniqueMods) {
    tbl$addColumnInfo(name = mod, title = mod, type = "string", combine = FALSE)
    tbl[[mod]] <- modProbes[[mod]]
  }

  return(totEffects)
}

.procPathTotalEffectsTable <- function(container, options, procResults, modelIdx) {
  if (!is.null(container[["totalEffectsTable"]])) return()

  totEffectsTable <- createJaspTable(title = gettext("Total effects"))
  totEffectsTable$dependOn(
    options = c("moderationProbes", "moderationProbeType", "moderationProbesMeanSD"),
    nestedOptions = list(c("processModels", as.character(modelIdx), "totalEffects"))
  )
  totEffectsTable$position <- 3
  container[["totalEffectsTable"]] <- totEffectsTable

  if (!.procIsValidModel(container, procResults)) return()

  bootstrapCiType <- .procGetBootstrapCiType(options)

  pathCoefs <- lavaan::parameterEstimates(procResults, boot.ci.type = bootstrapCiType,
                                          level = options$ciLevel)

  if (options$standardizedModelEstimates) {
    pathCoefs["rowId"] <- pathCoefs$lhs
    pathCoefs["est.std"] <- .procStandardizedEstimates(procResults, options)
  }

  if (!procResults@Fit@converged) {
    totEffectsTable$addFootnote(.procConvergenceMsg())
  }

  .procBootstrapSamplesFootnote(totEffectsTable, procResults, options)

  medEffects <- pathCoefs[pathCoefs$op == ":=",]

  totEffects <- .procPathTotalEffectsTableHelper(totEffectsTable, medEffects)

  # Add column with parameter labels
  if (options$parameterLabels) {
    totEffectsTable <- .procEffectsTablesParameterLabels(totEffectsTable, totEffects)
  }

  .procCoefficientsTable(totEffectsTable, options, totEffects)
}

.procEffectsTablesParameterLabels <- function(jaspTable, effects) {
  jaspTable$addColumnInfo(name = "label", title = gettext("Label"), type = "string")
  jaspTable[["label"]] <- gsub("-", "\u2212", gsub("\\+", " \uFF0B ", gsub("\\*", " \u273B ", effects$rhs)))
  return(jaspTable)
}

.procCovariancesTable <- function(container, options, procResults, modelIdx) {
  if (!is.null(container[["covariancesTable"]])) return()

  pathCoefTable <- createJaspTable(title = gettext("Residual covariances"))
  pathCoefTable$dependOn(
    nestedOptions = list(c("processModels", as.character(modelIdx), "residualCovariances"))
  )
  pathCoefTable$position <- 4
  container[["covariancesTable"]] <- pathCoefTable

  if (!.procIsValidModel(container, procResults)) return()

  bootstrapCiType <- .procGetBootstrapCiType(options)

  pathCoefs <- lavaan::parameterEstimates(procResults, boot.ci.type = bootstrapCiType,
                                          level = options$ciLevel)

  if (!procResults@Fit@converged) {
    pathCoefTable$addFootnote(.procConvergenceMsg())
  }

  .procBootstrapSamplesFootnote(pathCoefTable, procResults, options)

  pathCoefs <- pathCoefs[pathCoefs$op == "~~" & !is.na(pathCoefs$z),]

  pathCoefTable$addColumnInfo(name = "lhs", title = "", type = "string")
  pathCoefTable$addColumnInfo(name = "op",  title = "", type = "string")
  pathCoefTable$addColumnInfo(name = "rhs", title = "", type = "string")

  pathCoefTable[["lhs"]] <- gsub("__", ":", pathCoefs$rhs)
  pathCoefTable[["op"]]  <- rep("\u2194", nrow(pathCoefs))
  pathCoefTable[["rhs"]] <- gsub("__", ":", pathCoefs$lhs)

  .procCoefficientsTable(pathCoefTable, options, pathCoefs)
}

.procContainerLocalTests <- function(jaspResults, options) {
  if (!is.null(jaspResults[["localTestContainer"]])) {
    localTestContainer <- jaspResults[["localTestContainer"]]
  } else {
    localTestContainer <- createJaspContainer(gettext("Local tests"))
    localTestContainer$dependOn(.procGetDependencies())

    jaspResults[["localTestContainer"]] <- localTestContainer
  }

  return(localTestContainer)
}

.procLocalTestTables <- function(container, dataset, options, modelsContainer) {
  if(is.null(modelsContainer)) return()

  procResults <- lapply(options[["processModels"]], function(mod) modelsContainer[[mod[["name"]]]][["fittedModel"]]$object)
  modelNames <- sapply(options[["processModels"]], function(mod) mod[["name"]])

  for (i in 1:length(procResults)) {
    if (is.null(container[[modelNames[i]]])) {
      modelContainer <- createJaspContainer(title = modelNames[i])
      modelContainer$dependOn(
        nestedOptions = .procGetSingleModelsDependencies(as.character(i))
      )
      container[[modelNames[i]]] <- modelContainer
    } else {
      modelContainer <- container[[modelNames[i]]]
    }

    # Sets container error if invalid model
    .procSetContainerError(modelContainer, procResults[[i]])

    contrasts <- modelsContainer[[modelNames[i]]][["contrasts"]]$object

    if (options[["processModels"]][[i]][["localTests"]])
      .procLocalTestTable(modelContainer, dataset, options, procResults[[i]], contrasts, i)
  }
}

.procLocalTestTable <- function(container, dataset, options, procResults, contrasts, modelIdx) {
  if (!is.null(container[["localTestTable"]])) return()

  localTestTable <- createJaspTable(title = gettext("Conditional independence tests"))
  localTestTable$dependOn(
    c("ciLevel", "localTestCorrectionForAllModels"),
    nestedOptions = list(
      c("processModels", as.character(modelIdx), "localTests"),
      c("processModels", as.character(modelIdx), "localTestType"),
      c("processModels", as.character(modelIdx), "localTestBootstrap"),
      c("processModels", as.character(modelIdx), "localTestBootstrapSamples")
    )
  )
  container[["localTestTable"]] <- localTestTable
  
  if (!.procIsValidModel(container, procResults)) return()
  # Only test variables in dataset that are part of model
  dataset <- dataset[procResults@Data@ov$name]
  # Exclude completely empty rows because dagitty cannot handle them
  dataset <- dataset[!apply(dataset, 1, function(x) all(is.na(x))),]

  if (!procResults@Fit@converged) {
    localTestTable$addFootnote(gettext("Model did not converge."))
  }

  testType <- options[["processModels"]][[modelIdx]][["localTestType"]]

  localTestTable$addColumnInfo(name = "lhs",  title = "", type = "string")
  localTestTable$addColumnInfo(name = "op1",  title = "", type = "string")
  localTestTable$addColumnInfo(name = "rhs",  title = "", type = "string")
  localTestTable$addColumnInfo(name = "op2",  title = "", type = "string")
  localTestTable$addColumnInfo(name = "cond", title = "", type = "string")

  keyEst <- "estimate"

  if (testType == "cis.chisq") {
    keyEst <- "rmsea"
    localTestTable$addColumnInfo(name = keyEst, title = gettext("RMSEA"),         type = "number", format = "sf:4;dp:3" )
    localTestTable$addColumnInfo(name = "x2",   title = gettext("&#967;&sup2;"),  type = "number", format = "sf:4;dp:3" )
    localTestTable$addColumnInfo(name = "df",   title = gettext("df"),            type = "integer"                      )
  } else {
    localTestTable$addColumnInfo(name = keyEst, title = gettext("Estimate"),      type = "number", format = "sf:4;dp:3" )
  }

  adjustMethod <- options[["localTestCorrectionForAllModels"]]

  if (adjustMethod != "none") {
    adjustMethodRef <- list(
      "holm" = "Holm",
      "hochberg" = "Hochberg",
      "hommel" = "Hommel",
      "bonferroni" = "Bonferroni",
      "BH" = "Benjamini-Hochberg",
      "BY" = "Benjamini-Yekutieli"
    )
    localTestTable$addFootnote(.procMultiComparisonFootnote(adjustMethodRef[[adjustMethod]]))
  }

  nReps  <- NULL
  keyErr <- "p.value"

  if (options[["processModels"]][[modelIdx]][["localTestBootstrap"]] || testType == "cis.loess") {
    keyErr <- "std.error"
    adjustMethod <- "none"
    nReps <- options[["processModels"]][[modelIdx]][["localTestBootstrapSamples"]]
    localTestTable$addColumnInfo(name = keyErr,   title = gettext("Std. error"),   type = "number", format = "sf:4;dp:3")
  } else {
    localTestTable$addColumnInfo(name = keyErr,   title = gettext("p"),          type = "number", format = "dp:3;p:.001")
  }

  localTestTable$addColumnInfo(name = "ci.lower", title = gettext("Lower"),      type = "number", format = "sf:4;dp:3",
                    overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  localTestTable$addColumnInfo(name = "ci.upper", title = gettext("Upper"),      type = "number", format = "sf:4;dp:3",
                    overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

  if (testType == "cis" && !is.null(contrasts) && length(contrasts) > 0) {
    localTestTable$setError(.procLocalTestLinearMsg())
    return()
  }

  parTable <- lavaan::parTable(procResults)
  # Only include free parameters in DAG
  parTable <- parTable[parTable$op != ":=" & parTable$free > 0 & !grepl(":|__", parTable$rhs) & !grepl(":|__", parTable$lhs),]

  arrows <- apply(parTable, 1, function(row) {
    op <- switch(row[["op"]],
      "~" = " <- ",
      "~~" = " <-> "
    )
    return(paste(row[["lhs"]], op, row[["rhs"]]))
  })

  graph <- dagitty::dagitty(paste("dag {", paste(arrows, collapse = "\n")," } "))

  # Bootstrapped local tests (and cis.loess) resample the data
  jaspBase::.setSeedJASP(options)
  localTestResult <- dagitty::localTests(
    graph,
    dataset,
    type = testType,
    conf.level = options$ciLevel,
    R = nReps,
    abbreviate.names = FALSE
  )

  if (nrow(localTestResult) > 0) {
    implicationSplit <- strsplit(row.names(localTestResult), "\\s+(\\|+|_+\\|+_+)\\s+")
    localTestTable[["lhs"]]  <- sapply(implicationSplit, function(row) row[1])
    localTestTable[["op1"]]  <- rep("\u2AEB", length(implicationSplit))
    localTestTable[["rhs"]]  <- sapply(implicationSplit, function(row) row[2])
    localTestTable[["cond"]] <- sapply(implicationSplit, function(row) { if (length(row) == 3) row[3] else "" })
    localTestTable[["op2"]]  <- sapply(implicationSplit, function(row) { if (length(row) == 3) "\u2223" else "" })
    localTestTable[[keyEst]] <- localTestResult[[keyEst]]
    localTestTable[[keyErr]] <- p.adjust(localTestResult[[keyErr]], method = adjustMethod)
    if (testType == "cis.chisq") {
      localTestTable[["x2"]] <- localTestResult[["x2"]]
      localTestTable[["df"]] <- localTestResult[["df"]]
      localTestTable[["ci.lower"]] <- localTestResult[[paste0("rmsea ", ((1-options$ciLevel)/2)*100, "%")]]
      localTestTable[["ci.upper"]] <- localTestResult[[paste0("rmsea ", (1-(1-options$ciLevel)/2)*100, "%")]]
    } else {
      localTestTable[["ci.lower"]] <- localTestResult[[paste0(((1-options$ciLevel)/2)*100, "%")]]
      localTestTable[["ci.upper"]] <- localTestResult[[paste0((1-(1-options$ciLevel)/2)*100, "%")]]
    }
  } else {
    localTestTable$setError(.procNoImpliedTestsMsg())
  }
}


.procRsquared <- function(jaspResults, options, modelsContainer) {
  # adapted from .semRsquared() from jaspSem/R/sem.R (one table for several models)
  if (!options[["rSquared"]] || !is.null(jaspResults[["rSquaredTable"]])) return()
  
  # retrieve model objects
  procResults <- lapply(options[["processModels"]], function(mod) modelsContainer[[mod[["name"]]]][["fittedModel"]]$object)
  modelNames <- sapply(options[["processModels"]], function(mod) mod[["name"]])
  resultIsValid <- sapply(procResults, function(mod) inherits(mod, "lavaan") && mod@Options[["do.fit"]])
  procResults <- procResults[resultIsValid]
  modelNames <- modelNames[resultIsValid]
  # init table
  tabr2 <- createJaspTable(gettext("R-squared"))
  tabr2$addColumnInfo(name = "__var__", title = "", type = "string")
  for (i in seq_along(modelNames)) {
    tabr2$addColumnInfo(name = paste0("rsq_", i), title = modelNames[i],
                        overtitle = "R\u00B2", type = "number")
  }
  
  tabr2$dependOn(
    options = c(.procGetDependencies(), "rSquared"),
    nestedOptions = .procGetAllModelsDependencies(options)
  )
  tabr2$position <- 1
  
  jaspResults[["rSquaredTable"]] <- tabr2
  
  converged <- sapply(procResults, function(mod) mod@Fit@converged)

  if (any(!converged)) {
    tabr2$addFootnote(
      message = .procConvergenceMsg(),
      symbol = "\u2020",
      colNames = paste0("rsq_", which(!converged))
    )
  }

  # compute data and fill table
  if (any(converged)) {
    # retrieve r²
    r2li <- lapply(procResults, lavaan::inspect, what = "r2")
    
    # generate df with variable names
    r2df <- data.frame("varname__" = unique(unlist(lapply(r2li, names))))
    tabr2[["__var__"]] <- unique(unlist(lapply(r2li, names)))
  
    for (i in 1:length(r2li)) {
      # fill matching vars from model with df
      r2df[match(names(r2li[[i]]), r2df[["varname__"]]), i + 1] <- r2li[[i]]
      # add column to table
      tabr2[[paste0("rsq_", i)]] <- r2df[[i + 1]]
    }
  }
}

# Plotting functions ----

.procPathPlots <- function(container, options, modelsContainer) {
  for (i in 1:length(options[["processModels"]])) {
    modelOptions <- options[["processModels"]][[i]]
    modelName <- modelOptions[["name"]]
    if (is.null(container[[modelName]])) {
      pathPlotsContainer <- createJaspContainer(title = modelName)
      pathPlotsContainer$dependOn(
        nestedOptions = .procGetSingleModelsDependencies(as.character(i))
      )
      container[[modelName]] <- pathPlotsContainer
    } else {
      pathPlotsContainer <- container[[modelName]]
    }

    .procSetContainerError(pathPlotsContainer, modelsContainer[[modelName]][["fittedModel"]]$object)

    if (options[["processModels"]][[i]][["conceptualPathPlot"]])
      .procConceptPathPlot(pathPlotsContainer, options, modelsContainer[[modelName]], i)

    if (options[["processModels"]][[i]][["statisticalPathPlot"]])
      .procStatPathPlot(pathPlotsContainer, options, modelsContainer[[modelName]], i)
  }
}

.procConceptPathPlot <- function(container, options, modelContainer, modelIdx) {
  if (!is.null(container[["conceptPathPlot"]])) return()

  procPathPlot <- createJaspPlot(title = gettext("Conceptual path plot"), height = 480, width = 480)
  procPathPlot$dependOn(
    options = c("pathPlotsLegendLabels", "pathPlotsLegendColor", "pathPlotsLabelLength", "useColorPalette", "colorPalette"),
    nestedOptions = list(c("processModels", as.character(modelIdx), "conceptualPathPlot"))
  )
  container[["conceptPathPlot"]] <- procPathPlot

  if (container$getError()) return()

  procPathPlot$plotObject <- .procLavToGraph(modelContainer, type = "conceptual", estimates = FALSE, options)
}

.procStatPathPlot <- function(container, options, modelContainer, modelIdx) {
  if (!is.null(container[["statPathPlot"]])) return()

  procPathPlot <- createJaspPlot(title = gettext("Statistical path plot"), height = 480, width = 480)
  procPathPlot$dependOn(
    options = c(
      "statisticalPathPlotsParameterEstimates",
      "statisticalPathPlotsCovariances",
      "statisticalPathPlotsResidualVariances",
      "pathPlotsLegendLabels",
      "pathPlotsLegendColor",
      "pathPlotsLabelLength",
      "useColorPalette",
      "colorPalette"
    ),
    nestedOptions = list(c("processModels", as.character(modelIdx), "statisticalPathPlot"))
  )
  container[["statPathPlot"]] <- procPathPlot

  if (container$getError()) return()

  procPathPlot$plotObject <- .procLavToGraph(modelContainer, type = "statistical", estimates = options[["statisticalPathPlotsParameterEstimates"]], options)
}

# Residual plots ----
.procContainerResidualPlots <- function(jaspResults, options) {
  if (!is.null(jaspResults[["residualPlotContainer"]]))
    return(jaspResults[["residualPlotContainer"]])

  residualPlotContainer <- createJaspContainer(gettext("Residual plots"))
  residualPlotContainer$dependOn(.procGetDependencies())

  jaspResults[["residualPlotContainer"]] <- residualPlotContainer

  return(residualPlotContainer)
}

.procResidualPlots <- function(jaspResults, options, modelsContainer) {
  showPlots <- sapply(options[["processModels"]], function(mod) mod[["residualVsFittedPlot"]] || mod[["residualQqPlot"]])

  if (!any(showPlots)) return()

  container <- .procContainerResidualPlots(jaspResults, options)

  for (i in which(showPlots)) {
    modelName <- options[["processModels"]][[i]][["name"]]

    # Models that cannot be fitted yet (e.g., incomplete Hayes configurations) have no residuals
    if (!.procCheckFitModel(modelsContainer[[modelName]][["graph"]]$object)) next

    if (is.null(container[[modelName]])) {
      modelContainer <- createJaspContainer(title = modelName)
      modelContainer$dependOn(
        nestedOptions = .procGetSingleModelsDependencies(as.character(i))
      )
      container[[modelName]] <- modelContainer
    } else {
      modelContainer <- container[[modelName]]
    }

    fittedModel <- modelsContainer[[modelName]][["fittedModel"]]$object
    .procSetContainerError(modelContainer, fittedModel)

    if (modelContainer$getError()) next

    residuals <- try(.procResiduals(fittedModel))

    if (jaspBase::isTryError(residuals)) {
      modelContainer$setError(jaspBase::.extractErrorMessage(residuals))
      next
    }

    for (j in seq_along(residuals)) {
      .procResidualPlotsSingleVariable(modelContainer, options, residuals[[j]], names(residuals)[j], j, i, fittedModel)
    }
  }
}

.procResiduals <- function(fittedModel) {
  # Residuals of the regression equation of each dependent variable (outcome and mediators):
  # observed values minus the values predicted by the path coefficients
  parTbl <- lavaan::parameterTable(fittedModel)
  data   <- lavaan::lavInspect(fittedModel, "data")
  regs   <- parTbl[parTbl$op == "~", ]

  residuals <- lapply(unique(regs$lhs), function(dep) {
    reg       <- regs[regs$lhs == dep, ]
    preds     <- data[, reg$rhs, drop = FALSE]
    intercept <- parTbl$est[parTbl$lhs == dep & parTbl$op == "~1"]

    # Without a mean structure the intercepts are implied by the sample means
    if (length(intercept) == 0)
      intercept <- mean(data[, dep], na.rm = TRUE) - sum(reg$est * colMeans(preds, na.rm = TRUE))

    predicted <- drop(intercept + preds %*% reg$est)
    residual  <- data[, dep] - predicted
    resVar    <- parTbl$est[parTbl$lhs == dep & parTbl$op == "~~" & parTbl$rhs == dep]
    complete  <- !is.na(residual)

    return(data.frame(
      predicted    = predicted[complete],
      residual     = residual[complete],
      standardized = residual[complete] / sqrt(resVar)
    ))
  })
  names(residuals) <- unique(regs$lhs)

  return(residuals)
}

.procResidualPlotsSingleVariable <- function(container, options, residuals, varName, varIdx, modelIdx, fittedModel) {
  varKey <- paste0("variable", varIdx)

  if (is.null(container[[varKey]])) {
    varContainer <- createJaspContainer(title = decodeColNames(varName))
    varContainer$position <- varIdx
    container[[varKey]] <- varContainer
  } else {
    varContainer <- container[[varKey]]
  }

  modelOptions <- options[["processModels"]][[modelIdx]]

  if (modelOptions[["residualVsFittedPlot"]] && is.null(varContainer[["residualVsFittedPlot"]])) {
    residualPlot <- createJaspPlot(title = gettext("Residuals vs. Predicted"), width = 530, height = 400)
    residualPlot$dependOn(nestedOptions = list(c("processModels", as.character(modelIdx), "residualVsFittedPlot")))
    residualPlot$position <- 1
    varContainer[["residualVsFittedPlot"]] <- residualPlot

    residualPlot$plotObject <- .procResidualVsFittedPlot(residuals)
  }

  if (modelOptions[["residualQqPlot"]] && is.null(varContainer[["residualQqPlot"]])) {
    qqPlot <- createJaspPlot(title = gettext("Q-Q Plot Standardized Residuals"), width = 400, height = 400)
    qqPlot$dependOn(nestedOptions = list(
      c("processModels", as.character(modelIdx), "residualQqPlot"),
      c("processModels", as.character(modelIdx), "qqPlotCi"),
      c("processModels", as.character(modelIdx), "qqPlotCiLevel")
    ))
    qqPlot$position <- 2
    varContainer[["residualQqPlot"]] <- qqPlot

    ciLevel <- if (modelOptions[["qqPlotCi"]]) modelOptions[["qqPlotCiLevel"]] else NULL

    if (inherits(fittedModel, "blavaan")) {
      # Posterior means of the standardized residuals, with the credible interval of each as an error bar
      stdResiduals <- try(.procBayesStandardizedResiduals(fittedModel, varName, ciLevel))

      if (jaspBase::isTryError(stdResiduals)) {
        qqPlot$setError(jaspBase::.extractErrorMessage(stdResiduals))
      } else {
        qqPlot$plotObject <- jaspGraphs::plotQQnorm(
          stdResiduals[["mean"]],
          lower         = stdResiduals[["lower"]],
          upper         = stdResiduals[["upper"]],
          yName         = gettext("Standardized residuals"),
          ablineColor   = "darkred",
          ablineOrigin  = TRUE,
          identicalAxes = TRUE
        )
      }
    } else {
      qqPlot$plotObject <- jaspGraphs::plotQQnorm(
        residuals[["standardized"]],
        yName         = gettext("Standardized residuals"),
        ablineColor   = "darkred",
        ablineOrigin  = TRUE,
        identicalAxes = TRUE,
        ciLevel       = ciLevel
      )
    }
  }
}

.procResidualVsFittedPlot <- function(residuals) {
  xBreaks <- jaspGraphs::getPrettyAxisBreaks(residuals[["predicted"]])
  yBreaks <- jaspGraphs::getPrettyAxisBreaks(c(residuals[["residual"]], 0))

  plotObj <- ggplot2::ggplot(residuals, ggplot2::aes(x = predicted, y = residual)) +
    ggplot2::geom_hline(yintercept = 0, colour = "darkred") +
    jaspGraphs::geom_point() +
    ggplot2::scale_x_continuous(name = gettext("Predicted Values"), breaks = xBreaks, limits = range(xBreaks)) +
    ggplot2::scale_y_continuous(name = gettext("Residuals"), breaks = yBreaks, limits = range(yBreaks)) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  return(plotObj)
}

.procMainGraphLayoutPosHelper <- function(nodes) {
  # This function positions nodes alternatingly above and below zero with increasing distance
  nUniqueNodes <- length(unique(nodes))

  if (nUniqueNodes %% 2 == 0) {
    nUniqueNodesHalf <- nUniqueNodes/2
    pos <- -nUniqueNodesHalf:nUniqueNodesHalf
  } else {
    nUniqueNodesHalf <- floor(nUniqueNodes/2)
    pos <- -nUniqueNodesHalf:(nUniqueNodesHalf+1)
  }
  pos <- pos[pos != 0]

  # If node is outside of pos range, replace with max of node
  adjustedNodes <- pmatch(nodes, 1:nUniqueNodes, nomatch = nUniqueNodes, duplicates.ok = TRUE)

  # Reverse to start with positive pos
  return(rev(pos)[adjustedNodes])
}

.procMainGraphLayout <- function(graph) {
  igraph::V(graph)$posX <- NA
  igraph::V(graph)$posY <- NA

  # Calc pos of treat nodes, if not treats take first exo
  if (sum(igraph::V(graph)$isTreat) > 0) {
    igraph::V(graph)[isTreat]$posX <- 0
    igraph::V(graph)[isTreat]$posY <- .procMainGraphLayoutPosHelper(1:sum(igraph::V(graph)$isTreat))
    # Set y pos of first treat node to 0
    igraph::V(graph)[isTreat]$posY[1] <- 0
  } else {
    igraph::V(graph)[isExo]$posX[1] <- 0
    igraph::V(graph)[isExo]$posY[1] <- 0
  }

  igraph::V(graph)[isDep]$posX <- 1
  igraph::V(graph)[isDep]$posY <- .procMainGraphLayoutPosHelper(1:sum(igraph::V(graph)$isDep))
  igraph::V(graph)[isDep]$posY[1] <- 0
  
  return(graph)
}

.procMedGraphLayout <- function(graph) {
  # Add basic layout to graph
  graph <- .procMainGraphLayout(graph)

  # Get all simple paths (each node only visited once) from exo nodes to dep var node
  if (sum(igraph::V(graph)$isTreat) > 0) {
    sourceNode <- igraph::V(graph)[isTreat]$name[1]
  } else {
    sourceNode <- igraph::V(graph)[isExo]$name[1]
  }

  medPaths <- igraph::all_simple_paths(
    graph,
    from = sourceNode,
    to = igraph::V(graph)[isDep]$name,
    mode = "out"
  )
  medPathLengths <- sapply(medPaths, length)

  # Sort paths according to length (longest at top)
  medPaths <- medPaths[sort(medPathLengths, decreasing = TRUE, index.return = TRUE)$ix]
  
  # Calc pos of mediator nodes
  if (any(igraph::V(graph)$isMed)) {
    igraph::V(graph)[isMed]$posX <- sapply(igraph::V(graph)[isMed]$name, function(v) {
      # Which position has mediator in first occuring path
      return(na.omit(sapply(medPaths, function(path) match(v, names(path))))[1])
    }) - 1
    igraph::V(graph)[isMed]$posY <- .procMainGraphLayoutPosHelper(
      sapply(igraph::V(graph)[isMed]$name, 
        function(v) {
          # Which index has first occuring path
          return(max(which(sapply(medPaths, function(path) v %in% names(path))), na.rm = TRUE))
        }
      )
    )
  }
  # Adjust pos of dependent according to longest med path
  igraph::V(graph)[isDep]$posX <- max(medPathLengths) - 1
  
  return(graph)
}

.procGraphLayoutConceptual <- function(graph) {
  # Add mediator layout to graph
  graph <- .procMedGraphLayout(graph)
  
  # Calc pos of moderator nodes
  if (any(igraph::E(graph)$isMod)) {
    # Calc pos based on higher order interactions
    for (i in 1:length(igraph::V(graph)[isHigherOrderInt])) {
      # Get vars of interaction
      modIntVars <- igraph::V(graph)[isHigherOrderInt][i]$intVars[[1]]
      
      nMods <- length(modIntVars)-1
      # Get target vars of interaction
      target <- igraph::E(graph)[.from(igraph::V(graph)[isHigherOrderInt][i]$name)]$target
      
      for (l in 1:length(target)) {
        # Delete edges from moderators to target variable
        for (v in modIntVars[-1]) {
          deleteEdgeToTarget <- igraph::are_adjacent(graph, v, target[l]) &&
            # Don't delete if moderator is mediator
            !igraph::V(graph)[name == v]$isMed &&
            # Don't delete if moderator has edge to independent variable
            (!igraph::are_adjacent(graph, v, modIntVars[[1]]) || 
            # But do delete when moderator also moderates edge to independent variable
            any(sapply(igraph::E(graph)[target == modIntVars[[1]]]$modVars, function(modV) v %in% modV[[1]])))

          if (deleteEdgeToTarget) {
            graph <- igraph::delete_edges(graph,
              paste(v, target[l], sep = "|")
            )
          }
        }

        # Add helper nodes ("i"lj)
        helperNodeNames <- paste0("i", i, l, 1:nMods)
        graph <- igraph::add_vertices(graph, 
          nMods,
          name = helperNodeNames,
          posX = NA, posY = NA, isHigherOrderInt = FALSE
        )

        # Add edges from moderators to helper nodes
        graph <- igraph::add_edges(graph,
          edges = c(rbind(modIntVars[-1], helperNodeNames)),
          source = modIntVars[-1],
          target = helperNodeNames
        )
        
        # Create new target variable to modify later
        helperTarget <- target[l]

        for (j in 2:length(modIntVars)) {
          helperNodeName <- paste0("i", i, l, j-1)
          # Pos of helper nodes is mean of source and target nodes
          helperNodePosX <- mean(c(igraph::V(graph)[modIntVars[j-1]]$posX, igraph::V(graph)[helperTarget]$posX))
          helperNodePosY <- mean(c(igraph::V(graph)[modIntVars[j-1]]$posY, igraph::V(graph)[helperTarget]$posY))
          
          igraph::V(graph)[helperNodeName]$posX <- helperNodePosX
          igraph::V(graph)[helperNodeName]$posY <- helperNodePosY

          # Only assign pos of nodes that do not have pos yet
          if (is.na(igraph::V(graph)[modIntVars[j]]$posX) && is.na(igraph::V(graph)[modIntVars[j]]$posY)) {
            # Pos of moderator depends on index
            if (j %% 2 == 0) {
              # Place first moderator above source and target
              igraph::V(graph)[modIntVars[j]]$posX <- helperNodePosX
              igraph::V(graph)[modIntVars[j]]$posY <- .minMaxSubAddOne(igraph::V(graph)$posY)
            } else {
              # Place second moderator to the right of source and target
              igraph::V(graph)[modIntVars[j]]$posX <- .minMaxSubAddOne(helperNodePosX)
              igraph::V(graph)[modIntVars[j]]$posY <- helperNodePosY
            }
          }
          # Set helper node as next target
          helperTarget <- helperNodeName
        }
      }
    }
  }

  return(graph)
}

.procGraphLayoutStatistical <- function(graph) {
  # Add mediator layout to graph
  graph <- .procMedGraphLayout(graph)

  if (any(igraph::E(graph)$isMod)) {
    # Calc pos based on higher order interactions
    for (i in 1:sum(igraph::V(graph)$isHigherOrderInt)) {
      # Get vars of interaction
      modIntVars <- igraph::V(graph)[isHigherOrderInt][i]$intVars[[1]]
      # Get target var of interaction
      target <- igraph::E(graph)[.from(igraph::V(graph)[isHigherOrderInt][i]$name)]$target

      for (j in 1:length(igraph::V(graph)[isInt | isPartOfInt])) {
        # Update all interaction terms nested in current higher order interaction
        if (all(igraph::V(graph)[isInt | isPartOfInt]$intVars[j][[1]] %in% modIntVars)) {
          # x pos is mean of source and target
          igraph::V(graph)[isInt | isPartOfInt]$posX[j] <- mean(c(igraph::V(graph)[modIntVars[1]]$posX, igraph::V(graph)[target]$posX))
          # y pos depends on index 
          if (i %% 2 == 0) {
            # Place second higher-order terms below min pos
            igraph::V(graph)[isInt | isPartOfInt]$posY[j] <- min(igraph::V(graph)$posY, na.rm = TRUE) - 1
          } else {
            # Place first higher-order terms above max pos
            igraph::V(graph)[isInt | isPartOfInt]$posY[j] <- max(igraph::V(graph)$posY, na.rm = TRUE) + 1
          }
        }
      }
    }
  }

  graph <- .procGraphLayoutCovariates(graph)

  return(graph)
}

.procResCovGraphWithoutCovariates <- function(resCovGraph, covariates) {
  # The variances and covariances of covariates are not drawn in the statistical
  # path plot: they are not of interest, and their arcs would run through the
  # paths of the model. They are still listed in the covariances table.
  covariates <- intersect(covariates, igraph::V(resCovGraph)$name)
  if (length(covariates) == 0) return(resCovGraph)
  return(igraph::delete_edges(resCovGraph, igraph::E(resCovGraph)[.inc(covariates)]))
}

.procPathPlotNodeSize <- function() {
  # Width and height of the square nodes in the path plots, in plot coordinates
  return(0.625)
}

.procGraphLayoutCovariates <- function(graph) {
  # Place the covariates such that none of their paths runs through another
  # node: such a path reads as an indirect effect (e.g., C -> M -> Y instead of
  # C -> Y). Preferably, the covariates form one evenly spaced row below the
  # diagram. When the nodes of a model leave no such row (e.g., moderators below
  # the diagram), each covariate gets the closest free position around the diagram.
  isCov <- igraph::V(graph)$isCov %in% TRUE
  if (!any(isCov)) return(graph)

  nodeNames <- igraph::V(graph)$name
  covNames  <- nodeNames[isCov]

  # Nodes that are drawn (hidden helper nodes have no position)
  isFixed  <- !isCov & !is.na(igraph::V(graph)$posX) & !is.na(igraph::V(graph)$posY)
  fixedPos <- cbind(igraph::V(graph)$posX[isFixed], igraph::V(graph)$posY[isFixed])
  rownames(fixedPos) <- nodeNames[isFixed]

  edgeSource <- igraph::E(graph)$source
  edgeTarget <- igraph::E(graph)$target
  isCovEdge  <- edgeSource %in% covNames & edgeTarget %in% rownames(fixedPos)
  isCoreEdge <- !(edgeSource %in% covNames) & edgeSource %in% rownames(fixedPos) & edgeTarget %in% rownames(fixedPos)

  paths <- list(
    covSource = edgeSource[isCovEdge],
    covTarget = edgeTarget[isCovEdge],
    coreFrom  = fixedPos[edgeSource[isCoreEdge], , drop = FALSE],
    coreTo    = fixedPos[edgeTarget[isCoreEdge], , drop = FALSE]
  )

  covPos <- .procCovariateRowPositions(covNames, fixedPos, paths)
  if (is.null(covPos))
    covPos <- .procCovariateFreePositions(covNames, fixedPos, paths)

  posX <- igraph::V(graph)$posX
  posY <- igraph::V(graph)$posY
  posX[isCov] <- covPos[covNames, 1]
  posY[isCov] <- covPos[covNames, 2]
  igraph::V(graph)$posX <- posX
  igraph::V(graph)$posY <- posY

  return(graph)
}

.procCovariateRowPositions <- function(covNames, fixedPos, paths) {
  # One evenly spaced row of covariates below the diagram, in the highest row
  # and with the fewest crossing paths, as close to the centre as possible.
  # NULL if no row up to three steps below the diagram keeps all paths clear of the nodes.
  nCov   <- length(covNames)
  xRange <- range(fixedPos[, 1])
  for (row in 1:3) {
    candidates <- NULL
    for (step in if (nCov > 1) c(1, 1.5, 2) else 1) {
      for (center in seq(xRange[1] - 1, xRange[2] + 1, by = 0.5)) {
        covPos <- cbind(center + (seq_len(nCov) - (nCov + 1) / 2) * step, min(fixedPos[, 2]) - row)
        rownames(covPos) <- covNames
        score <- .procCovariatePathScore(covPos, fixedPos, paths)
        candidates <- rbind(candidates, data.frame(
          hits = score$hits, crossings = score$crossings, offset = abs(center - mean(xRange)), step = step, center = center
        ))
      }
    }
    candidates <- candidates[candidates$hits == 0, ]
    if (nrow(candidates) > 0) {
      best   <- candidates[order(candidates$crossings, candidates$offset, candidates$step)[1], ]
      covPos <- cbind(best$center + (seq_len(nCov) - (nCov + 1) / 2) * best$step, min(fixedPos[, 2]) - row)
      rownames(covPos) <- covNames
      return(covPos)
    }
  }
  return(NULL)
}

.procCovariateFreePositions <- function(covNames, fixedPos, paths) {
  # Place the covariates one at a time on a grid around the diagram (not inside
  # it): first avoid paths through nodes, then prefer positions below the
  # diagram, then left of it, then close to the previous covariate (the first
  # covariate starts below the centre), and then few crossing paths. If paths
  # still run through nodes, the first covariate tries its next best positions.
  xRange <- range(fixedPos[, 1])
  yRange <- range(fixedPos[, 2])
  grid <- as.matrix(expand.grid(
    x = seq(xRange[1] - 3, xRange[2] + 3, by = 0.5),
    y = seq(yRange[1] - 4, yRange[2] + 4, by = 1)
  ))
  isOutside <- grid[, 1] < xRange[1] | grid[, 1] > xRange[2] | grid[, 2] < yRange[1] | grid[, 2] > yRange[2]
  grid <- grid[isOutside, , drop = FALSE]
  region <- ifelse(grid[, 2] < yRange[1], 0, ifelse(grid[, 1] < xRange[1], 1, 2))

  placeCovariates <- function(firstChoice) {
    covPos <- matrix(numeric(0), ncol = 2)
    anchor <- c(mean(xRange), yRange[1] - 1)
    for (cov in covNames) {
      nodes <- rbind(fixedPos, covPos)
      # A node needs a free square around it
      isTaken <- abs(outer(grid[, 1], nodes[, 1], "-")) < 1 & abs(outer(grid[, 2], nodes[, 2], "-")) < 1
      free    <- which(rowSums(isTaken) == 0)
      if (length(free) == 0) {
        # No free position left on the grid: start a new row below all nodes
        position <- c(x = anchor[[1]], y = min(nodes[, 2]) - 1)
      } else {
        scores <- vapply(free, function(k) {
          candPos <- rbind(covPos, grid[k, ])
          rownames(candPos) <- c(rownames(covPos), cov)
          unlist(.procCovariatePathScore(candPos, fixedPos, paths))
        }, numeric(2))
        distance <- sqrt((grid[free, 1] - anchor[1])^2 + (grid[free, 2] - anchor[2])^2)
        ranked   <- free[order(scores["hits", ], region[free], distance, scores["crossings", ])]
        choice   <- if (cov == covNames[1]) min(firstChoice, length(ranked)) else 1
        position <- grid[ranked[choice], ]
      }
      covPos <- rbind(covPos, position)
      rownames(covPos)[nrow(covPos)] <- cov
      anchor <- position
    }
    return(covPos)
  }

  best <- NULL
  for (firstChoice in 1:5) {
    covPos <- placeCovariates(firstChoice)
    hits   <- .procCovariatePathScore(covPos, fixedPos, paths)$hits
    if (is.null(best) || hits < best$hits)
      best <- list(covPos = covPos, hits = hits)
    if (best$hits == 0) break
  }
  return(best$covPos)
}

.procCovariatePathScore <- function(covPos, fixedPos, paths) {
  # Number of times that a path runs through a node (hits) and that a covariate
  # path crosses another path (crossings), for covariates at `covPos` (a matrix
  # with rownames). Each crossing of two covariate paths is counted twice.
  # A small clearance around the nodes keeps paths from grazing them.
  halfSize <- .procPathPlotNodeSize() / 2 + 0.05

  isPlaced  <- paths$covSource %in% rownames(covPos)
  covSource <- paths$covSource[isPlaced]
  covTarget <- paths$covTarget[isPlaced]
  covFrom   <- covPos[covSource, , drop = FALSE]
  covTo     <- fixedPos[covTarget, , drop = FALSE]
  nodes     <- rbind(fixedPos, covPos)

  # Covariate paths through any node other than their own source and target
  pairs <- .procIndexPairs(length(covSource), nrow(nodes), c("path", "node"))
  isOwn <- rownames(nodes)[pairs$node] == covSource[pairs$path] | rownames(nodes)[pairs$node] == covTarget[pairs$path]
  hits  <- sum(!isOwn & .procSegmentHitsBox(
    covFrom[pairs$path, 1], covFrom[pairs$path, 2], covTo[pairs$path, 1], covTo[pairs$path, 2],
    nodes[pairs$node, 1], nodes[pairs$node, 2], halfSize
  ))
  # Paths of the model through a covariate
  pairs <- .procIndexPairs(nrow(paths$coreFrom), nrow(covPos), c("path", "node"))
  hits  <- hits + sum(.procSegmentHitsBox(
    paths$coreFrom[pairs$path, 1], paths$coreFrom[pairs$path, 2], paths$coreTo[pairs$path, 1], paths$coreTo[pairs$path, 2],
    covPos[pairs$node, 1], covPos[pairs$node, 2], halfSize
  ))

  allFrom <- rbind(paths$coreFrom, covFrom)
  allTo   <- rbind(paths$coreTo, covTo)
  pairs   <- .procIndexPairs(length(covSource), nrow(allFrom), c("path", "other"))
  crossings <- sum(.procSegmentsCross(
    covFrom[pairs$path, 1], covFrom[pairs$path, 2], covTo[pairs$path, 1], covTo[pairs$path, 2],
    allFrom[pairs$other, 1], allFrom[pairs$other, 2], allTo[pairs$other, 1], allTo[pairs$other, 2]
  ))

  return(list(hits = hits, crossings = crossings))
}

.procIndexPairs <- function(n1, n2, names) {
  # All combinations of the indices 1..n1 and 1..n2 (as expand.grid, but faster)
  pairs <- list(rep(seq_len(n1), times = n2), rep(seq_len(n2), each = n1))
  names(pairs) <- names
  return(pairs)
}

.procSegmentHitsBox <- function(x1, y1, x2, y2, boxX, boxY, halfSize) {
  # Does the line segment from (x1, y1) to (x2, y2) pass through the square with
  # centre (boxX, boxY) and half-width `halfSize`? Vectorised over all arguments.
  # Slab method: the segment hits the square if the parameter ranges in which it
  # lies between the left and right edges, and between the bottom and top edges,
  # overlap each other and [0, 1].
  n  <- max(length(x1), length(boxX))
  if (n == 0) return(logical(0))
  x1 <- rep_len(x1, n); y1 <- rep_len(y1, n); x2 <- rep_len(x2, n); y2 <- rep_len(y2, n)
  boxX <- rep_len(boxX, n); boxY <- rep_len(boxY, n)

  slab <- function(start, delta, lower, upper) {
    tMin <- pmin((lower - start) / delta, (upper - start) / delta)
    tMax <- pmax((lower - start) / delta, (upper - start) / delta)
    # A segment parallel to the slab lies either within it for all t, or for none
    isParallel <- delta == 0
    isWithin   <- start >= lower & start <= upper
    tMin[isParallel] <- ifelse(isWithin[isParallel], -Inf, Inf)
    tMax[isParallel] <- ifelse(isWithin[isParallel], Inf, -Inf)
    return(list(min = tMin, max = tMax))
  }
  tx <- slab(x1, x2 - x1, boxX - halfSize, boxX + halfSize)
  ty <- slab(y1, y2 - y1, boxY - halfSize, boxY + halfSize)
  return(pmax(tx$min, ty$min, 0) <= pmin(tx$max, ty$max, 1))
}

.procSegmentsCross <- function(ax1, ay1, ax2, ay2, bx1, by1, bx2, by2) {
  # Do the line segments a and b properly cross? Vectorised over all arguments.
  # Segments that only share an end point (e.g., two paths into the same node) do not cross.
  orientation <- function(px, py, qx, qy, rx, ry) sign((qx - px) * (ry - py) - (qy - py) * (rx - px))
  return(
    orientation(bx1, by1, bx2, by2, ax1, ay1) * orientation(bx1, by1, bx2, by2, ax2, ay2) < 0 &
    orientation(ax1, ay1, ax2, ay2, bx1, by1) * orientation(ax1, ay1, ax2, ay2, bx2, by2) < 0
  )
}

.procLavToGraph <- function(container, type, estimates, options) {
  graph <- container[["graph"]]$object

  if (!.procCheckGraph(graph)) return()
  
  if (type == "conceptual") {
    # Covariates are statistical controls, not part of the conceptual model, so they are not shown
    if (any(igraph::V(graph)$isCov))
      graph <- igraph::delete_vertices(graph, igraph::V(graph)[isCov])
    graph <- .procGraphLayoutConceptual(graph)
  } else {
    graph <- .procGraphLayoutStatistical(graph)
  }

  layout <- cbind(igraph::V(graph)$posX, igraph::V(graph)$posY)
  rownames(layout) <- igraph::V(graph)$name

  # Order of node labels as in graph
  nodeNames <- igraph::V(graph)$name

  # Get idx of hidden helper node (to make it invisible)
  nodeIsHelper <- grepl("i[[:digit:]]", nodeNames)

  # Make hidden helper node invisible step 2
  nodeLabels <- gsub("__", ":", decodeColNames(nodeNames))
  nodeLabels[nodeIsHelper] <- ""

  # Create abbreviated node labels to plot in nodes
  nodeLabelsAbbr <- abbreviate(
    .procDecodeVarNames(nodeLabels),
    minlength = options[["pathPlotsLabelLength"]]
  )
  
  # Get edge labels for statistical plot
  if (type == "conceptual") {
    edgeLabels <- ""
  } else {
    edgeLabels <- if (estimates && !is.null(igraph::E(graph)$parEst)) round(as.numeric(igraph::E(graph)$parEst), 3) else igraph::E(graph)$parName

    resCovGraph <- igraph::as.directed(container[["resCovGraph"]]$object, mode = "arbitrary")
    resCovGraph <- .procResCovGraphWithoutCovariates(resCovGraph, igraph::V(graph)$name[igraph::V(graph)$isCov %in% TRUE])
  }

  # Node size (scales with number of nodes automatically)
  nodeSize <- .procPathPlotNodeSize()

  # Create variable for margin around edge ends (no margin for helper nodes)
  endCaps <- rep(ggraph::square(nodeSize, unit = "native"), length(igraph::E(graph)))
  endCaps[grepl("i[[:digit:]]", igraph::E(graph)$target)] <- ggraph::square(0, unit = "native")

  # Create border color vector: helper nodes get transparent borders
  igraph::V(graph)$nodeBorderColor <- ifelse(nodeLabels == "", "transparent", "black")

  # Create dummy alpha variable for nodes (nessecary for creating the legend)
  nodeAlpha <- if (options[["pathPlotsLegendLabels"]]) nodeLabels else NULL

  # Create node type variable for coloring
  nodeType <- ifelse(igraph::V(graph)$isMed, "Mediator",
    ifelse(igraph::V(graph)$isInt | igraph::V(graph)$isPartOfInt, "Moderator",
      ifelse(igraph::V(graph)$isCov, "Covariate",
        ifelse(igraph::V(graph)$isExo, "Independent",
          ifelse(igraph::V(graph)$isDep, "Dependent", NA)
        )
      )
    )
  )

  # Create function from color palette
  colorFun <- jaspGraphs::JASPcolors(options[["colorPalette"]], asFunction = TRUE)

  nodeTypeLevels <- unique(na.omit(nodeType))
  if (options[["useColorPalette"]]) {
    # colorFun interpolates the palette, so each colour depends on the number of
    # node types. Covariates therefore get a fixed light grey outside the palette:
    # adding covariates, or dropping them in the conceptual plot, must not
    # recolour the other node types
    paletteLevels <- nodeTypeLevels[nodeTypeLevels != "Covariate"]
    typeCols <- c(colorFun(length(paletteLevels)), "#D9D9D9")
    names(typeCols) <- c(paletteLevels, "Covariate")
    # Same order as nodeTypeLevels, which labels the legend
    typeCols <- typeCols[nodeTypeLevels]
    igraph::V(graph)$nodeFill <- ifelse(is.na(nodeType), "transparent", typeCols[nodeType])
  } else {
    igraph::V(graph)$nodeFill <- "transparent"
  }

  # Scale layout so that there is always one full step between each pos
  decimalPos <- layout[!nodeIsHelper,] %% 1
  
  # Path plots look better without scaling x-axis
  # if (any(na.omit(decimalPos[,1]) > 0)) {
  #   layout[,1] <- layout[,1] * (1/min(decimalPos[,1][decimalPos[,1] > 0], na.rm = TRUE))
  # }
  if (any(na.omit(decimalPos[,2]) > 0)) {
    yScale <- (1/min(decimalPos[,2][decimalPos[,2] > 0], na.rm = TRUE))
    layout[,2] <- layout[,2] * yScale
  }
  
  # Labels of covariate paths sit a third of the way along the path, where the
  # paths of different covariates are apart, rather than in the middle of the
  # plot where they cross the other paths. On short paths, they keep clear of
  # the covariate, at most halfway along the path.
  isCovPath <- igraph::E(graph)$source %in% igraph::V(graph)$name[igraph::V(graph)$isCov %in% TRUE]
  pathLength <- sqrt(
    (layout[igraph::E(graph)$target, 1] - layout[igraph::E(graph)$source, 1])^2 +
    (layout[igraph::E(graph)$target, 2] - layout[igraph::E(graph)$source, 2])^2
  )
  labelPos <- ifelse(isCovPath, pmin(0.5, pmax(0.35, (nodeSize / 2 + 0.3) / pathLength)), 0.5)
  # Only plots with covariate paths map label_pos. In other plots every label
  # sits halfway (ggraph's default), and leaving the mapping out keeps their
  # plot structure unchanged, which the plot tests compare.
  edgeMapping <- if (any(isCovPath)) {
    ggplot2::aes(label = edgeLabels, end_cap = endCaps, label_pos = labelPos)
  } else {
    ggplot2::aes(label = edgeLabels, end_cap = endCaps)
  }

  xRange <- diff(range(layout[,1], na.rm = TRUE))
  yRange <- diff(range(layout[,2], na.rm = TRUE))

  labelScale <- pmax(xRange, yRange)

  plotLayout <- ggraph::create_layout(graph, layout = layout[match(igraph::V(graph)$name, rownames(layout)), , drop = FALSE])

  if (type == "statistical") {
    graph <- graph + resCovGraph
  }

  p <- ggraph::ggraph(
      graph,
      layout = layout
    ) +
    # Add square nodes
    ggraph::geom_node_tile(
      ggplot2::aes(fill = nodeFill, color = nodeBorderColor),
      height = nodeSize,
      width = nodeSize,
      size = 0.9 # Width of border
    ) +
    # Add edges between nodes
    ggraph::geom_edge_link(
      data = ggraph::get_edges()(plotLayout),
      edgeMapping,
      edge_width = 0.9,
      color = "black",
      arrow = ggplot2::arrow(length = grid::unit(0.05, "native")),
      start_cap = ggraph::square(nodeSize, unit = "native"), # Arrow start has always margin
      angle_calc = "along",
      label_size = 7/sqrt(labelScale),
      label_dodge = grid::unit(0.025, "native"),
      label_push = grid::unit(-0.01, "native")
    ) +
    # Add abbreviated node lables with dummy alpha variable to display them in legend
    ggraph::geom_node_text(
      ggplot2::aes(label = nodeLabelsAbbr, alpha = nodeAlpha),
      size = 20/(labelScale + options[["pathPlotsLabelLength"]] - 3)
    ) +
    # Use identity scales: colors are pre-computed, no automatic legend
    ggplot2::scale_color_identity()

  # Add color legend when option is enabled and colors are used
  if (options[["pathPlotsLegendColor"]] && options[["useColorPalette"]]) {
    p <- p + ggplot2::scale_fill_identity(
      guide  = "legend",
      name   = NULL,
      labels = nodeTypeLevels,
      breaks = typeCols
    )
  } else {
    p <- p + ggplot2::scale_fill_identity()
  }
  
  if (type == "statistical" && length(igraph::V(resCovGraph)) > 0) {
    if (estimates && !is.null(igraph::E(resCovGraph)$parEst)) {
    covEdgeLabels <- round(as.numeric(igraph::E(resCovGraph)$parEst), 3)
    } else {
      covEdgeLabels <- ""
    }
    # drop = FALSE is important here to keep matrix for 2 elements!
    covLayout <- layout[rownames(layout) %in% igraph::V(resCovGraph)$name, , drop = FALSE]
    covPlotLayout <- ggraph::create_layout(
      resCovGraph, layout = covLayout[match(igraph::V(resCovGraph)$name, rownames(covLayout)), , drop = FALSE]
    )
    
    if (options[["statisticalPathPlotsCovariances"]]) {
      p <- p + 
        ggraph::geom_edge_arc(
          data = ggraph::get_edges()(covPlotLayout),
          mapping = ggplot2::aes(label = covEdgeLabels),
          fold = TRUE,
          edge_width = 0.9,
          color = "black",
          alpha = 0.5,
          arrow = ggplot2::arrow(ends = "both", length = grid::unit(0.025, "native")),
          start_cap = ggraph::square(nodeSize, unit = "native"),
          end_cap = ggraph::square(nodeSize, unit = "native"),
          angle_calc = "along",
          label_dodge = grid::unit(0.025, "native")
        )
    }

    if (options[["statisticalPathPlotsResidualVariances"]]) {
      # Look up the loop direction now: the plot can be drawn after its data has been decoded,
      # when the variable names in `source` no longer match the vertex names of `graph`
      covLoopEdges <- ggraph::get_edges()(covPlotLayout)
      covLoopEdges$loopDirection <- ifelse(igraph::V(graph)[covLoopEdges$source]$isDep, 45, 135)
      p <- p +
        ggraph::geom_edge_loop(
          data = covLoopEdges,
          mapping = ggplot2::aes(label = covEdgeLabels, direction = loopDirection),
          edge_width = 0.9,
          color = "black",
          alpha = 0.5,
          arrow = ggplot2::arrow(ends = "both", length = grid::unit(0.025, "native")),
          start_cap = ggraph::square(nodeSize, unit = "native"),
          end_cap = ggraph::square(nodeSize, unit = "native"),
          angle_calc = "along",
          label_dodge = grid::unit(0.025, "native")
        )
    }
  }

  globalLabelSize <- 16

  if (options[["pathPlotsLegendLabels"]]) {
    # Get labels of nodes that are in visbile in plot
    nodeLabelUnique <- unique(nodeLabels[!is.na(igraph::V(graph)$posX)])
    nodeLabelUnique[nodeLabelUnique == ""] <- NA
    nodeLabelUniqueSorted <- sort(nodeLabelUnique, index.return = TRUE)

    # Add legend for label abbreviations by manually overiding dummy alpha variable
    p <- p + ggplot2::scale_alpha_manual(
      name = "",
      na.translate = FALSE,
      # Make all labels fully visible
      values = rep(1, length(nodeLabelUnique)),
      limits = .procDecodeVarNames(sort(nodeLabelUnique)),
      guide = ggplot2::guide_legend(
        # Sort abbreviated labels according to sort index of full labels
        override.aes = list(
          label = unique(nodeLabelsAbbr[!is.na(igraph::V(graph)$posX)])[nodeLabelUniqueSorted[["ix"]]],
          # Make legend labels same size as legend text
          size = globalLabelSize/ggplot2::.pt
        )
      )
    )
  }

  p <- p +
    ggplot2::coord_fixed() +
    jaspGraphs::getEmptyTheme() +
    ggplot2::theme(
      # Remove grey background in legend key
      legend.key = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(
        size = globalLabelSize,
        # Increase spacing dynamically between legend key and labels
        margin = ggplot2::margin(0, 0, 0, 4*options[["pathPlotsLabelLength"]])
      )
    )

  return(p)
}

.procPlotSyntax <- function(container, options, modelsContainer) {
  if (!options[["syntax"]] || is.null(modelsContainer)) return()

  if (is.null(container[["syntaxContainer"]])) {
    syntaxContainer <- createJaspContainer(title = gettext("Model syntax"))
    syntaxContainer$dependOn(c(.procGetDependencies(), "syntax"))
    container[["syntaxContainer"]] <- syntaxContainer
  } else {
    syntaxContainer <- container[["syntaxContainer"]]
  }

  for (i in 1:length(options[["processModels"]])) {
    modelName <- options[["processModels"]][[i]][["name"]]
    if (is.null(syntaxContainer[[modelName]]) && !is.null(modelsContainer[[modelName]][["syntax"]])) {
      modelSyntax <- createJaspHtml(modelsContainer[[modelName]][["syntax"]]$object, class = "jasp-code", title = modelName)
      modelSyntax$dependOn(
        nestedOptions = .procGetSingleModelsDependencies(as.character(i))
      )
      syntaxContainer[[modelName]] <- modelSyntax
    }
  }
}


# Error messages ----

.procCheckAllModelsFailed <- function(jaspResults, options, modelsContainer) {
  procResults <- lapply(options[["processModels"]], function(mod) modelsContainer[[mod[["name"]]]][["fittedModel"]]$object)
  allFailed <- all(vapply(procResults, function(r) !inherits(r, "lavaan"), logical(1)))
  if (allFailed) {
    # Use the first error message
    for (r in procResults) {
      if (is.character(r)) {
        .quitAnalysis(r)
        return()
      }
    }
    .quitAnalysis(.procEstimationMsg())
  }
}

.procDagMsg <- function() gettext("Model must be a directed acyclic graph -- it must not contain loops.")

.procHayesModelMsg <- function(modelName, modelNumber) gettextf("%1$s: Hayes configuration %2$s not implemented", modelName, modelNumber)

.procEstimationMsg <- function() gettextf("Estimation failed because of an internal error.")

.procFimlMsg <- function() gettext("Full Information Maximum Likelihood estimation only available with 'ML' or 'Auto' estimators. Please choose a different estimator or option for missing value handling.")

.procConvergenceMsg <- function() gettext("Model did not converge.")

.procNotIdentifiedMsg <- function(impliedVarianceRatios = FALSE, impliedVarianceMagnitudes = FALSE) {
  reasons <- c()
  if (impliedVarianceRatios) {
    reasons <- c(reasons, gettext("<li>Some implied model variances are > 1,000,000</li>"))
  }
  if (impliedVarianceMagnitudes) {
    reasons <- c(reasons, gettext("<li>Some implied model variances are at least a factor 1000 times larger than others</li>"))
  }
  gettextf("The information matrix could not be inverted. This may be a symptom that the model is not identified. Possible reasons: <ul>%s</ul>", paste(reasons, collapse = ""))
}

.procModelIncompleteMsg <- function() gettext("At least one model is incomplete or no model is specified. Please add at least one model and complete specified models.")

.procInformationCriteriaMsg <- function() gettext("The AIC, BIC and additional information criteria are only available with ML-type estimators.")

.procIncomparableModelsMsg <- function() gettext("The models differ in the variables they describe or in the cases used, so their information criteria and log-likelihoods cannot be compared. With 'Independent variables' selected under 'Residual Covariances', a model also describes its independent variables, moderators, and covariates; otherwise only its mediators and dependent variables.")

.procCausalAssumptionsMsg <- function() gettext(
  "<b>Important</b>: Parameter estimates can only be interpreted as causal effects if all confounding effects are accounted for and if the causal effect directions are correctly specified."
)

.procModelCheckMsg <- function() gettext("Please check the model specification and lavaan syntax.")

.procLocalTestLinearMsg <- function() gettext("Linear test type cannot be applied to factor variables. Choose a different test type or remove all factor variables from the model.")

.procNoImpliedTestsMsg <- function() gettext("The specified model does not imply any (conditional) independencies that can be tested.")

.procPartialStandardizedFootnote <- function() gettext("Partially standardized estimate because effect involves categorical predictor.")

.procMeanCenteredModeratorsFootnote <- function() gettext("Moderation effect estimates are based on mean-centered variables.")

.procBootstrappedCiFootnote <- function(txt) gettextf("Confidence intervals are %s bootstrapped. Standard errors, <em>z</em>-values and <em>p</em>-values are not bootstrapped.", txt)

.procBootstrapFailedSamplesFootnote <- function(n) gettextf("Not all bootstrap samples were successful: CI based on %.0f samples.", n)

procNoModMedIndexFootnote <- function() gettext("Model does not contain moderated indirect effects for<br>which the moderated medation index can be calculated.")

.procMultiComparisonFootnote <- function(txt) gettextf("<em>p</em>-values adjusted for multiple comparisons with the %s method.", txt)


# Helper functions ----

.doCallPaste <- function(obj, sep) {
  return(do.call(paste, append(obj, list(sep = sep))))
}

.computeWeights <- function(x) {
  diffExp <- exp(-0.5*(x - min(x, na.rm = TRUE)))
  return(diffExp/sum(diffExp, na.rm = TRUE))
}

.minMaxSubAddOne <- function(x) {
  # If max(x) is higher than min(x), return min(x) - 1, otherwise max(x) + 1
  minMax <- range(x, na.rm = TRUE)

  if (abs(minMax[2]) > abs(minMax[1])) return(minMax[1] - 1)

  return(minMax[2] + 1)
}
