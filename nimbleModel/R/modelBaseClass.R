update_model_calc_methods_LAT <- function(code, symTab, auxEnv, info) {
  # On input, model$calculate(instrList)
  # has become MethodCall(model, calculate(instrList))
  # and here the input will be code = calculate(instrList)
  # as exprClasses
  method <- switch(code$name,
    calculate = "calculate_impl",
    calculate_indexed = "calculate_indexed_impl",
    calculateDiff = "calculateDiff_impl",
    calculateDiff_indexed = "calculateDiff_indexed_impl",
    simulate = "simulate_impl",
    simulate_indexed = "simulate_indexed_impl",
    getLogProb = "getLogProb_impl",
    getLogProb_indexed = "getLogProb_indexed_impl",
    getBound = "getBound_impl",
    getBound_indexed = "getBound_indexed_impl",
    getParam = "getParam_impl",
    getParam_indexed = "getParam_indexed_impl",
    getParamID = "getParamID_impl",
    getValues_indexed = "getValues_indexed_impl",
    setValues_indexed = "setValues_indexed_impl",
    getValues_nodes = "getValues_nodes_impl",
    setValues_nodes = "setValues_nodes_impl"
  )
  returnType <- switch(code$name,
    calculate = "numericScalar",
    calculate_indexed = "numericScalar",
    calculateDiff = "numericScalar",
    calculateDiff_indexed = "numericScalar",
    simulate = "void",
    simulate_indexed = "void",
    getLogProb = "numericScalar",
    getLogProb_indexed = "numericScalar",
    getBound = "numericScalar",
    getBound_indexed = "numericScalar",
    getParam = "ETaccessor()",
    getParam_indexed = "ETaccessor()",
    getParamID = "integerScalar",
    getValues_indexed = "numericVector",
    setValues_indexed = "void",
    getValues_nodes = "numericVector",
    setValues_nodes = "void"
  )
  code$name <- method
  code$type <- nCompiler:::type2symbol(!!returnType)
  invisible(NULL)
}

# `boundID` is a numeric boundID, 1 for lower and 2 for upper (as in nimble), which is what compiled code
# must pass, or (uncompiled only) "lower" or "upper".
bound_to_boundID <- function(boundID, caller) {
  if (is.numeric(boundID) && length(boundID) == 1 && boundID %in% c(1, 2)) {
    return(boundID)
  }
  if (!(is.character(boundID) && length(boundID) == 1 && boundID %in% c("lower", "upper"))) {
    stop(caller, ": 'boundID' must be 1 (lower) or 2 (upper), or \"lower\" or \"upper\"")
  }
  if (boundID == "lower") 1 else 2
}

#' @export
modelBase_nClass <- nClass(
  classname = "modelBase_nClass",
  Rpublic = list(
    thisModel = NULL,
    modelDef = NULL,
    dataRules = NULL,
    nondataRules = NULL,
    predictiveRules = NULL,
    nonpredictiveRules = NULL,
    declFunList = NULL,
    initialize = function(sizes = list(), inits = list(), data = list(), ..., .initialize = FALSE) {
      # It is not very easy to set debug onto the initialize function, so
      # here is a magic flag.
      if (isTRUE(.GlobalEnv$.debugModelInit)) browser()
      super$initialize(...)

      CppObj_provided <- "CppObj" %in% ...names()
      # To do, replace this hack with a method get_self().
      self$thisModel <- self # A hack needed because we use `self` as method argument name below.

      if (isCompiled()) {
        # self$setup_decl_mgmt_from_names(declFunNames)
        # setting up the canonically indexed vector of node functions
        # now happens in the C++ constructor.
      } else {
        # This assumes there is a derived class.
        declFunNameToIndex <- self$declFunNameToIndex_
        declFunNames <- names(declFunNameToIndex)
        self$declFunList <- list()
        length(self$declFunList) <- length(declFunNames)
        names(self$declFunList) <- declFunNames
        for (declFunName in declFunNames) {
          self[[declFunName]] <- eval(as.name(self$CpublicDeclFuns[[declFunName]]))$new()
          self[[declFunName]]$setModel(self)
          self$declFunList[[declFunNameToIndex[[declFunName]]]] <- self[[declFunName]]
        }
      }

      # TODO: create a merge_and_set function that handles all three of the following.
      if (isTRUE(.initialize)) {
        # This assumes there is a derived object with defaultSizes, defaultInits, and defaultData.

        # TODO: do we want to handle data differently?
        # TODO: need to work through not setting as 'data' if values are NA;
        #   check back against how dataRules work in nimbleModel work.
        # # this and the next line used inits. was that a typo? I think so.
        allData <- self$defaultData
        if (!missing(data)) {
          for (nm in names(data)) {
            allData[[nm]] <- data[[nm]]
          }
        }

        if (!CppObj_provided) {
          self$reset(sizes = sizes, inits = inits, allData = allData)
        }

        dataVarIndices <- names(modelDef$constants) %in% modelDef$varNames & !names(modelDef$constants) %in% names(allData) # don't overwrite anything in 'allData'
        # TODO: revise messaging below using new nimbleModel messaging system.
        if (sum(names(modelDef$constants) %in% names(allData))) {
          messageIfVerbose("  [Note] Found the same variable(s) in both 'data' and 'constants'; using variable(s) from 'data'.\n")
        }
        if (sum(dataVarIndices)) {
          allData <- c(allData, modelDef$constants[dataVarIndices])
          messageIfVerbose("  [Note] Adding '", paste(names(modelDef$constants)[dataVarIndices], collapse = ", "), "' as data for building model.")
        }
        # To-do: possibly build these elsewhere, or make them lazy build-on-demand.
        makeDataRules(allData)
        makePredictiveRules()
      }
    },
    reset = function(sizes = list(), inits = list(), data = list(), allData = NULL) {
      allSizes <- self$defaultSizes
      if (!missing(sizes)) {
        for (nm in names(sizes)) {
          allSizes[[nm]] <- sizes[[nm]]
        }
      }
      # Every variable, including scalars (with empty sizes), is passed to
      # resize_from_list, which also sets all values to NA before inits and data are set.
      allSizes <- lapply(allSizes, \(s) if (is.null(s)) integer() else s)
      if (length(allSizes)) resize_from_list(allSizes)

      allInits <- self$defaultInits
      if (!missing(inits)) {
        for (nm in names(inits)) {
          allInits[[nm]] <- inits[[nm]]
        }
      }
      if (length(allInits)) set_from_list(allInits)

      if (missing(inits)) {
        allInits <- self$defaultInits
      } else if (length(inits)) set_from_list(inits)

      if (is.null(allData)) {
        allData <- self$defaultData
        if (!missing(data)) { # this and the next line used inits. was that a typo? I think so.
          for (nm in names(data)) {
            allData[[nm]] <- data[[nm]]
          }
        }
      }
      if (length(allData)) set_from_list(allData)
    },
    makeDataRules = function(data) {
      nms <- names(data)
      dataRules <- lapply(seq_along(nms), function(i) {
        varRulesClass$new(newDataRules(data[[i]], nms[i]), varName = nms[i])
      })
      self$dataRules <- dataRules[!sapply(dataRules, function(oneVarRules) is.null(oneVarRules$rules))]
      names(self$dataRules) <- sapply(self$dataRules, `[[`, "varName")
      nondataRules <- lapply(seq_along(nms), function(i) {
        varRulesClass$new(newDataRules(data[[i]], nms[i], nondata = TRUE), varName = nms[i])
      })
      self$nondataRules <- nondataRules[!sapply(nondataRules, function(oneVarRules) is.null(oneVarRules$rules))]
      names(self$nondataRules) <- sapply(self$nondataRules, `[[`, "varName")
    },

    # Start from ranges based on dataRules and walk upwards,
    # excluding any parents of such ranges.
    # For now, this doesn't use any notion of "touched", so there is duplicative
    # walking up the tree for nodes with multiple data descendants, but given
    # graph processing is declaration-based, this doesn't seem like an efficiency
    # concern, particularly since `candidateRules` will progressively shrink.
    makePredictiveRules = function() {
      # predictive rules
      candidateRules <- unlist(lapply(modelDef$calcRules, function(oneVarRules) {
        stoch <- sapply(oneVarRules$rules, function(rule) rule$declRule$decl$stoch)
        return(oneVarRules$rules[stoch])
      })) # `unlist` removes length-0 entries.
      candidateRules <- newVarRules(candidateRules)

      dataRanges <- unlist(lapply(dataRules, function(oneVarDataRules) {
        lapply(oneVarDataRules$rules, function(dataRule) {
          dataRule$rule$apply(dataRule$varName)
        })
      }))
      self$predictiveRules <- excludeFromPredictiveRules(self, dataRanges, candidateRules)

      # nonpredictive rules
      candidateRules <- unlist(lapply(modelDef$calcRules, function(oneVarRules) {
        return(oneVarRules$rules)
      }))
      candidateRules <- newVarRules(candidateRules)

      for (oneVarPredictiveRules in predictiveRules) {
        for (predictiveRule in oneVarPredictiveRules$rules) {
          predictiveRange <- predictiveRule$fullRange
          varName <- predictiveRule$varName
          tmp <- unlist(lapply(candidateRules[[varName]]$rules, exclude, predictiveRange))
          tmp <- tmp[!sapply(tmp, is.null)]
          if (length(tmp)) {
            candidateRules[[varName]] <- varRulesClass$new(tmp, varName)
          } else {
            candidateRules[[varName]] <- NULL
          }
        }
      }

      self$nonpredictiveRules <- candidateRules
    },
    getVarNames = function(includeLogProb = FALSE, nodeRanges) {
      if (missing(nodeRanges)) {
        if (includeLogProb) {
          return(modelDef$varNames)
        } else {
          return(names(modelDef$varInfo))
        }
      } else {
        if (!is.list(nodeRanges)) {
          nodeRanges <- list(nodeRanges)
        }
        return(unique(sapply(nodeRanges, `[[`, "varName")))
      }
    },

    # TODO: these various methods were in nimble::modelBaseClass but they don't
    # need to be part of model class since the declaration info is embedded in the input nodeRanges arg.
    # Think more about this.
    getDistribution = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("getDistribution: argument must be a `nodeRange` or list of `nodeRange`s")
      }
      RHSonly <- sapply(nodeRanges, function(x) is.null(x$decl))
      result <- rep(NA, length(RHSonly))
      result[!RHSonly] <- sapply(nodeRanges[!RHSonly], function(x) x$decl$distributionName)
      return(result)
    },
    getDimension = function(nodeRange, params = NULL, valueOnly = is.null(params) &&
                              !includeParams, includeParams = !is.null(params)) {
      if (!inherits(nodeRange, "nodeRangeClass")) {
        stop("getDimension: argument must be a `nodeRange`")
      }
      if (is.null(nodeRange$decl)) {
        return(NA)
      } # RHSonly
      return(nimbleModel:::getDimension(nodeRange$decl$distributionName, params, valueOnly, includeParams))
    },
    isStoch = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("isStoch: argument must be a `nodeRange` or list of `nodeRange`s")
      }
      RHSonly <- sapply(nodeRanges, function(x) is.null(x$decl))
      result <- rep(FALSE, length(RHSonly))
      result[!RHSonly] <- sapply(nodeRanges[!RHSonly], function(x) x$decl$stoch)
      return(result)
    },
    isDeterm = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("isDeterm: argument must be a `nodeRange` or list of `nodeRange`s")
      }
      RHSonly <- sapply(nodeRanges, function(x) is.null(x$decl))
      result <- rep(FALSE, length(RHSonly))
      result[!RHSonly] <- sapply(nodeRanges[!RHSonly], function(x) !x$decl$stoch)
      return(result)
    },
    isDiscrete = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("isDiscrete: argument must be a `nodeRange` or list of `nodeRange`s")
      }
      RHSonly <- sapply(nodeRanges, function(x) is.null(x$decl))
      result <- rep(NA, length(RHSonly))
      result[!RHSonly] <- sapply(nodeRanges[!RHSonly], function(x) nimbleModel:::isDiscrete(x$decl$distributionName))
      return(result)
    },
    isMultivariate = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("isMultivariate: argument must be a `nodeRange` or list of `nodeRange`s")
      }
      stoch <- isStoch(nodeRanges)
      result <- rep(NA, length(nodeRanges))
      result[stoch] <- sapply(nodeRanges[stoch], function(x) getValueDim(getDistributionInfo(x$decl$distributionName)) > 0)
      return(result)
    },
    isBinary = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("isBinary: argument must be a `nodeRange` or list of `nodeRange`s")
      }

      result <- rep(NA, length(nodeRanges))
      stoch <- isStoch(nodeRanges)
      dists <- getDistribution(nodeRanges[stoch])
      binary <- rep(FALSE, length(dists))
      binary[dists == "dbern"] <- TRUE
      binomInds <- which(dists == "dbin")
      if (length(binomInds)) {
        tmp <- sapply(binomInds, function(ind) getParamExpr(nodeRanges[stoch][[ind]], "size") == 1)
        binary[binomInds[tmp]] <- TRUE
      }
      result[stoch] <- binary
      return(result)
    },
    isTruncated = function(nodeRanges) {
      if (!is.list(nodeRanges)) {
        nodeRanges <- list(nodeRanges)
      }
      if (!all(sapply(nodeRanges, inherits, "nodeRangeClass"))) {
        stop("isTruncated: argument must be a `nodeRange` or list of `nodeRange`s")
      }
      RHSonly <- sapply(nodeRanges, function(x) is.null(x$decl))
      result <- rep(NA, length(RHSonly))
      result[!RHSonly] <- sapply(nodeRanges[!RHSonly], function(x) x$decl$truncated)
      return(result)
    },
    isData = function(nodeRanges, reduceToScalar = FALSE) {
      # Returns list or vector of boolean indicators of being data, at the node level.
      # Handles either character string input, as in nimble, or list of node/varRanges.
      # As with nimble, if any element of a multivariate node is data, then the whole node is flagged as data.
      returnList <- FALSE
      if (inherits(nodeRanges, "varRangeClass")) {
        nodeRanges <- list(nodeRanges)
      }
      if (is.list(nodeRanges)) {
        returnList <- TRUE
        nodeRanges <- flatten(lapply(nodeRanges, \(x)
        if (inherits(x, "varRangeClass")) getNodes(x, includeRHSonly = TRUE) else x))
      }
      if (is.character(nodeRanges)) {
        nodeRanges <- getNodes(nodeRanges, includeRHSonly = TRUE, nodesAsChars = FALSE)
      }
      if (!(is.list(nodeRanges) && all(sapply(nodeRanges, inherits, "nodeRangeClass")))) {
        stop("isData: argument must be a character vector, a `nodeRange` or `varRange` or list of `nodeRange`s")
      }

      allElements <- lapply(nodeRanges, \(v) v$toNodeChars())

      dataElements <- lapply(allElements, \(listItem)
      unlist(lapply(listItem, \(x) {
        if (getVarName(x) %in% names(dataRules)) {
          unlist(lapply(
            dataRules[[getVarName(x)]]$apply(x),
            \(v) if (is.null(v)) v else x
          )) # Use `x` not `v` as any data elements mean whole node is data by old nimble handling.
        } else {
          NULL
        }
      })))

      isData <- lapply(seq_along(allElements), \(i) {
        result <- rep(FALSE, length(allElements[[i]]))
        names(result) <- allElements[[i]]
        result[allElements[[i]] %in% dataElements[[i]]] <- TRUE
        if (returnList && reduceToScalar) {
          numData <- sum(result)
          if (numData == length(result)) result <- TRUE
          if (numData == 0) result <- FALSE
        }
        return(result)
      })
      if (length(isData) == 1) {
        isData <- isData[[1]]
      }

      if (!returnList) {
        isData <- unlist(isData)
        if (reduceToScalar) {
          numData <- sum(isData)
          if (numData == length(isData)) isData <- TRUE
          if (numData == 0) isData <- FALSE
        }
      }
      return(isData)
    },

    # Returns the expr corresponding to 'param' in the distribution of `nodeRange`.
    getParamExpr = function(nodeRange, param) {
      if (!inherits(nodeRange, "nodeRangeClass")) {
        stop("getParamExpr: argument `nodeRange` must be a `nodeRange` object")
      }
      decl <- nodeRange$decl
      if (!decl$stoch) stop("getParamExpr: `nodeRange` must be stochastic")
      if (param %in% names(decl$valueExpr)) {
        expr <- decl$valueExpr[[param]]
      } else if (param %in% names(decl$altParamExprs)) {
        expr <- decl$altParamExprs[[param]]
      } else {
        stop("getParamExpr: `", param, "` is not present in the parameterization")
      }
      if (length(expr) > 1) {
        # Substitute looping index values into the expression.
        indexVarRange <- decl$declRule$loopIndexingRule$apply(nodeRange)
        indexValues <- indexVarRange$indexRangeExprs
        names(indexValues) <- decl$context$indexVarNames
        expr <- eval(substitute(substitute(EXPR, indexValues), list(EXPR = expr)))
        return(evalNumeric(expr))
      } else {
        return(expr)
      }
    },

    # Returns the entire RHS valueExpr for `nodeRange`.
    getValueExpr = function(nodeRange) {
      if (!inherits(nodeRange, "nodeRangeClass")) {
        stop("getValueExpr: argument must be a `nodeRange`")
      }
      decl <- nodeRange$decl
      expr <- decl$valueExpr
      if (length(expr) > 1) {
        # First get canonical parameterization for stoch cases.
        if (decl$stoch) {
          expr <- expr[!names(expr) %in% c("lower_", "upper_") &
            !grepl("^\\.", names(expr))]
        }
        # Substitute loop index values into the expression.
        indexVarRange <- decl$declRule$loopIndexingRule$apply(nodeRange)
        indexValues <- indexVarRange$indexRangeExprs
        names(indexValues) <- decl$context$indexVarNames
        expr <- eval(substitute(substitute(EXPR, indexValues), list(EXPR = expr)))
        return(evalNumeric(expr))
      } else {
        return(expr)
      }
    },
    # `self` arg masks the reference to the object.
    # TODO: perhaps we should rename the arg `includeSelf`, but that is not back compatible.
    getDependencies = function(nodes, omit = NULL, self = TRUE,
                               determOnly = FALSE, stochOnly = FALSE,
                               includeData = TRUE, dataOnly = FALSE,
                               includePredictive = getNimbleModelOption("getDependenciesIncludesPredictiveNodes"),
                               predictiveOnly = FALSE,
                               includeRHSonly = FALSE, RHSonlyOnly = FALSE,
                               downstream = FALSE, immediateOnly = FALSE,
                               nodesAsChars = getNimbleModelOption("nodesAsChars"),
                               returnScalarComponents = FALSE, .sort = FALSE) {
      nimbleModel::getDependencies(
        thisModel, nodes, omit, self,
        determOnly, stochOnly, includeData, dataOnly,
        includePredictive, predictiveOnly,
        includeRHSonly, RHSonlyOnly,
        downstream, immediateOnly,
        nodesAsChars, returnScalarComponents, .sort
      )
    },
    getParents = function(nodes, omit = NULL, self = FALSE,
                          determOnly = FALSE, stochOnly = FALSE,
                          includeData = TRUE, dataOnly = FALSE,
                          includeRHSonly = FALSE, RHSonlyOnly = FALSE,
                          upstream = FALSE, immediateOnly = FALSE,
                          nodesAsChars = getNimbleModelOption("nodesAsChars"),
                          returnScalarComponents = FALSE, .sort = FALSE) {
      nimbleModel::getParents(
        thisModel, nodes, omit, self,
        determOnly, stochOnly, includeData, dataOnly,
        includeRHSonly, RHSonlyOnly,
        upstream, immediateOnly,
        nodesAsChars, returnScalarComponents, .sort
      )
    },
    getNodes = function(nodes, determOnly = FALSE, stochOnly = FALSE,
                        includeData = TRUE, dataOnly = FALSE,
                        includeRHSonly = FALSE, RHSonlyOnly = FALSE,
                        topOnly = FALSE, latentOnly = FALSE, endOnly = FALSE,
                        includePredictive = TRUE, predictiveOnly = FALSE,
                        nodesAsChars = getNimbleModelOption("nodesAsChars"),
                        returnScalarComponents = FALSE,
                        .sort = FALSE) {
      if (!missing(nodes)) {
        nimbleModel::getNodes(
          self, nodes, determOnly, stochOnly, includeData, dataOnly,
          includeRHSonly, RHSonlyOnly,
          topOnly, latentOnly, endOnly,
          includePredictive, predictiveOnly,
          nodesAsChars, returnScalarComponents, .sort
        )
      } else {
        nimbleModel::getNodes(
          self,
          determOnly = determOnly, stochOnly = stochOnly,
          includeData = includeData, dataOnly = dataOnly,
          includeRHSonly = includeRHSonly, RHSonlyOnly = RHSonlyOnly,
          topOnly = topOnly, latentOnly = latentOnly, endOnly = endOnly,
          includePredictive = includePredictive, predictiveOnly = predictiveOnly,
          nodesAsChars = nodesAsChars, returnScalarComponents = returnScalarComponents,
          .sort = .sort
        )
      }
    },
    getNodeNames = function(determOnly = FALSE, stochOnly = FALSE,
                            includeData = TRUE, dataOnly = FALSE,
                            includeRHSonly = FALSE, RHSonlyOnly = FALSE,
                            topOnly = FALSE, latentOnly = FALSE, endOnly = FALSE,
                            includePredictive = TRUE, predictiveOnly = FALSE,
                            returnType = "names",
                            returnScalarComponents = FALSE) {
      nimbleModel::getNodeNames(
        self, determOnly, stochOnly, includeData, dataOnly,
        includeRHSonly, RHSonlyOnly, topOnly, latentOnly, endOnly,
        includePredictive, predictiveOnly, returnType, returnScalarComponents
      )
    },
    expandNodeNames = function(nodes, returnScalarComponents = FALSE,
                               returnType = "names", sort = FALSE, unique = TRUE) {
      nimbleModel::expandNodeNames(self, nodes, returnScalarComponents, "names", sort, unique)
    },
    topologicallySortNodes = function(nodes) {
      nimbleModel::expandNodeNames(self, nodes, sort = TRUE, unique = TRUE)
    },
    getConditionallyIndependentSets = function(nodes, givenNodes, omit = NULL,
                                               explore = c("both", "down", "up"),
                                               unknownAsGiven = TRUE, returnScalarComponents = FALSE,
                                               endAsGiven = FALSE,
                                               nodesAsChars = getNimbleModelOption("nodesAsChars")) {
      nimbleModel::getConditionallyIndependentSets(
        self, nodes, givenNodes, omit, explore, unknownAsGiven,
        returnScalarComponents, endAsGiven, nodesAsChars
      )
    },
    setupMargNodes = function(paramNodes, randomEffectsNodes, calcNodes,
                              calcNodesOther,
                              split = TRUE,
                              check = TRUE,
                              allowDiscreteLatent = FALSE) {
      nimbleModel::setupMargNodes(self, paramNodes, randomEffectsNodes, calcNodes,
        calcNodesOther,
        split = TRUE, check = TRUE, allowDiscreteLatent = FALSE
      )
    },
    calc_op = function(instr, fn, fn_cpp) {
      # No nodes means the whole model.
      instrList <- if (missing(instr)) makeAllNodesInstrList(self) else makeInstrList(self, instr)
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        return(self[[fn_cpp]](instrList))
      }
      instrs <- instrList$instr_nList
      logProb <- 0
      for (i in 1:length(instrs)) {
        logProb <- logProb + declFunList[[instrs[[i]]$declID]][[fn]](instrs[[i]])
      }
      return(logProb)
    },
    calculate = function(instrList) {
      logProb <- calc_op(instrList, "calculate", "calculate_impl")
      return(logProb)
    },
    calculateDiff = function(instrList) {
      logProb <- calc_op(instrList, "calculateDiff", "calculateDiff_impl")
      return(logProb)
    },
    getLogProb = function(instrList) {
      logProb <- calc_op(instrList, "getLogProb", "getLogProb_impl")
      return(logProb)
    },
    simulate = function(instrList, includeData = FALSE) {
      # No nodes means the whole model.
      instrList <- if (missing(instrList)) {
        makeAllNodesInstrList(self, includeData)
      } else {
        makeInstrList(self, instrList, includeData = includeData)
      }
      if (is.null(instrList)) {
        return(invisible(NULL))
      }
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        self$simulate_impl(instrList)
      } else {
        instrs <- instrList$instr_nList
        for (i in 1:length(instrs)) {
          declFunList[[instrs[[i]]$declID]]$simulate(instrs[[i]])
        }
      }
      return(invisible(NULL))
    },
    # `one_instr` is a single instr_nClass (if an instList is provided, the first one is used).
    # Within it, one node will be used (see declFunBase_nClass$first_idx).
    # `param` is an integer paramID or a character param name.
    getParamID = function(instr, param) {
      instrList <- makeInstrList(self, instr)
      first_instr <- instrList$instr_nList[[1]]
      if (is.numeric(param)) {
        paramID <- param
      } else if (is.character(param)) {
        if (isCompiled()) {
          one_instr <- if (nCompiler:::isCompiled(first_instr)) first_instr else makeCompiledInstr(first_instr)
          paramID <- self$getParamID_impl(one_instr, param)
        } else {
          paramID <- declFunList[[first_instr$declID]]$getParamID(param)
        }
      } else {
        stop("getParamID: argument `param` must be a character param name or (redundantly) a numeric paramID.")
      }
      return(paramID)
    },
    getParam = function(instr, paramID) {
      input_paramID <- paramID # an integer paramID or a character param name
      instrList <- makeInstrList(self, instr)
      first_instr <- instrList$instr_nList[[1]]
      if (isCompiled()) {
        one_instr <- if (nCompiler:::isCompiled(first_instr)) first_instr else makeCompiledInstr(first_instr)
      }
      if (is.numeric(input_paramID)) {
        paramID <- input_paramID
      } else if (is.character(input_paramID)) {
        paramID <- self$getParamID(instrList, input_paramID)
        # getParamID(
        #  self$modelDef$declInfo[[one_instr$declID]]$distributionName,
        #  param
        # )
        # FIXME: Upon switching from the general function getParamID to the constructed method,
        #  I am not sure that we return NA as a failure value.
        if (is.na(paramID)) stop("getParam: argument `paramID` is not a valid parameter name for this node.")
      } else {
        stop("getParam: argument `paramID` must be an integer paramID or a character param name.")
      }
      if (isCompiled()) {
        return(self$getParam_impl(one_instr, paramID))
      }
      declFunList[[first_instr$declID]]$getParam(first_instr, paramID)
    },
    getBound = function(instr, boundID) {
      instrList <- makeInstrList(self, instr)
      first_instr <- instrList$instr_nList[[1]]
      boundID <- bound_to_boundID(boundID, "getBound")
      if (isCompiled()) {
        one_instr <- if (nCompiler:::isCompiled(first_instr)) first_instr else makeCompiledInstr(first_instr)
        return(self$getBound_impl(one_instr, boundID))
      }
      declFunList[[first_instr$declID]]$getBound(first_instr, boundID)
    },
    # One node of an instruction list, with no loop: `step` (1-based) numbers the nodes of the whole list
    # in calculation order, i.e. this is `nodes[step]`. `instr` is anything `makeInstrList` accepts.
    calc_indexed_op = function(instr, step, fn, fn_cpp, includeData = TRUE) {
      instrList <- makeInstrList(self, instr, includeData = includeData)
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        return(self[[fn_cpp]](instrList, step))
      }
      loc <- instrList_find_singleton(instrList, step)
      instr_j <- instrList$instr_nList[[loc$j]]
      declFunList[[instr_j$declID]][[fn]](instr_j, loc$k)
    },
    calculate_indexed = function(instrList, i) {
      calc_indexed_op(instrList, i, "calculate_singleton", "calculate_indexed_impl")
    },
    calculateDiff_indexed = function(instrList, i) {
      calc_indexed_op(instrList, i, "calculateDiff_singleton", "calculateDiff_indexed_impl")
    },
    getLogProb_indexed = function(instrList, i) {
      calc_indexed_op(instrList, i, "getLogProb_singleton", "getLogProb_indexed_impl")
    },
    # As with `simulate`, data nodes are omitted (and so not numbered) unless `includeData = TRUE`.
    simulate_indexed = function(instrList, i, includeData = FALSE) {
      calc_indexed_op(instrList, i, "simulate_singleton", "simulate_indexed_impl", includeData = includeData)
      return(invisible(NULL))
    },
    getParam_indexed = function(instrList, i, paramID) {
      input_paramID <- paramID # an integer paramID or a character param name
      instrList <- makeInstrList(self, instrList)
      loc <- instrList_find_singleton(instrList, i)
      instr_j <- instrList$instr_nList[[loc$j]]
      if (is.numeric(input_paramID)) {
        paramID <- input_paramID
      } else if (is.character(input_paramID)) {
        paramID <- self$getParamID(instr_j, input_paramID)
        if (is.na(paramID)) stop("getParam_indexed: argument `paramID` is not a valid parameter name for this node.")
      } else {
        stop("getParam_indexed: argument `paramID` must be an integer paramID or a character param name.")
      }
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        return(self$getParam_indexed_impl(instrList, i, paramID))
      }
      declFunList[[instr_j$declID]]$getParam_singleton(instr_j, loc$k, paramID)
    },
    getBound_indexed = function(instrList, i, boundID) {
      boundID <- bound_to_boundID(boundID, "getBound_indexed")
      instrList <- makeInstrList(self, instrList)
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        return(self$getBound_indexed_impl(instrList, i, boundID))
      }
      loc <- instrList_find_singleton(instrList, i)
      instr_j <- instrList$instr_nList[[loc$j]]
      declFunList[[instr_j$declID]]$getBound_singleton(instr_j, loc$k, boundID)
    },
    # The flattened values of node i from an instrList.
    # This is used by values(model, nodes[i], mode = "node").
    getValues_indexed = function(instrList, i) {
      check_values_node_input(self, instrList)
      calc_indexed_op(instrList, i, "getValues_singleton", "getValues_indexed_impl")
    },
    setValues_indexed = function(instrList, i, value) {
      check_values_node_input(self, instrList)
      instrList <- makeInstrList(self, instrList)
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        self$setValues_indexed_impl(instrList, i, as.numeric(value))
        return(invisible(NULL))
      }
      loc <- instrList_find_singleton(instrList, i)
      instr_j <- instrList$instr_nList[[loc$j]]
      declFunList[[instr_j$declID]]$setValues_singleton(instr_j, loc$k, as.numeric(value))
      invisible(NULL)
    },
    # The flattened values of all the nodes of an instrList, in its (sorted) order.
    # This is used by values(model, nodes, mode = "node").
    getValues_nodes = function(instrList) {
      check_values_node_input(self, instrList)
      instrList <- makeInstrList(self, instrList)
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        return(self$getValues_nodes_impl(instrList))
      }
      unlist(lapply(instrList$instr_nList, \(instr) declFunList[[instr$declID]]$getValues_instr(instr)), use.names = FALSE)
    },
    setValues_nodes = function(instrList, value) {
      check_values_node_input(self, instrList)
      instrList <- makeInstrList(self, instrList)
      value <- as.numeric(value)
      if (isCompiled()) {
        if (inherits(instrList, "RinstrList") || !nCompiler:::isCompiled(instrList)) {
          instrList <- makeCompiledInstrList(instrList)
        }
        self$setValues_nodes_impl(instrList, value)
        return(invisible(NULL))
      }
      instrs <- instrList$instr_nList
      total <- sum(vapply(instrs, \(instr) declFunList[[instr$declID]]$valuesLength(instr), numeric(1)))
      if (length(value) != total) {
        stop("setValues: value has length ", length(value), " but the nodes have ", total, " values.")
      }
      offset <- 0
      for (instr in instrs) offset <- declFunList[[instr$declID]]$setValues_instr(instr, value, offset)
      invisible(NULL)
    }
  ),
  Cpublic = list(
    ping = nFunction(
      name = "ping",
      function() {
        return(TRUE)
        returnType(logical())
      },
      compileInfo = list(virtual = TRUE)
    ),
    makeCompiledInstrList = nFunction(
      name = "makeCompiledInstrList",
      function(input = "SEXP") {
        ans <- instrList_nClass$new()
        cppLiteral("ans->set_all_values(input);")
        return(ans)
      },
      returnType = "instrList_nClass"
    ),
    # Like `makeCompiledInstrList` but for a single instr_nClass (used by
    # `getParam`, which takes one node rather than a list of them).
    makeCompiledInstr = nFunction(
      name = "makeCompiledInstr",
      function(input = "SEXP") {
        ans <- instr_nClass$new()
        cppLiteral("ans->set_all_values(input);")
        return(ans)
      },
      returnType = "instr_nClass"
    ),
    calculate_impl = nFunction(
      name = "calculate_impl",
      function(instrList) {
        cat("Uncompiled `calculate_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass") {
          # NOTE: instrList input will be ordered.
          cppLiteral('Rprintf("modelBase_nClass calculate_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    calculateDiff_impl = nFunction(
      name = "calculateDiff_impl",
      function(instrList) {
        cat("Uncompiled `calculateDiff_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass") {
          # NOTE: instrList input will be ordered.
          cppLiteral('Rprintf("modelBase_nClass calculateDiff_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    getLogProb_impl = nFunction(
      name = "getLogProb_impl",
      function(instrList) {
        cat("Uncompiled `getLogProb_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass") {
          # NOTE: instrList input will be ordered.
          cppLiteral('Rprintf("modelBase_nClass getLogProb_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    simulate_impl = nFunction(
      name = "simulate_impl",
      function(instrList) {
        cat("Uncompiled `simulate_impl` should never be called.\n")
        return(invisible(NULL))
      },
      returnType = "void",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass") {
          # NOTE: instrList input will be ordered.
          cppLiteral('Rprintf("modelBase_nClass simulate_impl (should not see this)\\n");')
        },
        virtual = TRUE
      )
    ),
    getParamID_impl = nFunction(
      name = "getParamID_impl",
      function(node, param) {
        cat("Uncompiled `getParamID_impl` should never be called.\n")
        return(NULL)
      },
      # We must return a general object because it may have different nDim
      returnType = "integer()",
      compileInfo = list(
        C_fun = function(node = "instr_nClass", param = "string()") {
          cppLiteral('Rprintf("modelBase_nClass getParamID_impl (should not see this)\\n"); return 0;')
        },
        virtual = TRUE
      )
    ),
    getParam_impl = nFunction(
      name = "getParam_impl",
      function(node, paramID) {
        cat("Uncompiled `getParam_impl` should never be called.\n")
        return(NULL)
      },
      # We must return a general object because it may have different nDim
      returnType = "ETaccessor()",
      compileInfo = list(
        C_fun = function(node = "instr_nClass", paramID = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass getParam_impl (should not see this)\\n"); return nullptr;')
        },
        virtual = TRUE
      )
    ),
    getBound_impl = nFunction(
      name = "getBound_impl",
      function(node, boundID) {
        cat("Uncompiled `getBound_impl` should never be called.\n")
        return(0)
      },
      # We must return a general object because it may have different nDim
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(node = "instr_nClass", boundID = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass getBound_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    # One node (list step) of an instruction list; see `calc_indexed_op`.
    calculate_indexed_impl = nFunction(
      name = "calculate_indexed_impl",
      function(instrList, step) {
        cat("Uncompiled `calculate_indexed_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass calculate_indexed_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    calculateDiff_indexed_impl = nFunction(
      name = "calculateDiff_indexed_impl",
      function(instrList, step) {
        cat("Uncompiled `calculateDiff_indexed_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass calculateDiff_indexed_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    getLogProb_indexed_impl = nFunction(
      name = "getLogProb_indexed_impl",
      function(instrList, step) {
        cat("Uncompiled `getLogProb_indexed_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass getLogProb_indexed_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    simulate_indexed_impl = nFunction(
      name = "simulate_indexed_impl",
      function(instrList, step) {
        cat("Uncompiled `simulate_indexed_impl` should never be called.\n")
        return(invisible(NULL))
      },
      returnType = "void",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass simulate_indexed_impl (should not see this)\\n");')
        },
        virtual = TRUE
      )
    ),
    getParam_indexed_impl = nFunction(
      name = "getParam_indexed_impl",
      function(instrList, step, paramID) {
        cat("Uncompiled `getParam_indexed_impl` should never be called.\n")
        return(NULL)
      },
      # We must return a general object because it may have different nDim
      returnType = "ETaccessor()",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar", paramID = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass getParam_indexed_impl (should not see this)\\n"); return nullptr;')
        },
        virtual = TRUE
      )
    ),
    getBound_indexed_impl = nFunction(
      name = "getBound_indexed_impl",
      function(instrList, step, boundID) {
        cat("Uncompiled `getBound_indexed_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericScalar",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar", boundID = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass getBound_indexed_impl (should not see this)\\n");')
          return(0)
        },
        virtual = TRUE
      )
    ),
    getValues_indexed_impl = nFunction(
      name = "getValues_indexed_impl",
      function(instrList, step) {
        cat("Uncompiled `getValues_indexed_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericVector",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar") {
          cppLiteral('Rprintf("modelBase_nClass getValues_indexed_impl (should not see this)\\n");')
          return(nNumeric(length = 0))
        },
        virtual = TRUE
      )
    ),
    setValues_indexed_impl = nFunction(
      name = "setValues_indexed_impl",
      function(instrList, step, value) {
        cat("Uncompiled `setValues_indexed_impl` should never be called.\n")
      },
      returnType = "void",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", step = "integerScalar", value = "numericVector") {
          cppLiteral('Rprintf("modelBase_nClass setValues_indexed_impl (should not see this)\\n");')
        },
        virtual = TRUE
      )
    ),
    getValues_nodes_impl = nFunction(
      name = "getValues_nodes_impl",
      function(instrList) {
        cat("Uncompiled `getValues_nodes_impl` should never be called.\n")
        return(0)
      },
      returnType = "numericVector",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass") {
          cppLiteral('Rprintf("modelBase_nClass getValues_nodes_impl (should not see this)\\n");')
          return(nNumeric(length = 0))
        },
        virtual = TRUE
      )
    ),
    setValues_nodes_impl = nFunction(
      name = "setValues_nodes_impl",
      function(instrList, value) {
        cat("Uncompiled `setValues_nodes_impl` should never be called.\n")
      },
      returnType = "void",
      compileInfo = list(
        C_fun = function(instrList = "instrList_nClass", value = "numericVector") {
          cppLiteral('Rprintf("modelBase_nClass setValues_nodes_impl (should not see this)\\n");')
        },
        virtual = TRUE
      )
    )
  ),
  # See comment above about needing to ensure a virtual destructor
  predefined = quote(system.file(file.path("include", "nimbleModel", "predef"), package = "nimbleModel") |> file.path("modelBase_nC")),
  compileInfo = list(
    # Each of these model methods, called from compiled code as model$method(...), becomes the
    # corresponding *_impl method (see update_model_calc_methods_LAT).
    opDefs = sapply(
      c(
        "calculate", "calculate_indexed", "calculateDiff", "calculateDiff_indexed",
        "simulate", "simulate_indexed", "getLogProb", "getLogProb_indexed",
        "getBound", "getBound_indexed", "getParam", "getParam_indexed", "getParamID",
        "getValues_indexed", "setValues_indexed", "getValues_nodes", "setValues_nodes"
      ),
      function(method) {
        matchDef <- if (method %in% c("calculate", "calculateDiff", "simulate", "getLogProb")) {
          function(instrList) {}
        } else if (method %in% c("calculate_indexed", "calculateDiff_indexed", "simulate_indexed", "getLogProb_indexed")) {
          function(instrList, i) {}
        } else if (method == "getParam") {
          function(instr, paramID) {}
        } else if (method == "getBound") {
          function(instr, boundID) {}
        } else if (method == "getParam_indexed") {
          function(instrList, i, paramID) {}
        } else if (method == "getBound_indexed") {
          function(instrList, i, boundID) {}
        } else if (method == "getParamID") {
          function(instr, param) {}
        } else if (method == "getValues_indexed") {
          function(instrList, i) {}
        } else if (method == "setValues_indexed") {
          function(instrList, i, value) {}
        } else if (method == "getValues_nodes") {
          function(instrList) {}
        } else if (method == "setValues_nodes") {
          function(instrList, value) {}
        }
        # matchDef belongs at the top level of an opDef (see nCompiler:::normalizeCallArgs). For model$method(...),
        # labelAbstractTypesEnv$MethodCall uses it to put the arguments in order before calling the handler.
        list(
          matchDef = matchDef,
          labelAbstractTypes = list(handler = update_model_calc_methods_LAT)
        )
      },
      simplify = FALSE
    ),
    interface = "full",
    createFromR = FALSE,
    Hincludes = c('"declFunBase_nClass_c_.h"', '"instr_nClass_c_.h"', '"instrList_nClass_c_.h"'),
    needed_units = list("declFunBase_nClass", "instr_nClass", "nList(instr_nClass)", "instrList_nClass"),
    exportName = "modelBase_nClass_new",
    packageNames = c(uncompiled = "modelBase_nClass_R", compiled = "modelBase_nClass"),
    depends = "nimbleModel",
    HpostCode = "#include <nimbleModel/predef/modelClass_/modelClass_.h>"
  )
)
