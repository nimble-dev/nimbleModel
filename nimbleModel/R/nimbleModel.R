nmKeywords <- list(copy = "nmCopy")

# It's unclear what this should return since in nimble one gets a model object
# but with nCompiler, we need a modelClass to compile and then we can create an instance.
# If we create an instance as the output here, one can't then compile that with an algorithm via `nCompile`.
# Need to think more about the workflow for nimble 2.0.
#' @export
nimbleModel <- function(code,
                        constants = list(),
                        data = list(),
                        inits = list(),
                        dimensions = list(),
                        compile = FALSE,
                        returnClass = FALSE, # Match object-based behavior of nimble::nimbleModel().
                        where = globalenv(),
                        debug = FALSE,
                        check = getNimbleOption("checkModel"),
                        calculate = TRUE,
                        name = NULL,
                        buildDerivs = getNimbleOption("buildModelDerivs"),
                        userEnv = parent.frame()) {
  # TODO: arg list taken from `nimble`. Revisit which options are needed.
  # For the moment this goes through (original) nimbleModel R6 class and then nimbleModel nClass. Clean that up once ideas are in place.
  # Presumably everything would be in Rpublic initialize for modelBaseClass, so this function will just call modelBase_nClass$new().

  if (length(constants) && sum(names(constants) == "")) {
    stop("nimbleModel: 'constants' must be a named list")
  }
  if (length(dimensions) && sum(names(dimensions) == "")) {
    stop("nimbleModel: 'dimensions' must be a named list")
  }
  if (length(inits) > 0 && is.list(inits[[1]])) {
    nMessage("Detected JAGS-style initial values, provided as a list of lists. Using the first set of initial values", level = INFO)
    inits <- inits[[1]]
  }
  if (length(inits)) {
    unnamed <- which(names(inits) == "")
    if (length(unnamed) || is.null(names(inits))) {
      nMessage("One or more unnamed elements found in inits.", level = WARN)
      if (length(unnamed)) {
        inits <- inits[-unnamed]
      } else {
        inits <- list()
      }
    }
  }

  if (length(data) && sum(names(data) == "")) {
    stop("nimbleModel: 'data' must be a named list")
  }
  if (any(!sapply(data, function(x) {
    is.numeric(x) || is.logical(x) ||
      (is.data.frame(x) && all(sapply(x, "is.numeric")))
  }))) {
    stop("nimbleModel: elements of 'data' must be numeric")
  }

  # TODO: determine if we will need these.
  origInits <- inits
  origData <- data

  modelDef <- modelDefClass$new(code,
    constants = constants,
    dimensions = dimensions, inits = inits,
    data = data, userEnv = userEnv
  )
  # TODO: we would need to modify this if constant vars are not put into varInfo.
  inits <- c(inits, constants[names(constants) %in% modelDef$varNames])

  # At this point, data will have been removed from constants.
  specificModelClass <- make_modelClass_from_nimbleModel(modelDef, data, inits, name)
  if (compile) specificModelClass <- nCompiler::nCompile(specificModelClass)
  if (returnClass) {
    return(specificModelClass)
  }
  model <- specificModelClass$new()
}

make_modelClass_from_nimbleModel <- function(modelDef, data, inits, name = NULL) {
  modelVarInfo <- get_varInfo_from_nimbleModel(modelDef)
  declInfoList <- list()
  declFunClassList <- list()
  declFunNames <- names(modelDef$declFunNameToIndex)
  for (i in seq_along(modelDef$declInfo)) {
    declInfo <- modelDef$declInfo[[i]]
    decl_methods <- make_decl_methods_from_declInfo(declInfo)
    declVars <- decl_methods |>
      lapply(\(x) all.vars(body(x))) |>
      unlist() |>
      unique() |>
      setdiff(c("idx", "paramID_", "boundID_", "LocalNewLogProb_", "LocalAns_", "model", "param_name_")) %||% character()
    # Other method locals (e.g. in getValues_into_one) are named Local*_.
    declVars <- declVars[!grepl("^Local[[:alnum:]]*_$", declVars)]
    declVarInfo <- modelVarInfo$vars[declVars]
    declID <- as.numeric(declInfo$declRule$ID) # Formerly `sourceLineNumber`, which may not be unique.
    declFun_membername <- declFunNames[i]
    declFun_classname <- paste0(declFun_membername, "_class") # name of an nClass generator
    declFun_RvarName <- paste0(declFun_membername, "_gen") # name of R var holding the nClass generator
    # Currently, we can't just make a list of these but need them as named objects in the environment,
    # which is passed into the nClass() call so that `initialize()` can use them via R's scoping.
    # Length of `idx` for this declaration. Not `context$singleContexts`, which for a lifted node
    # can include loop indices the node doesn't use (see the test "lifted node that uses only some of its loop indices" in test-nimbleModel.R).
    nIdx <- length(declInfo$declRule$loopIndexingRule$indexVarNames)
    assign(declFun_RvarName, make_declFun_nClass(declVarInfo, decl_methods, declFun_classname, declID, nIdx))
    declInfoList[[i]] <- make_decl_info_for_model_nClass(declFun_membername, declFun_RvarName, declFun_classname, declVarInfo)
  }
  # We have a canonical ordering of decls, but it does arise from a couple of places that should match.
  # so we check here.
  ordered_decl_names <- lapply(declInfoList, function(x) x$membername) |> unlist()
  if (!identical(ordered_decl_names, names(modelDef$declFunNameToIndex))) {
    stop("declaration ordering in declInfoList does not matchdeclFunNameToIndex")
  }
  modelClassInstance <- makeModel_nClass(modelVarInfo, declInfoList,
    inits = inits, data = data,
    modelDef = modelDef, classname = name %||% modelLabelCreator(),
    env = environment()
  )
}

# The two "addModelDollarSign" functions are borrowed directly from nimble.
# This should add model$ in front of any names that are not already part of a '$' expression

nm_addModelDollarSign <- function(expr, exceptionNames = character(0)) {
  if (is.numeric(expr)) {
    return(expr)
  }
  if (inherits(expr, "srcref")) {
    return(expr)
  }
  if (is.name(expr)) {
    if ((as.character(expr) %in% exceptionNames) || (as.character(expr) == "")) {
      return(expr)
    }
    proto <- quote(model$a)
    proto[[3]] <- expr
    return(proto)
  }
  if (is.call(expr)) {
    if (expr[[1]] == "$") {
      expr[2] <- lapply(expr[2], function(listElement) nm_addModelDollarSign(listElement, exceptionNames))
      return(expr)
    }
    if (expr[[1]] == "returnType") {
      return(expr)
    }
    if (length(expr) > 1) {
      expr[2:length(expr)] <- lapply(expr[-1], function(listElement) nm_addModelDollarSign(listElement, exceptionNames))
      return(expr)
    }
  }
  return(expr)
}

# Turn variables and methods into a declFun nClass
make_declFun_nClass <- function(varInfo = list(),
                                methods = list(),
                                classname,
                                declID,
                                nIdx) {
  # varInfo will be a list (names not used) of name, nDim, sizes.
  # These are the model member variables to be used by the declFxn.
  # They will be used in a constructor to set up C++ references to model variables.
  CpublicVars <- varInfo |> lapply(\(x) paste0("ref(double(", x$nDim, ", interface=FALSE))"))
  names(CpublicVars) <- varInfo |>
    lapply(\(x) x$name) |>
    unlist()


  #  varInfo_2_symbol <- \(x) nCompiler:::symbolBasic$new(
  #    type="double", nDim=x$nDim, name="", isRef=TRUE, isConst=FALSE, interface=FALSE) # In future maybe isConst=TRUE, but it might not matter much
  #  symbolList <- varInfo |> lapply(varInfo_2_symbol)
  #  names(symbolList) <- varInfo |> lapply(\(x) x$name) |> unlist()
  numVars <- length(varInfo)

  #  CpublicVars <- names(symbolList) |> lapply(\(x) eval(substitute(quote(T(symbolList$NAME)),
  #                                                    list(NAME=as.name(x)))))
  #  names(CpublicVars) <- names(symbolList)
  # This is a kluge to have a model field in the Cpublic_obj,
  # needed for uncompiled purposes, and for compiled purposes
  # we instead use references to model variables. So
  # the declared type here is arbitrary.
  initFun <- function() {}

  if (numVars > 0) {
    # ctorArgNames <- paste0(names(symbolList), '_')
    ctorArgNames <- paste0(names(CpublicVars), "_")
    # List used when generating C++ constructor code to allow direct initializers, necessary for references.
    # initializersList <- paste0(names(symbolList), '(', ctorArgNames ,')')
    initializersList <- paste0(names(CpublicVars), "(", ctorArgNames, ")")
    formals(initFun) <- structure(as.pairlist(CpublicVars), names = ctorArgNames)
  } else {
    initializersList <- character()
  }
  # nIdx lets the C++ base class compile only the runners this declaration's instructions can use.
  baseclass <- paste0("declFunClass_<", classname, ", ", nIdx, ">")

  # Rpublic method to set the model pointer/reference.
  setModel <- function(model) {
    if (!isCompiled()) {
      self$model <- model
      # private$Cpublic_obj$model <- model
    } else {
      nMessage("setModel called on compiled object; no action taken", level = WARN)
    }
  }

  #  This was a prototype
  # Actually, we are using this. Ok? // CJP
  declFun_nClass <- substitute(
    nClass(
      inherit = declFunBase_nClass,
      classname = CLASSNAME,
      Rpublic = RPUBLIC,
      Cpublic = CPUBLIC,
      compileInfo = list(
        createFromR = FALSE, # Without a default constructor (which we've disabled here), createFromR is impossible
        nClass_inherit = list(base = BASECLASS),
        interfaceExclude = "getParam_one"
      ) # Ideally this line would be obtained from a base nClass, but we insert it directly for now
    ),
    list(
      CPUBLIC = c(
        declID = declID,
        list(
          nFunction(
            initFun,
            compileInfo = list(constructor = TRUE, initializers = initializersList)
          )
        ) |> structure(names = classname),
        CpublicVars,
        list(model = "RcppList"),
        methods
      ),
      RPUBLIC = list( # model = NULL,
        setModel = setModel
      ),
      CLASSNAME = classname,
      BASECLASS = baseclass
    )
  )
  eval(declFun_nClass)
}
# test <- nCompiler:::type2symbol('CppVar(baseType = type2cpp("numericVector"), ref=TRUE, const=TRUE)')

# Make all the info needed to include a decl in a model class.
# The decl_nClass should be created first.
# Currently it needs to have a name to include in nCompile(). Later we might be able to pass the object itself
# At first drafting this is fairly trivial but could grow in complexity.

make_decl_info_for_model_nClass <- function(membername,
                                            declFunName,
                                            classname,
                                            varInfo = list()) {
  ctorArgs <- varInfo |>
    lapply(\(x) x$name) |>
    unlist()

  list(
    declFunName = declFunName,
    membername = membername,
    classname = classname,
    ctorArgs = ctorArgs
  )
}

makeModel_nClass <- function(modelVarInfo,
                             decls = list(),
                             classname,
                             inits = list(),
                             data = list(),
                             modelDef = NULL,
                             env = parent.frame()) {
  # varInfo will be a list (names not used) of name, nDim, sizes.
  CpublicModelVars <- modelVarInfo$vars |> lapply(\(x) paste0("numericArray(nDim=", x$nDim, ")"))
  names(CpublicModelVars) <- modelVarInfo$vars |>
    lapply(\(x) x$name) |>
    unlist()
  # These opDefs are in place but not actually used. They should start from custom_default
  # and nCompiler needs to support custom opDefs for calls like obj$method().
  opDefs <- list(
    base_ping = nCompiler::getOperatorDef("custom_call"),
    setup_auto_decl_mgmt = nCompiler::getOperatorDef("custom_call"),
    do_setup_decl_mgmt_from_names = nCompiler::getOperatorDef("custom_call")
  )
  opDefs$base_ping$returnType <- nCompiler::type2symbol(quote(void())) # How can this be passed into nClass?
  opDefs$base_ping$labelAbstractTypes$recurse <- FALSE
  opDefs$setup_auto_decl_mgmt$returnType <- nCompiler::type2symbol(quote(void()))
  opDefs$setup_auto_decl_mgmt$labelAbstractTypes$recurse <- FALSE
  opDefs$do_setup_decl_mgmt_from_names$returnType <- nCompiler::type2symbol(quote(void()))
  opDefs$do_setup_decl_mgmt_from_names$labelAbstractTypes$recurse <- FALSE

  if (missing(classname)) {
    classname <- modelLabelCreator()
  }
  # The C++ class name. We give it to nClass as cpp_classname so that it matches the base class below.
  cpp_classname <- unname(Rname2CppName(classname))

  CpublicMethods <- list(
    do_setup_auto_decl_mgmt = nFunction(
      name = "call_setup_auto_decl_mgmt",
      function() {},
      compileInfo = list(
        C_fun = function() {
          setup_auto_decl_mgmt()
        }
      )
    ),
    setup_decl_mgmt_from_names = nFunction(
      name = "call_setup_decl_mgmt_from_names",
      function(declNames) {},
      compileInfo = list(
        C_fun = function(declNames = "RcppCharacterVector") {
          do_setup_decl_mgmt_from_names(declNames)
        }
      )
    ),
    # print_decls = nFunction(
    #   name = "print_decls",
    #   function() {},
    #   compileInfo=list(
    #     C_fun = function() {cppLiteral('modelClass_::c_print_decls();')})
    # ),
    set_from_list = nFunction(
      name = "set_from_list",
      function(Rlist) {
        for (v in names(Rlist)) {
          if (exists(v, self, inherits = FALSE)) self[[v]] <- Rlist[[v]]
        }
      },
      compileInfo = list(
        C_fun = function(Rlist = "RcppList") {
          cppLiteral("modelClass_::set_from_list(Rlist);")
        }
      )
    ),
    resize_from_list = nFunction(
      name = "resize_from_list",
      function(Rlist) {
        for (v in names(Rlist)) {
          if (exists(v, self, inherits = FALSE)) {
            # A scalar has empty sizes and is set to NA (a double NA, as in C++).
            self[[v]] <- if (length(Rlist[[v]])) nArray(value = NA, dim = Rlist[[v]]) else NA_real_
          }
        }
      },
      compileInfo = list(
        C_fun = function(Rlist = "RcppList") {
          cppLiteral("modelClass_::resize_from_list(Rlist);")
        }
      )
    )
  )
  # decls will be a list of membername, declName, (decl) classname, ctorArgs (list)
  decl_pieces <- decls |> lapply(\(x) {
    # nClass_type <- paste0(x$declFxnName, "()")
    init_string <- paste0(
      'nCpp("', x$membername, "( new ", x$classname, "(",
      paste0(x$ctorArgs, collapse = ","), '))")'
    )
    list(
      nClass_type = x$declFunName,
      init_string = init_string
    )
  })

  declFunNameToIndex <- modelDef$declFunNameToIndex

  CpublicDeclFuns <- decl_pieces |>
    lapply(\(x) x$nClass_type) |>
    setNames(names(declFunNameToIndex))
  clashes <- intersect(names(CpublicDeclFuns), names(CpublicModelVars))
  if (length(clashes)) {
    stop(
      "Model variable name(s) ", paste(clashes, collapse = ", "),
      " clash with names generated for model declarations. Please rename those variables."
    )
  }
  # CpublicDeclFuns <- list(
  #   beta_decl = 'decl_dnorm()'
  # )
  CpublicCtor <- list(
    nFunction(
      function() {
        cppLiteral("setup_decl_mgmt();") # This will be the default but can be overridden by decls that need to do something special. We could also have a version that takes decl names as input and only sets up those.
      },
      compileInfo = list(
        constructor = TRUE,
        # initializers = c('nCpp("beta_decl(new decl_dnorm(mu, beta, 1))")'))
        initializers = decl_pieces |> lapply(\(x) x$init_string) |> unlist()
      )
    )
  ) |> structure(names = classname)

  declFunPtrsSetupLiterals <- paste0("declFunPtrs[(", as.integer(declFunNameToIndex), ")-1] = ", names(declFunNameToIndex))
  declFunPtrsResizeLiteral <- paste0("declFunPtrs.resize(", length(declFunNameToIndex), ")")
  setup_decl_mgmt_body <- as.list(c(declFunPtrsResizeLiteral, declFunPtrsSetupLiterals)) |>
    lapply(\(x) substitute(nCpp(X), list(X = x)))
  setup_decl_mgmt_fun <- function() {}
  for (i in seq_along(setup_decl_mgmt_body)) {
    body(setup_decl_mgmt_fun)[[i + 1]] <- setup_decl_mgmt_body[[i]]
  }
  Cpublic_setup_decl_mgmt <- list(setup_decl_mgmt = nFunction(name = "setup_decl_mgmt", fun = setup_decl_mgmt_fun))

  baseclass <- paste0("modelClass_<", cpp_classname, ">")
  # CpublicDeclFuns has elements like "decl_1 = quote(declFxn_1())"
  # We provide it in Cpublic to declare C++ member variables with types.
  # We also place the list itself in the class so that we can look up for uncompiled execution
  # the objects that need to be created in initialize.
  # If we someday make type declarations and initializations more automatic, we can avoid this duplication.
  generator_code <- substitute(
    nClass(
      classname = CLASSNAME,
      inherit = modelBase_nClass,
      compileInfo = list(
        opDefs = OPDEFS,
        cpp_classname = CPP_CLASSNAME,
        nClass_inherit = list(base = BASECLASS) # ,
        #                         needed_units = list("declFxnBase_nClass"), # needed for package=TRUE
        #                         Hincludes = '"declFxnBase_nClass_c_.h"' # needed for package=TRUE
      ),
      Rpublic = RPUBLIC,
      Cpublic = CPUBLIC,
      env = env
    ),
    list(
      OPDEFS = opDefs,
      # A list of individual elements
      RPUBLIC = list(
        declFunNameToIndex_ = modelDef$declFunNameToIndex,
        defaultSizes = modelVarInfo$sizes,
        defaultInits = inits,
        defaultData = data,
        modelDef = modelDef,
        CpublicDeclFuns = CpublicDeclFuns,
        initialize = function(...) {
          if (isTRUE(.GlobalEnv$.debugModelInit)) browser()
          super$initialize(..., .initialize = TRUE)
        }
      ),
      # A concatenation of lists
      CPUBLIC = c(CpublicDeclFuns, Cpublic_setup_decl_mgmt, CpublicModelVars, CpublicCtor, CpublicMethods),
      CLASSNAME = classname,
      CPP_CLASSNAME = cpp_classname,
      BASECLASS = baseclass
    )
  )
  model_generator <- eval(generator_code)
  model_generator$set("public", "NCgenerator", model_generator)
  env$model_generator <- model_generator
  model_generator
}

# Get varInfo from new nimbleModel
get_varInfo_from_nimbleModel <- function(mDef) {
  extract <- \(x) x |> lapply(\(x) list(name = x$varName, nDim = x$nDim))
  vars <- mDef$varInfo |> extract()
  logProbVars <- mDef$logProbVarInfo |> extract()
  # The resize_from_list method will error out if a scalar is included.
  # The maxs is empty for scalars, so they are automatically omitted from the sizes result here.
  # TODO: CJP sees scalars included as numeric(0) in sizes, so not omitted. Will this be a problem for resize_from_list?
  # TODO: If ok, put sizes info into the same list as vars info.
  extract_sizes <- \(x) x |> lapply(\(x) x$maxs)
  sizes <- mDef$varInfo |> extract_sizes()
  logProb_sizes <- mDef$logProbVarInfo |> extract_sizes()
  list(
    vars = c(vars, logProbVars),
    sizes = c(sizes, logProb_sizes)
  )
}

# make_stoch_calculate <- function(LHSrep, RHSrep, logProbExprRep) {
#   lenRHS <- length(RHSrep)
#   if(length(RHS) > 1) {
#     RHSrep[3:(lenRHS+1)] <- RHSrep[2:lenRHS]
#     names(RHSrep)[3:(lenRHS+1)] <- names(RHSrep)[2:lenRHS]
#   }
#   RHSrep[[2]] <- LHSrep
#   names(RHSrep)[2] <- ""
#   RHSrep[[lenRHS+2]] <- 1
#   names(RHSrep)[lenRHS+2] <- "log"
#   # We create separate code for R and C execution.
#   calc1Cfun <- substitute(
#     function(idx) {LHS <- RHS; return(LHS)},
#     list(LHS = logProbExprRep, RHS = RHSrep)
#   ) |> eval()
#   make_calculate_from_Cfun(calc1Cfun)
# }

make_stoch_sim_line <- function(LHSrep, RHSrep, dynamicIndexLimitsExpr, numElements) {
  distName <- nCompiler::safeDeparse(RHSrep[[1]])
  distInfo <- getDistributionInfo(distName)
  sim_code <- as.name(distInfo$simulateName)
  if (is.null(sim_code)) stop("Could not find simulation ('r') function for ", distName)
  RHSrep[[1]] <- sim_code
  # scoot all named arguments right 1 position
  if (length(RHSrep) > 1) {
    for (i in (length(RHSrep) + 1):3) {
      RHSrep[i] <- RHSrep[i - 1]
      names(RHSrep)[i] <- names(RHSrep)[i - 1]
    }
  }
  RHSrep[[2]] <- 1
  names(RHSrep)[2] <- ""
  if ("lower_" %in% names(RHSrep) || "upper_" %in% names(RHSrep)) {
    RHSrep <- make_stoch_sim_trunc_line(RHSrep, distInfo = distInfo, discrete = getAllDistributionsInfo("discrete")[distName])
  }
  if (nimbleModelOptions()$allowDynamicIndexing && !is.null(dynamicIndexLimitsExpr)) {
    if (numElements == 1) {
      nanExpr <- -Inf # TODO: NaN
    } else {
      nanExpr <- substitute(
        rep(-Inf, LENGTH), # TODO: NaN
        list(LENGTH = numElements)
      )
    }
    sim_line <- substitute(
      if (isTRUE(CONDITION)) {
        LHS <- RHS
      } else {
        LHS <- NANEXPR
        nMessage(TEXT, level = 300) # Use of WARN messes up setting `declVars` in `make_modelClass_from_nimbleModel`.
      },
      list(
        LHS = LHSrep,
        RHS = RHSrep,
        NANEXPR = nanExpr,
        CONDITION = dynamicIndexLimitsExpr,
        TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHSrep))
      )
    )
  } else {
    sim_line <- substitute(
      LHS <- RHS,
      list(LHS = LHSrep, RHS = RHSrep)
    )
  }
  sim_line
}

make_stoch_calc_line <- function(LHSrep, RHSrep, logProbExprRep, dynamicIndexLimitsExpr, diff = FALSE) {
  distName <- nCompiler::safeDeparse(RHSrep[[1]])
  distInfo <- getDistributionInfo(distName)
  RHSrep[[1]] <- as.name(distInfo$densityName)
  lenRHS <- length(RHSrep)
  if (length(RHSrep) > 1) {
    RHSrep[3:(lenRHS + 1)] <- RHSrep[2:lenRHS]
    names(RHSrep)[3:(lenRHS + 1)] <- names(RHSrep)[2:lenRHS]
  }
  RHSrep[[2]] <- LHSrep
  names(RHSrep)[2] <- ""
  if ("lower_" %in% names(RHSrep) || "upper_" %in% names(RHSrep)) {
    return(make_stoch_calc_trunc_line(logProbExprRep, LHSrep, RHSrep,
      diff = diff, distInfo = distInfo, discrete = getAllDistributionsInfo("discrete")[distName],
      dynamicIndexLimitsExpr = dynamicIndexLimitsExpr
    ))
  }
  RHSrep[[lenRHS + 2]] <- 1
  names(RHSrep)[lenRHS + 2] <- "log"
  if (nimbleModelOptions()$allowDynamicIndexing && !is.null(dynamicIndexLimitsExpr)) {
    if (!diff) {
      calc_line <- substitute(
        if (isTRUE(CONDITION)) {
          LOGPROB <- STOCHCALC
        } else {
          LOGPROB <- -Inf # TODO: NaN
          nMessage(TEXT, level = 300)
        },
        list(
          LOGPROB = logProbExprRep,
          STOCHCALC = RHSrep,
          CONDITION = dynamicIndexLimitsExpr,
          TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHSrep))
        )
      )
    } else {
      calc_line <- substitute(
        if (isTRUE(CONDITION)) {
          LocalNewLogProb_ <- STOCHCALC
        } else {
          LocalNewLogProb_ <- -Inf # TODO: NaN
          nMessage(TEXT, level = 300)
        },
        list(
          STOCHCALC = RHSrep,
          CONDITION = dynamicIndexLimitsExpr,
          TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHSrep))
        )
      )
    }
  } else {
    if (!diff) {
      calc_line <- substitute(
        LHS <- RHS,
        list(LHS = logProbExprRep, RHS = RHSrep)
      )
    } else {
      calc_line <- substitute(
        LocalNewLogProb_ <- RHS,
        list(RHS = RHSrep)
      )
    }
  }
  calc_line
}

make_determ_calc_line <- function(LHSrep, RHSrep, dynamicIndexLimitsExpr, numElements) {
  if (nimbleOptions()$allowDynamicIndexing && !is.null(dynamicIndexLimitsExpr)) {
    if (numElements == 1) {
      nanExpr <- -Inf # TODO: NaN
    } else {
      nanExpr <- substitute(
        nimRep(-Inf, LENGTH), # TODO: NaN
        list(LENGTH = numElements)
      )
    }
    calc_line <- substitute(
      if (isTRUE(CONDITION)) {
        LHS <- RHS
      } else {
        LHS <- NANEXPR
        nMessage(TEXT, level = 300)
      },
      list(
        LHS = LHSrep,
        RHS = RHSrep,
        NANEXPR = nanExpr,
        CONDITION = dynamicIndexLimitsExpr,
        TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHSrep))
      )
    )
  } else {
    calc_line <- substitute(
      LHS <- RHS,
      list(LHS = LHSrep, RHS = RHSrep)
    )
  }
  calc_line
}


make_stoch_sim_trunc_line <- function(RHS, distInfo, discrete = FALSE) {
  lowerPosn <- which("lower_" == names(RHS))
  upperPosn <- which("upper_" == names(RHS))
  lower <- RHS[[lowerPosn]]
  upper <- RHS[[upperPosn]]
  RHS <- RHS[-c(lowerPosn, upperPosn)]
  d_code <- as.name(distInfo$densityName)

  cdf_code <- as.name(distInfo$cdfName)
  quantile_code <- as.name(distInfo$quantileName)
  if (is.null(cdf_code) || is.null(quantile_code)) {
    stop("Could not find probability ('p') and/or quantile ('q') function for ", distInfo$BUGSdistName)
  }

  lowerTailName <- "lower.tail"
  logpName <- "log.p"
  logName <- "log"
  # setup for runif(1, pdist(lower,...), pdist(upper,...))
  # pdist() expression template for inputs to runif()
  pdistTemplate <- RHS
  pdistTemplate[[1]] <- cdf_code # as.name(paste0("p", dist))
  pdistTemplate <- addArg(pdistTemplate, 1, lowerTailName)
  pdistTemplate <- addArg(pdistTemplate, 0, logpName)

  if (discrete) {
    ddistTemplate <- RHS
    ddistTemplate[[1]] <- d_code
    ddistTemplate <- addArg(ddistTemplate, 0, logName)
    ceilTemplate <- quote(ceiling(x))
  } else {
    ddistTemplate <- NULL
  }

  # create bounds for runif() using pdist expressions
  MIN_EXPR <- 0
  MAX_EXPR <- 1
  VALUE_EXPR <- 0
  if (lower != -Inf) {
    pdistTemplate[[2]] <- lower
    if (discrete) {
      ceilTemplate[[2]] <- lower
      ddistTemplate[[2]] <- ceilTemplate
      pdistTemplate[[2]] <- ceilTemplate
    }
    VALUE_EXPR <- ddistTemplate
    MIN_EXPR <- pdistTemplate
  }
  if (upper != Inf) {
    pdistTemplate[[2]] <- upper
    MAX_EXPR <- pdistTemplate
  }

  # now create full runif() expression
  if (discrete && lower != -Inf) {
    substCode <- quote(runif(1, MIN - VALUE, MAX))
  } else {
    substCode <- quote(runif(1, MIN, MAX))
  }
  RUNIF_EXPR <- eval(substitute(substitute(e, list(
    MIN = MIN_EXPR,
    MAX = MAX_EXPR,
    VALUE = VALUE_EXPR
  )), list(e = substCode)))

  # create full qdist(runif(...),...) expression
  RHS[[1]] <- quantile_code
  RHS[[2]] <- RUNIF_EXPR
  RHS <- addArg(RHS, 1, lowerTailName)
  RHS <- addArg(RHS, 0, logpName)

  return(RHS)
}

make_stoch_calc_trunc_line <- function(logProbNodeExpr, LHS, RHS, diff = FALSE, distInfo, discrete = FALSE, dynamicIndexLimitsExpr) {
  lowerPosn <- which("lower_" == names(RHS))
  upperPosn <- which("upper_" == names(RHS))
  lower <- RHS[[lowerPosn]]
  upper <- RHS[[upperPosn]]
  RHS <- RHS[-c(lowerPosn, upperPosn)]
  d_code <- as.name(distInfo$densityName)

  lowerTailName <- "lower.tail"
  logpName <- "log.p"
  logName <- "log"

  cdf_code <- as.name(distInfo$cdfName)
  if (is.null(cdf_code)) {
    stop("Could not find probability ('p') function for ", distInfo$BUGSdistName)
  }

  pdistTemplate <- RHS
  pdistTemplate[[1]] <- cdf_code
  pdistTemplate <- addArg(pdistTemplate, 1, lowerTailName)
  pdistTemplate <- addArg(pdistTemplate, 0, logpName)

  if (discrete) {
    ddistTemplate <- RHS
    ddistTemplate[[1]] <- d_code
    ddistTemplate <- addArg(ddistTemplate, 0, logName)
    ceilTemplate <- quote(ceiling(x))
  } else {
    ddistTemplate <- NULL
  }

  PDIST_LOWER <- 0
  PDIST_UPPER <- 1
  DDIST_LOWER <- 0
  if (lower != -Inf) {
    pdistTemplate[[2]] <- lower
    if (discrete) {
      ceilTemplate[[2]] <- lower
      ddistTemplate[[2]] <- ceilTemplate
      pdistTemplate[[2]] <- ceilTemplate
    }
    PDIST_LOWER <- pdistTemplate
    DDIST_LOWER <- ddistTemplate
  }
  if (upper != Inf) {
    pdistTemplate[[2]] <- upper
    PDIST_UPPER <- pdistTemplate
  }

  RHS <- addArg(RHS, 1, logName) # add log=1 now that pdist() created without 'log'

  code <- substitute(
    if (isTRUE(CONDITION)) {
      LocalNewLogProb_ <- STOCHCALC
    } else {
      LocalNewLogProb_ <- -Inf # TODO: NaN
      nMessage(TEXT, level = 300)
    },
    list(
      STOCHCALC = RHS,
      CONDITION = dynamicIndexLimitsExpr,
      TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHS))
    )
  )


  if (nimbleModelOptions()$allowDynamicIndexing && !is.null(dynamicIndexLimitsExpr)) {
    if (diff) {
      if (discrete && lower != -Inf) {
        substCode <- quote(if (isTRUE(CONDITION)) {
          if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
            LocalNewLogProb_ <- DENSITY - log(PDIST_UPPER - PDIST_LOWER + DDIST_LOWER)
          } else {
            LocalNewLogProb_ <- -Inf
          }
        } else {
          LocalNewLogProb_ <- -Inf # TODO: NaN
          nMessage(TEXT, level = 300)
        })
      } else {
        substCode <- quote(if (isTRUE(CONDITION)) {
          if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
            LocalNewLogProb_ <- DENSITY - log(PDIST_UPPER - PDIST_LOWER)
          } else {
            LocalNewLogProb_ <- -Inf
          }
        } else {
          LocalNewLogProb_ <- -Inf # TODO: NaN
          nMessage(TEXT, level = 300)
        })
      }
      code <- eval(substitute(substitute(
        e,
        list(
          LOWER = lower,
          UPPER = upper,
          VALUE = LHS,
          DENSITY = RHS,
          PDIST_LOWER = PDIST_LOWER,
          PDIST_UPPER = PDIST_UPPER,
          DDIST_LOWER = DDIST_LOWER,
          CONDITION = dynamicIndexLimitsExpr,
          TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHS))
        )
      ), list(e = substCode)))
    } else {
      if (discrete && lower != -Inf) {
        substCode <- quote(if (isTRUE(CONDITION)) {
          if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
            LOGPROB <- DENSITY - log(PDIST_UPPER - PDIST_LOWER + DDIST_LOWER)
          } else {
            LOGPROB <- -Inf
          }
        } else {
          LOGPROB <- -Inf # TODO: NaN
          nMessage(TEXT, level = 300)
        })
      } else {
        substCode <- quote(if (isTRUE(CONDITION)) {
          if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
            LOGPROB <- DENSITY - log(PDIST_UPPER - PDIST_LOWER)
          } else {
            LOGPROB <- -Inf
          }
        } else {
          LOGPROB <- -Inf # TODO: NaN
          nMessage(TEXT, level = 300)
        })
      }
      code <- eval(substitute(substitute(
        e,
        list(
          LOWER = lower,
          UPPER = upper,
          VALUE = LHS,
          LOGPROB = logProbNodeExpr,
          DENSITY = RHS,
          PDIST_LOWER = PDIST_LOWER,
          PDIST_UPPER = PDIST_UPPER,
          DDIST_LOWER = DDIST_LOWER,
          CONDITION = dynamicIndexLimitsExpr,
          TEXT = paste0("Dynamic index out of bounds: ", safeDeparse(RHS))
        )
      ), list(e = substCode)))
    }
  } else {
    if (diff) {
      if (discrete && lower != -Inf) {
        substCode <- quote(if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
          LocalNewLogProb_ <- DENSITY - log(PDIST_UPPER - PDIST_LOWER + DDIST_LOWER)
        } else {
          LocalNewLogProb_ <- -Inf
        })
      } else {
        substCode <- quote(if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
          LocalNewLogProb_ <- DENSITY - log(PDIST_UPPER - PDIST_LOWER)
        } else {
          LocalNewLogProb_ <- -Inf
        })
      }
      code <- eval(substitute(substitute(
        e,
        list(
          LOWER = lower,
          UPPER = upper,
          VALUE = LHS,
          DENSITY = RHS,
          PDIST_LOWER = PDIST_LOWER,
          PDIST_UPPER = PDIST_UPPER,
          DDIST_LOWER = DDIST_LOWER
        )
      ), list(e = substCode)))
    } else {
      if (discrete && lower != -Inf) {
        substCode <- quote(if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
          LOGPROB <- DENSITY - log(PDIST_UPPER - PDIST_LOWER + DDIST_LOWER)
        } else {
          LOGPROB <- -Inf
        })
      } else {
        substCode <- quote(if (isTRUE(LOWER <= VALUE & VALUE <= UPPER)) {
          LOGPROB <- DENSITY - log(PDIST_UPPER - PDIST_LOWER)
        } else {
          LOGPROB <- -Inf
        })
      }
      code <- eval(substitute(substitute(
        e,
        list(
          LOWER = lower,
          UPPER = upper,
          VALUE = LHS,
          LOGPROB = logProbNodeExpr,
          DENSITY = RHS,
          PDIST_LOWER = PDIST_LOWER,
          PDIST_UPPER = PDIST_UPPER,
          DDIST_LOWER = DDIST_LOWER
        )
      ), list(e = substCode)))
    }
  }
  return(code)
}


# make_nFxn_from_Cfun <- function(Cfun) {
#   Rfun <- Cfun
#   body(calc1Rfun) <- nm_addModelDollarSign(body(Cfun), exceptionNames = c("idx"))
#   nFxn <- nFunction(
#     name = "calc_one",
#     fun = Rfun,
#     compileInfo = list(C_fun = Cfun),
#     argTypes = list(idx = "integerVector"),
#     returnType = "numericScalar"
#   )
#   # declVars <- all.vars(body(calc1Cfun)) |> setdiff("idx")
#   nFxn
# }

make_decl_method_nFxn <- function(f, name, returnType = "numericScalar") {
  Cfun <- f
  Rfun <- f
  body(Rfun) <- nm_addModelDollarSign(body(f), exceptionNames = c("idx", "LocalNewLogProb_", "LocalAns_", "WARN"))
  if (is.null(returnType)) returnType <- "void"
  nFxn <- nFunction(
    name = name,
    fun = Rfun,
    argTypes = list(idx = "integerVector"),
    returnType = T(returnType),
    compileInfo = list(C_fun = Cfun),
    refArgs = "idx",
    control = list(updateArgPassing = FALSE)
  )
  nFxn
}

make_decl_methods_from_declInfo <- function(declInfo) {
  # pieces are adapted from Chris' code in nimbleModel and/or old nimble.
  #
  # This function creates a calc_one nFunction that calculates single index case.
  # This will then be used by generic iterator over indices.
  # Vectorized cases can be added in this basic framework later.
  modelCode <- declInfo$calculateCode
  LHS <- modelCode[[2]]
  RHS <- modelCode[[3]]
  type <- if (modelCode[[1]] == "~") "stoch" else "determ" # or use declInfo$stoch (logical)
  # Use the loop indices that instructions fill (see loopIndexingRuleClass), not all of `context`,
  # which for a lifted node can include loop indices the node doesn't use
  # (see the test "lifted node that uses only some of its loop indices" in test-nimbleModel.R).
  # (This is a regression test of a bug fixed on 2026-10-29.)
  indexVarNames <- declInfo$declRule$loopIndexingRule$indexVarNames
  replacements <- sapply(
    seq_along(indexVarNames),
    function(i) parse(text = paste0("idx[", i, "]"))[[1]]
  )
  names(replacements) <- indexVarNames
  LHSrep <- eval(substitute(substitute(e, replacements), list(e = LHS)))
  RHSrep <- eval(substitute(substitute(e, replacements), list(e = RHS)))

  if (length(declInfo$dynamicIndexInfo)) {
    dynamicIndexLimitsExpr <- generateDynamicIndexLimitsExpr(declInfo$dynamicIndexInfo)
    dynamicIndexLimitsExprRep <- eval(substitute(substitute(e, replacements), list(e = dynamicIndexLimitsExpr)))
  } else {
    dynamicIndexLimitsExprRep <- NULL
  }
  nodeRange <- declInfo$declRule$apply()
  if (length(nodeRange$indexRanges[!nodeRange$boolExternalIndexRanges])) {
    numElements <- prod(sapply(nodeRange$indexRanges[!nodeRange$boolExternalIndexRanges], function(x) x$numElements))
  } else {
    numElements <- 1
  }

  if (type == "determ") {
    methodList <- eval(substitute(
      list(
        # sim_one returns a dummy 0 so that simulate can share the calc runners.
        sim_one = (function(idx) {
          calc_one(idx)
          return(0)
        }) |>
          make_decl_method_nFxn("sim_one"),
        calc_one = (function(idx) {
          DETERMCALC
          return(0)
        }) |>
          make_decl_method_nFxn("calc_one"),
        calcDiff_one = (function(idx) {
          calc_one(idx)
          return(0)
        }) |>
          make_decl_method_nFxn("calcDiff_one"),
        getLogProb_one = (function(idx) {
          return(0)
        }) |>
          make_decl_method_nFxn("getLogProb_one")
      ),
      list(DETERMCALC = make_determ_calc_line(LHSrep, RHSrep, dynamicIndexLimitsExprRep, numElements))
    ))
    # Dummy version of getParam_one:
    getParamMethods <- list(getParam_one = make_getParam_one_nFxn())
    getBoundMethods <- list(getBound_one = make_getBound_one_nFxn())
    getParamIDMethod <- make_getParamID_method()
  }
  if (type == "stoch") {
    logProbExpr <- declInfo$genLogProbExpr()
    logProbExprRep <- eval(substitute(substitute(e, replacements), list(e = logProbExpr)))
    methodList <- eval(substitute(
      list(
        sim_one = (function(idx) {
          STOCHSIM
          return(0)
        }) |>
          make_decl_method_nFxn("sim_one"),
        calc_one = (function(idx) {
          STOCHCALC
          return(LOGPROB)
        }) |>
          make_decl_method_nFxn("calc_one"),
        calcDiff_one = (function(idx) {
          STOCHCALC_DIFF
          LocalAns_ <- LocalNewLogProb_ - LOGPROB
          LOGPROB <- LocalNewLogProb_
          return(LocalAns_)
        }) |>
          make_decl_method_nFxn("calcDiff_one"),
        getLogProb_one = (function(idx) {
          return(LOGPROB)
        }) |>
          make_decl_method_nFxn("getLogProb_one")
      ),
      list(
        LOGPROB = logProbExprRep,
        STOCHSIM = make_stoch_sim_line(LHSrep, RHSrep, dynamicIndexLimitsExprRep, numElements),
        STOCHCALC = make_stoch_calc_line(LHSrep, RHSrep, logProbExprRep, dynamicIndexLimitsExprRep),
        STOCHCALC_DIFF = make_stoch_calc_line(LHSrep, RHSrep, logProbExprRep, dynamicIndexLimitsExprRep, diff = TRUE)
      )
    ))
    altParamExprs <- declInfo$altParamExprs
    if (length(altParamExprs)) {
      altParamExprsRep <- lapply(
        altParamExprs,
        function(expr) eval(substitute(substitute(e, replacements), list(e = expr)))
      )
    } else {
      altParamExprsRep <- list()
    }
    getParamMethods <- make_getParam_methods(declInfo$distributionName, LHSrep, RHSrep, altParamExprsRep)
    boundExprs <- declInfo$boundExprs
    if (length(boundExprs)) {
      boundExprsRep <- lapply(
        boundExprs,
        function(expr) eval(substitute(substitute(e, replacements), list(e = expr)))
      )
    } else {
      boundExprsRep <- list()
    }
    getBoundMethods <- make_getBound_methods(declInfo$distributionName, LHSrep, RHSrep, boundExprsRep)
    getParamIDMethod <- make_getParamID_method(declInfo$distributionName)
  }
  valuesMethods <- make_values_one_methods(LHSrep)
  c(methodList, getParamMethods, getBoundMethods, getParamIDMethod, valuesMethods)
}

# Generated per-node methods for values(model, nodes[i], mode = "node") and
# values(model, nodes, mode = "node"). For one node (its LHS, as LHSrep with idx filled in):
#   valuesLength_one(idx): the number of values (as a double, since that is the type of
#     index arithmetic in the DSL).
#   getValues_into_one(idx, LocalOut_, LocalOff_): copy the values, flattened in column-major
#     order, into LocalOut_ starting after LocalOff_ (a 0-based offset).
#   setValues_from_one(idx, LocalV_, LocalOff_): the reverse.
# These do no checking. The loops over nodes, the offsets and the length checks are hand-coded
# in declFunClass_.h, which calls these without virtual dispatch.
# The vector arguments (and idx) are passed by reference in C++, so a loop over nodes doesn't copy them.
# As for the other per-node methods, updateArgPassing = FALSE keeps the uncompiled versions by value.
#
# The compiled code depends on D, the number of ranges in the LHS:
# D = 0 (scalar) and D = 1 use the LHS directly in DSL code.
# D >= 2 needs a flattened view. In that case, we put
# the index expressions into local variables and call
# nm_getBlock_into_ or nm_setBlock_from_
# (in declFunClass_.h), which use a RuntimeFlatView.
# All locals are named Local*_, which is used above as a pattern
# to exclude from the model$ prefixing in nm_addModelDollarSign.
make_values_one_methods <- function(LHSrep) {
  if (is.name(LHSrep)) {
    # A scalar variable. (A non-scalar variable on the LHS is always indexed.)
    varName <- as.character(LHSrep)
    indexExprs <- list()
  } else {
    varName <- as.character(LHSrep[[2]])
    indexExprs <- as.list(LHSrep)[-(1:2)]
  }
  isRange <- vapply(indexExprs, \(e) is.call(e) && identical(e[[1]], as.name(":")), logical(1))
  D <- sum(isRange)
  if (D == 0) {
    C_len <- function(idx) {
      return(1)
    }
    C_get <- substitute(function(idx, LocalOut_, LocalOff_) {
      LocalOut_[LocalOff_ + 1] <- LHS
    }, list(LHS = LHSrep)) |> eval()
    C_set <- substitute(function(idx, LocalV_, LocalOff_) {
      LHS <- LocalV_[LocalOff_ + 1]
    }, list(LHS = LHSrep)) |> eval()
  } else if (D == 1) {
    e <- indexExprs[[which(isRange)]]
    LEN <- substitute((B - A + 1), list(A = e[[2]], B = e[[3]]))
    C_len <- substitute(function(idx) {
      return(LEN)
    }, list(LEN = LEN)) |> eval()
    C_get <- substitute(function(idx, LocalOut_, LocalOff_) {
      LocalOut_[(LocalOff_ + 1):(LocalOff_ + LEN)] <- LHS
    }, list(LHS = LHSrep, LEN = LEN)) |> eval()
    C_set <- substitute(function(idx, LocalV_, LocalOff_) {
      LHS <- LocalV_[(LocalOff_ + 1):(LocalOff_ + LEN)]
    }, list(LHS = LHSrep, LEN = LEN)) |> eval()
  } else {
    # D >= 2.
    # Create local variables to calculate index starts and ends (which could be expressions like i + 1).
    # Then call nm_getBlock_into_/nm_setBlock_from_ (in declFunClass_.h) in C++.
    boundLines <- list()
    blocks <- character()
    lenExprs <- list()
    for (k in seq_along(indexExprs)) {
      e <- indexExprs[[k]]
      if (isRange[k]) {
        S <- paste0("LocalS", k, "_")
        E <- paste0("LocalE", k, "_")
        boundLines <- c(
          boundLines,
          substitute(S <- A, list(S = as.name(S), A = e[[2]])),
          substitute(E <- B, list(E = as.name(E), B = e[[3]]))
        )
        blocks <- c(blocks, paste0("nm_r_(", S, ", ", E, ")"))
        lenExprs <- c(lenExprs, substitute((B - A + 1), list(A = e[[2]], B = e[[3]])))
      } else {
        I <- paste0("LocalI", k, "_")
        boundLines <- c(boundLines, substitute(I <- A, list(I = as.name(I), A = e)))
        blocks <- c(blocks, paste0("nm_i_(", I, ")"))
      }
    }
    blocksCode <- paste0("{", paste(blocks, collapse = ", "), "}")
    lenExpr <- Reduce(\(a, b) substitute(A * B, list(A = a, B = b)), lenExprs)
    C_len <- substitute(function(idx) {
      return(LEN)
    }, list(LEN = lenExpr)) |> eval()
    C_get <- as.call(c(
      as.name("{"), boundLines,
      substitute(nCpp(CODE), list(CODE = paste0(
        "nm_getBlock_into_(", varName, ", ", blocksCode, ", LocalOut_.data() + LocalOff_)"
      )))
    ))
    C_get <- eval(substitute(function(idx, LocalOut_, LocalOff_) BODY, list(BODY = C_get)))
    C_set <- as.call(c(
      as.name("{"), boundLines,
      substitute(nCpp(CODE), list(CODE = paste0(
        "nm_setBlock_from_(", varName, ", ", blocksCode, ", LocalV_.data() + LocalOff_)"
      )))
    ))
    C_set <- eval(substitute(function(idx, LocalV_, LocalOff_) BODY, list(BODY = C_set)))
  }

  # Uncompiled versions. These take arguments by value (updateArgPassing = FALSE), so getValues_into_one returns LocalOut_.
  R_len <- substitute(function(idx) {
    return(length(LHS))
  }, list(LHS = LHSrep)) |> eval()
  R_get <- substitute(function(idx, LocalOut_, LocalOff_) {
    LocalOut_[LocalOff_ + seq_along(LHS)] <- as.numeric(LHS)
    return(LocalOut_)
  }, list(LHS = LHSrep)) |> eval()
  R_set <- substitute(function(idx, LocalV_, LocalOff_) {
    LHS <- LocalV_[LocalOff_ + seq_along(LHS)]
  }, list(LHS = LHSrep)) |> eval()
  exceptionNames <- c("idx", "LocalOut_", "LocalV_", "LocalOff_")
  body(R_len) <- nm_addModelDollarSign(body(R_len), exceptionNames = exceptionNames)
  body(R_get) <- nm_addModelDollarSign(body(R_get), exceptionNames = exceptionNames)
  body(R_set) <- nm_addModelDollarSign(body(R_set), exceptionNames = exceptionNames)
  list(
    valuesLength_one = nFunction(
      name = "valuesLength_one",
      R_len,
      compileInfo = list(C_fun = C_len),
      returnType = "numericScalar", # index arithmetic in the DSL is double; declFunClass_ casts to int
      argTypes = list(idx = "integerVector"),
      refArgs = "idx",
      control = list(updateArgPassing = FALSE)
    ),
    getValues_into_one = nFunction(
      name = "getValues_into_one",
      R_get,
      compileInfo = list(C_fun = C_get),
      returnType = "void",
      argTypes = list(idx = "integerVector", LocalOut_ = "numericVector", LocalOff_ = "integerScalar"),
      refArgs = c("idx", "LocalOut_"),
      control = list(updateArgPassing = FALSE)
    ),
    setValues_from_one = nFunction(
      name = "setValues_from_one",
      R_set,
      compileInfo = list(C_fun = C_set),
      returnType = "void",
      argTypes = list(idx = "integerVector", LocalV_ = "numericVector", LocalOff_ = "integerScalar"),
      refArgs = c("idx", "LocalV_"),
      control = list(updateArgPassing = FALSE)
    )
  )
}

make_getParamID_method <- function(distName) {
  if (missing(distName)) {
    return(
      list(getParamID_one = nFunction(
        name = "getParamID_one",
        fun = function(param_name_) {
          stop("getParamID is not valid for a deterministic node.")
        },
        returnType = "integer()",
        argTypes = list(param_name_ = "string()"),
        compileInfo = list(
          C_fun = function(param_name_) {
            nCpp("Rcpp::stop(\"getParamID is not valid for a deterministic node.\")")
          }
        )
      ))
    )
  }
  paramIDs <- getDistributionInfo(distName)$paramIDs
  paramNames <- names(paramIDs)
  if (!length(paramIDs)) {
    fun <- function(param_name_) {
      return(0)
    }
  } else {
    if_then_lines <- lapply(
      seq_along(paramNames),
      function(i) {
        bquote(if (param_name_ == .(paramNames[i])) {
          return(.(as.numeric(paramIDs[i])))
        })
      }
    )
    fun_body <- quote({})
    for (i in seq_along(if_then_lines)) {
      fun_body[[i + 1]] <- if_then_lines[[i]]
    }
    fun_body[[length(if_then_lines) + 2]] <- quote(return(0))
    fun <- bquote(
      function(param_name_) {
        .(fun_body)
      }
    ) |> eval()
    attr(fun, "srcref") <- NULL
  }
  nFxn <- nFunction(
    name = "getParamID_one",
    fun = fun,
    returnType = "integer()",
    argTypes = list(param_name_ = "characterScalar()")
  )
  list(getParamID_one = nFxn)
}

make_getParam_methods <- function(distName, LHSrep, RHSrep, altParamExprsRep) {
  reqdExprs <- if (length(RHSrep) > 1) as.list(RHSrep)[-1] else list()
  if (length(reqdExprs) > 0) names(reqdExprs) <- names(RHSrep)[-1]
  allParamExprs <- c(list(value = LHSrep), reqdExprs, altParamExprsRep)
  paramNamesToUse <- getParamNames(distName)
  allParamExprs <- allParamExprs[names(allParamExprs) %in% paramNamesToUse]
  paramNames <- names(allParamExprs)
  paramIDs <- as.integer(getParamID(distName, paramNames))
  sort_order <- order(paramIDs)
  paramNames <- paramNames[sort_order]
  paramIDs <- paramIDs[sort_order]
  allParamExprs <- allParamExprs[sort_order]
  nDims <- as.integer(getDimension(distName, paramNames))
  getParamOne <- make_getParam_one_nFxn(paramIDs, allParamExprs, isRef, computeMethodNames)
  list(getParam_one = getParamOne)
}

make_getParam_one_nFxn <- function(paramIDs = integer(0), exprs = list(),
                                   isRefFlags = logical(0), computeMethodNames = character(0)) {
  if (!length(paramIDs)) {
    Cfun <- function(idx, paramID_) {
      return(ETaccess(0, copy = TRUE))
    }
    Rfun <- function(idx, paramID_) {
      return(0)
    }
  } else {
    case_lines <- lapply(
      exprs,
      function(expr) {
        # LocalAns_ is already filtered out of all.vars results
        # to determine model variables, so use that name here too.
        bquote(LocalAns_ <- ETaccess(.(expr), copy = TRUE))
      }
    )


    switch_line <- bquote(nSwitch(paramID_, .(paramIDs)))
    switch_line[3 + (1:(length(case_lines)))] <- case_lines

    Cfun <- bquote(
      function(idx, paramID_) {
        .(switch_line)
        return(LocalAns_)
      }
    ) |> eval()

    R_case_lines <- lapply(
      exprs,
      function(expr) {
        # LocalAns_ is already filtered out of all.vars results
        # to determine model variables, so use that name here too.
        bquote(LocalAns_ <- .(expr))
      }
    )
    R_switch_line <- bquote(nSwitch(paramID_, .(paramIDs)))
    R_switch_line[3 + (1:(length(R_case_lines)))] <- R_case_lines
    Rfun <- bquote(
      function(idx, paramID_) {
        .(R_switch_line)
        return(LocalAns_)
      }
    ) |> eval()
    body(Rfun) <- nm_addModelDollarSign(body(Rfun), exceptionNames = c("idx", "paramID_", "LocalAns_"))
  }
  nFunction(
    name = "getParam_one",
    Rfun,
    compileInfo = list(C_fun = Cfun),
    returnType = "ETaccessor()",
    argTypes = list(idx = "integerVector", paramID_ = "integerScalar"),
    refArgs = "idx",
    control = list(updateArgPassing = FALSE)
  )
}

make_getBound_methods <- function(distName, LHSrep, RHSrep, boundExprsRep) {
  getBoundOne <- make_getBound_one_nFxn(boundExprsRep)
  list(getBound_one = getBoundOne)
}

make_getBound_one_nFxn <- function(boundExprs = list()) {
  if (!length(boundExprs)) {
    Rfun <- function(idx, boundID_) {
      return(NA)
    }
    Cfun <- function(idx, boundID_) {
      return(0)
    }
  } else {
    init_line <- quote(LocalAns_ <- 0) # avoid Windows compile warning of possibly uninitialized return value.
    case_lines <- lapply(
      boundExprs,
      function(expr) {
        # LocalAns_ is already filtered out of all.vars results
        # to determine model variables, so use that name here too.
        bquote(LocalAns_ <- .(expr))
      }
    )


    switch_line <- bquote(nSwitch(boundID_, 1:2)) # boundID 1 is the lower bound, 2 the upper (as in nimble)
    switch_line[3 + (1:(length(case_lines)))] <- case_lines

    Rfun <- bquote(
      function(idx, boundID_) {
        .(init_line)
        .(switch_line)
        return(LocalAns_)
      }
    ) |> eval()
    Cfun <- bquote(
      function(idx, boundID_) {
        .(init_line)
        .(switch_line)
        return(LocalAns_)
      }
    ) |> eval()
    body(Rfun) <- nm_addModelDollarSign(body(Rfun), exceptionNames = c("idx", "boundID_", "LocalAns_"))
  }
  nFunction(
    name = "getBound_one",
    Rfun,
    compileInfo = list(C_fun = Cfun),
    returnType = "numericScalar",
    argTypes = list(idx = "integerVector", boundID_ = "integerScalar"),
    refArgs = "idx",
    control = list(updateArgPassing = FALSE)
  )
}

#' @export
#' Turn model code into an object for use in \code{nimbleModel} or \code{readBUGSmodel}
#'
#' Takes one or more R expressions or code objects, combines them if necessary, and returns the
#' resulting code as an R call object in the form needed by \code{\link{nimbleModel}}
#' and optionally usable by \code{\link{readBUGSmodel}}.
#'
#' @param ... One or more R code expressions or objects containing R code, providing the code for the model. See details.
#' @author Daniel Turek and Ken Kellner
#' @export
#' @details
#' You may provide code to \code{nimbleCode} in two ways. The first way
#' is to provide the code as an argument directly, wrapped in curly brackets (\{\}).
#' The second is to create an object containing code with either \code{nimbleCode} or \code{quote},
#' and pass that object to \code{nimbleCode}. You may mix and match these two approaches.
#' Note that code provided directly but not wrapped in \{\} will be rejected.
#' When multiple pieces of code are provided as arguments, they will be combined into
#' a single code object by \code{nimbleCode} and unnecessary curly brackets will be
#' automatically removed.
#'
#' When providing a single block of code directly, the result from \code{nimbleCode}
#' is equivalent to using the R function \code{\link{quote}}.  \code{nimbleCode} is
#' simply provided as a more readable alternative for NIMBLE users not familiar with \code{quote}.
#' @examples
#' # Provide a single block of code directly
#' code <- nimbleCode({
#'   x ~ dnorm(mu, sd = 1)
#'   mu ~ dnorm(0, sd = prior_sd)
#' })
#'
#' code_new <- nimbleCode({
#'   prior_sd ~ dhalfflat()
#' })
#'
#' # Combine multiple previously saved code objects
#' code2 <- nimbleCode(code, code_new)
#'
#' # Combine code and previously saved code objects
#' code3 <- nimbleCode(
#'   {
#'     y ~ dnorm(mu, sd = 1)
#'   },
#'   code,
#'   code_new
#' )
#'
nimbleCode <- function(...) {
  # Doing this substitution first is necessary to keep R from evaluating directly
  # provided code chunks, which will usually result in an error.
  code <- substitute(list(...))
  if (length(code) == 1) {
    stop("Must provide at least one argument")
  }
  code <- code[2:length(code)] # Drop list prefix.

  # Iterate through each code element and extract the code from it.
  out <- lapply(1:length(code), function(i) {
    # If element i is a call (a directly provided code chunk)
    if (is.call(code[[i]])) {
      # Check it is in brackets
      if (code[[i]][[1]] == "{") {
        # If it is, return the code unchanged.
        return(code[[i]])
      } else {
        # Error if not in brackets.
        stop("Call ", safeDeparse(code[[i]]), " must be wrapped in brackets { }",
          call. = FALSE
        )
      }
    } else {
      # If not a call, we assume element i must be an object containing code.
      # We need to extract element i from the ...
      # Can do this by evaluating `..i`.
      out <- eval(str2lang(paste0("..", i)))
      # Check that the evaluated result is code and error if it isn't.
      if (is.call(out)) {
        if (out[[1]] != "{") {
          stop("Call ", safeDeparse(code[[i]]), " must be wrapped in brackets { }",
            call. = FALSE
          )
        }
        return(out)
      } else {
        stop("Object ", safeDeparse(code[[i]]), " does not contain valid code",
          call. = FALSE
        )
      }
    }
  })

  # Combine all the code chunks if more than one.
  # This could be done regardless of number of chunks, but possibly better
  # not to run this code unless absolutely necessary.
  if (length(code) > 1) {
    out <- embedListInRbracket(out)
    out <- removeExtraBrackets(out)
  } else {
    out <- out[[1]]
  }
  out
}
