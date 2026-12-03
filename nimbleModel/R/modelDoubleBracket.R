# Support for `model[[v]]`, `model[[v, as = T]]` and `model[[v, flex = TRUE]]`.
#
# `getVarIndsInfo` turns `v` (a string such as "beta" or "beta[2:5, 3]", or a
# varRange/nodeRange) into the information used for a block of a model variable:
# the variable name, an n x 2 integer matrix of [start, stop] index rows, and
# the number of dimensions of the block. nimble2 uses it in keyword-processed
# setup code for `model[[v]]`; the `[[` and `[[<-` methods below use it uncompiled.
#
# The index matrix follows the convention of nimble2's indicesList2matrix and
# nCompiler's make_STM_from_var_inds/rebind_STM_from_var_inds (R indices, i.e. from 1):
#   - [i, NA]:   a single index, which drops the dimension;
#   - [a, b]:    a range a:b, which keeps the dimension, even when a == b;
#   - [NA, NA]:  a blank index (all of the dimension), which keeps it;
#   - 0 rows:    the whole variable.
# Dropping follows the index range class exactly: an indexRangeScalar drops its
# dimension and an indexRangeSequence keeps it (so `beta[3:3, 2]` has one dimension).
# Only blocks are supported. Other index sets are errors that point to `values()`.

doubleBracketBlockError <- function(what) {
  stop("model[[v]] supports only a whole variable or a contiguous block of one ",
    "(such as `beta[2:5, 3]`), but got ", what, ". ",
    "For other sets of nodes or elements, use `values()`.",
    call. = FALSE
  )
}

# Index rows from one indexRange that covers a single index slot.
indexRangeToIndsRow <- function(ir) {
  if (inherits(ir, "indexRangeMatrixClass")) {
    # A contiguous set of single indices, such as from c(2, 3, 4), is a sequence.
    ir <- ir$toSequence()
  }
  if (inherits(ir, "indexRangeScalarClass")) {
    return(c(ir$value, NA))
  }
  if (inherits(ir, "indexRangeSequenceClass")) {
    if (ir$end == .Machine$integer.max) {
      doubleBracketBlockError("an index range with no fixed end (from dynamic indexing)")
    }
    return(c(ir$start, ir$end))
  }
  NULL
}

#' Variable name and block indices for `model[[v]]`
#'
#' @param v A string such as `"beta"` or `"beta[2:5, 3]"`, or a varRange or nodeRange.
#' @param model Optional model. If given, the number of indices and their bounds are
#'   checked against the variable, and `nDim` is determined for a whole variable.
#' @return A list with `varName` (character), `inds` (an n x 2 integer matrix of
#'   [start, stop] rows, with NA stop for a dropped dimension, [NA, NA] for a blank
#'   index, and 0 rows for the whole variable) and `nDim` (the number of dimensions
#'   of the block; NA for a whole variable when `model` is not given).
#' @export
getVarIndsInfo <- function(v, model = NULL) {
  if (inherits(v, "varRangeClass")) {
    varName <- v$varName
    if (v$isNone()) {
      inds <- NULL
    } else {
      nSlots <- length(v$indexSlotToRange)
      inds <- matrix(NA_integer_, nrow = nSlots, ncol = 2)
      for (r in seq_along(v$indexRanges)) {
        slots <- v$rangeToIndexSlot[[r]]
        row <- if (length(slots) == 1) indexRangeToIndsRow(v$indexRanges[[r]]) else NULL
        if (is.null(row)) doubleBracketBlockError(paste0("`", v$toChar(), "`"))
        inds[slots, ] <- as.integer(row)
      }
    }
  } else if (is.character(v)) {
    if (length(v) != 1) {
      stop("model[[v]] needs a single variable or block, but `v` has length ", length(v), ".", call. = FALSE)
    }
    expr <- parse(text = v, keep.source = FALSE)[[1]]
    if (is.name(expr)) {
      varName <- as.character(expr)
      inds <- NULL
    } else {
      if (!is.call(expr) || !identical(expr[[1]], as.name("[")) || !is.name(expr[[2]])) {
        stop("model[[v]]: `", v, "` is not a variable name or an indexed variable name.", call. = FALSE)
      }
      varName <- as.character(expr[[2]])
      indExprs <- as.list(expr)[-c(1, 2)]
      inds <- matrix(NA_integer_, nrow = length(indExprs), ncol = 2)
      for (i in seq_along(indExprs)) {
        # Check for a blank before assigning, since a variable holding the empty symbol is "missing".
        if (identical(indExprs[[i]], quote(expr = ))) next # blank: [NA, NA]
        ir <- try(newIndexRange(indExprs[[i]], sort = FALSE), silent = TRUE)
        row <- if (inherits(ir, "try-error") || is.null(ir)) NULL else indexRangeToIndsRow(ir)
        if (is.null(row)) doubleBracketBlockError(paste0("`", v, "`"))
        inds[i, ] <- as.integer(row)
      }
    }
  } else if (is.list(v)) {
    stop("model[[v]] needs a single variable or block, not a list. ",
      "For several nodes or blocks, use `values()`.",
      call. = FALSE
    )
  } else {
    stop("model[[v]]: `v` must be a string or a varRange/nodeRange.", call. = FALSE)
  }
  if (is.null(inds)) inds <- matrix(0L, nrow = 0, ncol = 2)

  nDropped <- sum(!is.na(inds[, 1]) & is.na(inds[, 2]))
  nDim <- if (nrow(inds)) nrow(inds) - nDropped else NA_integer_
  if (!is.null(model)) {
    varInfo <- model$modelDef$varInfo[[varName]]
    if (is.null(varInfo)) {
      stop("model[[v]]: `", varName, "` is not a variable in the model.", call. = FALSE)
    }
    if (nrow(inds)) {
      if (nrow(inds) != varInfo$nDim) {
        stop("model[[v]]: `", varName, "` has ", varInfo$nDim, " dimension(s), but ",
          nrow(inds), " indices were given.",
          call. = FALSE
        )
      }
      if (any(inds > rep(varInfo$maxs, 2), na.rm = TRUE)) {
        stop("model[[v]]: indices for `", varName, "` are out of bounds (sizes ",
          paste(varInfo$maxs, collapse = ", "), ").",
          call. = FALSE
        )
      }
    } else {
      nDim <- varInfo$nDim
    }
  }
  list(varName = varName, inds = inds, nDim = as.integer(nDim))
}

# R index arguments (for `[` and `[<-`) from an index matrix.
indsToIndexArgs <- function(inds) {
  lapply(seq_len(nrow(inds)), function(i) {
    if (is.na(inds[i, 1])) {
      quote(expr = ) # blank
    } else if (is.na(inds[i, 2])) {
      inds[i, 1]
    } else {
      inds[i, 1]:inds[i, 2]
    }
  })
}

# Extract a block of a variable's value, dropping exactly the dimensions with single indices.
getVarBlock <- function(value, inds) {
  if (!nrow(inds)) {
    return(value)
  }
  block <- do.call(`[`, c(list(value), indsToIndexArgs(inds), list(drop = FALSE)))
  keptDims <- dim(block)[!(!is.na(inds[, 1]) & is.na(inds[, 2]))]
  if (length(keptDims) > 1) {
    dim(block) <- keptDims
    block
  } else {
    as.vector(block)
  }
}

# Is `v` a plain name, with no indexing, for the fast path to .subset2?
isPlainName <- function(v) {
  is.character(v) && length(v) == 1 && !grepl("[", v, fixed = TRUE)
}

# The uncompiled forms of model[[v]] (compiled forms are made by nimble2):
#   - model[[v]]:              v is a name or block (string or varRange); the
#                              block's value, dropping single-index dimensions.
#   - model[[v, as = T]]:      the block's value viewed as type T, as by nAs().
#   - model[[v, flex = TRUE]]: v must be a name with no indexing; the variable's value.
# A plain name with no other arguments goes straight to the field, as for any R6 object.

#' @export
`[[.modelBase_nClass` <- function(x, i, ..., as, flex = FALSE) {
  if (missing(as) && isFALSE(flex) && isPlainName(i)) {
    return(.subset2(x, i))
  }
  if (...length()) stop("model[[v]]: unexpected arguments.", call. = FALSE)
  if (!missing(as)) {
    if (!missing(flex) && isFALSE(flex)) {
      stop("model[[v, as = T]] cannot be used with flex = FALSE (`as` implies flex = TRUE).", call. = FALSE)
    }
    info <- getVarIndsInfo(i, x)
    block <- getVarBlock(.subset2(x, info$varName), info$inds)
    return(eval(substitute(nAs(BLOCK, TYPE), list(BLOCK = block, TYPE = substitute(as)))))
  }
  if (isTRUE(flex)) {
    checkFlexDoubleBracketV(i)
    return(.subset2(x, i))
  }
  info <- getVarIndsInfo(i, x)
  getVarBlock(.subset2(x, info$varName), info$inds)
}

#' @export
`[[<-.modelBase_nClass` <- function(x, i, ..., as, flex = FALSE, value) {
  if (missing(as) && isFALSE(flex) && isPlainName(i)) {
    assign(i, value, envir = x)
    return(invisible(x))
  }
  if (...length()) stop("model[[v]] <- value: unexpected arguments.", call. = FALSE)
  if (!missing(as)) {
    if (!missing(flex) && isFALSE(flex)) {
      stop("model[[v, as = T]] <- value cannot be used with flex = FALSE (`as` implies flex = TRUE).", call. = FALSE)
    }
    info <- getVarIndsInfo(i, x)
    # View the block as type T (checking that value conforms), then write it back.
    asEnv <- new.env()
    asEnv$block <- getVarBlock(.subset2(x, info$varName), info$inds)
    asEnv$value <- value
    eval(substitute(nAs(block, TYPE) <- value, list(TYPE = substitute(as))), envir = asEnv)
    value <- asEnv$block
  } else if (isTRUE(flex)) {
    checkFlexDoubleBracketV(i)
    assign(i, value, envir = x)
    return(invisible(x))
  } else {
    info <- getVarIndsInfo(i, x)
  }
  if (!nrow(info$inds)) {
    assign(info$varName, value, envir = x)
  } else {
    varValue <- .subset2(x, info$varName)
    varValue <- do.call(`[<-`, c(list(varValue), indsToIndexArgs(info$inds), list(value = value)))
    assign(info$varName, varValue, envir = x)
  }
  invisible(x)
}

# For model[[v, flex = TRUE]], v is passed to nCompiler's obj[[name]], so it must be a name.
checkFlexDoubleBracketV <- function(v) {
  if (inherits(v, "varRangeClass") || (is.character(v) && length(v) == 1 && grepl("[", v, fixed = TRUE))) {
    stop("model[[v, flex = TRUE]] needs `v` to be a variable name with no indexing. ",
      "For a block, use model[[v, as = T]].",
      call. = FALSE
    )
  }
  if (!(is.character(v) && length(v) == 1)) {
    stop("model[[v, flex = TRUE]] needs `v` to be a single variable name.", call. = FALSE)
  }
}
