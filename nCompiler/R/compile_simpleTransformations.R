## Many cases handled here are simple replacements, e.g. ^ to pow.
## These could easily be done elsewhere, but it works cleanly to do them here.

####################################
## System to processSpecificCalls ##
####################################

compile_simpleTransformations <- function(code,
                                          symTab,
                                          auxEnv,
                                          opInfoName = "simpleTransformations",
                                          handlerEnv = simpleTransformationsEnv) {
  nErrorEnv$stateInfo <- paste0("handling ", opInfoName, " for ", code$name, ".")
  if (code$isName) {
    return(invisible())
  }
  if (code$isCall) {
    for (i in seq_along(code$args)) {
      if (inherits(code$args[[i]], "exprClass")) {
        compile_simpleTransformations(
          code$args[[i]],
          symTab,
          auxEnv,
          opInfoName,
          handlerEnv
        )
      }
    }

    opInfo <- check_cachedOpInfo(code, where = auxEnv$where, update = TRUE, allowFail = TRUE)
    handlingInfo <- getOperatorField(opInfo$opDef, opInfoName)
    # handlingInfo <- getOperatorDef(code$name, opInfoName)
    # opInfo <- getOperatorDef(code$name) #operatorDefEnv[[code$name]]
    # if(!is.null(opInfo)) {
    #   handlingInfo <- opInfo[[opInfoName]]
    if (!is.null(handlingInfo)) {
      handler <- handlingInfo[["handler"]]
      if (!is.null(handler)) {
        if (is.function(handler)) {
          handler(code, symTab, auxEnv, handlingInfo)
        } else {
          eval(call(handler, code, symTab, auxEnv, handlingInfo),
            envir = handlerEnv
          )
        }
      }
    }
    # }
  }
  nErrorEnv$stateInfo <- character()
  invisible(NULL)
}

simpleTransformationsEnv <- new.env()
simpleTransformationsEnv$.debug <- FALSE

inSimpleTransformationsEnv <- function(expr) {
  expr <- substitute(expr)
  eval(expr, envir = simpleTransformationsEnv)
}

inSimpleTransformationsEnv(
  RateScaleDist <-
    function(code, symTab, auxEnv, info) {
      rate_missing <- isTRUE("rate" %in% code$aux$provided_as_missing)
      scale_missing <- isTRUE("scale" %in% code$aux$provided_as_missing)
      if (!rate_missing && !scale_missing) {
        stop(exprClassProcessingErrorMsg(
          code,
          "Distribution must have either rate or scale argument, not both."
        ), call. = FALSE)
      }
      # If neither is provided, both are 1, so use whichever parameterization
      # avoids an inversion on the C++ side (given in info$default).
      if (rate_missing && scale_missing) {
        rate_missing <- !identical(info$default, "rate")
      }
      if (!rate_missing) {
        code$name <- paste0(code$name, "_rate")
        removeArg(code, "scale", allow_missing = TRUE)
      } else {
        code$name <- paste0(code$name, "_scale")
        removeArg(code, "rate", allow_missing = TRUE)
      }
    }
)

## for min(V), no change.  for min(v1, v2), change to pairmin(v1, v2)
inSimpleTransformationsEnv(
  minMax <-
    function(code, symTab, auxEnv, info) {
      if (length(code$args) == 2) code$name <- paste0("pair", code$name)
    }
)

## Used e.g. for invisible(foo(x)) --> foo(x)
inSimpleTransformationsEnv(
  RemoveLayer <-
    function(code, symTab, auxEnv, info) {
      removeExprClassLayer(code)
    }
)

inSimpleTransformationsEnv(
  replace <-
    function(code, symTab, auxEnv, info) {
      repl <- info$replacement
      if (is.null(repl)) {
        stop(
          paste0(
            "No valid replacement for ",
            code$name
          ),
          call. = FALSE
        )
      }
      code$name <- repl
    }
)

inSimpleTransformationsEnv(
  replaceAndNormalize <-
    function(code, symTab, auxEnv, info) {
      repl <- info$replacement
      if (is.null(repl)) {
        stop(
          paste0(
            "No valid replacement for ",
            code$name
          ),
          call. = FALSE
        )
      }
      code$name <- repl
      compile_normalizeCalls(code, symTab, auxEnv)
    }
)

inSimpleTransformationsEnv(
  ## for(i in seq_along(x)) becomes for(i in 1L:length(x)), as in nimble.
  ## This is equivalent only as a for-loop range (where 1:0 gives no iterations in C++),
  ## so other uses are an error.
  SeqAlong <-
    function(code, symTab, auxEnv, info) {
      caller <- code$caller
      if (!(inherits(caller, "exprClass") && isTRUE(caller$name == "for") &&
        isTRUE(code$callerArgID == 2))) {
        stop(exprClassProcessingErrorMsg(
          code,
          "seq_along is supported only as a for-loop range, as in for(i in seq_along(x))."
        ), call. = FALSE)
      }
      newExpr <- nParse(quote(1L:length(X)))
      setArg(newExpr$args[[2]], 1, code$args[[1]])
      setArg(caller, 2, newExpr)
      compile_normalizeCalls(newExpr, symTab, auxEnv)
      invisible(NULL)
    }
)

inSimpleTransformationsEnv(
  Literal <-
    function(code, symTab, auxEnv, info) {
      if (!is.null(code$aux$compileArgs$text)) {
        code$aux$compileArgs$text <- eval(code$aux$compileArgs$text, envir = auxEnv$closure)
      }
    }
)
inSimpleTransformationsEnv(
  CheckOpAssignment <-
    function(code, symTab, auxEnv, info) {
      arg1 <- code$args[[1]]
      arg1_opInfo <- check_cachedOpInfo(arg1, where = auxEnv$where, update = TRUE, allowFail = TRUE)
      arg1_useOpAssign <- isTRUE(arg1_opInfo$opDef$useOpAssign)
      if (!arg1_useOpAssign) {
        return(invisible(NULL))
      }

      if (isTRUE(arg1$isCall)) {
        # change `<-`(length(x), 5) to `length<-`(x, 5)
        name <- arg1$name


        assign_name <- paste0(name, "<-")
        code$name <- assign_name
        arg2 <- code$args[[2]]
        arg1names <- names(arg1$args)
        code$args <- list() # rebuild from scratch
        for (i in seq_along(arg1$args)) {
          insertArg(code, i, arg1$args[[i]], arg1names[i])
        }
        insertArg(code, length(code$args) + 1, arg2, "value")
        compile_normalizeCalls(code, symTab, auxEnv)
      }
    }
)

inSimpleTransformationsEnv(
  EvalDrop <-
    function(code, symTab, auxEnv, info) {
      # The drop argument to brackets has weird behavior in R
      # It is TRUE unless it is FALSE, "FALSE", or "F", or 0
      # These are all results from as.logical.
      # NA and NaN result in TRUE, so we go through isFALSE.
      drop_arg <- code$aux$compileArgs$drop
      drop_arg <- eval(drop_arg, envir = auxEnv$where)
      drop_arg <- as.logical(drop_arg)
      drop_arg <- !isFALSE(drop_arg)
      code$aux$compileArgs$drop <- drop_arg
    }
)

inSimpleTransformationsEnv(
  Switch <- function(code, symTab, auxEnv, handlingInfo) {
    if (length(code$args) < 2) stop("nSwitch must have at least 2 arguments: the value to check and at least one option.")
    IDs <- code$aux$compileArgs$IDs
    if (is.null(IDs)) {
      IDs <- 1:(length(code$args) - 1)
    } else {
      IDs <- eval(IDs, envir = auxEnv$where)
    }
    if (!is.numeric(IDs)) stop("IDs for nSwitch must be numeric.")
    if (length(IDs) != length(code$args) - 1) stop("Number of IDs for nSwitch must match the number of options.")
    code$aux$compileArgs$IDs <- IDs
    if (code$caller$name != "{") stop("nSwitch can not be used within an expression. It does not return anything.")
  }
)

inSimpleTransformationsEnv(
  EvalCompileArgs <- function(code, symTab, auxEnv, info) {
    for (argname in names(code$aux$compileArgs)) {
      evaled_arg <- eval(code$aux$compileArgs[[argname]], envir = auxEnv$where)
      code$aux$compileArgs[[argname]] <- evaled_arg
    }
  }
)

inSimpleTransformationsEnv(
  SetSize <- function(code, symTab, auxEnv, handlingInfo) {
    iDotsArgs <- which(names(code$args) == "")
    if (length(iDotsArgs) == 0) {
      stop(exprClassProcessingErrorMsg(
        code,
        'setSize is missing size argument(s), which should be provided in "...".'
      ), call. = FALSE)
    }
    if (length(iDotsArgs) == 1) {
      names(code$args)[iDotsArgs] <- "size"
    } else if (length(iDotsArgs) > 1) {
      newExpr <- nParse(quote(nC()))
      for (i in seq_along(iDotsArgs)) {
        insertArg(newExpr, ID = i, value = code$args[[iDotsArgs[i]]])
      }
      setArg(code, ID = iDotsArgs[1], value = newExpr)
      names(code$args)[iDotsArgs[1]] <- "size"
      for (i in length(iDotsArgs):2) {
        removeArg(code, ID = iDotsArgs[i])
      }
    }
    # fill over-rides fillZeros (which is for backward compatibility)
    # if fill is missing, replace it will fillZeros (which has a default).
    if (isTRUE("fill" %in% code$aux$provided_as_missing)) {
      setArg(code, "fill", code$args$fillZeros, add = TRUE)
    }
    removeArg(code, "fillZeros", allow_missing = TRUE)
    # obj over-rides numObj (which is for backward compatibility)
    # if obj is missing, replace it will numObj.
    if (isTRUE("obj" %in% code$aux$provided_as_missing)) {
      if (isTRUE("numObj" %in% code$aux$provided_as_missing)) {
        stop(exprClassProcessingErrorMsg(
          code,
          "setSize is missing required obj argument"
        ), call. = FALSE)
      }
      setArg(code, "obj", code$args$numObj, add = TRUE)
    }
    removeArg(code, "numObj", allow_missing = TRUE)
    # presence of value sets fill to TRUE.
    if (!isTRUE("value" %in% code$aux$provided_as_missing)) {
      code$args$fill <- literalLogicalExpr(TRUE)
    }
    # If this final processed order is ever changed,
    # it needs to be changed in the LengthAssign handler
    # for labelAbstractTypes too.
    exprClass_put_args_in_order(
      function(obj, size, copy, fill, value) {},
      code,
      insertDefaults = FALSE
    )
  }
)

# Not used, as we have custom `is_na{,n}` for early stopping efficiency.
inSimpleTransformationsEnv(
  any_na <-
    function(code, symTab, auxEnv, info) {
      code$name <- sub("any_", "is_", code$name)
      wrapInExprClass(code, "any")
    }
)
