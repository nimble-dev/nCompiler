## Each operator will have a list of information for each compiler stage.
## The information for each stage will be a list.

## Check in which handlers below returnTypeCode is actually used

returnTypeCodes <- list(
  AD = 1L,
  double = 2L,
  integer = 3L,
  logical = 4L,
  promote = 5L,
  promoteToDoubleOrAD = 6L,
  promoteNoLogical = 7L,
  character = 8L,
  characterOrPromote = 9L,
  characterOrPromoteToDoubleOrAD = 10L,
  characterOrPromoteNoLogical = 11L
)

returnTypeString2Code <- function(returnTypeString) {
  if (is.character(returnTypeString)) {
    do.call("switch", c(list("double"), returnTypeCodes))
  } else {
    returnTypeString
  }
}

returnTypeCode2String <- function(returnTypeCode) {
  if (is.numeric(returnTypeCode)) {
    names(returnTypeCodes)[returnTypeCode]
  } else {
    returnTypeCode
  }
}

operatorDefEnv <- new.env(parent = emptyenv())
operatorDefUserEnv <- new.env(parent = operatorDefEnv)

getHandlerEnv <- function(stage) {
  switch(stage,
    simpleTransformations = simpleTransformationsEnv,
    processAD = processADenv,
    labelAbstractTypes = labelAbstractTypesEnv,
    normalizeCalls = normalizeCallsEnv, # not really a handler environment
    generateCpp = genCppEnv,
    finalTransformations = finalTransformationsEnv,
    eigenImpl = eigenizeEnv,
    NULL
  )
}

#' @export
registerOpDef <- function(opDefs, modify = TRUE, replaceEnv = TRUE) {
  opNames <- names(opDefs)
  if (is.null(opNames)) {
    stop("opDef must be a named list, with names that are the operator names.")
  }
  for (i in seq_along(opDefs)) {
    opName <- opNames[i]
    currentOpDef <- opDefs[[opName]]
    if (isTRUE(replaceEnv)) {
      for (field in names(currentOpDef)) {
        if (is.list(currentOpDef[[field]])) {
          handler <- currentOpDef[[field]][["handler"]]
          if (is.function(handler)) {
            handlerEnv <- getHandlerEnv(field)
            if (!is.null(handlerEnv)) {
              environment(handler) <- handlerEnv
              currentOpDef[[field]][["handler"]] <- handler
            }
          }
        }
      }
    }
    if (isTRUE(modify)) {
      existingOpDef <- getOperatorDef(opName)
      if (!is.null(existingOpDef)) {
        for (field in names(currentOpDef)) {
          existingOpDef[[field]] <- currentOpDef[[field]]
        }
        currentOpDef <- existingOpDef
      }
    }
    operatorDefUserEnv[[opName]] <- currentOpDef
  }
}

#' @export
deregisterOpDef <- function(names) {
  if (!isTRUE(is.character(names))) names <- ls(names, all.names = TRUE) # in case an env or list is passed in as names.
  suppressWarnings(rm(list = names, envir = operatorDefUserEnv))
}

## Utility for assigning multiples
assignOperatorDef <- function(ops, def) {
  for (op in ops) {
    operatorDefEnv[[op]] <- def
  }
}

updateOperatorDef <- function(ops, field, subfield = NULL, val) {
  for (op in ops) {
    if (is.null(subfield)) {
      operatorDefEnv[[op]][[field]] <- val
    } else {
      operatorDefEnv[[op]][[field]][[subfield]] <- val
    }
  }
}

getOperatorField <- function(opDef, field = NULL, subfield = NULL) {
  if (is.null(opDef)) {
    return(NULL)
  }
  if (is.null(field)) {
    return(opDef)
  }
  if (is.null(opDef[[field]])) {
    return(NULL)
  }
  if (is.null(subfield)) {
    return(opDef[[field]])
  }
  opDef[[field]][[subfield]]
}

#' @export
getOperatorDef <- function(op, field = NULL, subfield = NULL) {
  opDef <- get0(op, envir = operatorDefUserEnv)
  #  opDef <- operatorDefEnv[[op]]
  if (is.null(opDef)) {
    return(NULL)
  }
  getOperatorField(opDef, field, subfield)
}

assignOperatorDef(
  "ETaccess",
  list(
    matchDef = function(obj, copy = FALSE) {},
    compileArgs = "copy",
    simpleTransformations = list(
      handler = "EvalCompileArgs"
    ),
    labelAbstractTypes = list(
      handler = "ETaccess"
    ),
    cppOutput = list(
      handler = "ETaccess"
    )
  )
)

assignOperatorDef(
  "nCppVec",
  list(
    matchDef = function(type, length) {},
    compileArgs = c("type"),
    labelAbstractTypes = list(
      handler = "nCppVec"
    ),
    cppOutput = list(
      handler = "nCppVec"
    )
  )
)

nCompiler:::assignOperatorDef(
  # A dummy to have something non-null during update_cachedOpInfo during compile_normalizeCalls
  "nClassBuilder",
  list()
)

assignOperatorDef(
  "nFunctionRef",
  list(
    cppOutput = list(handler = "Generic_nClass_method_ref")
  )
)

assignOperatorDef(
  "nFunction_default", # This is used for non-method nFunctions in normalizeCalls and for any (including method) nFunctions after normalizeCalls
  list(
    labelAbstractTypes = list(
      handler = "nFunction_or_method_call"
    ),
    eigenImpl = list(
      handler = "nFunction_call"
    ),
    #   normalizeCalls = list(
    #      handler = 'nFunction_or_method_call'),
    cppOutput = list(
      handler = "Generic_nFunction"
    )
  )
)

assignOperatorDef(
  "custom_default",
  list(
    labelAbstractTypes = list(
      handler = "custom_call"
      # May use nFunction field.
    ),
    cppOutput = list(
      handler = "AsIs"
    )
  )
)

assignOperatorDef(
  "DEBUG_LAT",
  list(
    labelAbstractTypes = list(
      handler = "DEBUG"
    )
  )
)

assignOperatorDef(
  "DEBUG_EIGEN",
  list(
    labelAbstractTypes = list(
      handler = "SKIP"
    ),
    eigenImpl = list(
      beforeHandler = "DEBUG_START",
      handler = "DEBUG_END"
    )
  )
)

assignOperatorDef(
  c("dim"),
  list(
    labelAbstractTypes = list(
      handler = "dim"
    ),
    cppOutput = list(
      handler = "dim"
    )
  )
)

assignOperatorDef( # c()
  c("nC"),
  list(
    labelAbstractTypes = list(
      handler = "nC",
      return_nDim = 1,
      returnTypeCode = returnTypeCodes$promote
    ),
    eigenImpl = list(
      handler = "nC"
    )
  )
)

assignOperatorDef(
  c("construct_new_nClass"),
  list(
    cppOutput = list(
      handler = "nClass_constructor"
    )
  )
)

assignOperatorDef(
  c("nAD", "nNumeric", "nInteger", "nLogical", "nCharacter"),
  list(
    matchDef = function(length = 0, value = 0, init = TRUE, fillZeros = TRUE, recycle = TRUE) {},
    labelAbstractTypes = list(
      handler = "InitData",
      return_nDim = 1
    ),
    eigenImpl = list(
      handler = "TensorCreation"
    )
  )
)
assignOperatorDef(
  c("nMatrix"),
  list(
    matchDef = function(value = 0, nrow = NA, ncol = NA, init = TRUE, fillZeros = TRUE, recycle = TRUE, type = "double") {},
    compileArgs = c("type"),
    labelAbstractTypes = list(
      handler = "InitData",
      returnTypeCode = returnTypeCodes$promote
    ),
    eigenImpl = list(
      handler = "TensorCreation"
    )
  )
)
assignOperatorDef(
  c("nArray"),
  list(
    matchDef = function(value = 0, dim, init = TRUE, fillZeros = TRUE, recycle = TRUE, nDim, type = "double") {},
    compileArgs = c("type", "nDim"),
    labelAbstractTypes = list(
      handler = "InitData",
      returnTypeCode = returnTypeCodes$promote
    ),
    eigenImpl = list(
      handler = "TensorCreation"
    )
  )
)
updateOperatorDef(
  "nAD",
  "labelAbstractTypes", "returnTypeCode", returnTypeCodes$AD
)
updateOperatorDef(
  "nNumeric",
  "labelAbstractTypes", "returnTypeCode", returnTypeCodes$double
)
updateOperatorDef(
  "nInteger",
  "labelAbstractTypes", "returnTypeCode", returnTypeCodes$integer
)
updateOperatorDef(
  "nLogical",
  "labelAbstractTypes", "returnTypeCode", returnTypeCodes$logical
)
updateOperatorDef(
  "nCharacter",
  "labelAbstractTypes", "returnTypeCode", returnTypeCodes$character
)
assignOperatorDef(
  "type_is",
  list(
    matchDef = function(type, value) {},
    compileArgs = c("type"),
    help = 'type_is("integerVector", foo(x)) declares that foo(x) return an integer vector (or any valid type declaration including e.g. quote(integerVector())).',
    labelAbstractTypes = list(
      handler = "type_is"
    )
  )
)

assignOperatorDef(
  # Note that nAs<- is supported but does not need
  # separate assignment op handlers. Hence
  # we do not have useAssignOp = TRUE.
  "nAs",
  list(
    matchDef = function(object, type) {},
    compileArgs = c("type"),
    help = 'as(object, type) (or nAs(object, type)) uses "object" as if it is of type "type", where the type is limited to basic types.',
    labelAbstractTypes = list(
      handler = "As"
    ),
    eigenImpl = list(
      handler = "As"
    ),
    cppOutput = list(
      handler = "As"
    )
  )
)

assignOperatorDef(
  c("if", "while"),
  list(
    labelAbstractTypes = list(
      handler = "recurse_labelAbstractTypes"
    ),
    cppOutput = list(
      handler = "IfOrWhile"
    )
  )
)

assignOperatorDef(
  c("which"),
  list(
    labelAbstractTypes = list(
      handler = "Which"
    ),
    eigenImpl = list(
      handler = "Which"
    )
  )
)

assignOperatorDef(
  c("for"),
  list(
    labelAbstractTypes = list(
      handler = "For"
    ),
    cppOutput = list(
      handler = "For"
    )
  )
)

assignOperatorDef(
  c("parallel_for"),
  list(
    labelAbstractTypes = list(
      handler = "ParallelFor"
    ),
    finalTransformations = list(
      handler = "ParallelFor"
    ) ## Creates GeneralFor in the parallel_loop_body class
  )
)

assignOperatorDef(
  c("parallel_reduce"),
  list(
    labelAbstractTypes = list(
      handler = "ParallelReduce"
    ),
    finalTransformations = list(
      handler = "ParallelReduce"
    )
  )
)

assignOperatorDef(
  c("GeneralFor"),
  list(
    cppOutput = list(
      handler = "GeneralFor"
    )
  )
)

assignOperatorDef(
  c("nRep"),
  list(
    matchDef = function(x, times, length.out, each) {},
    labelAbstractTypes = list(
      handler = "VectorReturnType",
      returnTypeCode = returnTypeCodes$characterOrPromote
    ),
    eigenImpl = list(
      handler = "Rep"
    )
  )
)

assignOperatorDef(
  c(":"),
  list(
    labelAbstractTypes = list(
      handler = "Colon"
    ),
    eigenImpl = list(
      handler = "Colon"
    )
  )
)

assignOperatorDef(
  c("nSeq"),
  list(
    matchDef = function(from, to, by, length.out) {},
    labelAbstractTypes = list(
      handler = "Seq"
    ),
    eigenImpl = list(
      handler = "Seq" # ,
      #      i1 = literalIntegerExpr(1), # see compile_zzz_operatorLists.R, where there are added after the relevant definitions
      #      d1 = literalDoubleExpr(1)
    )
  )
)

assignOperatorDef(
  c("("),
  list(
    labelAbstractTypes = list(
      handler = "UnaryCwise"
    ),
    cppOutput = list(
      handler = "Paren"
    )
  )
)

assignOperatorDef(
  c("["),
  list(
    matchDef = function(x, i, j, ..., drop = TRUE) {},
    useOpAssign = TRUE,
    compileArgs = c("drop"),
    isGeneric = TRUE,
    simpleTransformations = list(
      handler = "EvalDrop"
    ),
    labelAbstractTypes = list(
      handler = "Bracket"
    ),
    eigenImpl = list(
      handler = "Bracket"
    ), ## converts `[` to `index[`
    cppOutput = list(
      handler = "IndexingBracket"
    ) ## needed for generated code such as for AD.
  )
)

assignOperatorDef(
  c("[<-"),
  list(
    matchDef = function(x, i, j, ..., drop = TRUE, value) {},
    compileArgs = c("drop"),
    isGeneric = TRUE,
    simpleTransformations = list(
      handler = "EvalDrop"
    ),
    labelAbstractTypes = list(
      handler = "Bracket",
      isAssign = TRUE
    ),
    eigenImpl = list(
      handler = "Bracket",
      isAssign = TRUE
    ), ## converts `[` to `index[` or `index(`
    cppOutput = list(
      handler = "IndexingBracket"
    ) ## needed for generated code such as for AD.
  )
)

assignOperatorDef(
  c("[["),
  list(
    # There are not currently uses with multiple indices
    matchDef = function(x, i) {},
    useOpAssign = TRUE,
    isGeneric = TRUE,
    labelAbstractTypes = list(
      handler = "DoubleBracket"
    ),
    # eigenImpl = list(
    #   handler = 'Bracket',
    #   ),
    cppOutput = list(
      handler = "IndexingBracket"
    ) # generates to single bracket for C++
  )
)

assignOperatorDef(
  c("[[<-"),
  list(
    # There are not currently uses with multiple indices
    matchDef = function(x, i, value) {},
    isGeneric = TRUE,
    labelAbstractTypes = list(
      handler = "DoubleBracket",
      isAssign = TRUE
    ),
    eigenImpl = list(
      handler = "revert_OpAssign"
    ) # ,
    #      isAssign = TRUE),
    # cppOutput will go back to `[[` opDef after reverse_OpAssign
    #    cppOutput = list(
    #      handler = 'IndexingBracket') # generates to single bracket for C++
  )
)

assignOperatorDef(
  c("index["),
  list(
    cppOutput = list(
      handler = "IndexingBracket"
    )
  )
)

assignOperatorDef(
  c("index("),
  list(
    cppOutput = list(
      handler = "IndexingParen"
    )
  )
)

assignOperatorDef(
  c("IndexByScalar"),
  list(
    cppOutput = list(handler = "IndexByScalar")
  )
)

assignOperatorDef(
  c("IndexByVec"),
  list(
    cppOutput = list(handler = "IndexByVec")
  )
)

assignOperatorDef(
  c("IndexBySeqs"),
  list(
    cppOutput = list(handler = "IndexBySeqs")
  )
)

assignmentOperators <- c("<-", "<<-", "=")

assignOperatorDef(
  assignmentOperators,
  list(
    simpleTransformations = list(
      handler = "CheckOpAssignment"
    ),
    labelAbstractTypes = list(
      handler = "Assign"
    ),
    eigenImpl = list(
      beforeHandler = "Assign_Before",
      handler = "Assign"
    ),
    cppOutput = list(
      handler = "Assign",
      cppString = " = "
    )
  )
)

assignOperatorDef(
  "return",
  list(
    labelAbstractTypes = list(
      handler = "Return"
    ),
    eigenImpl = list(
      handler = "Return"
    ),
    cppOutput = list(
      handler = "Return"
    )
  )
)

assignOperatorDef(
  "::",
  list(cppOutput = list(handler = "MidOperator"))
)

assignOperatorDef(
  "$",
  list(
    isGeneric = TRUE,
    labelAbstractTypes = list(
      handler = "DollarSign"
    )
  )
)

assignOperatorDef(
  "MethodCall",
  list(
    help = "MethodCall(A, foo(x)) is the parsed representation of A$foo(x), for internal use only.",
    labelAbstractTypes = list(
      handler = "MethodCall"
    ),
    cppOutput = list(
      handler = "MethodCall"
    )
  )
)

assignOperatorDef(
  "chainedCall",
  list(
    labelAbstractTypes = list(
      handler = "ChainedCall"
    ),
    cppOutput = list(
      handler = "ChainedCall"
    )
  )
)

assignOperatorDef(
  c("+", "-"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryUnaryCwise",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    eigenImpl = list(
      handler = "cWiseAddSub",
      replacements = list(
        "+" = list(
          "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::plus>",
          "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::plus>"
        ),
        "-" = list(
          "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::minus>",
          "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::minus>"
        )
      )
    ),
    cppOutput = list(
      handler = "BinaryOrUnary"
    )
  )
)

assignOperatorDef(
  c("inprod"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryReduction"
    ),
    eigenImpl = list(
      handler = "BinaryReduction"
    )
  )
)

assignOperatorDef(
  c("min", "max"),
  list(
    simpleTransformations = list(
      handler = "minMax"
    ),
    labelAbstractTypes = list(
      handler = "UnaryReduction",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    eigenImpl = list(
      handler = "Reduction",
      removeForScalar = TRUE,
      method = TRUE
    ),
    cppOutput = list()
  )
)
updateOperatorDef("max", "cppOutput", "cppString", "maximum")
updateOperatorDef("min", "cppOutput", "cppString", "minimum")

assignOperatorDef(
  "invisible",
  list(
    simpleTransformations = list(
      handler = "RemoveLayer"
    )
  )
)

assignOperatorDef(
  c("pairmin", "pairmax"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwise",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    cppOutput = list()
  )
)
updateOperatorDef("pairmax", "cppOutput", "cppString", "std::max")
updateOperatorDef("pairmin", "cppOutput", "cppString", "std::min")

assignOperatorDef(
  c("pmin", "pmax"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwise",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    eigenImpl = list(
      handler = "cWiseBinary",
      method = TRUE
    ),
    cppOutput = list()
  )
)
updateOperatorDef("pmax", "cppOutput", "cppString", "cwiseMax")
updateOperatorDef("pmin", "cppOutput", "cppString", "cwiseMin")

assignOperatorDef(
  "eigencast",
  list(
    help = "eigencast(A, type) is for A.cast<type>().",
    cppOutput = list(
      handler = "EigenCast"
    )
  )
)

assignOperatorDef(
  "nEval_",
  list(
    help = "nEval_(A, type) is for forcing evaluation of A before assignment in x <- A, needed to fix aliasing if A is an expression containing parts of x",
    cppOutput = list(
      handler = "nEval_"
    )
  )
)


assignOperatorDef(
  "scalarcast", # Ensure that an argument produces a scalar result, even for example from a 0-dimensional tensor. Currently for internal use only.
  list(
    help = "scalarcast(A, type) is for scalar_cast_<type>::cast(A).",
    compileArgs = c("type"),
    cppOutput = list(
      handler = "ScalarCast"
    )
  )
)

assignOperatorDef( ## Used only for diag(x); could it use eigencast instead?
  "StaticCast",
  list(
    help = "StaticCast(A) is for static_cast<code$type>(A).",
    cppOutput = list(
      handler = "StaticCast"
    )
  )
)

assignOperatorDef(
  "->method",
  list(
    help = "->method(A, foo, b) is for A->foo(b)",
    cppOutput = list(
      handler = "PtrMethod"
    )
  )
)

assignOperatorDef(
  "->member",
  list(
    help = "->member(A, b) is for A->b",
    cppOutput = list(
      handler = "PtrMember"
    )
  )
)

assignOperatorDef(
  ".method",
  list(
    help = ".method(A, foo, b) is for A.foo(b)",
    cppOutput = list(
      handler = "Method"
    )
  )
)

assignOperatorDef(
  ".member",
  list(
    help = ".member(A, b) is for A.b",
    cppOutput = list(
      handler = "Member"
    )
  )
)

assignOperatorDef(
  c("nCpp", "cppLiteral"),
  list(
    matchDef = function(text, types) {},
    compileArgs = c("text", "types"),
    help = 'cppLiteral("x = y;") inserts x = y; directly into the C++ output.',
    simpleTransformations = list(handler = "Literal"),
    labelAbstractTypes = list(handler = "Literal"),
    cppOutput = list(handler = "Literal")
  )
)

assignOperatorDef(
  c("mean", "prod", "squaredNorm", "sum"),
  list(
    help = "Example help entry",
    labelAbstractTypes = list(
      handler = "UnaryReduction",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "Reduction",
      removeForScalar = TRUE,
      method = TRUE
    ),
    cppOutput = list(
      handler = "TensorReduction"
    )
  )
)

updateOperatorDef("squaredNorm", "eigenImpl", "removeForScalar", FALSE)

assignOperatorDef(
  c("nVar", "nSd"),
  list(
    help = "Example help entry",
    labelAbstractTypes = list(
      handler = "UnaryReduction",
      returnTypeCode = returnTypeCodes$double
    )
  )
)

assignOperatorDef(
  c("any_na", "any_nan"),
  list(
    help = "Example help entry",
    labelAbstractTypes = list(
      handler = "UnaryReduction",
      returnTypeCode = returnTypeCodes$logical
    )
  )
)

assignOperatorDef(
  c("all", "any"),
  list(
    help = "Example help entry",
    labelAbstractTypes = list(
      handler = "UnaryReduction",
      returnTypeCode = returnTypeCodes$logical
    ),
    eigenImpl = list(
      handler = "Reduction",
      noPromotion = TRUE,
      castLogical = TRUE,
      removeForScalar = TRUE,
      method = TRUE
    ),
    cppOutput = list()
  )
)

assignOperatorDef(
  c("exp", "lgamma", "log", "sqrt", "tanh"), # We had an 'rsqrt'.  What was the use case for it?
  list(
    help = "Example help entry",
    labelAbstractTypes = list(
      handler = "UnaryCwise",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "cWiseUnary",
      method = TRUE
    ),
    cppOutput = list()
  )
)

assignOperatorDef(
  c("abs", "cube", "square"),
  list(
    help = "Example help entry",
    labelAbstractTypes = list(
      handler = "UnaryCwise",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    eigenImpl = list(
      handler = "cWiseUnary",
      method = TRUE
    ),
    cppOutput = list(
      handler = "AsIs"
    )
  )
)

updateOperatorDef("cube", "eigenImpl", "scalarCall", "nc_cube")
updateOperatorDef("square", "eigenImpl", "scalarCall", "nc_square")

assignOperatorDef(
  c(
    "sin", "cos", "tan", "asin", "acos", "atan", "asinh", "acosh", "atanh",
    "logit", "ilogit", "expit", "probit", "iprobit", "phi", "cloglog",
    "icloglog", "ceiling", "floor", "round", "trunc", "gamma", "lgamma",
    "loggam", "log1p", "factorial", "lfactorial", "logfact", "cosh", "sinh",
    "nStep", "nIs_na", "nIs_nan"
  ),
  list(
    help = "cWiseUnary operators implemented via Tensor.unaryExpr",
    labelAbstractTypes = list(
      handler = "UnaryCwise",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "cWiseUnary_external",
      method = TRUE
    ),
    cppOutput = list(
      handler = "AsIs" # relevant only for scalar cases
    )
  )
)
updateOperatorDef(
  "nStep", "labelAbstractTypes", "returnTypeCode", returnTypeCodes$integer
)
updateOperatorDef(
  c("nIs_na", "nIs_nan"), "labelAbstractTypes", "returnTypeCode", returnTypeCodes$logical
)
updateOperatorDef("expit", "eigenImpl", "nameReplacement", "ilogit")
updateOperatorDef("phi", "eigenImpl", "nameReplacement", "iprobit")
updateOperatorDef("ceiling", "eigenImpl", "nameReplacement", "ceil")
updateOperatorDef("round", "eigenImpl", "nameReplacement", "nRound")
updateOperatorDef("trunc", "eigenImpl", "nameReplacement", "nTrunc")
updateOperatorDef("gamma", "eigenImpl", "nameReplacement", "gammafn")
updateOperatorDef("lgamma", "eigenImpl", "nameReplacement", "lgammafn")
updateOperatorDef("loggam", "eigenImpl", "nameReplacement", "lgammafn")
updateOperatorDef("logfact", "eigenImpl", "nameReplacement", "lfactorial")


## binaryMidLogicalOperatorsComparison
assignOperatorDef(
  c("==", "!=", "<=", ">=", "<", ">"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwiseLogical",
      returnTypeCode = returnTypeCodes$logical
    ),
    eigenImpl = list(
      handler = "cWiseBinaryLogical"
    ),
    cppOutput = list(
      handler = "MidOperator"
    )
  )
)

assignOperatorDef(
  c("!"),
  list(
    labelAbstractTypes = list(
      handler = "UnaryCwise",
      returnTypeCode = returnTypeCodes$logical
    ),
    eigenImpl = list(
      handler = "cWiseUnary_external",
      method = TRUE
    ),
    cppOutput = list(
      handler = "AsIs" # relevant only for scalar cases
    )
  )
)

assignOperatorDef(
  c("&", "|"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwiseLogical",
      returnTypeCode = returnTypeCodes$logical
    ),
    eigenImpl = list(
      handler = "cWiseBinaryLogicalAndOr"
    ),
    cppOutput = list(
      handler = "MidOperator"
    )
  )
)

updateOperatorDef("<=", "eigenImpl", "swapOp", ">=")
updateOperatorDef(">=", "eigenImpl", "swapOp", "<=")
updateOperatorDef("<", "eigenImpl", "swapOp", ">")
updateOperatorDef(">", "eigenImpl", "swapOp", "<")
updateOperatorDef("&", "cppOutput", "cppString", " && ")
updateOperatorDef("|", "cppOutput", "cppString", " || ")
updateOperatorDef("<=", "eigenImpl", "replacements", list(
  "<=" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::leq>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::leq>"
  )
))
updateOperatorDef(">=", "eigenImpl", "replacements", list(
  ">=" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::geq>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::geq>"
  )
))
updateOperatorDef("<", "eigenImpl", "replacements", list(
  "<" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::lt>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::lt>"
  )
))
updateOperatorDef(">", "eigenImpl", "replacements", list(
  ">" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::gt>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::gt>"
  )
))
updateOperatorDef("&", "eigenImpl", "replacements", list(
  "&" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::logical_and>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::logical_and>"
  )
))
updateOperatorDef("|", "eigenImpl", "replacements", list(
  "|" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::logical_or>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::logical_or>"
  )
))
updateOperatorDef("==", "eigenImpl", "replacements", list(
  "==" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::logical_eq>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::logical_eq>"
  )
))
updateOperatorDef("!=", "eigenImpl", "replacements", list(
  "!=" = list(
    "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::logical_neq>",
    "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::logical_neq>"
  )
))


assignOperatorDef(
  # This is for C++ Lambda expressions,
  # which may be generated as part of implementation
  # of some Eigen component-wise operations
  # or from callWithDefaults.
  "LambdaFun_",
  list(
    cppOutput = list(handler = "LambdaFun_")
  )
)

assignOperatorDef(
  # seq_along(x) is supported only as a for-loop range,
  # where it becomes 1L:length(x) during simpleTransformations.
  "seq_along",
  list(
    matchDef = function(along.with) {},
    simpleTransformations = list(handler = "SeqAlong")
  )
)

assignOperatorDef(
  # callWithDefaults({line1; ...; call}) runs lines (e.g. ones that set
  # temporaries for default argument values) and then the call,
  # whose value is the value of callWithDefaults. It can be used
  # within an expression. Each compiler stage handles the lines
  # as lines of a `{`. During finalTransformations it becomes an
  # immediately invoked C++ lambda.
  "callWithDefaults",
  list(
    matchDef = function(body) {},
    labelAbstractTypes = list(handler = "CallWithDefaults"),
    finalTransformations = list(handler = "CallWithDefaults")
  )
)

assignOperatorDef(
  c("/"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwise",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "cWiseMultDiv",
      replacements = list(
        "/" = list(
          "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::divide>",
          "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::divide>"
        )
      )
    ),
    cppOutput = list(
      handler = "MidOperator"
    )
  )
)

assignOperatorDef(
  c("*"),
  list(
    returnTypeHandling = list(
      code = returnTypeCodes$promoteNoLogical
    ),
    labelAbstractTypes = list(
      handler = "BinaryCwise",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    eigenImpl = list(
      handler = "cWiseMultDiv",
      replacements = list(
        "*" = list(
          "LHS" = "nCompiler::binaryOpReshapeLHS<nCompiler::product>",
          "RHS" = "nCompiler::binaryOpReshapeRHS<nCompiler::product>"
        )
      )
    ),
    cppOutput = list(
      handler = "MidOperator"
    )
  )
)

assignOperatorDef(
  c("^", "pow"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwise",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "cWiseByScalar", ## Eigen::Tensor requires the rhs of pow to be scalar
      method = TRUE
    ),
    cppOutput = list(
      # cppString = 'pow' # added to simple name changes below
    )
  )
)

assignOperatorDef(
  c("%%", "nc_mod"),
  list(
    labelAbstractTypes = list(
      handler = "BinaryCwise",
      returnTypeCode = returnTypeCodes$promoteNoLogical
    ),
    eigenImpl = list(
      ## Eigen::Tensor requires the rhs of % to be scalar
      handler = "cWiseByScalar",
      ## Backwards compatibility with nimble functionality
      allScalar = TRUE
    ),
    cppOutput = list(
      handler = "AsIs"
      ## cppString = 'nc_mod'
    )
  )
)

assignOperatorDef(
  c("nMul"),
  list(
    matchDef = function(x, y) {},
    labelAbstractTypes = list(
      handler = "nMul"
    )
  )
)


assignOperatorDef(
  # Note: besselK is not a distribution, but its usage has nearly identical
  # functional needs as density functions
  c(
    "dbeta", "dbinom", "dlnorm", "dexp_nComp_rate", "dexp_nComp_scale", # "rate" and "scale" names are created by simpleTransformations -> RateScaleDist.
    "dgamma_rate", "dgamma_scale", "dinvgamma_rate", "dinvgamma_scale",
    "dnbinom", "dnorm", "dt", "dt_nonstandard", "dunif", "dweibull", "besselK",
    "dlogis", "dpois", "dchisq"
  ),
  list(
    labelAbstractTypes = list(
      handler = "Distribution",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "PromoteAllButLastArg"
    ),
    cppOutput = list(
      handler = "RR_Distribution"
    )
  )
)

assignOperatorDef(
  c("dexp_nComp", "dgamma", "dinvgamma"),
  list(
    matchDef = function(x, shape, rate = 1, scale = 1, log = FALSE) {},
    simpleTransformations = list(
      handler = "RateScaleDist",
      default = "scale"
    ), # used if neither rate nor scale is provided
    labelAbstractTypes = list(
      handler = "ERROR"
    )
  )
)
# invgamma uses rate on the C++ side without inversion
updateOperatorDef("dinvgamma", "simpleTransformations", "default", "rate")

assignOperatorDef(
  c(
    "pexp_nComp_rate", "pexp_nComp_scale", "qexp_nComp_rate", "qexp_nComp_scale", # "rate" and "scale" names are created by simpleTransformations -> RateScaleDist.
    "pgamma_rate", "pgamma_scale", "qgamma_rate", "qgamma_scale",
    "pinvgamma_rate", "pinvgamma_scale", "qinvgamma_rate", "qinvgamma_scale",
    "pbeta", "pbinom", "plnorm", "pnbinom", "pnorm", "pt", "pt_nonstandard", "punif", "pweibull", "plogis", "ppois", "pchisq",
    "qbeta", "qbinom", "qlnorm", "qnbinom", "qnorm", "qt", "qt_nonstandard", "qunif", "qweibull", "qlogis", "qpois", "qchisq"
  ),
  list(
    labelAbstractTypes = list(
      handler = "Distribution",
      returnTypeCode = returnTypeCodes$double,
      scalarArgs = c("lower.tail", "log.p")
    ),
    eigenImpl = list(
      handler = "PromoteAllButLastArg",
      scalarArgs = c("lower.tail", "log.p")
    ),
    cppOutput = list(
      handler = "RR_Distribution"
    )
  )
)

assignOperatorDef(
  c("pexp_nComp", "qexp_nComp", "pgamma", "qgamma", "pinvgamma", "qinvgamma"),
  list(
    matchDef = function(q, shape, rate = 1, scale = 1, lower.tail = TRUE, log.p = FALSE) {},
    simpleTransformations = list(
      handler = "RateScaleDist",
      default = "scale"
    ), # used if neither rate nor scale is provided
    labelAbstractTypes = list(
      handler = "ERROR"
    )
  )
)
updateOperatorDef(
  "pexp_nComp", "matchDef",
  val = function(q, rate = 1, scale = 1, lower.tail = TRUE, log.p = FALSE) {}
)
updateOperatorDef(
  "qexp_nComp", "matchDef",
  val = function(p, rate = 1, scale = 1, lower.tail = TRUE, log.p = FALSE) {}
)
updateOperatorDef(
  c("qgamma", "qinvgamma"), "matchDef",
  val = function(p, shape, rate = 1, scale = 1, lower.tail = TRUE, log.p = FALSE) {}
)
# invgamma uses rate on the C++ side without inversion
updateOperatorDef(c("pinvgamma", "qinvgamma"), "simpleTransformations", "default", "rate")

updateOperatorDef(
  "dbeta", "matchDef",
  val = function(x, shape1, shape2, log = FALSE) {}
)
updateOperatorDef(
  "dbinom", "matchDef",
  val = function(x, size, prob, log = FALSE) {}
)
updateOperatorDef(
  "dexp_nComp", "matchDef",
  val = function(x, rate = 1, scale = 1, log = FALSE) {}
)
updateOperatorDef(
  "dpois", "matchDef",
  val = function(x, lambda, log = FALSE) {}
)
updateOperatorDef(
  "dchisq", "matchDef",
  val = function(x, df, ncp = 0, log = FALSE) {}
)
updateOperatorDef(
  "dlnorm", "matchDef",
  val = function(x, meanlog = 0, sdlog = 1, log = FALSE) {}
)
updateOperatorDef(
  "dnbinom", "matchDef",
  val = function(x, size, prob, log = FALSE) {}
)
updateOperatorDef(
  "dnorm", "matchDef",
  val = function(x, mean = 0, sd = 1, log = FALSE) {}
)
updateOperatorDef(
  "dlogis", "matchDef",
  val = function(x, location = 0, scale = 1, log = FALSE) {}
)
updateOperatorDef(
  "dt", "matchDef",
  val = function(x, df, log = FALSE) {}
)
updateOperatorDef(
  "dt_nonstandard", "matchDef",
  val = function(x, df = 1, mu = 0, sigma = 1, log = FALSE) {}
)
updateOperatorDef(
  "dunif", "matchDef",
  val = function(x, min = 0, max = 1, log = FALSE) {}
)
updateOperatorDef(
  "dweibull", "matchDef",
  val = function(x, shape, scale = 1, log = FALSE) {}
)
updateOperatorDef(
  "besselK", "matchDef",
  val = function(x, nu, expon.scaled = FALSE) {}
)
updateOperatorDef("besselK", "labelAbstractTypes", "scalarArgs", c("expon.scaled"))
updateOperatorDef("besselK", "eigenImpl", "scalarArgs", c("expon.scaled"))

assignOperatorDef(
  c(
    "rbeta", "rbinom", "rlnorm",
    "rexp_nComp_rate", "rexp_nComp_scale", # "rate" and "scale" names are created by simpleTransformations -> RateScaleDist.
    "rgamma_rate", "rgamma_scale", "rinvgamma_rate", "rinvgamma_scale",
    "rnbinom", "rnorm", "rt", "rt_nonstandard", "runif", "rweibull", "rlogis",
    "rpois", "rchisq"
  ),
  list(
    labelAbstractTypes = list(
      handler = "RandomGeneration",
      returnTypeCode = returnTypeCodes$double
    ),
    eigenImpl = list(
      handler = "RandomGeneration"
    ),
    cppOutput = list(
      handler = "RR_Distribution"
    )
  )
)

updateOperatorDef("rbeta", "matchDef", val = function(n, shape1, shape2) {})
updateOperatorDef("rbinom", "matchDef", val = function(n, size, prob) {})
updateOperatorDef("rpois", "matchDef", val = function(n, lambda) {})
updateOperatorDef("rchisq", "matchDef", val = function(n, df, ncp = 0) {})
updateOperatorDef("rlnorm", "matchDef", val = function(n, meanlog = 0, sdlog = 1) {})
updateOperatorDef("rnbinom", "matchDef", val = function(n, size, prob) {})
updateOperatorDef("rnorm", "matchDef", val = function(n, mean = 0, sd = 1) {})
updateOperatorDef("rlogis", "matchDef", val = function(n, location = 0, scale = 1) {})
updateOperatorDef("rt", "matchDef", val = function(n, df) {})
updateOperatorDef("rt_nonstandard", "matchDef", val = function(n, df = 1, mu = 0, sigma = 1) {})
updateOperatorDef("runif", "matchDef", val = function(n, min = 0, max = 1) {})
updateOperatorDef("rweibull", "matchDef", val = function(n, shape, scale = 1) {})

assignOperatorDef(
  c("rexp_nComp", "rgamma", "rinvgamma"),
  list(
    matchDef = function(n, shape, rate = 1, scale = 1) {},
    simpleTransformations = list(
      handler = "RateScaleDist",
      default = "scale"
    ), # used if neither rate nor scale is provided
    labelAbstractTypes = list(
      handler = "ERROR"
    )
  )
)
updateOperatorDef("rexp_nComp", "matchDef", val = function(n, rate = 1, scale = 1) {})
# invgamma uses rate on the C++ side without inversion
updateOperatorDef("rinvgamma", "simpleTransformations", "default", "rate")

assignOperatorDef(
  c("dmnorm_chol"),
  list(
    matchDef = function(x, mean, cholesky, prec_param = TRUE, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rmnorm_chol"),
  list(
    matchDef = function(n = 1, mean, cholesky, prec_param = TRUE) {},
    labelAbstractTypes = list(
      handler = "MVDist",
      return_nDim = 1
    )
  )
)

assignOperatorDef(
  c("dmvt_chol"),
  list(
    matchDef = function(x, mu, cholesky, df, prec_param = TRUE, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rmvt_chol"),
  list(
    matchDef = function(n = 1, mu, cholesky, df, prec_param = TRUE) {},
    labelAbstractTypes = list(
      handler = "MVDist",
      return_nDim = 1
    )
  )
)

assignOperatorDef(
  c("dwish_chol"),
  list(
    matchDef = function(x, cholesky, df, scale_param = TRUE, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rwish_chol"),
  list(
    matchDef = function(n = 1, cholesky, df, scale_param = TRUE) {},
    labelAbstractTypes = list(
      handler = "MVDist",
      return_nDim = 2
    )
  )
)

assignOperatorDef(
  c("ddirch"),
  list(
    matchDef = function(x, alpha, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rdirch"),
  list(
    matchDef = function(n = 1, alpha) {},
    labelAbstractTypes = list(
      handler = "MVDist",
      return_nDim = 1
    )
  )
)

assignOperatorDef(
  c("dmulti"),
  list(
    matchDef = function(x, size, prob, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rmulti"),
  list(
    matchDef = function(n = 1, size, prob) {},
    labelAbstractTypes = list(
      handler = "MVDist",
      return_nDim = 1
    )
  )
)

assignOperatorDef(
  c("dinvwish_chol"),
  list(
    matchDef = function(x, cholesky, df, scale_param = TRUE, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rinvwish_chol"),
  list(
    matchDef = function(n = 1, cholesky, df, scale_param = TRUE) {},
    labelAbstractTypes = list(
      handler = "MVDist",
      return_nDim = 2
    )
  )
)

# dcat and rcat have a scalar value but a vector parameter, so they use the MVDist handler
# (scalar double return) and the Eigen::Tensor wrappers in dists/dcat_tensor.h and rcat_tensor.h.
assignOperatorDef(
  c("dcat"),
  list(
    matchDef = function(x, prob, log = FALSE) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("rcat"),
  list(
    matchDef = function(n = 1, prob) {},
    labelAbstractTypes = list(
      handler = "MVDist"
    )
  )
)

assignOperatorDef(
  c("nSwitch"),
  list(
    matchDef = function(expr, IDs, ...) {},
    compileArgs = c("IDs"),
    simpleTransformations = list(
      handler = "Switch"
    ),
    labelAbstractTypes = list(
      handler = "Switch"
    ),
    cppOutput = list(
      handler = "Switch"
    )
  )
)

assignOperatorDef(
  c("length"), # methods here are for Eigen objects and may be overloaded for user nClasses.
  list(
    matchDef <- function(x) {},
    isGeneric = TRUE,
    useOpAssign = TRUE,
    labelAbstractTypes = list(
      handler = "UnaryReduction",
      returnTypeCode = returnTypeCodes$integer
    ),
    eigenImpl = list(
      handler = "Length",
      noPromotion = TRUE,
      replaceForScalar = 1,
      method = TRUE,
      methodName = "size"
    ),
    cppOutput = list(
      # cppString = 'size'
    )
  )
)

assignOperatorDef(
  c("length<-"),
  list(
    matchDef <- function(x, value) {},
    isGeneric = TRUE,
    labelAbstractTypes = list(
      handler = "LengthAssign"
    )
    # LAT step turns this into setSize(), so its handlers take over.
    # ,
    # eigenImpl = list(
    #   handler = 'LengthAssign',
    #   methodName = 'resize'), # length<-(x, value) will become `.method(x, "setLength", scalarcast(value)))` with the cast type "int"
    # cppOutput = list(
    #   #handler = 'OpAssign'
    #   #cppString = 'setLength'
    # )
  )
)

assignOperatorDef(
  "setSize",
  list(
    # fill is an alternative name for fillZeros, which was in nimble.
    # nimble's "numObj" argument is renamed "obj" here, but in case of legacy code with named "numObj",
    # .  that is supported at the end of the argument list.
    # value is a new optional argument for initialization values.
    # if value is provided, then fill is set to TRUE
    # if fill is set, it over-rides fillZeros.
    # The ... argument supports either a single vector of sizes
    # or one-by-one sizes.
    # A key difference from native R `length<-` is that fill values are 0, FALSE, or "", never NA.
    # Note that Rcpp's string support is limited for NA.
    matchDef = function(obj, ..., copy = TRUE, fillZeros = TRUE,
                        fill, value, numObj) {},
    simpleTransformations = list(
      handler = "SetSize"
    ),
    labelAbstractTypes = list(
      handler = "SetSize"
    ),
    cppOutput = list(
      cppString = "setSize_"
    )
  )
)

assignOperatorDef(
  "asSparse",
  list(
    matchDef = function(x, prune = FALSE) {},
    labelAbstractTypes = list(
      handler = "asSparse"
    ),
    eigenImpl = list(
      handler = "asSparse"
    )
  )
)

assignOperatorDef(
  "asDense",
  list(
    matchDef = function(x) {},
    labelAbstractTypes = list(
      handler = "asDense"
    ),
    eigenImpl = list(
      handler = "asDense"
    )
  )
)

assignOperatorDef(
  c("nrow", "ncol"),
  list(
    labelAbstractTypes = list(
      handler = "RecurseAndLabel",
      returnTypeCode = returnTypeCodes$integer
    )
  )
)

assignOperatorDef(
  "Cholesky",
  list(
    matchDef = function(A) {},
    labelAbstractTypes = list(
      handler = "Cholesky"
    )
  )
)

assignOperatorDef(
  c("nChol"),
  list(
    matchDef = function(x) {},
    labelAbstractTypes = list(
      handler = "nChol",
      returnTypeCode = returnTypeCodes$double
    )
  )
)

assignOperatorDef(
  c("nLogdet"),
  list(
    matchDef = function(x) {},
    labelAbstractTypes = list(
      handler = "nLogdet"
    )
  )
)

assignOperatorDef(
  c("nInverse"),
  list(
    matchDef = function(x) {},
    labelAbstractTypes = list(
      handler = "nInverse"
    )
  )
)

assignOperatorDef(
  c("nEquals"),
  list(
    matchDef = function(x1, x2) {},
    labelAbstractTypes = list(
      handler = "nEquals",
      returnTypeCode = returnTypeCodes$integer
    ),
    cppOutput = list(
      handler = "AsIs"
    )
  )
)

assignOperatorDef(
  c("nDiag", "nDiagonal"),
  list(
    matchDef = function(x = 1, nrow, ncol) {},
    labelAbstractTypes = list(
      handler = "Diag"
    ),
    eigenImpl = list(
      handler = "Diag"
    )
  )
)

assignOperatorDef(
  c("nForwardsolve", "nBacksolve", "nSolve"),
  list(
    labelAbstractTypes = list(
      handler = "Solve",
      argTypeInd = 2
    )
  )
)

updateOperatorDef("nForwardsolve", "matchDef", val = function(l, x) {})
updateOperatorDef("nBacksolve", "matchDef", val = function(r, x) {})
updateOperatorDef("nSolve", "matchDef", val = function(a, b) {})

assignOperatorDef(
  c("t"),
  list(
    matchDef = function(x) {},
    labelAbstractTypes = list(
      handler = "Transpose"
    ),
    eigenImpl = list(
      handler = "Transpose"
    ),
    cppOutput = list(
      cppString = "t__"
    )
  )
)

assignOperatorDef(
  "nEigen",
  list(
    matchDef = function(x, symmetric = FALSE, valuesOnly = FALSE) {},
    labelAbstractTypes = list(
      handler = "nEigen"
    )
  )
)

assignOperatorDef(
  "nSvd",
  list(
    matchDef = function(x, vectors = 1) {},
    labelAbstractTypes = list(
      handler = "nSvd"
    )
  )
)

assignOperatorDef(
  "nOptim",
  list(
    labelAbstractTypes = list(
      handler = "nOptim"
    ),
    cppOutput = list(
      handler = "PrependNamespace"
    )
  )
)

assignOperatorDef(
  "nDerivs",
  list(
    matchDef = function(call, wrt, order, update = TRUE, reset = FALSE, roles) {},
    labelAbstractTypes = list(
      handler = "nDerivs"
    ),
    processAD = list(
      handler = "nDerivs"
    ),
    cppOutput = list(
      handler = "nDerivs"
    )
  )
)

# Output operators. See the `Output` handler in compile_generateCpp.R for the cppOutput settings.
assignOperatorDef(
  "nCat", # like R's cat: arguments separated by " "
  list(
    labelAbstractTypes = list(
      handler = "output"
    ),
    cppOutput = list(
      handler = "Output",
      cppFun = "nCout_",
      sep = " ",
      useDigits = TRUE
    )
  )
)

assignOperatorDef(
  "nimCat", # like nimble's nimCat: arguments not separated
  list(
    labelAbstractTypes = list(
      handler = "output"
    ),
    cppOutput = list(
      handler = "Output",
      cppFun = "nCout_",
      useDigits = TRUE
    )
  )
)

assignOperatorDef(
  c("nPrint", "nimPrint"), # like nimble's nimPrint: arguments not separated, followed by a newline
  list(
    labelAbstractTypes = list(
      handler = "output"
    ),
    cppOutput = list(
      handler = "Output",
      cppFun = "nCout_",
      newline = TRUE,
      useDigits = TRUE
    )
  )
)

assignOperatorDef(
  "nMessage",
  list(
    matchDef = function(..., level = INFO) {},
    labelAbstractTypes = list(
      handler = "nMessage"
    ),
    cppOutput = list(
      handler = "Output",
      cppFun = "nMessage_",
      levelArg = "level"
    )
  )
)

assignOperatorDef(
  "nWarning",
  list(
    labelAbstractTypes = list(
      handler = "output"
    ),
    cppOutput = list(
      handler = "Output",
      cppFun = "nWarning_"
    )
  )
)

assignOperatorDef(
  "nStop",
  list(
    labelAbstractTypes = list(
      handler = "output"
    ),
    cppOutput = list(
      handler = "Output",
      cppFun = "nStop_"
    )
  )
)

assignOperatorDef(
  "progress_bar",
  list(
    labelAbstractTypes = list(
      handler = "output"
    ),
    cppOutput = list(
      handler = "progress_bar"
    )
  )
)

assignOperatorDef(
  "progress_update",
  list(
    cppOutput = list(
      handler = "progress_update"
    )
  )
)

assignOperatorDef(
  "R_CheckUserInterrupt",
  list()
)

assignOperatorDef(
  "Rbrowser",
  list(
    help = "Rbrowser() inserts a call to R's browser() function for debugging purposes. This works even from compiled code.",
    matchDef = function(view, update) {},
    compileArgs = c("view", "update"),
    cppOutput = list(
      handler = "Rbrowser"
    )
  )
)

assignOperatorDef(
  "check_recover",
  list(
    labelAbstractTypes = list(
      handler = "boolOutput"
    )
  )
)

# Putting this here for now, but really part of nimble2.
assignOperatorDef(
  "getNimbleOption",
  list(
    matchDef = function(name) {},
    labelAbstractTypes = list(
      handler = "boolOutput"
    )
  )
)

## assignOperatorDef(
##   c('list'),
##   list(
##     labelAbstractTypes = list(handler = 'List'),
##   eigenImpl = list(toEigen = 'No'),
##   cppOutput = list(handler = 'List')
## )

specificCallReplacements <- list(
  "^" = "pow", # previously commented and changed instead at cppOutput. Was there a problem?
  "%%" = "nc_mod", # ditto
  #    length = 'size',
  is.na = "nIs_na",
  is.nan = "nIs_nan",
  #    lgamma = 'lgammafn',
  #    logfact = 'lfactorial',
  #    loggam = 'lgammafn',
  #    gamma = 'gammafn',
  #    expit = 'ilogit',
  #    phi = 'iprobit',
  #    ceiling = 'ceil',
  #    trunc = 'ftrunc',
  nDim = "dim",
  checkInterrupt = "R_CheckUserInterrupt"
)

for (op in names(specificCallReplacements)) {
  assignOperatorDef(
    op,
    list(
      simpleTransformations = list(
        handler = "replace",
        replacement = specificCallReplacements[[op]]
      )
    )
  )
}

ifOrWhile <- c("if", "while")


# aliasRiskOperators <- c('t', 'asRow') # If we develop asRow
# These are currently hard-coded in compile_eigenize system.

callToSkipInEigenization <- c(
  "copy",
  "setValues",
  "setValuesIndexRange",
  "getValues",
  "getValuesIndexRange",
  "setSize",
  "resize",
  "getsize",
  "size",
  "resizeNoPtr",
  "assert",
  "return",
  "blank",
  "rankSample",
  "nimArr_dmnorm_chol",
  "nimArr_dmvt_chol",
  "nimArr_dwish_chol",
  "nimArr_dinvwish_chol",
  "nimArr_dcar_normal",
  "nimArr_dmulti",
  "nimArr_dcat",
  "nimArr_dinterval",
  "nimArr_ddirch",
  "nimArr_rmnorm_chol",
  "nimArr_rmvt_chol",
  "nimArr_rwish_chol",
  "nimArr_rinvwish_chol",
  "nimArr_rcar_normal",
  "nimArr_rmulti",
  "nimArr_rcat",
  "nimArr_rinterval",
  "nimArr_rdirch",
  "calculate",
  "calculateDiff",
  "simulate",
  "getLogProb",
  "nimEquals",
  "startNimbleTimer",
  "endNimbleTimer"
)

## http://en.cppreference.com/w/cpp/language/operator_precedence

## Used to decide when to put parentheses around LHS or RHS based on operator precendence.
operatorRank <- c(
  list("<-" = 100, "^" = 4, "::" = 3),
  makeCallList(c("*", "/", "%*%", "%%"), 5),
  makeCallList(c("+", "-"), 6),
  makeCallList(c(">", "<", "<=", ">="), 7),
  makeCallList(c("==", "!="), 8),
  list("!" = 10), ## follows R's precedence order, not C's
  list(
    "&" = 13,
    "|" = 14,
    "&&" = 13,
    "||" = 14
  )
)

# rDistNames: every name that can be written to draw random numbers. These are
# all "r" functions with an operator definition for random generation,
# including ones normally created internally (e.g. rgamma_rate) since they
# work if written directly, plus the names converted to those (e.g. rgamma,
# rexp via nKeyWords). Used, for example, to warn about random draws in nClass
# field defaults (which are drawn once per class and then re-used for each object, in uncompiled execution).
rDistNames <- local({
  isRandomOpDef <- function(nm) {
    opDef <- operatorDefEnv[[nm]]
    labelHandler <- getOperatorField(opDef, "labelAbstractTypes", "handler")
    simpleHandler <- getOperatorField(opDef, "simpleTransformations", "handler")
    identical(labelHandler, "RandomGeneration") ||
      (identical(labelHandler, "MVDist") && startsWith(nm, "r")) ||
      (identical(simpleHandler, "RateScaleDist") && startsWith(nm, "r"))
  }
  opNames <- Filter(isRandomOpDef, ls(operatorDefEnv))
  keywordNames <- names(nKeyWords)[unlist(nKeyWords) %in% opNames]
  sort(unique(c(opNames, keywordNames)))
})
