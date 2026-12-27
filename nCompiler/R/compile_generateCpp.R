##############################################################
## Section for outputting C++ code from an exprClass object ##
##############################################################

# This should be moved into opDefs or handlers
nimCppKeywordsThatFillSemicolon <- c(
  "{",
  "for",
  ifOrWhile,
  "nSwitch",
  # 'cppLiteral',
  "cppComment"
)

genCppEnv <- new.env()
genCppEnv$.debug <- FALSE

inGenCppEnv <- function(expr) {
  expr <- substitute(expr)
  eval(expr, envir = genCppEnv)
}

compile_generateCpp <- function(code,
                                symTab = NULL,
                                indent = "",
                                showBracket = TRUE,
                                asArg = FALSE) {
  nErrorEnv$stateInfo <- paste0(
    "handling generateCpp for ",
    code$name,
    "."
  )
  logging <- get_nOption("compilerOptions")[["logging"]]
  if (logging) appendToLog(paste("###", nErrorEnv$stateInfo, "###"))

  if (isTRUE(code$isLiteral)) {
    value <- code$name
    if (is.na(value) && !is.nan(value)) { # Handle NA of any R type.
      return("NA_REAL")
    } # This will be cast to integer NA if used in int and to TRUE if used in logical.
    if (is.numeric(value)) {
      return(
        if (is.nan(value)) {
          "(nCompiler_NaN())" # This will be cast to a 0 if used in int and TRUE if used in logical.
        } else if (is.infinite(value)) {
          paste0(
            "(", sign(value),
            " * std::numeric_limits<double>::infinity())"
          )
        } else if (identical(code$type$type, "double") &&
          (abs(value) > 9007199254740992 || identical(value %% 1, 0))) {
          ## If value is a whole number we need to add "." or ".0" to the end
          ## or use scientific notation so C++ knows it's actually a double.
          format(x = value, nsmall = 1)
        } else {
          value
        }
      )
    }
    if (is.character(value)) {
      return(paste0(
        '\"',
        gsub("\\n", "\\\\n", value),
        '\"'
      ))
    }
    if (is.null(value)) {
      return("R_NilValue")
    }
    if (is.logical(value)) {
      return(if (value) {
        "true"
      } else {
        "false"
      })
    }
  }
  if (is.list(code)) {
    stop(paste0("Error generating C++ code, there is a list where there ",
      "shouldn't be one.  It is probably inside map information.",
      call. = FALSE
    ))
  }

  if (length(code$isName) == 0) {
    stop("Error generating C++ code, length(code$isName) == 0.", call. = FALSE)
  }
  if (isTRUE(code$isName)) {
    return(genCppEnv$exprName2Cpp(code, symTab, asArg))
  }
  if (code$name == "{") {
    iOffset <- as.integer(showBracket)
    ans <- vector("list", length(code$args) + 2 * iOffset)
    if (showBracket) ans[[1]] <- paste0(indent, "{")
    newInd <- if (showBracket) paste0(indent, " ") else indent
    for (i in seq_along(code$args)) {
      oneEntry <- compile_generateCpp(
        code$args[[i]],
        symTab,
        newInd,
        FALSE
      )
      if (code$args[[i]]$isCall) {
        if (!(code$args[[i]]$name %in% nimCppKeywordsThatFillSemicolon)) {
          oneEntry <- pasteSemicolon(oneEntry)
        }
      }
      ans[[i + iOffset]] <- if (showBracket) {
        addIndentToList(oneEntry, newInd)
      } else {
        oneEntry
      }
    }
    if (showBracket) {
      ans[[length(code$args) + 2]] <- paste0(indent, "}")
    }
    return(ans)
  }
  # All calls must have valid opInfo or be a core DSL operator
  # This compiler stage is called from cppDefs' generate() methods,
  # so where$auxEnv is not available.
  # This means that any penultimate compiler stages that changed the
  # call name to something non-core (and hence potentially the handler)
  # must update the cachedOpInfo.
  # or we must add a final pass to do so.
  # An example is changes made in eigenization, such as inserting `index[`.
  # This is a core operator so it will be found in the check_cachedOpInfo with update=TRUE.
  opInfo <- check_cachedOpInfo(code, where = baseenv(), update = TRUE, allowFail = TRUE)
  handlingInfo <- NULL
  isGeneric <- isTRUE(opInfo$opDef$isGeneric)
  if (isGeneric) {
    if (length(code$args) > 0) {
      arg1 <- code$args[[1]]
      handlingInfo <- symbol_find_overload(arg1$type, code$name, "cppOutput", inherits = TRUE)
      # if(inherits(arg1$type, "symbolNC")) {
      #   handlingInfo <- NC_find_overload(arg1$type$NCgenerator, code$name, "cppOutput", inherits=TRUE)
      # }
      handler <- handlingInfo[["handler"]]
    }
  }
  if (is.null(handlingInfo)) {
    handler <- getOperatorField(opInfo$opDef, "cppOutput", "handler")
  }
  #  handler <- getOperatorDef(code$name, "cppOutput", "handler")
  # opInfo <- operatorDefEnv[[code$name]]
  # if(!is.null(opInfo)) {
  #   handlingInfo <- opInfo[["cppOutput"]]
  #   if(!is.null(handlingInfo)) {
  #     handler <- handlingInfo$handler
  if (!is.null(handler)) {
    if (logging) {
      appendToLog(paste("Calling handler", handler, "for", code$name))
    }
    if (is.function(handler)) {
      res <- handler(code, symTab)
    } else {
      res <- eval(
        call(
          handler,
          code,
          symTab
        ),
        envir = genCppEnv
      )
    }
    if (logging) {
      appendToLog(paste(
        "Finished handling", handler, "for",
        code$name, "with result:"
      ))
      appendToLog(res)
    }
    return(res)
  }
  #   }
  # }
  ## default: not yet updated
  return(eval(call("AsIs", code, symTab),
    envir = genCppEnv
  ))
}

inGenCppEnv(
  exprName2Cpp <- function(code, symTab, asArg = FALSE, checkOp = FALSE) {
    if (!is.null(symTab)) {
      sym <- symTab$getSymbol(code$name, inherits = TRUE)
      if (!is.null(sym)) {
        return(sym$generateUse(asArg = asArg))
      }
    }
    if (checkOp) {
      return(getCppString(code))
    }
    return(code$name)
  }
)

inGenCppEnv(
  getCppString <- function(code) {
    opString <- getOperatorDef(code$name, "cppOutput", "cppString")
    if (is.null(opString)) {
      return(code$name)
    }
    opString
  }
)

inGenCppEnv(
  AsIs <- function(code, symTab) {
    paste0(
      exprName2Cpp(code, symTab, checkOp = TRUE),
      "(", paste0(
        unlist(lapply(code$args,
          compile_generateCpp,
          symTab,
          asArg = TRUE
        )),
        collapse = ", "
      ),
      ")"
    )
  }
)

inGenCppEnv(
  Assign <- function(code, symTab) {
    orig_name <- code$name
    code$name <- "="
    res <- MidOperator(code, symTab)
    code$name <- orig_name
    res
  }
)

inGenCppEnv(
  MakeScalar <- function(code, symTab) {
    compile_generateCpp(code$args[[1]], symTab)
  }
)

# inGenCppEnv(
#   nList_doubleBracket <- function(code, symTab) {
#     browser()
#     inserts <- NULL
#     if(length(inserts) == 0) NULL else inserts
#   }
# )

inGenCppEnv(
  nCppVec <- function(code, symTab) {
    elementSym <- code$type$elementSym
    paste0(
      "nCppVec<", elementSym$genCppVar()$generate(), ">(",
      paste0(unlist(lapply(code$args,
        compile_generateCpp,
        symTab,
        asArg = TRUE
      )), collapse = ","), ")"
    )
  }
)

inGenCppEnv(
  ETaccess <- function(code, symTab) {
    copy <- isTRUE(code$aux$compileArgs$copy)
    copy_piece <- if (copy) "<true>" else ""
    paste0(
      "ETaccessPtr", copy_piece, "(",
      paste0(unlist(lapply(code$args,
        compile_generateCpp,
        symTab,
        asArg = TRUE
      )), collapse = ","), ")"
    )
  }
)

inGenCppEnv(
  Switch <- function(code, symTab) {
    IDs <- code$aux$compileArgs$IDs
    numChoices <- length(code$args) - 1
    if (numChoices <= 0) {
      return("")
    }
    choicesCode <- vector("list", numChoices)
    choiceValues <- IDs
    if (length(choiceValues) != numChoices) stop(paste0("number of switch choices does not match number of indices."))
    for (i in 1:numChoices) {
      if (code$args[[i + 1]]$name != "{") {
        bracketedCode <- insertExprClassLayer(code, i + 1, "{")
      }
      choicesCode[[i]] <- list(
        paste0("case ", choiceValues[i], ":"),
        compile_generateCpp(code$args[[i + 1]], symTab, showBracket = FALSE), "break;"
      )
    }
    ans <- list(paste("switch(", code$args[[1]]$name, ") {"), choicesCode, "}")
    ans
  }
)

inGenCppEnv(
  Generic_nClass_method_ref <- function(code, symTab) {
    paste0(
      "nCompiler::nBind(&", compile_generateCpp(code$args[[2]]), "::",
      compile_generateCpp(code$args[[1]]), ", this)"
    )
  }
)

inGenCppEnv(
  Generic_nFunction <- function(code, symTab) {
    # cpp_method_name is set for foo in A$foo(x) (see MethodCall)
    cpp_code_name <- code$aux$cpp_method_name %||% code$aux$cachedOpInfo$obj_internals$cpp_code_name
    paste0(
      cpp_code_name,
      "(", paste0(
        unlist(lapply(code$args,
          compile_generateCpp,
          symTab,
          asArg = TRUE
        )),
        collapse = ", "
      ),
      ")"
    )
  }
)

inGenCppEnv(
  nClass_constructor <- function(code, symTab) {
    paste0(
      "nClass_builder<", code$aux$cpp_classname, ">()",
      "(", paste0(
        unlist(lapply(code$args,
          compile_generateCpp,
          symTab,
          asArg = TRUE
        )),
        collapse = ", "
      ),
      ")"
    )
  }
)

inGenCppEnv(
  ChainedCall <- function(code, symTab) {
    paste0(
      compile_generateCpp(code$args[[1]], symTab),
      "(", paste0(
        unlist(lapply(code$args[-1],
          compile_generateCpp,
          symTab,
          asArg = TRUE
        )),
        collapse = ", "
      ),
      ")"
    )
  }
)

inGenCppEnv(
  ## MethodCall(A, foo(x)) -> (A)->[output for foo(x)]
  ## foo(x) is generated by its own handler, as if called directly within a method of A's class.
  ## For the default handler (Generic_nFunction), the C++ name is aux$cpp_method_name,
  ## set during labelAbstractTypes.
  ## A custom opDef handler that cannot support use with an explicit object
  ## can check for code$caller$name == "MethodCall".
  MethodCall <- function(code, symTab) {
    isSelf <- code$args[[1]]$name == "self" && inherits(code$args[[1]]$type, "symbolSelf")
    objOutput <- if (isSelf) "this" else compile_generateCpp(code$args[[1]], symTab)
    paste0("(", objOutput, ")->", compile_generateCpp(code$args[[2]], symTab))
  }
)

inGenCppEnv(
  MidOperator <- function(code, symTab) {
    if (length(code$args) != 2) stop("Error: expecting 2 arguments for operator ", code$name)
    if (is.null(code$caller)) {
      useParens <- FALSE
    } else {
      thisRank <- operatorRank[[code$name]]
      callingRank <- if (!is.null(code$caller)) {
        operatorRank[[code$caller$name]]
      } else {
        NULL
      }
      useParens <- FALSE ## default to FALSE - possibly dangerous if we've missed a case
      if (!is.null(callingRank)) {
        if (!is.null(thisRank)) {
          if (callingRank <= thisRank) {
            useParens <- TRUE
          }
        }
      }
    }

    firstPart <- compile_generateCpp(code$args[[1]], symTab)
    secondPart <- compile_generateCpp(code$args[[2]], symTab)

    if (!isTRUE(get_nOption("automaticDerivatives"))) {
      ## The code generated for automatic derivatives creates problems here.
      ## The decision is made here (rather than in eigenization) because every
      ## assignment reaches this point, including ones to a scalar-indexed LHS.
      if (code$name %in% assignmentOperators && checkFlexAssignment(code$args[[1]], code$args[[2]])) {
        firstPart <- paste0("flex_(", firstPart, ")")
      }
    }

    opString <- getCppString(code)
    output <- paste0(firstPart, opString, secondPart)

    if (useParens) {
      output <- paste0("(", output, ")")
    }

    output
  }
)

inGenCppEnv(
  BinaryOrUnary <- function(code, symTab) {
    if (length(code$args) == 2) {
      return(MidOperator(code, symTab))
    }
    AsIs(code, symTab)
  }
)

inGenCppEnv(
  IfOrWhile <- function(code, symTab) {
    part1 <- paste0(code$name, "(", compile_generateCpp(code$args[[1]], symTab), ")")
    part2 <- compile_generateCpp(code$args[[2]], symTab)
    if (is.list(part2)) {
      part2[[1]] <- paste(part1, part2[[1]])
    } else {
      part2 <- list(paste(part1, part2))
    }
    if (length(code$args) == 2) {
      return(part2)
    }

    part3 <- compile_generateCpp(code$args[[3]], symTab)
    if (is.list(part3)) {
      part2[[length(part2)]] <- paste(part2[[length(part2)]], "else", part3[[1]])
      part3 <- c(part2, part3[-1])
      return(part3)
    } else {
      part2[[length(part2)]] <- paste(part2[[length(part2)]], "else", part3)
      return(part2)
    }
    stop("Error in IfOrWhile")
  }
)

inGenCppEnv(
  GeneralFor <- function(code, symTab) {
    init <- compile_generateCpp(code$args[[1]], symTab)
    cond <- compile_generateCpp(code$args[[2]], symTab)
    incr <- compile_generateCpp(code$args[[3]], symTab)
    body <- compile_generateCpp(code$args[[4]], symTab)
    opener <- paste0(
      "for(",
      init, "; ",
      cond, "; ",
      incr, ")"
    )
    if (is.list(body)) {
      body[[1]] <- paste(opener, body[[1]])
      return(body)
    } else {
      return(paste(opener, body))
    }
  }
)

inGenCppEnv(
  For <- function(code, symTab) {
    if (code$args[[2]]$name != ":") stop("Error: for now for loop ranges must be defined with :")
    begin <- compile_generateCpp(code$args[[2]]$args[[1]], symTab)
    end <- compile_generateCpp(code$args[[2]]$args[[2]], symTab)
    iterVar <- compile_generateCpp(code$args[[1]], symTab)
    part1 <- paste0(
      "for(",
      iterVar,
      "=",
      begin, "; ",
      iterVar,
      "<= static_cast<int>(",
      end,
      "); ++",
      iterVar,
      ")"
    )
    part2 <- compile_generateCpp(code$args[[3]], symTab)
    if (is.list(part2)) {
      part2[[1]] <- paste(part1, part2[[1]])
      return(part2)
    } else {
      return(paste(part1, part2))
    }
  }
)

inGenCppEnv(
  Return <- function(code, symTab) {
    if (length(code$args) == 0) {
      return("return")
    }
    AsIs(code, symTab)
  }
)

# cppOutputMemberData <- function(code, symTab) {
#   paste0( nimGenerateCpp(code$args[[1]], symTab), '.', Rname2CppName(code$args[[2]]$name))
# }

inGenCppEnv(
  ## Member(A, x) -> A.x
  Member <- function(code, symTab, connector = ".") {
    isSelf <- code$args[[1]]$name == "self" && inherits(code$args[[1]]$type, "symbolSelf")
    objOutput <- if (isSelf) "this" else compile_generateCpp(code$args[[1]], symTab)
    paste0(
      "(",
      objOutput,
      ")", connector, Rname2CppName(code$args[[2]]$name)
    )
  }
)

inGenCppEnv(
  ## Member(A, x) -> A.x
  PtrMember <- function(code, symTab) {
    Member(code, symTab, connector = "->")
  }
)

inGenCppEnv(
  ## This differs from old system
  ## Method(A, foo, x) -> A.foo(x)
  Method <- function(code, symTab, connector = ".") {
    isSelf <- code$args[[1]]$name == "self" && inherits(code$args[[1]]$type, "symbolSelf")
    objOutput <- if (isSelf) "this" else compile_generateCpp(code$args[[1]], symTab)
    objPart <- paste0("(", objOutput, ")", connector)
    opString <- getCppString(code$args[[2]])
    methodCall <- paste0(
      opString, "(",
      paste0(
        unlist(lapply(code$args[-c(1, 2)], compile_generateCpp, symTab)),
        collapse = ", "
      ), ")"
    )
    paste0(objPart, methodCall)
  }
)
inGenCppEnv(
  ## This differs from old system
  ## Method(A, foo, x) -> A.foo(x)
  PtrMethod <- function(code, symTab) {
    Method(code, symTab, connector = "->")
  }
)

inGenCppEnv(
  MinusOne <- function(x) {
    if (is.numeric(x)) {
      return(x - 1)
    }
    paste0("(", x, ") - 1")
  }
)

inGenCppEnv(
  IndexingBracket <- function(code, symTab, brackets = c("[", "]")) {
    # It seems universal that an indexing operation on an NC must be
    # using operator[ in C++ and must want the shared_ptr to be derefenced.
    # If that turns out not to be universal, then overloadDefs can be utilized
    # to specify different handlers for different cases.
    arg1res <- compile_generateCpp(code$args[[1]], symTab)
    if (inherits(code$args[[1]]$type, "symbolNC")) {
      arg1res <- paste0("(*", arg1res, ")")
    }
    paste0(
      arg1res,
      brackets[1],
      paste0(
        unlist(
          lapply(code$args[-1], function(x) {
            MinusOne(compile_generateCpp(x, symTab))
          })
        ),
        collapse = ", "
      ),
      brackets[2]
    )
  }
)

inGenCppEnv(
  IndexingParen <- function(code, symTab) {
    IndexingBracket(code, symTab, c("(", ")"))
  }
)

inGenCppEnv(
  IndexByScalar <- function(code, symTab) {
    paste0(
      "ISINGLE_(",
      compile_generateCpp(code$args[[1]], symTab), ",",
      MinusOne(compile_generateCpp(code$args[[2]], symTab)), ",",
      compile_generateCpp(code$args[[3]], symTab), ")"
    )
    ## paste0("nCompiler::IndexByScalar<",
    ##        compile_generateCpp(code$args[[1]], symTab),
    ##        ">().op(",
    ##        compile_generateCpp(code$args[[2]], symTab),
    ##        ",",
    ##        compile_generateCpp(code$args[[3]], symTab),
    ##        ")")
  }
)

inGenCppEnv(
  IndexByVec <- function(code, symTab) {
    paste0(
      "IVEC_(",
      compile_generateCpp(code$args[[1]], symTab), ",",
      compile_generateCpp(code$args[[2]], symTab), ",",
      compile_generateCpp(code$args[[3]], symTab), ",",
      "true)" # Use R-based indexing by subtracting 1 in C++
    )
    ## paste0("nCompiler::IndexByVec<",
    ##        compile_generateCpp(code$args[[1]], symTab),
    ##        ">().op(",
    ##        compile_generateCpp(code$args[[2]], symTab),
    ##        ",",
    ##        compile_generateCpp(code$args[[3]], symTab),
    ##        ")")
  }
)

inGenCppEnv(
  IndexBySeqs <- function(code, symTab) {
    midpieces <- list()
    NumSeqs <- compile_generateCpp(code$args[[1]], symTab)
    ## piece1 <- paste0("nCompiler::IndexBySeqs<",
    ##                  NumSeqs,
    ##                  ">().op(nCompiler::IndexBySeqs<",N,">::AllSliceDetails{")
    piece1 <- paste0("ISEQS_((", NumSeqs, "), SEQS_(")
    midpieces <- list()
    iArg <- 2
    for (i in 1:((length(code$args) - 2) / 3)) {
      midpieces[[i]] <- paste0(
        "SEQ_((",
        compile_generateCpp(code$args[[iArg]], symTab), "), (",
        MinusOne(compile_generateCpp(code$args[[iArg + 1]], symTab)), "), (",
        MinusOne(compile_generateCpp(code$args[[iArg + 2]], symTab)), "))"
      )

      ## midpieces[[i]] <- paste0("nCompiler::IndexBySeqs<",N,">::SliceDetail{",
      ##                          "static_cast<Eigen::Index>(", compile_generateCpp(code$args[[iArg]], symTab), ")",
      ##                          ",",
      ##                          "static_cast<Eigen::Index>(", compile_generateCpp(code$args[[iArg+1]], symTab), ")",
      ##                          ",",
      ##                          "static_cast<Eigen::Index>(", compile_generateCpp(code$args[[iArg+2]], symTab), ")",
      ##                          "}")
      iArg <- iArg + 3
    }
    piece2 <- paste0(unlist(midpieces), collapse = ", \n ")
    piece3 <- paste0(compile_generateCpp(code$args[[iArg]], symTab))
    ans <- paste0(piece1, "\n ", piece2, "),\n (", piece3, "))")
    ans
  }
)

inGenCppEnv(
  Paren <- function(code, symTab) {
    paste0("(", compile_generateCpp(code$args[[1]], symTab), ")")
  }
)

inGenCppEnv(
  Literal <- function(code, symTab) {
    # For cases that have been in code all the way through compilation,
    # the text was removed as a compile-time argument as is in compileArgs$text.
    # But there are also cases such as buildSEXPgenerator where cppLiteral is
    # parsed but not compile-time args have not been separated (and must be string literals). Therefore we
    # look for both situations here and just paste them together.
    part1 <- character()
    if (length(code$args) > 0) {
      part1 <- code$args |>
        lapply(`[[`, "name") |>
        unlist() |>
        paste0(collapse = "")
    }
    part2 <- paste0(code$aux$compileArgs$text, collapse = "\n")
    paste0(part1, part2, collapse = "")
  }
)

inGenCppEnv(
  RR_Distribution <- function(code, symTab) {
    callingNamespace <- ifelse(
      all(sapply(code$args, function(arg) arg$type$nDim) == 0),
      "nCompiler::scalarArgDist",
      "nCompiler::tensorArgDist"
    )
    paste0(
      callingNamespace, "::", code$name, "(",
      paste0(
        unlist(lapply(code$args, compile_generateCpp, symTab)),
        collapse = ", "
      ), ")"
    )
  }
)

inGenCppEnv(
  nEval_ <- function(code, symTab) {
    paste0(
      "nCompiler::nEval_<",
      code$type$genCppVar()$generate(""),
      ">::go(",
      compile_generateCpp(code$args[[1]], symTab),
      ")"
    )
  }
)

inGenCppEnv(
  dim <- function(code, symTab) {
    scalarType <- symbolBasic$new(nDim = 0, type = code$type$type)
    paste0(
      code$name, "<", trimws(scalarType$genCppVar()$generate("")),
      ">(", compile_generateCpp(code$args[[1]], symTab), ")"
    )
  }
)

inGenCppEnv(
  ## This differs from old system
  ## EigenCast(A, type) -> A.cast<type>() if A$type$nDim > 0
  ## EigenCast(A, type) -> static_cast<type>(A) if A is scalar
  EigenCast <- function(code, symTab) {
    if (code$type$nDim > 0) {
      paste0(
        "(", compile_generateCpp(code$args[[1]], symTab),
        ").cast<", compile_generateCpp(code$args[[2]]), ">()"
      )
    } else {
      paste0(
        "static_cast<", compile_generateCpp(code$args[[2]]), ">(",
        compile_generateCpp(code$args[[1]], symTab), ")"
      )
    }
  }
)

inGenCppEnv(
  ScalarCast <- function(code, symTab) {
    newType <- code$aux$compileArgs$type
    paste0(
      "scalar_cast_<",
      newType,
      ">::cast(",
      compile_generateCpp(code$args[[1]], symTab),
      ")"
    )
  }
)

inGenCppEnv(
  as_op_scalarToCpp <- function(type) {
    switch(type,
      double = "double",
      integer = "int",
      logical = "bool",
      stop(paste0("as_op: unknown scalar type '", type, "'"), call. = FALSE)
    )
  }
)

nCompiler:::inGenCppEnv(
  As <- function(code, symTab) {
    obj_cpp <- compile_generateCpp(code$args[[1]], symTab)
    target_sym <- code$type
    #    tgt_type <- code$type$type
    #    tgt_nDim <- code$type$nDim
    use_stm <- isTRUE(code$aux$useSTM)
    is_lhs <- isTRUE(code$aux$onLHS)

    # tgt_cpp  <- as_op_scalarToCpp(target_sym$type)
    # aux$asMode is set when the nAs layer is inserted for argument passing (see nFunction_call in eigenization).
    mode_arg <- if (!is.null(code$aux$asMode)) {
      paste0(", AsMode::", code$aux$asMode)
    } else if (is_lhs) ", AsMode::LHS" else if (use_stm) ", AsMode::STM" else ""
    # All proxy types expose operator()() — always append ().
    #    paste0('as_nC<', tgt_cpp, ', ', tgt_nDim, mode_arg, '>(', obj_cpp, ')()')
    paste0(
      "as_nC<", target_sym$genCppVar()$generate(""),
      mode_arg, ">(", obj_cpp, ")()"
    )
  }
)

inGenCppEnv(
  ## StaticCast(A) -> static_cast<code$type>(A)
  StaticCast <- function(code, symTab) {
    # remove argument name, if any, so that we can extract the variable's type
    code$type$name <- ""
    # generate c++ variable for type
    cpp_var <- code$type$genCppVar()
    # generate a c++ static_cast call
    paste0(
      "static_cast<", trimws(cpp_var$generate()), ">(",
      compile_generateCpp(code$args[[1]], symTab), ")"
    )
  }
)

nCompiler:::inGenCppEnv(
  # Lambda (anonymous) function (expression) in C++/
  # These are not part of the user-facing language for nCompiler
  # but may be created as part of an implementation.
  # Example: x is a vector.
  #          cos(x) becomes x.unaryExpr( [](double x) {return cos(x);} );
  # The part inside the unaryExpr is a C++ lambda function
  #
  # This has two arguments. The first is a literal whose
  # character string gives
  # the '[](double x)' or variants of it.
  # The second is to be generated as the code, with
  # extra {} for good measure. It can be a single expression
  # (e.g. return(cos(x__))) or a `{` whose lines make the body.
  # An optional third argument, TRUE, means to invoke the lambda
  # immediately by appending (), as for callWithDefaults.
  LambdaFun_ <- function(code, symTab) {
    def <- code$args[[2]]
    body <- if (isTRUE(def$isCall) && isTRUE(def$name == "{")) {
      # Lines get their semicolons from the `{` handler.
      paste0(unlist(compile_generateCpp(def, symTab, showBracket = FALSE)), collapse = "\n")
    } else {
      paste0(paste0(unlist(compile_generateCpp(def, symTab)), collapse = "\n"), ";")
    }
    invoke <- length(code$args) > 2 && isTRUE(code$args[[3]]$name)
    paste0(
      compile_generateCpp(code$args[[1]], symTab),
      "{",
      body,
      "}",
      if (invoke) "()" else ""
    )
  }
)

inGenCppEnv(
  PrependNamespace <- function(code, symTab) {
    orig_name <- code$name
    code$name <- paste0("nCompiler::", code$name, sep = "")
    res <- compile_generateCpp(code, symTab)
    code$name <- orig_name
    res
  }
)

inGenCppEnv(
  # Output operators (nCat, nimCat, nPrint, nimPrint, nStop, nWarning, nMessage).
  # The arguments are streamed into a local std::ostringstream, which is passed to a C++
  # function (see utils.h). A local stream, instead of a global one as in nimble,
  # needs no clean-up and is thread-safe.
  # Settings come from the opDef's cppOutput entry:
  #   cppFun: the C++ function to call.
  #   sep: separator streamed between arguments (default "").
  #   newline: whether to stream a final newline.
  #   useDigits: whether to use nOption 'digits' (if set) for numeric output.
  #   levelArg: name of an argument that is passed as a second C++ argument instead of streamed.
  Output <- function(code, symTab) {
    info <- getOperatorDef(code$name, "cppOutput")
    args <- code$args
    extraCppArgs <- ""
    if (!is.null(info$levelArg)) {
      iLevel <- which(names(args) == info$levelArg)
      if (length(iLevel) == 1) {
        extraCppArgs <- paste0(", ", compile_generateCpp(args[[iLevel]], symTab, asArg = TRUE))
        args <- args[-iLevel]
      }
    }
    items <- unlist(lapply(args, compile_generateCpp, symTab, asArg = TRUE))
    if (isTRUE(info$newline)) items <- c(items, '"\\n"')
    sep <- if (is.null(info$sep)) "" else info$sep
    streamed <- if (length(items) == 0) {
      '""'
    } else {
      paste0(items, collapse = if (nzchar(sep)) paste0(' << "', sep, '" << ') else " << ")
    }
    setup <- ""
    if (isTRUE(info$useDigits) && !is.null(get_nOption("digits"))) {
      setup <- paste0("nC_output_.precision(", get_nOption("digits"), "); nC_output_ << std::fixed; ")
    }
    paste0(
      "{std::ostringstream nC_output_; ", setup,
      "nC_output_ << ", streamed, "; ",
      info$cppFun, "(nC_output_", extraCppArgs, ");}"
    )
  }
)

inGenCppEnv(
  progress_bar <- function(code, symTab) {
    paste0(
      "Rprogress_bar(",
      compile_generateCpp(code$args[[1]], symTab), ",",
      compile_generateCpp(code$args[[2]], symTab),
      ")"
    )
  }
)

# Perhaps we don't need this if we rename the C++ wrapper to be `progress_update`.
# But we might want to allow arguments to be passed through...
inGenCppEnv(
  progress_update <- function(code, symTab) {
    "Rprogress_update()"
  }
)

inGenCppEnv(
  Rbrowser <- function(code, symTab) {
    view <- code$aux$compileArgs$view
    view <- eval(view)
    update <- code$aux$compileArgs$update
    update <- eval(update)
    inline_vector_view <- if (length(view)) {
      paste0("{", paste0("\"", view, "\"", collapse = ", "), "}")
    } else {
      "{}"
    }
    inline_vector_update <- if (length(update)) {
      paste0("{", paste0("\"", update, "\"", collapse = ", "), "}")
    } else {
      "{}"
    }
    view_variadic_args <- character()
    if (length(view)) {
      view_variadic_args <- paste0(view, collapse = ", ")
    }
    variadic_sep <- if (length(update) && length(view)) ", " else character()
    update_variadic_args <- character()
    if (length(update)) {
      update_variadic_args <- paste0(update, collapse = ", ")
    }
    paste0(
      "Rbrowser(", inline_vector_view, ", ",
      inline_vector_update,
      if (inline_vector_view != "{}" || inline_vector_update != "{}") "," else "", # Avoid extra comma if no vars specified.
      view_variadic_args,
      variadic_sep,
      update_variadic_args,
      ")"
    )
  }
)
