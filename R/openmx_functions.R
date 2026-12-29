#' @title Apply pattern replacement over a vector
#' @description \code{lsub} returns a list of the same length as
#' \code{replacement}, each element of which is the result of applying
#' \code{\link[base:grep]{gsub}} to \code{x} using \code{\link{lapply}}.
#' @param x A character vector where matches are sought.
#' @param replacement a character vector of length 1 or more. Each element is
#' applied to \code{x} in turn. Default: NULL
#' @param pattern A character string containing a regular expression (or
#' character string when \code{fixed = TRUE}). Default: \code{'{C}'}.
#' @param fixed logical. If TRUE, pattern is a string to be matched as is.
#' Default: TRUE
#' @param ... Parameters passed on to \code{\link[base:grep]{gsub}}.
#' @return A list of results returned by \code{\link[base:grep]{gsub}}.
#' @examples
#' lsub("a{C}", 1:3)
#' @rdname lsub
#' @export
lsub <- function(x, replacement = NULL, pattern = "{C}", fixed = TRUE, ...){
  lapply(replacement, gsub, pattern = pattern, x = x, fixed = fixed, ...)
}


# @importFrom utils getFromNamespace
#vnames <- getFromNamespace("vnames", "lavaan")


#' @title Convert lavaan syntax to RAM specification
#' @description Converts SEM models to RAM models for
#' \code{OpenMx}.
#' @details For models specified using lavaan syntax, the procedure is as
#' follows:
#' \enumerate{
#'  \item Apply \code{\link[lavaan]{lavaanify}} to the \code{model}. The default
#'  arguments to \code{\link[lavaan]{lavaanify}} correspond to those of the
#'  \code{\link[lavaan]{sem}} function.
#'  \item Apply the method for `data.frame` to the resulting lavaan parameter
#'  table. This uses \code{\link[OpenMx]{mxPath}} for means, regression
#'  coefficients, and (co)variances, and the specified `threshold_method` for
#'  thresholds.
#'  \item Apply \code{\link[OpenMx]{mxModel}} to the resulting list of `mxPath`
#'  and `mxMatrix` elements to create an `mxModel` using RAM specification.
#' }
#' If `fixed.x = TRUE` is passed on to \code{\link[lavaan]{lavaanify}}, the means
#' and (co)variances of exogenous observed variables are fixed to their sample
#' values, as in `lavaan`, and cases with missing values on these variables are
#' dropped. The likelihood in `OpenMx` includes these variables, so its value
#' differs from the one reported by `lavaan`.
#' @param x An object for which a method exists, such as a \code{tidy_sem}
#' object, or character vector describing the user-specified model using
#' the lavaan model syntax.
# @param groups Optional character vector for multi-group models, containing
# either group names, or if
# \code{x} is an object that contains data, the name of the column that
# contains a grouping
# variable.
# @param data Optional data.frame to include in the model.
#' @param ... Parameters passed on to other functions.
#' @return Returns an \code{\link[OpenMx]{mxModel}}.
#' @examples
#' as_ram("y ~ x")
#' @rdname as_ram
#' @export
#' @importFrom lavaan lavaanify
# @importFrom OpenMx mxModel imxReportProgress
# @importFrom OpenMx mxAutoStart mxData mxExpectationMixture mxPath
# @importFrom OpenMx mxFitFunctionML mxMatrix mxModel mxRun mxTryHard
# @importFrom OpenMx omxAssignFirstParameters mxCompare mxFitFunctionMultigroup
#' @importFrom lavaan mplus2lavaan.modelSyntax
#' @importFrom stats cutree dist hclust
#' @importFrom methods formalArgs
# @import OpenMx
as_ram <- function(x, ...){
  if(!isTRUE(requireNamespace("OpenMx", quietly = TRUE))) {
    return(NULL)
  }
  UseMethod("as_ram", x)
}

#' @method as_ram character
#' @export
as_ram.character <- function(x, groups = NULL, data = NULL, ...) {
  Args_lav <- lav_from_dots(...)

  # Construct arguments without duplicates
  args <- Args_lav
  args$model <- x

  if (!is.null(groups)) {
    args$ngroups <- if (length(groups) == 1L && !is.null(data)) {
      length(unique(data[[groups]]))
    } else {
      length(groups)
    }
  }

  x <- do.call(lavaanify, args)

  as_ram(
    x = x,
    groups = groups,
    data = data,
    ...
  )
}

#' @method as_ram tidy_sem
#' @export
as_ram.tidy_sem <- function(x, ...) {
  args <- list(x = x$syntax)
  args[names(list(...))] <- list(...)
  if (is.null(args$data)) {
    args$data <- x$data
  }
  gv <- group_var(x)
  if (!is.null(gv)) {
    args$groups <- gv
  }
  do.call(as_ram, args)
}
#' @method as_ram data.frame
#' @param groups Character, either corresponding to the name of a column in
#' `data`, or else a vector of group names.
#' @param data Optional, a `data.frame` which is added to the model. Thresholds
#' are added for dependent variables and indicators that are ordered factors.
#' @param threshold_method Character, one of `c("mxThreshold", "mx_deviances")`.
#' Method used to specify thresholds for ordinal indicators. See the
#' `mxThreshold` function in the `OpenMx` package, and
#' \code{\link{mx_deviances}}, respectively.
#' @rdname as_ram
#' @export
as_ram.data.frame <- function(x, groups = NULL, data = NULL,
                              threshold_method = "mxThreshold", ...) {
  if (!all(c("lhs", "rhs", "op", "free", "ustart") %in% names(x))) {
    stop("Not a valid lavaan parameter table.")
  }

  x <- add_thresholds(x, data)

  # OpenMx constrains parameters with the same label by itself
  x <- x[!is_label_constraint(x), , drop = FALSE]

  groupnames <- groups
  usedata <- !is.null(data)

  if (length(groups) == 1L && usedata) {
    groupnames <- as.character(unique(data[[groups]]))
  }

  if (!is.null(x[["group"]])) {
    x <- x[x$group != 0, , drop = FALSE]

    if (length(unique(x[["group"]])) > 1L) {
      grps <- lapply(seq_along(groupnames), function(i) {

        group_x <- x[
          x$group == i,
          names(x) != "group",
          drop = FALSE
        ]

        group_data <- if (usedata) {
          data[
            data[[groups]] == groupnames[i],
            names(data) != groups,
            drop = FALSE
          ]
        } else {
          NULL
        }

        out <- as_ram(
          x = group_x,
          data = group_data,
          threshold_method = threshold_method,
          ...
        )

        OpenMx::mxModel(
          out,
          name = groupnames[i],
          OpenMx::mxFitFunctionML()
        )
      })

      grps <- do.call(
        OpenMx::mxModel,
        c(
          list(
            model = "mg",
            OpenMx::mxFitFunctionMultigroup(groupnames)
          ),
          grps
        )
      )

      return(grps)
    }
  }
  dots <- list(...)
  if(!threshold_method %in% c("mx_deviances", "mxThreshold")){
    message(paste0("Argument `threshold_method` with value '", threshold_method, "' is not implemented."))
  }

  lavtab <- x
  # Parse categorical variables
  cats <- which(lavtab$op %in% c("|", "~*~"))
  catlist <- NULL
  if(length(cats) > 0){
    cattab <- lavtab[cats, , drop = FALSE]
    cattab$label[cattab$label == ""] <- NA
    lavtab <- lavtab[-cats, ]
    threshtab <- cattab[cattab$op == "|", , drop = FALSE]
    catvars <- unique(threshtab$lhs)
    num_thresholds <- sapply(catvars, function(v){length(unique(threshtab$rhs[threshtab$lhs == v]))})
    maxthresh <- max(num_thresholds)
    # Get tvalues for all methods
    if(any(!is.na(threshtab$ustart)) & !all(!is.na(threshtab$ustart))){
      message("User starts for categorical variable thresholds were ignored; either specify ALL thresholds by hand, or remove constraints. You can apply constraints to the `mxModel` object returned by `as_ram()`.")
    }
    if(all(!is.na(threshtab$ustart))){ # All start values provided
      tvalues <- unlist(lapply(catvars, function(v){
        tmp <- threshtab[threshtab$lhs == v, ]
        tmp$ustart[order(tmp$rhs)]
      }))
    } else {
      if(usedata){
        tvalues <- mx_data_quantiles(data[, catvars, drop = FALSE])
      } else {
        tvalues <- OpenMx::mxNormalQuantiles(nBreaks = num_thresholds)
      }
    }
    # Select threshold method
    if(threshold_method == "mx_deviances"){
      catlist <- mx_deviances(vars = catvars, nThresh = num_thresholds, values = tvalues, labels = threshtab$label)
    }
    if(threshold_method == "mxThreshold"){
      catlist <- lapply(unique(cattab$lhs), function(v){
        vthres <- cattab[cattab$lhs == v & cattab$op == "|", ]
        tvalues <- tryCatch(update_thresholds(vthres$ustart), error = function(e){
          stop("Could not complete thresholds for variable '", v, "'; either specify all thresholds by hand, or remove constraints.")
        })
        vthres <- vthres[order(vthres$rhs), ]
        Args <- list(
          vars = v,
          nThresh = nrow(vthres),
          free = !(vthres$free == 0),
          values = tvalues,
          labels = vthres$label
        )
        do.call(OpenMx::mxThreshold, Args)
      })
    }
  }
  # Parse defined parameters
  defined <- NULL
  defined_parameters <- which(lavtab$block == 0 & lavtab$plabel == "")
  if(length(defined_parameters) > 0){
    defined <- lavtab[defined_parameters, , drop = FALSE]
    lavtab <- lavtab[-defined_parameters, ]

  }
  # Identify observed and latent
  vnames <- lavaan::lavNames(object = lavtab, type = "all")

  if(!is.null(vnames[["lv"]])){
    latent <- unlist(vnames[["lv"]])
  } else {
    latent <- vector("character")
  }
  obs <- unlist(vnames[["ov"]])
  # Intercept needs rhs
  lavtab$rhs[lavtab$op == "~1"] <- "one"
  lavtab$op[lavtab$op == "~1"] <- "~"
  # Convert lavtab to paths
  mxpath_dots <- names(dots)[names(dots) %in% formalArgs(OpenMx::mxPath)]
  mxpath_dots <- dots[mxpath_dots]
  path_list <- lapply(1:nrow(lavtab), function(i){
    path <- lavtab[i, ]
    Args <- c(list(
      from = switch(path[["op"]],
                    "=~" = path[["lhs"]],
                    path[["rhs"]]),
      to = switch(path[["op"]],
                  "=~" = path[["rhs"]],
                  path[["lhs"]]),
      connect = "single",
      arrows = switch(path[["op"]],
                      `~~` = 2,
                      1),
      free = !(path[["free"]] == 0),
      values = path[["ustart"]]
    ), mxpath_dots)
    if(!path[["label"]] == "") Args$labels <- path[["label"]]
    do.call(fun_from_pack("OpenMx::mxPath"), Args)
  })
  if(length(defined) > 0){
    path_list <- c(
      path_list,
      lapply(1:nrow(defined), function(i){
        path <- defined[i, ]
        cl <- call(name = "OpenMx::mxAlgebra")
        cl[["expression"]] <- str2lang(path$rhs)
        cl[["name"]] <- path$lhs
        eval(cl)
      })
    )
  }
  if(!is.null(catlist)){
    path_list <- c(path_list, catlist)
  }
  # mxModel-specific arguments
  mxmodel_args <- list(
    model = "model",
    type='RAM',
    manifestVars = obs,
    latentVars = latent)
  mxmodel_dots <- names(dots)[names(dots) %in% formalArgs(OpenMx::mxModel)]
  if(isFALSE(is.null(mxmodel_dots))){
    mxmodel_args[mxmodel_dots] <- dots[mxmodel_dots]
  }
  out <- do.call(OpenMx::mxModel, c(mxmodel_args,
                     path_list))
  if(!is.null(catlist)){
    if(!threshold_method == "mxThreshold"){
      out$expectation$thresholds <- "Thresholds"
    }
  }
  # Add data if available
  if (usedata) {
    out <- mx_add_data(x = out, data = data, ...)
    out <- fix_x(out)
  }
  out
}


.mx_thresholds_internal <- function(df, ...){
  ord_vars <- sapply(df, inherits, what = "ordered")
  ord_var_nam <- names(df)[ord_vars]
  lapply(ord_var_nam, function(nam){
    tab <- table(df[[nam]])
    startvals <- qnorm(cumsum(prop.table(tab)[-length(tab)]))
    OpenMx::mxThreshold(vars = nam, nThresh = (length(tab)-1), free = TRUE, values = startvals)
  })
}
