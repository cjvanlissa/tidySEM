# The first starting values at which the likelihood can be computed
admissible_starts <- function(model){
  starts <- list(
    function() regression_starts(model),
    # Equality constraints and missing values can make covariances inadmissible
    function() regression_starts(model, covariances = FALSE),
    function() simple_starts(model, type = "ULS")
  )
  for(start in starts){
    out <- start()
    once <- OpenMx::mxModel(out, OpenMx::mxComputeOnce("fitfunction", "fit"))
    fit <- try(OpenMx::mxRun(once, silent = TRUE)$output$fit, silent = TRUE)
    if(isTRUE(is.finite(fit))) break
  }
  out
}

# Starting values from regressions, in which one indicator represents each latent
# variable
regression_starts <- function(model, covariances = TRUE){
  for(n in names(model@submodels)){
    model[[n]] <- regression_starts(model[[n]], covariances)
  }
  data <- model$data$observed
  if(is.data.frame(data) & !is.null(model[["A"]])){
    weights <- model$data$weight
    weights <- if(isTRUE(weights %in% names(data))) data[[weights]] else rep(1, nrow(data))
    paths <- model$A$free | model$A$values != 0
    for(i in seq_along(model@latentVars)){ # Repeat for higher order factors
      for(v in setdiff(model@latentVars, names(data))){
        indicators <- intersect(rownames(paths)[paths[, v]], names(data))
        if(length(indicators) == 0) next
        # Use an indicator with a fixed loading, if there is one
        free <- model$A$free[indicators, v]
        marker <- indicators[order(free)][1]
        loading <- if(all(free)) 1 else model$A$values[marker, v]
        # The mean of latent variables is zero, unless it is a parameter
        center <- !isTRUE(model$M$free[1, v])
        data[[v]] <- numeric_scores(data[[marker]], weights, center) / loading
      }
    }
    model <- mx_starts_auxiliary(model, data, weights, covariances = covariances)
  }
  # Parameters with the same label must have the same starting value
  OpenMx::omxAssignFirstParameters(model)
}

# Ordinal variables get a mean of zero and a variance of one
numeric_scores <- function(x, weights, center = FALSE){
  scores <- as.numeric(x)
  mom <- weighted_moments(data.frame(scores), weights)
  if(is.null(mom)) return(scores)
  if(center | is.ordered(x)) scores <- scores - mom$mean
  if(is.ordered(x)) scores <- scores / sqrt(mom$cov[1])
  scores
}

simple_starts <- function (model, type = c("ULS", "DWLS"))
{
  type <- type[1]
  isMultiGroupModel <- (is.null(model$expectation) && inherits(model$fitfunction, "MxFitFunctionMultigroup"))
  if (isMultiGroupModel) {
    submNames <- names(model@submodels)
    wmodel <- model
    for (amod in submNames) {
      wmodel[[amod]] <- OpenMx::mxModel(model[[amod]], asdhelper(model,
                                                                   subname = amod, type = type))
    }
    wmodel <- OpenMx::mxModel(wmodel, OpenMx::mxFitFunctionMultigroup(submNames))
  }
  else {
    wmodel <- OpenMx::mxModel(model, asdhelper(model,
                                                 type = type))
  }
  wmodel <- OpenMx::mxOption(wmodel, "Calculate Hessian", "No")
  wmodel <- OpenMx::mxOption(wmodel, "Standard Errors", "No")
  # End omxBuildAutoStartModel
  wmodel <- OpenMx::mxRun(wmodel, silent = TRUE)
  newparams <- coef(wmodel)
  oldparams <- coef(model)
  model <- OpenMx::omxSetParameters(model, values = newparams, labels = names(oldparams))
  return(model)
}


#' @importFrom stats coef cov
asdhelper <- function (model, subname = model@name, type)
{
  exps <-
    OpenMx::mxGetExpected(model, c("covariance", "means", "thresholds"),
                  subname = subname)
  useVars <- colnames(exps$means)
  data <- model[[subname]]$data$observed
  data <- data[, useVars, drop = FALSE]

  if (type == "ULS") {
    if(!any(sapply(data, is.ordered))){
      os <- list(cov = cov(data, use = "pair"))
      if (length(exps$means) > 0)
        os$means <- colMeans(data, na.rm = TRUE)
      return(list(
        OpenMx::mxData(
          data,
          type = "raw",
          numObs = nrow(data),
          observedStats = os
        ),
        OpenMx::mxFitFunctionWLS("ULS",
                         fullWeight = FALSE)
      ))
    }
    return(list(
      OpenMx::mxData(
        data,
        type = "raw"
      ),
      OpenMx::mxFitFunctionWLS("ULS",
                       fullWeight = FALSE)
    ))
  }
  mdata <- OpenMx::mxData(
    data,
    type = "raw"
  )
  return(list(mdata, OpenMx::mxFitFunctionWLS(
    type,
    ifelse(length(exps$means) >
             0, "marginals", "cumulants"),
    type != "ULS"
  )))
}


# With fixed.x = TRUE, the variances of exogenous variables are fixed to zero,
# until their sample values are known. Fix the means and (co)variances of these
# variables to the sample values. As in lavaan, this requires complete data.
fix_x <- function(model){
  if(is.null(model$data)){
    for(n in names(model@submodels)) model[[n]] <- fix_x(model[[n]])
    return(model)
  }
  # The data can belong to the model, or to all classes of a mixture model
  vars <- lapply(c(list(model), model@submodels), function(m){
    x <- exogenous(m, model$data$observed)
    if(length(x) > 0) x[diag(m$S$values)[x] == 0]
  })
  if(length(unlist(vars)) == 0) return(model)
  complete <- stats::complete.cases(model$data$observed[unique(unlist(vars))])
  if(!all(complete)){
    warning("Dropped ", sum(!complete), " cases with missing values on ",
            "exogenous variables. Use fixed.x = FALSE to retain these cases.",
            call. = FALSE)
    model@data@observed <- model$data$observed[complete, , drop = FALSE]
    model@data@numObs <- sum(complete)
  }
  model <- fix_x_values(model, vars[[1]], model$data)
  for(i in seq_along(model@submodels)){
    model@submodels[[i]] <- fix_x_values(model@submodels[[i]], vars[[i+1]], model$data)
  }
  model
}

fix_x_values <- function(model, vars, data){
  if(length(vars) == 0) return(model)
  x <- sample_moments(data, vars)
  S <- is_fixed(model$S)[vars, vars] & model$S$values[vars, vars] == 0
  model$S$values[vars, vars][S] <- x$S[S]
  if(!is.null(model[["M"]])){
    M <- is_fixed(model$M)[1, vars] & model$M$values[1, vars] == 0
    model$M$values[1, vars][M] <- x$M[M]
  }
  model
}

# Number of means and (co)variances of exogenous variables that are fixed to
# their sample values
n_fixed_x <- function(model){
  if(is.null(model$data)){
    return(sum(vapply(model@submodels, n_fixed_x, numeric(1))))
  }
  vars <- exogenous(model, model$data$observed)
  if(length(vars) == 0) return(0)
  x <- sample_moments(model$data, vars)
  same <- function(mat, value) is_fixed(mat) & abs(mat$values - value) < 1e-8
  S <- same(model$S[vars, vars], x$S)
  exo <- which(diag(S))
  S <- S[exo, exo, drop = FALSE]
  M <- if(is.null(model[["M"]])) FALSE else same(model$M[1, vars], x$M)[exo]
  sum(S[lower.tri(S, diag = TRUE)], M)
}

is_fixed <- function(mat) !mat$free & is.na(mat$labels)

# Observed variables that have a fixed variance, and no predictors
exogenous <- function(model, data){
  if(!inherits(model$expectation, "MxExpectationRAM")) return(character(0))
  is_num <- vapply(data, is.numeric, logical(1))
  vars <- intersect(model$manifestVars, names(data)[is_num])
  no_predictors <- rowSums(!is_fixed(model$A) | model$A$values != 0) == 0
  vars[no_predictors[vars] & diag(is_fixed(model$S))[vars]]
}

sample_moments <- function(data, vars){
  x <- as.matrix(data$observed[vars])
  weights <- rep(1, nrow(x))
  if(isTRUE(data$weight %in% names(data$observed))){
    weights <- data$observed[[data$weight]]
  }
  weights <- weights / sum(weights)
  means <- colSums(weights * x)
  x <- sweep(x, 2, means)
  covs <- crossprod(x, weights * x)
  list(S = (covs + t(covs)) / 2, M = means) # Exactly symmetric
}


#' @importFrom stats lm.wfit weighted.mean
mx_starts_auxiliary <- function(model, data, weights,
                             alpha = 0.5,
                             min_variance = 1e-3,
                             covariances = TRUE) {

  stopifnot(
    inherits(model, "MxModel"),
    is.data.frame(data),
    length(weights) == nrow(data)
  )

  weights <- as.numeric(weights)
  weights[!is.finite(weights) | weights < 0] <- 0

  if (sum(weights) <= 0) {
    weights[] <- 1
  }

  # All variables in the data, which can include scores for latent variables
  vars <- intersect(c(model@manifestVars, model@latentVars), names(data))

  continuous <- vars[vapply(
    data[vars],
    function(z) is.numeric(z) && !is.factor(z),
    logical(1)
  )]

  ordinal <- vars[vapply(
    data[vars],
    is.ordered,
    logical(1)
  )]

  # Initialize ordinal thresholds
  if(length(ordinal) > 0){
    thrsh <- mx_data_quantiles(data[, ordinal, drop = FALSE], weights = weights, alpha = alpha)
    for (v in ordinal) {

      thresholds <- thrsh[[v]]

      # Regression of a response with a residual variance of one
      predictors <- continuous[
        model$A$free[v, continuous] | model$A$values[v, continuous] != 0
      ]
      fit <- if (length(predictors)) weighted_regression(
        y = numeric_scores(data[[v]], weights),
        X = data[predictors],
        w = weights,
        min_variance = .2)

      if (!is.null(fit)) {

        slopes <- fit$coefficients[predictors] / sqrt(fit$variance)
        use <- model$A$free[v, predictors] & is.finite(slopes)
        model$A$values[v, predictors[use]] <- slopes[use]

        # Thresholds that reproduce the proportions of the categories
        mom <- weighted_moments(
          as.matrix(data[predictors]) %*% model$A$values[v, predictors],
          weights
        )
        thresholds <- thresholds * sqrt(1 + mom$cov[1]) + mom$mean
      }

      if ("Thresholds" %in% names(model@matrices)) {

        nr <- min(length(thresholds), nrow(model$Thresholds$values))

        free <- model$Thresholds$free[seq_len(nr), v]

        model$Thresholds$values[seq_len(nr)[free], v] <- thresholds[seq_len(nr)][free]
      }

      if ("mat_dev" %in% names(model@matrices)) {

        deviations <- c(thresholds[1], diff(thresholds))

        nr <- min(length(deviations), nrow(model$mat_dev$values))

        free <- model$mat_dev$free[seq_len(nr), v ]

        model$mat_dev$values[seq_len(nr)[free], v] <- deviations[seq_len(nr)][free]
      }
    }
  }

  # Initialize continuous means, regressions, and residual variances
  residuals <- list()
  for (v in continuous) {

    # The minimum is a proportion of the variance of variables on a small scale
    mom <- weighted_moments(
      data[v], weights
    )

    if (is.null(mom)) next

    minimum <- min_variance
    if (mom$cov[1] > 0) minimum <- minimum * min(1, mom$cov[1])

    # Predictors of v, based on RAM A matrix
    predictors <- continuous[
      vapply(
        continuous,
        function(p) isTRUE(model$A$free[v, p]),
        logical(1)
      )
    ]

    if (!length(predictors)) {

      # Intercept-only model
      if (isTRUE(model$M$free[1, v])) {
        model$M$values[1, v] <- mom$mean[v]
      }

      if (isTRUE(model$S$free[v, v])) {
        model$S$values[v, v] <- max(
          mom$cov[v, v], minimum
        )
      }

      residuals[[v]] <- data[[v]] -
        mom$mean[v]

    } else {

      fit <- weighted_regression(
        y = data[[v]],
        X = data[predictors],
        w = weights,
        min_variance = minimum)

      if (is.null(fit)) next

      # Regression coefficients
      for (p in predictors) {

        if (isTRUE(model$A$free[v, p]) &&
            is.finite(fit$coefficients[p])) {

          model$A$values[v, p] <-
            fit$coefficients[p]
        }
      }

      # Intercept
      if (isTRUE(model$M$free[1, v]) &&
          is.finite(fit$coefficients["(Intercept)"])) {

        model$M$values[1, v] <-
          fit$coefficients["(Intercept)"]
      }

      # Residual variance
      if (isTRUE(model$S$free[v, v])) {
        model$S$values[v, v] <- fit$variance
      }

      # Residuals for all observations
      b <- fit$coefficients[predictors]
      b[is.na(b)] <- 0

      residuals[[v]] <- data[[v]] -
        fit$coefficients["(Intercept)"] -
        as.matrix(data[predictors]) %*% b
    }
  }

  # Initialize residual covariances
  if (covariances && "S" %in% names(model@matrices)) {

    for (i in seq_along(continuous)) {
      for (j in seq_len(i - 1L)) {

        v1 <- continuous[i]
        v2 <- continuous[j]

        if (!isTRUE(model$S$free[v1, v2]) &&
            !isTRUE(model$S$free[v2, v1])) {
          next
        }

        if (is.null(residuals[[v1]]) ||
            is.null(residuals[[v2]])) {
          next
        }

        r1 <- as.numeric(residuals[[v1]])
        r2 <- as.numeric(residuals[[v2]])

        keep <- is.finite(r1) &
          is.finite(r2) &
          weights > 0

        if (sum(keep) < 2L) next

        w <- weights[keep]

        mu1 <- stats::weighted.mean(r1[keep], w)
        mu2 <- stats::weighted.mean(r2[keep], w)

        covariance <- sum(
          w *
            (r1[keep] - mu1) *
            (r2[keep] - mu2)
        ) / sum(w)

        if (isTRUE(model$S$free[v1, v2])) {
          model$S$values[v1, v2] <- covariance
        }

        if (isTRUE(model$S$free[v2, v1])) {
          model$S$values[v2, v1] <- covariance
        }
      }
    }
  }

  model
}


# Weighted mean and covariance, using complete cases
weighted_moments <- function(dat, w) {

  keep <- complete.cases(dat) & w > 0
  dat <- as.matrix(dat[keep, , drop = FALSE])
  w <- w[keep]

  if (!nrow(dat) || sum(w) <= 0) {
    return(NULL)
  }

  mu <- colSums(dat * w) / sum(w)

  centered <- sweep(dat, 2, mu, "-")

  cov <- crossprod(
    centered * sqrt(w),
    centered * sqrt(w)
  ) / sum(w)

  list(mean = mu, cov = cov)
}

# Weighted least squares for one dependent variable
weighted_regression <- function(y, X, w, min_variance = 1e-3) {

  dat <- data.frame(y = y, X, check.names = FALSE)

  keep <- complete.cases(dat) & w > 0

  if (sum(keep) < 2L) {
    return(NULL)
  }

  y <- y[keep]
  X <- as.matrix(X[keep, , drop = FALSE])
  w <- w[keep]

  # Intercept and predictors
  X <- cbind("(Intercept)" = 1, X)

  fit <- tryCatch(
    stats::lm.wfit(
      x = X,
      y = y,
      w = w
    ),
    error = function(e) NULL
  )

  if (is.null(fit)) {
    return(NULL)
  }

  coefs <- fit$coefficients
  names(coefs) <- colnames(X)

  residuals <- as.numeric(y - X %*% replace(coefs, is.na(coefs), 0))

  variance <- sum(w * residuals^2) / sum(w)

  list(
    coefficients = coefs,
    residuals = residuals,
    variance = max(variance, min_variance)
  )
}
