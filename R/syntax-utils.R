# Merge two lavaanify tables



# Replace .p1. labels
replace_ps <- function(vec, repl_nums){
  out <- vec
  rep_these <- which(grepl("^\\.p\\d+\\.$", vec))
  out[rep_these] <- paste0(".p", repl_nums[gsub(".", "", substring(vec[rep_these], first = 3), fixed = T)], ".")
  out
}

#' @importFrom lavaan lavOptions
lav_from_dots <- function(...){
  dots <- list(...)
  # Check if any lavaan options are passed in dots
  Args_lav <- dots[is_lav_option(dots)]
  names(Args_lav) <- dotted(names(Args_lav))
  # Set default options corresponding to sem() and cfa()
  Args_lav_default <- list(
    int.ov.free = TRUE,
    int.lv.free = FALSE,
    auto.fix.first = TRUE,
    auto.fix.single = TRUE,
    auto.var = TRUE,
    auto.cov.lv.x = TRUE,
    auto.efa = TRUE,
    auto.th = TRUE,
    auto.delta = TRUE,
    auto.cov.y = TRUE,
    meanstructure = TRUE
  )
  # As in lavaan::cfa(), std.lv = TRUE identifies latent variables by their
  # variance instead of their first loading
  if(isTRUE(Args_lav[["std.lv"]])) Args_lav_default[["auto.fix.first"]] <- FALSE
  # If user did not specify default, overwrite
  for(this_arg in names(Args_lav_default)){
    if(!this_arg %in% names(Args_lav)){
      Args_lav[[this_arg]] <- Args_lav_default[[this_arg]]
    }
  }
  # Use the argument names of the installed version of lavaan
  lav_opts <- formalArgs(lavaanify)
  names(Args_lav) <- lav_opts[match(names(Args_lav), dotted(lav_opts))]
  return(Args_lav)
}

# Which elements of a list are arguments of lavaanify()? lavaan 0.7 renamed its
# arguments, e.g., from fixed.x to fixed_x; both names are recognized.
is_lav_option <- function(x){
  if(is.null(names(x))) return(rep(FALSE, length(x)))
  dotted(names(x)) %in% dotted(setdiff(formalArgs(lavaanify), "..."))
}

dotted <- function(x) gsub("_", ".", x, fixed = TRUE)
