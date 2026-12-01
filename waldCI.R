# 1. Define the S4 class
setClass(
  "waldCI",
  slots = c(
    lb = "numeric",
    ub = "numeric",
    mean = "numeric",
    stern = "numeric",
    level = "numeric"
  )
)


# 2. Define the validator
setValidity("waldCI", function(object) {
  
  values <- list(
    object@lb,
    object@ub,
    object@mean,
    object@stern,
    object@level
  )
  
  # Each slot must contain one finite number
  if (any(lengths(values) != 1L)) {
    return("All slots must contain a single number.")
  }
  
  if (any(!is.finite(unlist(values)))) {
    return("All values must be finite.")
  }
  
  # Confidence level must be between 0 and 1
  if (object@level <= 0 || object@level >= 1) {
    return("Confidence level must be between 0 and 1.")
  }
  
  # Standard error must be nonnegative
  if (object@stern < 0) {
    return("Standard error must be nonnegative.")
  }
  
  # Lower bound must not exceed upper bound
  if (object@lb > object@ub) {
    return("Lower bound cannot exceed upper bound.")
  }
  
  TRUE
})


# Helper function: calculate bounds from mean and SE
wald_bounds <- function(mean, stern, level) {
  z <- qnorm((1 + level) / 2)
  c(mean - z * stern, mean + z * stern)
}


# 3. Custom constructor
makeWaldCI <- function(level, mean = NULL, stern = NULL,
                       lb = NULL, ub = NULL) {
  
  if (length(level) != 1L || !is.numeric(level) ||
      !is.finite(level) || level <= 0 || level >= 1) {
    stop("Level must be a single number between 0 and 1.")
  }
  
  # Case 1: mean and standard error are provided
  if (!is.null(mean) && !is.null(stern) &&
      is.null(lb) && is.null(ub)) {
    
    if (length(mean) != 1L || length(stern) != 1L ||
        !is.numeric(mean) || !is.numeric(stern) ||
        !is.finite(mean) || !is.finite(stern) ||
        stern < 0) {
      stop("Invalid mean or standard error.")
    }
    
    bounds <- wald_bounds(mean, stern, level)
    lb <- bounds[1]
    ub <- bounds[2]
    
    # Case 2: lower and upper bounds are provided
  } else if (!is.null(lb) && !is.null(ub) &&
             is.null(mean) && is.null(stern)) {
    
    if (length(lb) != 1L || length(ub) != 1L ||
        !is.numeric(lb) || !is.numeric(ub) ||
        !is.finite(lb) || !is.finite(ub) ||
        lb > ub) {
      stop("Invalid confidence interval bounds.")
    }
    
    mean <- (lb + ub) / 2
    z <- qnorm((1 + level) / 2)
    stern <- (ub - lb) / (2 * z)
    
  } else {
    stop("Provide either mean and stern, or lb and ub.")
  }
  
  new(
    "waldCI",
    lb = as.numeric(lb),
    ub = as.numeric(ub),
    mean = as.numeric(mean),
    stern = as.numeric(stern),
    level = as.numeric(level)
  )
}


# 4. Define the show method
setMethod("show", "waldCI", function(object) {
  cat("Wald Confidence Interval\n")
  cat("Confidence level:", object@level, "\n")
  cat("Mean:", object@mean, "\n")
  cat("Standard error:", object@stern, "\n")
  cat("Interval: [", object@lb, ", ",
      object@ub, "]\n", sep = "")
})


# 5. Define getter methods

setGeneric("lb", function(object) standardGeneric("lb"))
setMethod("lb", "waldCI", function(object) object@lb)

setGeneric("ub", function(object) standardGeneric("ub"))
setMethod("ub", "waldCI", function(object) object@ub)

# mean() is an existing generic
setMethod("mean", "waldCI", function(x, ...) x@mean)

setGeneric("stern", function(object) standardGeneric("stern"))
setMethod("stern", "waldCI", function(object) object@stern)

setGeneric("level", function(object) standardGeneric("level"))
setMethod("level", "waldCI", function(object) object@level)


# 6. Define setter methods

setGeneric("lb<-", function(object, value) {
  standardGeneric("lb<-")
})

setReplaceMethod("lb", "waldCI", function(object, value) {
  object@lb <- as.numeric(value)
  validObject(object)
  
  object@mean <- (object@lb + object@ub) / 2
  z <- qnorm((1 + object@level) / 2)
  object@stern <- (object@ub - object@lb) / (2 * z)
  
  validObject(object)
  object
})


setGeneric("ub<-", function(object, value) {
  standardGeneric("ub<-")
})

setReplaceMethod("ub", "waldCI", function(object, value) {
  object@ub <- as.numeric(value)
  validObject(object)
  
  object@mean <- (object@lb + object@ub) / 2
  z <- qnorm((1 + object@level) / 2)
  object@stern <- (object@ub - object@lb) / (2 * z)
  
  validObject(object)
  object
})


setGeneric("mean<-", function(object, value) {
  standardGeneric("mean<-")
})

setReplaceMethod("mean", "waldCI", function(object, value) {
  object@mean <- as.numeric(value)
  bounds <- wald_bounds(object@mean, object@stern, object@level)
  
  object@lb <- bounds[1]
  object@ub <- bounds[2]
  
  validObject(object)
  object
})


setGeneric("stern<-", function(object, value) {
  standardGeneric("stern<-")
})

setReplaceMethod("stern", "waldCI", function(object, value) {
  object@stern <- as.numeric(value)
  validObject(object)
  
  bounds <- wald_bounds(object@mean, object@stern, object@level)
  object@lb <- bounds[1]
  object@ub <- bounds[2]
  
  validObject(object)
  object
})


setGeneric("level<-", function(object, value) {
  standardGeneric("level<-")
})

setReplaceMethod("level", "waldCI", function(object, value) {
  object@level <- as.numeric(value)
  validObject(object)
  
  bounds <- wald_bounds(object@mean, object@stern, object@level)
  object@lb <- bounds[1]
  object@ub <- bounds[2]
  
  validObject(object)
  object
})


# 7. contains(): check whether a value is inside the CI
setGeneric("contains", function(object, value) {
  standardGeneric("contains")
})

setMethod("contains", "waldCI", function(object, value) {
  value >= object@lb & value <= object@ub
})


# 8. overlap(): check whether two CIs overlap
setGeneric("overlap", function(object1, object2) {
  standardGeneric("overlap")
})

setMethod(
  "overlap",
  signature(object1 = "waldCI", object2 = "waldCI"),
  function(object1, object2) {
    object1@lb <= object2@ub & object2@lb <= object1@ub
  }
)


# 9. as.numeric(): return the interval bounds
setMethod("as.numeric", "waldCI", function(x, ...) {
  c(x@lb, x@ub)
})


# 10. transformCI(): transform a confidence interval
setGeneric("transformCI", function(object, fun) {
  standardGeneric("transformCI")
})

setMethod("transformCI", "waldCI", function(object, fun) {
  
  if (!is.function(fun)) {
    stop("fun must be a function.")
  }
  
  warning("Only monotonic functions are appropriate for CI transformation.")
  
  new_bounds <- fun(c(object@lb, object@ub))
  
  if (!is.numeric(new_bounds) ||
      length(new_bounds) != 2L ||
      any(!is.finite(new_bounds))) {
    stop("The transformation must return two finite numbers.")
  }
  
  makeWaldCI(
    level = object@level,
    lb = min(new_bounds),
    ub = max(new_bounds)
  )
})
