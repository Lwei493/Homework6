# Problem 1

## a.

### define waldCI class


setClass("waldCI", slots = list(level = "numeric", 
                                mean = "numeric", 
                                sterr = "numeric", 
                                lb = "numeric", 
                                ub = "numeric")
)

### 1. Constructor

waldCI <- function(level = 0.95, mean = NULL, sterr = NULL, lb = NULL, ub = NULL) {
  z <- qnorm(1 - (1 - level) / 2)
  
  if (!is.null(mean) & !is.null(sterr)) {
    cal_lb <- mean - z * sterr
    cal_ub <- mean + z * sterr
    new("waldCI", level = level, mean = mean, sterr = sterr, lb = cal_lb, ub = cal_ub)
    
  } else if (!is.null(lb) && !is.null(ub)) {
    cal_mean <- (lb + ub) / 2
    cal_sterr <- (ub - lb) / (2 * z)
    new("waldCI", level = level, mean = cal_mean, sterr = cal_sterr, lb = lb, ub = ub)
    
  } else {
    stop("Must provide either (mean and sterr) OR (lb and ub).")
  }
}

### 2. Validator

# 2. Validator
setValidity("waldCI", function(object) {
  invalid <- character()
  
  # Check whether level is between 0 and 1
  if (length(object@level) != 1 | object@level <= 0 | object@level >= 1) {
    invalid <- c(invalid, "Confidence level must be between 0 and 1.")
  }
  
  # Check whether standard error is non-negative
  if (object@sterr < 0) {
    invalid <- c(invalid, "Standard error cannot be negative.")
  }
  
  # Check whether lower bound is larger than upper bound
  if (object@lb > object@ub) {
    invalid <- c(invalid, "Lower bound cannot be larger than upper bound.")
  }
  
  # Check for infinite boundaries
  if (!is.finite(object@lb) | !is.finite(object@ub)) {
    invalid <- c(invalid, "Confidence bounds must be finite (no infinite values).")
  }
  
  # Check the mathematical consistency among upper and lower bounds, and  mean,  standard error and level.
  z <- qnorm(1 - (1 - object@level) / 2)
  lb_z <- object@mean - z * object@sterr
  ub_z <- object@mean + z * object@sterr
  
  if (!(all.equal(object@lb, lb_z) == TRUE) | !(all.equal(object@ub, ub_z) == TRUE)) {
    invalid <- c(invalid, "Inconsistent internal state: lb/ub do not match the values calculated using the mean standard error and the level.")
  }
  
  if (length(invalid) == 0) TRUE 
  
  else invalid
})

### 3. Show method

##' @title Show a `waldCI` object.
##'
##' @param object A `waldCI` object.
setMethod("show", "waldCI", function(object) {
  cat(sprintf("Wald Confidence Interval:\n"))
  cat(sprintf("  Level: %g%%\n", object@level * 100))
  cat(sprintf("  Interval: [%f, %f]\n", object@lb, object@ub))
  cat(sprintf("  Mean: %f\n", object@mean))
  cat(sprintf("  Standard Error: %f\n", object@sterr))
})

### 4. Accessors

setGeneric("lb", function(object) standardGeneric("lb"))
##' @title Get the lower bound of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @return The lower bound value.
setMethod("lb", "waldCI", function(object) object@lb)

setGeneric("ub", function(object) standardGeneric("ub"))
##' @title Get the upper bound of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @return The upper bound value.
setMethod("ub", "waldCI", function(object) object@ub)

setGeneric("ave", function(object) standardGeneric("ave"))
##' @title Get the mean of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @return The mean value.
setMethod("ave", "waldCI", function(object) object@mean)

setGeneric("sterr", function(object) standardGeneric("sterr"))
##' @title Get the standard error of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @return The standard error value.
setMethod("sterr", "waldCI", function(object) object@sterr)

setGeneric("level", function(object) standardGeneric("level"))
##' @title Get the confidence level of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @return The confidence level value.
setMethod("level", "waldCI", function(object) object@level)

### 5. Setters

setGeneric("lb<-", function(object, value) standardGeneric("lb<-"))
##' @title Set the lower bound of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @param value New lower bound.
##' @return The updated `waldCI` object.
setMethod("lb<-", "waldCI", function(object, value) {
  z <- qnorm(1 - (1 - object@level) / 2)
  new_mean <- (value + object@ub) / 2
  new_sterr <- (object@ub - value) / (2 * z)
  object@lb <- value
  object@mean <- new_mean
  object@sterr <- new_sterr
  validObject(object)
  object}
)

setGeneric("ub<-", function(object, value) standardGeneric("ub<-"))
##' @title Set the upper bound of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @param value New upper bound.
##' @return The updated `waldCI` object.
setMethod("ub<-", "waldCI", function(object, value) {
  z <- qnorm(1 - (1 - object@level) / 2)
  new_mean <- (object@lb + value) / 2
  new_sterr <- (value - object@lb) / (2 * z)
  object@ub <- value
  object@mean <- new_mean
  object@sterr <- new_sterr
  validObject(object)
  object}
)

setGeneric("mean<-", function(object, value) standardGeneric("mean<-"))
##' @title Set the mean of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @param value New mean.
##' @return The updated `waldCI` object.
setMethod("mean<-", "waldCI", function(object, value) {
  z <- qnorm(1 - (1 - object@level) / 2)
  object@mean <- value
  object@lb <- value - z * object@sterr
  object@ub <- value + z * object@sterr
  validObject(object)
  object}
)

setGeneric("sterr<-", function(object, value) standardGeneric("sterr<-"))
##' @title Set the standard error of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @param value New standard error.
##' @return The updated `waldCI` object.
setMethod("sterr<-", "waldCI", function(object, value) {
  z <- qnorm(1 - (1 - object@level) / 2)
  object@sterr <- value
  object@lb <- object@mean - z * value
  object@ub <- object@mean + z * value
  validObject(object)
  object}
)

setGeneric("level<-", function(object, value) standardGeneric("level<-"))
##' @title Set the confidence level of a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @param value New confidence level.
##' @return The updated `waldCI` object.
setMethod("level<-", "waldCI", function(object, value) {
  z <- qnorm(1 - (1 - value) / 2)
  object@level <- value
  object@lb <- object@mean - z * object@sterr
  object@ub <- object@mean + z * object@sterr
  validObject(object)
  object}
)

### 6. contains method: returning a logical of whether a value is within a CI.

setGeneric("contains", function(object, value) standardGeneric("contains"))
##' @title Check if a value is within a `waldCI` object.
##'
##' @param object A `waldCI` object.
##' @param value A numeric value to test.
##' @return A logical value.
setMethod("contains", "waldCI", function(object, value) {
  value >= object@lb & value <= object@ub}
)

### 7. overlap method: takes in two waldCI’s, and returns a logical of whether the two confidence intervals overlap.

setGeneric("overlap", function(object1, object2) standardGeneric("overlap"))
##' @title Check if two `waldCI` objects overlap.
##'
##' @param object1 A `waldCI` object.
##' @param object2 A `waldCI` object.
##' @return A logical value.
setMethod("overlap", c("waldCI", "waldCI"), function(object1, object2) {
  !(object1@ub < object2@lb | object2@ub < object1@lb)}
)

### 8. as.numeric method: return c(lb, ub). (Hint: The second argument of setGeneric is not needed when an existing s3 function uses the .Primitive function.)

##' @title Coerce a `waldCI` object to a numeric vector.
##'
##' @param x A `waldCI` object.
##' @param ... Additional arguments.
##' @return A numeric vector containing lower and upper bounds.
setMethod("as.numeric", "waldCI", function(x, ...) {
  c(x@lb, x@ub)}
)

### 9. transformCI method: takes in a function and a waldCI, and returns the transformed waldCI object. Warn the user that only monotonic functions make sense.

setGeneric("transformCI", function(ci, func) standardGeneric("transformCI"))

##' @title Transform a `waldCI` object.
##'
##' Applies a transformation function to the lower and upper bounds of a `waldCI` object.
##' Note: Only monotonic functions make sense for this operation.
##' @param ci A `waldCI` object.
##' @param func A transformation function (e.g., `sqrt`, `log`).
##' @return A new, transformed `waldCI` object.
setMethod("transformCI", 
          signature(ci = "waldCI", func = "function"),
          function(ci, func) {
            
            warning("Only monotonic functions are appropriate for CI transformation.")
            
            new_bounds <- func(c(ci@lb, ci@ub))
            
            new_ci <- waldCI(level = ci@level, 
                             lb = min(new_bounds), 
                             ub = max(new_bounds))
            
            return(new_ci)}
)
