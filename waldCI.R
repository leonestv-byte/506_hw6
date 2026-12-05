#' An S4 class.
#'
#' @description
#' Stores a wald confidence interval.
#'
#' @slot level a confidence level.
#' @slot mean the mean for a distribution.
#' @slot sterr the standard error for a distribution.
#' @slot lb the lower bound for a distribution.
#' @slot ub the upper bound for a distribution.
#'
#' @export
setClass("waldCI", slots = c(
  level = "numeric",
  mean = "numeric",
  sterr = "numeric",
  lb = "numeric",
  ub = "numeric"
))

# Validator - By Standard, we do not
# use roxygen for setValidity()
setValidity("waldCI", function(object) {
  
  has_level <- length(object@level) == 1
  if (!has_level) {
    stop("level cannot be empty.")
  }
  
  if (object@level > 1) {
    stop("level too high")
  }
  if ( length(object@level) == 1 && object@level < 0) {
    stop("level too high")
  }
  
  if (length(object@sterr) == 1 && object@sterr < 0) {
    stop ("can't have a negative sterr")
  }
  if (length(object@lb) == 1 && length(object@ub) == 1
      && object@lb > object@ub) {
    stop("can't have lb greater than ub")
  }
  if (length(object@lb) == 1 && length(object@ub) == 1
      && object@lb == Inf) {
    stop("can't have infinite lb")
  }
  if (length(object@lb) == 1 && length(object@ub) == 1
      && object@ub == Inf) {
    stop("can't have infinite ub")
  }
  
  has_mean <- length(object@mean) == 1
  has_sterr <- length(object@sterr) == 1
  has_lb <- length(object@lb) == 1
  has_ub <- length(object@ub) == 1
  
  option_1 <- has_mean & has_sterr
  option_2 <- has_lb & has_ub
  
  
  if (option_1 | option_2) {
    return(TRUE)
  } else {
    stop("needs mean and sterr or lb and ub")
  }
  
})


#' Show a Wald Confidence Interval
#'
#' Prints a summary of
#' a Wald Confidence Interval.
#'
#' @param object A waldCI object.
#' @return Invisibly.
#' @export
setMethod("show", "waldCI",
          function(object) {
            cat(paste("The confidence level: ", object@level))
            cat("\n")
            cat(paste("The mean: ", object@mean))
            cat("\n")
            cat(paste("The standard error: ", object@sterr))
            cat("\n")
            cat(paste("The lower bound: ", object@lb))
            cat("\n")
            cat(paste("The upper bound: ", object@ub))
            cat("\n")
            return(invisible(object))
          }
)


# Confidence Level

#' Get the confidence level of a waldCI object
#'
#'
#' @param x An object of class waldCI.
#'
#' @return A numeric scalar that represents the
#' confidence level, between 0 and 1.
#' @export
setGeneric("level",
           function(x) {
             standardGeneric("level")
           })

#' @rdname level
#' @export
setMethod("level", "waldCI", function(x) {
  x@level
})



# Lower Bound

#' Get the lower bound of a waldCI object
#'
#'
#' @param x An object of class waldCI.
#'
#' @return A lower bound.
#' @export
setGeneric("lb",
           function(x) {
             standardGeneric("lb")
           })


#' @rdname lb
#' @export
setMethod("lb", "waldCI", function(x) {
  x@lb
})

# Upper Bound

#' Get the upper bound of a waldCI object
#'
#'
#' @param x An object of class waldCI.
#'
#' @return An upper bound.
#' @export
setGeneric("ub",
           function(x) {
             standardGeneric("ub")
           })

#' @rdname ub
#' @export
setMethod("ub", "waldCI", function(x) {
  x@ub
})


# Mean

#' Get the mean of a waldCI object
#'
#'
#' @param x An object of class waldCI.
#'
#' @return A mean of a distribution.
#' @export
setGeneric("mean",
           function(x) {
             standardGeneric("mean")
           })

#' @rdname mean
#' @export
setMethod("mean", "waldCI", function(x) {
  x@mean
})

# Standard Error

#' Get the standard deviation. of a waldCI object
#'
#'
#' @param x An object of class waldCI.
#'
#' @return A standard deviation.
#' @export
setGeneric("sterr",
           function(x) {
             standardGeneric("sterr")
           })

#' @rdname standard error.
#' @export
setMethod("sterr", "waldCI", function(x) {
  x@sterr
})


# Confidence Level

#' Set the confidence level of a waldCI object.
#'
#' @param x A waldCI object.
#' @param value A numeric value
#' specifying the new confidence level.
#'
#' @return The updated waldCI object.
#' @export
setGeneric("level<-", function(x, value) {
  standardGeneric("level<-")
})

#' @rdname level-set
#' @export
setMethod("level<-", "waldCI", function(x, value) {
  x@level <- value
  validObject(x)
  return(x)
})


# Lower Bound

#' Set the lower bound of a waldCI object.
#'
#' @param x A waldCI object.
#' @param value A numeric value specifying the lower bound.
#'
#' @return The updated waldCI object.
#' @export
setGeneric("lb<-", function(x, value) {
  standardGeneric("lb<-")
})

#' @rdname lowerbound-set
#' @export
setMethod("lb<-", "waldCI", function(x, value) {
  x@lb <- value
  validObject(x)
  return(x)
})


# Upper Bound

#' Set the lower bound of a waldCI object.
#'
#' @param x A waldCI object.
#' @param value A numeric value specifying the upper bound.
#'
#' @return The updated waldCI object.
#' @export
setGeneric("ub<-", function(x, value) {
  standardGeneric("ub<-")
})

#' @rdname upperbound-set
#' @export
setMethod("ub<-", "waldCI", function(x, value) {
  x@ub <- value
  validObject(x)
  return(x)
})

# Mean

#' Set the mean of a waldCI object.
#'
#' @param x A waldCI object.
#' @param value A numeric value specifying the mean.
#'
#' @return The updated waldCI object.
#' @export
setGeneric("mean<-", function(x, value) {
  standardGeneric("mean<-")
})

#' @rdname mean-set
#' @export
setMethod("mean<-", "waldCI", function(x, value) {
  x@mean <- value
  validObject(x)
  return(x)
})

# Error
#' Set the standard error of a waldCI object.
#'
#' @param x A waldCI object.
#' @param value A numeric value specifying the standard error.
#'
#' @return The updated waldCI object.
#' @export
setGeneric("sterr<-", function(x, value) {
  standardGeneric("sterr<-")
})


#' @rdname sterr-set
#' @export
setMethod("sterr<-", "waldCI", function(x, value) {
  x@sterr <- value
  validObject(x)
  return(x)
})

#' Check if a confidence interval contains a value
#'
#' Tests whether a value falls within a confidence interval.
#'
#' @param object An object of class waldCI.
#' @param value A value to check.
#'
#' @return True if contained, else false.
#' @export
setGeneric("contains",
           function(object, value) {
             standardGeneric("contains")
           })

#' @describeIn contains method.
#' @export
setMethod("contains", "waldCI",
          function(object, value) {
            
            has_mean <- length(object@mean) == 1
            has_sterr <- length(object@sterr) == 1
            has_lb <- length(object@lb) == 1
            has_ub <- length(object@ub) == 1
            
            option_1 <- has_mean & has_sterr
            option_2 <- has_lb & has_ub
            
            if (option_1) {
              lb <- object@mean - (2 * object@sterr)
              ub <- object@mean - (2 * object@sterr)
              return(value > lb & value < ub)
            } else {
              return(value > object@lb & value < object@ub)
            }
          }
)

#' Tests overlap.
#'
#' @param object_one the first waldCI.
#' @param object_two the second waldCI.
#'
#' @return True if contained, else false.
#' @export
setGeneric("overlap", function(object_one,
                               object_two) {
  standardGeneric("overlap")
})

#' @describeIn overlap method.
#' @export
setMethod("overlap",
          signature = c(object_one = "waldCI",
                        object_two = "waldCI"),
          function(object_one,
                   object_two) {
            
            has_mean <- length(object_one@mean) == 1
            has_sterr <- length(object_one@sterr) == 1
            has_lb <- length(object_one@lb) == 1
            has_ub <- length(object_one@ub) == 1
            
            option_1 <- has_mean & has_sterr
            option_2 <- has_lb & has_ub
            
            lb_one <- 0
            ub_one <- 0
            
            if (option_1) {
              lb_one <- object_one@mean - (2 * object_one@sterr)
              ub_one <- object_one@mean - (2 * object_one@sterr)
            } else {
              lb_one <- object_one@lb
              ub_one <- object_one@ub
            }
            
            has_mean <- length(object_two@mean) == 1
            has_sterr <- length(object_two@sterr) == 1
            has_lb <- length(object_two@lb) == 1
            has_ub <- length(object_two@ub) == 1
            
            option_1 <- has_mean & has_sterr
            option_2 <- has_lb & has_ub
            
            lb_two <- 0
            ub_two <- 0
            
            if (option_1) {
              lb_two <- object_two@mean - (2 * object_two@sterr)
              ub_two <- object_two@mean - (2 * object_two@sterr)
            } else {
              lb_two <- object_two@lb
              ub_two <- object_two@ub
            }
            
            overlap <- ((lb_one > lb_two
                         & lb_one < ub_two) |
                          (ub_one > lb_two
                           & ub_one < ub_two) |
                          (lb_two > lb_one
                           & lb_two < ub_one) |
                          (ub_two > lb_one
                           & ub_two < ub_one))
            
            return(overlap)
            
          })

#' Make a waldCI object a numeric.
#'
#' Extracts numeric representation.
#'
#' @param x A waldCI object.
#'
#' @return A vector.
#' @export
setMethod("as.numeric",
          signature = c(x = "waldCI"),
          function(x) {
            return(c(x@lb, x@ub))
          })


#' Tests transform confidence interval.
#'
#' @param object a wald confidence interval.
#' @param fn a function to transform with.
#'
#' @return True if contained, else false.
#' @export
setGeneric("transformCI", function(object, fn) {
  standardGeneric("transformCI")
})

#' @describeIn transform method.
#' @export
setMethod("transformCI",
          signature = c(object = "waldCI"),
          function(object, fn) {
            
            print("Warning: only monotonic functions make sense.")
            
            has_mean <- length(object@mean) == 1
            has_sterr <- length(object@sterr) == 1
            has_lb <- length(object@lb) == 1
            has_ub <- length(object@ub) == 1
            
            option_1 <- has_mean & has_sterr
            option_2 <- has_lb & has_ub
            
            if (option_1) {
              return(new("waldCI",
                         level = object@level,
                         mean = fn(object@mean),
                         sterr = fn(object@sterr)))
            } else {
              return(new("waldCI",
                         level = object@level,
                         lb = fn(object@lb),
                         ub = fn(object@ub)))
            }
          })












