#' @include generic_test.R
NULL


# empiricalGenericLocTest object -----------------------------------------------
setClass(
  "empiricalGenericGOFTest",
  contains = "empiricalTest",
  slots = list(
    percentiles = "numeric",
    expected = "ANY"
  ),
  prototype = list(
    percentiles = NA_real_,
    expected = NA_real_
  )
)


# initialize -------------------------------------------------------------------
setMethod(
  "initialize",
  signature(.Object = "empiricalGenericGOFTest"),
  function(
    .Object,
    ...
  ) {
    # Pass to empiricalTest for global attributes.
    .Object <- callNextMethod()

    return(.Object)
  }
)


# .compute_test_statistic ------------------------------------------------------

## generic ---------------------------------------------------------------------
setGeneric(".compute_test_statistic", function(object, ...) standardGeneric(".compute_test_statistic"))
