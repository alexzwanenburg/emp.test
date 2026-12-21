#' @include generic_test.R
#' @include generic_goodness_of_fit_test.R
NULL

#'Bootstrap goodness-of-fit test
#'
#'Performs a goodness-of-fit test on continuous variables.
#'
#'@param ... One or more continuous variables that are to be tested. Different
#'  types are allowed. Vectors consisting of `numeric` type data are allowed.
#'
#'  If more than one numeric variable is provided, tests are conducted
#'  separately for each variable. Note however, that what is being tested
#'  depends on `expected`.
#'@param expected The expected distribution. In addition to `numeric` values
#'  (forming an empiric distribution), `expected` can also be one of the
#'  following:
#'
#'   * A quantile function that returns `numeric` vectors. This function
#'  is then sampled to identify the expected distribution. The value argument is
#'  expected to be a vector of quantile probabilities named `p`, such as in
#'  `stats::qnorm`.
#'
#'   * `NULL` (default): in this case, the expected distribution is considered
#'  to be the joined distribution of all input variables. This results in an
#'   *independence* test. If a cumulative density function `cdf` is also provided,
#'  a quantile function will be approximated, and the joined distribution will
#'  be ignored.
#'
#'@param expected_args A named list of additional arguments supplied to
#'  `expected`, if `expected` is a custom function.
#'@param cdf The cumulative distribution function of the null distribution. The
#'  value argument is expected to be named `q`, like in `stats::pnorm`. If
#'  `expected` is `NULL`, the cumulative density function is used to compute
#'  values for test statistics (if required). If no quantile function is
#'  provided (`expected` or `qf`), a quantile function is computed from the
#'  cumulative density function and used to compute values for test statistics
#'  (if required).
#'
#'  `emp.test` does not check if the cumulative density function and a
#'  separately provided quantile function correspond to the same null
#'  distribution.
#'@param cdf_args A named list of arguments that is provided to `cdf`.
#'@param qf The quantile function of the null distribution. The value argument
#'  is expected to be named `p`, like in `stats::qnorm`. The quantile function
#'  is used for sampling under the null distribution, and for specific test
#'  statistics.
#'
#'  If `expected` is `NULL`, the quantile function is used to compute values for
#'  test statistics (if required). If no cumulated density function is provided
#'  (`cdf`), a cumulated density function is computed from the quantile function
#'  and used to compute values for test statistics (if required).
#'
#'  `emp.test` does not check if the quantile function and a separately provided
#'  cumulative distribution function correspond to the same null distribution.
#'@param qf_args A named list of arguments that is provided to `qf`.
#'@param alternative The alternative hypothesis. One of `"two_sided"` (default),
#'  `"greater"` and `"less"`. This parameter is only used if the test is
#'  performed point-wise (`test_statistic = NULL`).
#'@param test_statistic Test statistic computed from observed and expected data.
#'  `test_statistic` can be one of the following:
#'
#'   * `"cramer-von-mises"`: computes the Cramér-Von Mises test statistic.
#'
#'   * `"anderson-darling"`: computes the Anderson-Darling test statistic.
#'
#'   * `"kolmogorov-smirnov"` (default): computes the Kolmogorov-Smirnov test
#'  statistic.
#'
#'   * `"kuiper"`: computes Kuiper's test statistic.
#'
#'   * `"mean-residual-error"`: computes the mean residual error as a
#'  test statistic.
#'
#'   * A custom function that returns a single positive numeric value. The
#'  custom function receives four variables as input. Use `...` in the function
#'  declaration to handle any variables that are not used by the custom
#'  function.
#'
#'       * `x_sample`: Numeric sample values.
#'
#'       * `x_ref`: Numeric values forming the empirical reference distribution
#'       (see `expected`). Note: in case `cdf` or `qf` are provided, `x_ref`
#'       will be `NULL`.
#'
#'       * `reference_cdf`: Reference cumulative density function. Equal to
#'       `cdf`, if provided, an inferred CDF from the quantile function `qf`,
#'       if provided, or an empirical CDF based on the empirical reference
#'       distribution (see `expected`).
#'
#'       * `reference_qf`: Reference quantile function. Equal to `qf` or
#'       `expected`, if provided, a quantile function inferred from the
#'       cumulative density function `cdf`, if provided, or a quantile function
#'       based on the empirical reference distribution (see `expected`).
#'
#'   * `NULL`: computes a distribution under the null-hypothesis and compares
#'  each category of the observations in a point-wise manner.
#'
#'@param test_statistic_args A named list of arguments that is provided to
#'  `test_statistic`.
#'@inheritParams difference_test
#'
#'@details A goodness-of-fit test assesses how closely observed data matches
#'  expected data or distributions.
#'
#'  The bootstrap goodness-of-fit test is the empirical equivalent of
#'  statistical tests such as normality tests.
#'
#'@returns htest object
#'@export
numerical_goodness_of_fit_test <- function(
    ...,
    expected = NULL,
    expected_args = NULL,
    cdf = NULL,
    cdf_args = NULL,
    qf = NULL,
    qf_args = NULL,
    alternative = "two_sided",
    significance_level = 0.95,
    test_statistic = "kolmogorov-smirnov",
    test_statistic_args = NULL,
    n_bootstraps = 2000L,
    bootstrap_method = "antithetic",
    posthoc_power = FALSE
) {
  # Summary data is used unchanged for determining confidence intervals, and
  # thus can be cached.
  on.exit(.clear_emp_test_global_env())

  # Create test object.
  if (!is.null(test_statistic)) {
    # Test using test statistic.
    object <- methods::new(
      "empiricalNumericalGOFTest",
      data = list(...),
      expected = expected,
      expected_args = expected_args,
      cdf = cdf,
      cdf_args = cdf_args,
      qf = qf,
      qf_args = qf_args,
      significance_level = significance_level,
      test_statistic = test_statistic,
      test_statistic_args = test_statistic_args,
      n_bootstraps = n_bootstraps,
      bootstrap_method = bootstrap_method
    )

  } else {
    # Point test.
    object <- methods::new(
      "empiricalNumericalGOFPointTest",
      data = list(...),
      expected = expected,
      expected_args = expected_args,
      cdf = cdf,
      cdf_args = cdf_args,
      qf = qf,
      qf_args = qf_args,
      alternative = alternative,
      significance_level = significance_level,
      test_statistic = NULL,
      n_bootstraps = n_bootstraps,
      bootstrap_method = bootstrap_method
    )
  }

  # Perform the test.
  results <- run_test(
    object,
    compute_power = posthoc_power
  )

  # Return test information.
  return(results@htest)
}



#' Point-wise numerical goodness-of-fit bootstrap test
#'
#' Performs a point-wise goodness-of-fit test on numeric variables.
#'
#' @param alternative The alternative hypothesis. One of `"two_sided"`
#'   (default), `"greater"` and `"less"`.
#' @inheritParams numerical_goodness_of_fit_test
#'
#' @details A goodness-of-fit test assesses how closely observed data matches
#'   expected data or distributions.
#'
#'   The bootstrap categorical goodness-of-fit tests is the empirical equivalent
#'   of statistical tests such as the chi-square or g-test.
#'
#' @returns htest object
#' @export
pointwise_numerical_goodness_of_fit_test <- function(
    ...,
    expected = NULL,
    expected_args = NULL,
    alternative = "two_sided",
    significance_level = 0.95,
    n_bootstraps = 2000L,
    bootstrap_method = "antithetic",
    posthoc_power = FALSE
) {
  # Thin wrapper around numerical_goodness_of_fit_test
  return(
    numerical_goodness_of_fit_test(
      ...,
      expected = expected,
      expected_args = expected_args,
      alternative = alternative,
      significance_level = significance_level,
      test_statistic = NULL,
      test_statistic_args = NULL,
      n_bootstraps = n_bootstraps,
      bootstrap_method = bootstrap_method,
      posthoc_power = posthoc_power
    )
  )
}




# empiricalNumericalGOFTest object -------------------------------------------
setClass(
  "empiricalNumericalGOFTest",
  contains = "empiricalGenericGOFTest",
  slots = list(
    cdf = "ANY",
    qf = "ANY",
    alternative = "character"
  ),
  prototype = list(
    cdf = NULL,
    qf = NULL,
    alternative = "less"
  )
)



## initialize ------------------------------------------------------------------
setMethod(
  "initialize",
  signature(.Object = "empiricalNumericalGOFTest"),
  function(
    .Object,
    data,
    expected,
    expected_args = NULL,
    cdf = NULL,
    cdf_args = NULL,
    qf = NULL,
    qf_args = NULL,
    test_statistic,
    test_statistic_args = NULL,
    ...
  ) {
    # Pass to empiricalTest for global attributes.
    .Object <- callNextMethod()

    if (rlang::is_missing(data)) ..error_missing_variable("data")
    if (rlang::is_missing(expected)) ..error_missing_variable("expected")
    if (rlang::is_missing(expected_args)) ..error_missing_variable("expected_args")
    if (rlang::is_missing(test_statistic)) ..error_missing_variable("test_statistic")
    if (rlang::is_missing(test_statistic_args)) ..error_missing_variable("test_statistic_args")

    # Format data.
    .Object@input_data <- format_data(data = data)

    # Determine the number of samples that need to be drawn.
    .Object@n_draw_input_samples <- get_n_draw_input_samples(.Object)

    # Check and set expected.
    .Object@expected <- .set_expected_numerical(
      expected = expected,
      data = .Object@input_data,
      expected_args = expected_args
    )

    # If expected is NULL, but qf and / or cdf are present: remove any joint
    # sample distribution from .Object@expected.
    if (is.null(expected) && (is.function(qf) || is.function(cdf))) {
      .Object@expected <- NULL
    }

    # Not allowed: numeric expected with either quantile function or cumulative
    # density function.
    if (is.numeric(.Object@expected)) {
      if (is.function(cdf)) {
        # CDF cannot be used with numeric expected, as expected should be
        # generated from the same.
        rlang::abort(
          message = "Cumulative density function cdf cannot be combined with numeric expected.",
          class = c("emp_test_error", "input_argument_error")
        )
      }
      if (is.function(qf)) {
        # Quantile function cannot be used with numeric expected, as expected should be
        # generated from the same.
        rlang::abort(
          message = "Quantile function qf cannot be combined with numeric expected.",
          class = c("emp_test_error", "input_argument_error")
        )
      }
    }

    # Potential difficulties: qf and cdf are both provided.
    if (is.function(cdf) && is.function(qf)) {
      rlang::warn(
        message = "Please ensure that quantile function qf and cumulative density function cdf correspond to the same distribution.",
        class = "emp_test_warning"
      )
    }

    # Check test_statistic
    if (is.function(test_statistic)) {
      .Object@summary_function <- test_statistic
      .Object@summary_function_args <- test_statistic_args

      # test_statistic_args hike along with .Object.
      statistic <- tryCatch(
        .compute_test_statistic(
          object = .Object,
          x_sample = .Object@input_data[[1L]],
          x_ref = .Object@input_data[[1L]] + 0.5,
          reference_cdf = .empirical_cdf(.Object@input_data[[1L]]),
          reference_qf = .quantile_from_cdf(.empirical_cdf(.Object@input_data[[1L]]))
        ),
        error = identity
      )

      if (inherits(statistic, "error")) {
        rlang::abort(
          message = paste0(
            "The provided test_statistic function produced an error. Found: ",
            as.character(statistic)
          ),
          class = c("emp_test_error", "input_argument_error")
        )
      }

      if (!is.numeric(statistic)) {
        rlang::abort(
          message = paste0(
            "The provided test_statistic is expected to yield a single numeric value. ",
            "Found: output of class ", paste_s(class(statistic)), "."
          )
        )
      }

      if (length(statistic) > 1L) {
        rlang::abort(
          message = paste0(
            "The provided test_statistic is expected to yield a single numeric value. ",
            "Found: ", length(statistic), " values."
          )
        )
      }

    } else if (is.null(test_statistic)) {
      # pass --> Use bootstrap tests directly.
    } else if (is.character(test_statistic)) {

      # Determine which test statistic should be used.
      if (tolower(test_statistic) %in% c("cramer-von-mises", "cramer_von_mises", "cvm")) {
        test_statistic_fun <- test_statistic_cramer_von_mises

      } else if (tolower(test_statistic) %in% c("anderson-darling", "anderson_darling", "ad")) {
        test_statistic_fun <- test_statistic_anderson_darling

      } else if (tolower(test_statistic) %in% c("ks", "kolmogorov_smirnov", "kolmogorov-smirnov")) {
        test_statistic_fun <- test_statistic_ks_numeric

      } else if (tolower(test_statistic) %in% c("kuiper")) {
        test_statistic_fun <- test_statistic_kuiper_numeric

      } else if (tolower(test_statistic) %in% c("mean-residual-error", "mean_residual_error", "mre")) {
        test_statistic_fun <- test_statistic_mean_residual_error

      } else {
        rlang::abort(
          message = paste0(
            "test_statistic should be NULL, a function, or one of 'cramer-von-mises', ",
            "'anderson-darling', 'kolmogorov-smirnov', 'kuiper' and 'mean-residual-error'.",
            "Found: ", test_statistic, "."
          )
        )
      }

      # Assign as function.
      .Object@summary_function <- test_statistic_fun
      .Object@summary_function_args <- test_statistic_args

    } else {
      rlang::abort(
        message = paste0(
          "test_statistic should be NULL, a function, or one of 'cramer-von-mises', ",
          "'anderson-darling', 'kolmogorov-smirnov', 'kuiper' and 'mean-residual-error'.",
          "Found: an invalid value for test_statistic."
        ),
        class = c("emp_test_error", "input_argument_error")
      )
    }

    # Set quantile function.
    qf_fun <- NULL
    if (is.function(qf)) {
      force(qf)
      force(qf_args)

      qf_fun <- function(p) {
        do.call(qf, c(list("p" = p), qf_args))
      }
    } else if (is.function(.Object@expected)) {
      qf_fun <- .Object@expected
    }

    # Set cumulative density function.
    cdf_fun <- NULL
    if (is.function(cdf)) {
      force(cdf)
      force(cdf_args)

      cdf_fun <- function(q) {
        do.call(cdf, c(list("q" = q), cdf_args))
      }
    } else if (is.numeric(.Object@expected)) {
      # When CDF is not provided.
      cdf_temp <- .empirical_cdf(.Object@expected)
      cdf_fun <- function(q) cdf_temp(q)
    }

    # CDF from QF.
    if (is.null(cdf_fun) && is.function(qf_fun)) {
      cdf_temp <- .cdf_from_quantile(qf_fun)
      cdf_fun <- function(q) cdf_temp(q)
    }

    # QF from CDF.
    if (is.function(cdf_fun) && is.null(qf_fun)) {
      qf_temp <- .quantile_from_cdf(cdf_fun)
      qf_fun <- function(p) qf_temp(p)
    }

    # Expected is a quantile function.
    if (is.function(expected) && is.null(cdf_fun)) {
      cdf_temp <- .cdf_from_quantile(
        function(x) (do.call(expected, args = c(list("p" = x), expected_args)))
      )
      cdf_fun <- function(q) cdf_temp(q)
    }

    .Object@cdf <- cdf_fun
    .Object@qf <- qf_fun

    # Set percentiles
    .Object <- .set_percentiles(object = .Object)

    # Set name
    if (is.character(test_statistic)) {
      test_statistic <- gsub("_", "-", test_statistic)
      .Object@name <- paste0(
        "bootstrap numerical goodness-of-fit hypothesis (", test_statistic, ") test"
      )
    } else if (is.null(test_statistic)) {
      .Object@name <- "bootstrap point-wise numerical goodness-of-fit test"

    } else {
      .Object@name <- "bootstrap numerical goodness-of-fit hypothesis test"
    }

    return(.Object)
  }
)



## .set_percentiles ------------------------------------------------------------
setMethod(
  ".set_percentiles",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    ...
  ) {
    if (object@alternative == "two_sided") {
      # group 1 has either smaller or larger location than group 2
      # by default (0.025, 0.975)
      pctl <- c(0.5 - object@significance_level / 2.0, 0.5 + object@significance_level / 2.0)

    } else if (object@alternative == "less") {
      # group 1 has smaller summary statistic than group 2
      # by default (0.95)
      pctl <- object@significance_level

    } else if (object@alternative == "greater") {
      # group 1 has larger summary statistic than group 2
      # by default (0.05)
      pctl <- 1.0 - object@significance_level

    } else {
      ..error_reached_unreachable_code(paste0("alternative attribute was not correctly set: ", object@alternative))
    }

    object@percentiles <- pctl

    return(object)
  }
)


## get_n_draw_summary_samples --------------------------------------------------
setMethod(
  "get_n_draw_summary_samples",
  signature(object = "empiricalNumericalGOFTest"),
  function(object) {
    if (is.null(object@input_data)) return(0L)

    # Unlike estimation, categorical goodness-of-fit tests resample observed
    # data instead of the summary data. Summary data (containing the data under
    # the Null hypothesis) remains fixed.
    return(sum(lengths(object@input_data)))
  }
)



## .sample_data ----------------------------------------------------------------
setMethod(
  ".sample_data",
  signature(object = "empiricalNumericalGOFTest"),
  function(object, random_values, ...) {
    # Produce samples. For numerical goodness-of-fit tests, this
    # is a vector of the probabilities of observed data with
    data <- object@input_data
    if (is.null(random_values)) {
      ..error_reached_unreachable_code("random_values cannot be NULL as expected is always randomised.")
    }

    # Set reference CDF.
    ref_cdf <- object@cdf
    if (!is.function(ref_cdf)) {
      ..error_reached_unreachable_code("object@cdf was expected to be a function")
    }

    # Set reference quantile function.
    ref_qf <- object@qf
    if (!is.function(ref_qf)) {
      ..error_reached_unreachable_code("object@qf was expected to be a function")
    }

    # Set points where CDF is sampled.
    cdf_sample_points <- NULL
    if (is.numeric(object@expected)) {
      cdf_sample_points <- object@expected
    }

    # Depending on the contents of expected, we need to sample observed from the
    # expected (empirical distributions) or a quantile function.
    if (is.numeric(object@expected)) {
      # Random sample from expected, because we are trying to populate the test
      # statistic distribution under the null hypothesis.
      sampled_values <- object@expected[as.integer(ceiling(random_values * length(object@expected)))]

    } else {
      # Random sample from quantile function.
      sampled_values <- object@qf(random_values)
    }

    sampled_data <- list()
    index_start <- 1L
    for (variable in names(data)) {
      n_samples <- length(data[[variable]])
      index_end <- index_start + n_samples  - 1L

      # Sampled values for the current variable.
      x <- sampled_values[index_start:index_end]

      # Set data for tests.
      sampled_data[[variable]] <- list(
        "x_sample" = x,
        "x_ref" = cdf_sample_points,
        "reference_cdf" = ref_cdf,  # F_n
        "reference_qf" = ref_qf  # F-1_n
      )

      # Increment random value index counter.
      index_start <- index_end + 1L
    }

    return(sampled_data)
  }
)


## ..compute_summary_statistic -------------------------------------------------
setMethod(
  "..compute_summary_statistic",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    ...
  ) {
    # Produce samples. For numerical goodness-of-fit tests, this consist of two
    # sets of (empirical) cumulative density functions, and the values at which
    # these should be evaluated.
    samples <- .sample_data(object, ...)

    # Compute test statistics
    values <- lapply(
      samples,
      function(x, object) {
        .compute_test_statistic(
          object = object,
          x_sample = x$x_sample,
          x_ref = x$x_ref,
          reference_cdf = x$reference_cdf,
          reference_qf = x$reference_qf
        )
      },
      object = object
    )

    return(values)
  }
)



## .compute_test_statistic -----------------------------------------------------
setMethod(
  ".compute_test_statistic",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    x_sample,
    x_ref,
    reference_cdf,
    reference_qf
  ) {
    if (!is.function(object@summary_function)) {
      ..error_reached_unreachable_code("test_statistic should be a function")
    }

    return(do.call(
      object@summary_function,
      args = c(
        list(
          "x_sample" = x_sample,
          "x_ref" = x_ref,
          "reference_cdf" = reference_cdf,
          "reference_qf" = reference_qf
        ),
        object@summary_function_args
      )
    ))
  }
)



## .set_summary_data -----------------------------------------------------------
setMethod(
  ".set_summary_data",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    x,
    ...
  ) {
    # Combine summary statistic values into lists.
    x <- unlist(x, recursive = FALSE)
    x <- split(unlist(x), names(x[[1L]]))
    x <- lapply(x, unname)
    x <- lapply(x, sort)

    # Pre-sort the summary data, as the summary data will not be touched.
    object@summary_data <- x

    return(object)
  }
)



## ..bootstrap_test ------------------------------------------------------------
setMethod(
  "..bootstrap_test",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    random_values,
    ...
  ) {
    data <- list()
    index_start <- 1L

    # Set reference CDF.
    ref_cdf <- object@cdf
    if (!is.function(ref_cdf)) {
      ..error_reached_unreachable_code("object@cdf was expected to be a function")
    }

    # Set reference quantile function.
    ref_qf <- object@qf
    if (!is.function(ref_qf)) {
      ..error_reached_unreachable_code("object@qf was expected to be a function")
    }

    # Set points where CDF is sampled.
    cdf_sample_points <- NULL
    if (is.numeric(object@expected)) {
      cdf_sample_points <- object@expected
    }

    # Iterate over variables.
    for (group in names(object@input_data)) {
      input_data <- object@input_data[[group]]
      n_samples <- length(input_data)
      index_end <- index_start + n_samples  - 1L

      # Random sample from observed.
      x <- input_data[as.integer(ceiling(random_values[index_start:index_end] * n_samples))]

      # Set data for tests.
      data[[group]] <- list(
        "x_sample" = x,
        "x_ref" = cdf_sample_points,
        "reference_cdf" = ref_cdf,  # F_n
        "reference_qf" = ref_qf, # F-1_n
        "null" = object@summary_data[[group]]
      )

      # Increment random value index counter.
      index_start <- index_end + 1L
    }

    return(.test(
      object = object,
      data = data,
      hypothesis_test_only = TRUE
    ))
  }
)



## .test -----------------------------------------------------------------------
setMethod(
  ".test",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    data = NULL,
    hypothesis_test_only = FALSE,
    ...
  ) {
    test_output <- list()

    if (is.null(data)) {
      # Collect data for point-estimates.
      data <- list()

      # Set reference CDF.
      ref_cdf <- object@cdf
      if (!is.function(ref_cdf)) {
        ..error_reached_unreachable_code("object@cdf was expected to be a function")
      }

      # Set reference quantile function.
      ref_qf <- object@qf
      if (!is.function(ref_qf)) {
        ..error_reached_unreachable_code("object@qf was expected to be a function")
      }

      # Set points where CDF is sampled.
      cdf_sample_points <- NULL
      if (is.numeric(object@expected)) {
        cdf_sample_points <- object@expected
      }


      for (group in names(object@input_data)) {
        n_samples <- length(object@input_data[[group]])
        # Use observed directly.
        x <- object@input_data[[group]]

        # Set data for tests.
        data[[group]] <- list(
          "x_sample" = x,
          "x_ref" = cdf_sample_points,
          "reference_cdf" = ref_cdf,  # F_n
          "reference_qf" = ref_qf,  # F-1_n
          "null" = object@summary_data[[group]]
        )
      }
    }

    # Iterate for each variable.
    for (group in names(data)) {
      # Compute test statistic for the input (or bootstrapped input) data.
      obs_statistic <- .compute_test_statistic(
        object = object,
        x_sample = data[[group]]$x_sample,
        x_ref = data[[group]]$x_ref,
        reference_cdf = data[[group]]$reference_cdf,
        reference_qf = data[[group]]$reference_qf
      )

      # Compute bootstrap test results.
      results <- ..test(
        object = object,
        x_0 = obs_statistic,
        x_1 = data[[group]]$null,
        hypothesis_test_only = hypothesis_test_only,
        cache_name = group
      )
      test_output[[group]] <- results
    }

    return(test_output)
  }
)


## ..test ----------------------------------------------------------------------
setMethod(
  "..test",
  signature(object = "empiricalNumericalGOFTest"),
  function(
    object,
    x_0,
    x_1,
    hypothesis_test_only = FALSE,
    cache_name = NULL,
    ...
  ) {
    if (is.null(cache_name)) ..error_reached_unreachable_code("cache_name cannot be missing")

    # Use ..test_difference for consistency.
    results <- ..test_difference(
      object = object,
      x = x_1,
      location = x_0,
      hypothesis_test_only = hypothesis_test_only,
      cache_name = cache_name
    )

    if (hypothesis_test_only) {
      return(list("reject_null" = results$reject_null))
    }

    # Add additional data.
    results <- c(
      results,
      list(
        "expected" = object@expected,
        "test_statistic_observed" = x_0,
        "test_statistic_critical" = max(results$confidence_interval)
      )
    )

    return(results)
  }
)



# empiricalNumericalGOFPointTest object ----------------------------------------
setClass(
  "empiricalNumericalGOFPointTest",
  contains = "empiricalNumericalGOFTest",
  prototype = list(
    alternative = "two_sided"
  )
)



## initialize ------------------------------------------------------------------
setMethod(
  "initialize",
  signature(.Object = "empiricalNumericalGOFPointTest"),
  function(
    .Object,
    alternative = "two_sided",
    ...
  ) {
    # Pass to empiricalNumericalGOFTest for global attributes.
    .Object <- callNextMethod()

    # Sort input data.
    .Object@input_data <- lapply(.Object@input_data, sort)

    if (rlang::is_missing(alternative)) ..error_missing_variable("alternative")

    # Set the alternative hypothesis.
    .check_parameter_value_is_valid(
      x = alternative,
      var_name = "alternative",
      values = c("two_sided", "two.sided", "greater", "less")
    )
    if (alternative == "two.sided") alternative <- "two_sided"
    .Object@alternative <- alternative

    # Update percentiles.
    .Object <- .set_percentiles(object = .Object)

    return(.Object)
  }
)



## .sample_data ----------------------------------------------------------------
setMethod(
  ".sample_data",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(object, random_values, ...) {
    # Produce samples. For numerical goodness-of-fit tests, this is a vector of
    # the probabilities of observed data with
    data <- object@input_data
    if (is.null(random_values)) {
      ..error_reached_unreachable_code("random_values cannot be NULL as expected is always randomised.")
    }

    # Depending on the contents of expected, we need to sample observed from the
    # expected (empirical distributions) or a quantile function.
    if (is.numeric(object@expected)) {
      # Random sample from expected, because we are trying to populate the value
      # distribution under the null hypothesis.
      sampled_values <- object@expected[as.integer(ceiling(random_values * length(object@expected)))]

    } else {
      # Random sample from quantile function.
      sampled_values <- object@qf(random_values)
    }

    sampled_data <- list()
    index_start <- 1L
    for (variable in names(data)) {
      n_samples <- length(data[[variable]])
      index_end <- index_start + n_samples  - 1L

      # Sampled values for the current variable.
      sampled_data[[variable]] <- sort(sampled_values[index_start:index_end])

      # Increment random value index counter.
      index_start <- index_end + 1L
    }

    return(sampled_data)
  }
)


## ..compute_summary_statistic -------------------------------------------------
setMethod(
  "..compute_summary_statistic",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(
    object,
    ...
  ) {
    # Produce samples under the null-hypothesis.
    samples <- .sample_data(object, ...)

    return(samples)
  }
)



## .require_compute_summary_data -----------------------------------------------
setMethod(
  ".require_compute_summary_data",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(
    object,
    ...
  ) {
    # Even though summary_function is NULL, we need to sample the data under
    # the null hypothesis.
    return(TRUE)
  }
)



## .set_summary_data -----------------------------------------------------------
setMethod(
  ".set_summary_data",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(
    object,
    x,
    ...
  ) {
    # Combine summary statistic values into lists for each variable.
    variables <- names(object@input_data)

    # Remove division by chunk and bootstrap by unlisting twice.
    x <- unlist(unlist(x, recursive = FALSE), recursive = FALSE)

    # Convert vectors with counts for each category to a matrix for each
    # variable.
    results <- list()
    for (variable in variables) {
      n <- length(object@input_data[[variable]])
      y <- matrix(
        unlist(x[names(x) == variable]),
        ncol = n,
        byrow = TRUE
      )

      # Pre-sort matrix columns
      y <- apply(X = y, MARGIN = 2, FUN = sort)
      results[[variable]] <- y
    }

    # Store results.
    object@summary_data <- results

    return(object)
  }
)



## ..bootstrap_test ------------------------------------------------------------
setMethod(
  "..bootstrap_test",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(
    object,
    random_values,
    ...
  ) {
    data <- list()
    index_start <- 1L

    # Iterate over variables.
    for (group in names(object@input_data)) {
      input_data <- object@input_data[[group]]
      n_samples <- length(input_data)
      index_end <- index_start + n_samples  - 1L

      # Set data.
      data[[group]] <- list(
        "observed" = sort(input_data[as.integer(ceiling(random_values[index_start:index_end] * n_samples))]),
        "null" = object@summary_data[[group]]
      )

      # Increment random value index counter.
      index_start <- index_end + 1L
    }

    return(.test(
      object = object,
      data = data,
      hypothesis_test_only = TRUE
    ))
  }
)



## .test -----------------------------------------------------------------------
setMethod(
  ".test",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(
    object,
    data = NULL,
    hypothesis_test_only = FALSE,
    ...
  ) {
    test_output <- list()

    if (is.null(data)) {
      # Collect data for point-estimates.
      data <- list()
      for (group in names(object@input_data)) {
        data[[group]] <- list(
          "observed" = object@input_data[[group]],
          "null" = object@summary_data[[group]]
        )
      }
    }

    # Iterate over variables.
    for (group in names(data)) {
      results <- ..test(
        object = object,
        x_0 = data[[group]]$observed,
        x_1 = data[[group]]$null,
        hypothesis_test_only = hypothesis_test_only,
        cache_name = group
      )
      test_output[[group]] <- results
    }

    return(test_output)
  }
)



## ..test ----------------------------------------------------------------------
setMethod(
  "..test",
  signature(object = "empiricalNumericalGOFPointTest"),
  function(
    object,
    x_0,
    x_1,
    hypothesis_test_only = FALSE,
    cache_name = NULL,
    ...
  ) {
    if (is.null(cache_name)) ..error_reached_unreachable_code("cache_name cannot be missing")

    results_list <- list()
    # Suppress hypothesis_test_only because we need the p-values for
    # rejecting the null hypothesis while controlling the family-wise errors.
    for (ii in seq_along(x_0)) {
      results_list[[ii]] <- ..test_difference(
        object = object,
        x = x_1[, ii],
        location = x_0[ii],
        hypothesis_test_only = FALSE,
        cache_name = paste0(cache_name, "--", ii)
      )

      # Remove effect.
      results_list[[ii]]$effect <- NULL
    }

    # Combine p-values for individual categories while controlling the family-
    # wise error rate. This prevents anti-conservative behaviour through naive
    # selection of the minimum p-value.
    p_value <- unname(harmonicmeanp::p.hmp(
      p = sapply(results_list, function(x) (x$p_value)),
      L = length(results_list),
      multilevel = FALSE
    ))
    reject_null <- unname(p_value <= 1.0 - object@significance_level)

    if (hypothesis_test_only) {
      return(list("reject_null" = reject_null))
    }

    return(list(
      "expected" = if(is.numeric(object@expected)) object@expected else NULL,
      "observed" = x_0,
      "pointwise_tests" = results_list,
      "p_value" = p_value,
      "reject_null" = reject_null
    ))
  }
)
