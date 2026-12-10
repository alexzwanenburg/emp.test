test_statistic_chi_squared <- function(
  observed,
  expected
) {
  # Exclude elements where obs == exp. This also avoids obs == exp == 0, which
  # Would otherwise cause issues.
  equal <- observed == expected
  if (all(equal)) return(0.0)

  return(sum((observed[!equal] - expected[!equal])^2.0 / expected[!equal]))
}



test_statistic_g <- function(
    observed,
    expected
) {
  # Exclude elements where obs == exp. This also avoids obs == exp == 0, which
  # Would otherwise cause issues. Also exclude any obs == 0, because these do
  # not contribute.
  equal_or_zero <- (observed == expected) | (observed == 0L)
  if (all(equal_or_zero)) return(0.0)

  return(2.0 * sum(observed[!equal_or_zero] * log(observed[!equal_or_zero] / expected[!equal_or_zero])))
}



test_statistic_cressie_read <- function(
    observed,
    expected,
    lambda = 2.0 / 3.0
) {
  # Default lambda value after Cressie, N. & Read, T. R. C. Multinomial
  # goodness-of-fit tests. J. R. Stat. Soc. Series B Stat. Methodol. 46, 440–464 (1984).
  if (lambda == 0.0) {
    return(test_statistic_g(observed = observed, expected = expected))

  } else if (lambda == -1.0) {
    rlang::abort(
      message = "lambda = -1.0 is not defined for the Cressie-Read test statistic",
      class = c("emp_test_error", "input_argument_error")
    )
  }

  # Exclude elements where obs == exp. This also avoids obs == exp == 0, which
  # Would otherwise cause issues. Also exclude any obs == 0, because these do
  # not contribute.
  equal_or_zero <- (observed == expected) | (observed == 0L)
  if (all(equal_or_zero)) return(0.0)

  return(
    2.0 / (lambda * (lambda + 1.0)) *
      sum(observed[!equal_or_zero] * ((observed[!equal_or_zero] / expected[!equal_or_zero])^lambda - 1.0))
  )
}



test_statistic_ks <- function(
    observed,
    expected
) {
  return(max(abs(observed - expected)))
}



test_statistic_ks_numeric <- function(
    x_sample,
    x_ref,
    reference_cdf,
    ...
) {
  # Compute empirical cdf for the sample.
  sample_emp_cdf <- .empirical_cdf(x_sample)

  # Maximum distance can occur just before or just after the jump in the
  # empirical cdf.
  x <- sort(unique(c(
    x_sample,
    x_sample - 2.0 * .Machine$double.eps,
    x_ref,
    x_ref - 2.0 * .Machine$double.eps
  )))

  # Sample the sample empirical CDF at values x.
  observed <- sample_emp_cdf(x)

  # Check that the reference CDF is a function.
  if (!is.function(reference_cdf)) {
    rlang::abort(
      "reference_cdf should be a function",
      class = "emp_test_error"
    )
  }

  # Sample the reference CDF at values x.
  expected <- reference_cdf(x)

  return(test_statistic_ks(observed = observed, expected = expected))
}



test_statistic_kuiper <- function(
    observed,
    expected
) {
  return(max(c(max(observed - expected), 0.0)) + max(c(max(expected - observed), 0.0)))
}



test_statistic_kuiper_numeric <- function(
    x_sample,
    x_ref,
    reference_cdf,
    ...
) {
  # Compute empirical cdf for the sample.
  sample_emp_cdf <- .empirical_cdf(x_sample)

  # Maximum distance can occur just before or just after the jump in the
  # empirical cdf.
  x <- sort(unique(c(
    x_sample,
    x_sample - 2.0 * .Machine$double.eps,
    x_ref,
    x_ref - 2.0 * .Machine$double.eps
  )))

  # Sample the sample empirical CDF at values x.
  observed <- sample_emp_cdf(x)

  # Check that the reference CDF is a function.
  if (!is.function(reference_cdf)) {
    rlang::abort(
      "reference_cdf should be a function",
      class = "emp_test_error"
    )
  }

  # Sample the reference CDF at values x.
  expected <- reference_cdf(x)

  return(test_statistic_kuiper(observed = observed, expected = expected))
}



test_statistic_cramer_von_mises <- function(
    x_sample,
    reference_cdf,
    ...
) {
  if (!is.function(reference_cdf)) {
    rlang::abort(
      "reference_cdf should be a function",
      class = "emp_test_error"
    )
  }
  expected <- reference_cdf(x_sample)

  n <- length(expected)
  expected[expected < 1E-9] <- 1E-9
  expected[expected > 1.0 - 1E-9] <- 1.0 - 1E-9
  return(1.0 / (12.0 * n) + sum(((2.0 * seq_along(expected) - 1.0) / (2.0 * n) - expected)^2.0))
}



test_statistic_anderson_darling <- function(
    x_sample,
    reference_cdf,
    ...
) {
  if (!is.function(reference_cdf)) {
    rlang::abort(
      "reference_cdf should be a function",
      class = "emp_test_error"
    )
  }
  expected <- reference_cdf(x_sample)

  n <- length(expected)
  expected[expected < 1E-9] <- 1E-9
  expected[expected > 1.0 - 1E-9] <- 1.0 - 1E-9
  return(-n - 1.0 / n * sum((2.0 * seq_along(expected) - 1.0) * (log(expected) + log(1.0 - rev(expected)))))
}



test_statistic_mean_residual_error <- function(
    observed,
    expected
) {
  return(mean(abs(observed - expected)))
}
