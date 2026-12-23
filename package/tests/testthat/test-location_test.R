
testthat::test_that(
  "Two-sided location test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.1
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 0.1
    )
    testthat::expect_length(results_1$x_1$confidence_interval, 2L)
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.02)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.7525321) < 0.01)

    # Medium difference with posthoc power.
    results_1_pw <- emp.test::location_test(
      x_1 = x_1,
      location = 0.35,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.7115) < 0.01)

    # No difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = mean(x_1)
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = mean(x_1)
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.02)
    testthat::expect_equal(results_2$p.value, 1.00)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.9921477) < 0.01)

    # Medium difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.4
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 0.4
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.02)
    testthat::expect_lte(results_2$p.value, 0.05)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.01075503) < 0.01)

    # Large difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 1.0
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 1.0
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.0006665556) < 0.001)
  }
)



testthat::test_that(
  "Lower-tail one-sample location test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.1,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 0.1,
      alternative = "less"
    )
    testthat::expect_length(results_1$x_1$confidence_interval, 2L)
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.6237339) < 0.001)

    # Medium difference with posthoc power.
    results_1_pw <- emp.test::location_test(
      x_1 = x_1,
      location = 0.31,
      alternative = "less",
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.307) < 0.01)

    # No difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = mean(x_1),
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = mean(x_1),
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_equal(results_2$p.value, 0.50)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.4960738) < 0.001)

    # Medium difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.4,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 0.4,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.02)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.005377517) < 0.001)

    # Medium negative difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = -0.4,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = -0.4,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_gte(results_2$p.value, 0.99)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.9996667) < 0.001)

    # Large difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 1.0,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 1.0,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.0003332778) < 0.001)
  }
)



testthat::test_that(
  "Upper-tail one-sample location test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.1,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 0.1,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_length(results_1$x_1$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.3762661) < 0.001)

    # Medium difference with posthoc power.
    results_1_pw <- emp.test::location_test(
      x_1 = x_1,
      location = -0.05,
      alternative = "greater",
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.7345) < 0.01)

    # No difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = mean(x_1),
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = mean(x_1),
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_equal(results_2$p.value, 0.50)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.5039262) < 0.001)

    # Medium difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = -0.1,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = -0.1,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.02)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.01649805) < 0.001)

    # Medium negative difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.4,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = 0.4,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_gte(results_2$p.value, 0.95)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.9946225) < 0.001)

    # Large difference
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = -1.0,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      mu = -1.0,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.0003332778) < 0.001)
  }
)


# Test on multiple groups.
testthat::test_that(
  "Location test functions correctly with multiple groups",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- emp.test:::.rnorm(50L, seed = 20L)

    # Small difference.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      x_2 = x_2,
      location = 0.1
    )
    results_2a <- stats::t.test(
      x = x_1,
      mu = 0.1
    )
    results_2b <- stats::t.test(
      x = x_2,
      mu = 0.1
    )
    testthat::expect_setequal(names(results_1), c("x_1", "x_2"))

    testthat::expect_length(results_1$x_1$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2a$p.value), 0.075)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.7960086) < 0.001)

    testthat::expect_length(results_1$x_2$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$x_2$p_value - results_2b$p.value), 0.05)
    testthat::expect_true(abs(results_1$x_2$p_value - 0.2467793) < 0.001)
  }
)



# Test with different summary statistic.
testthat::test_that(
  "Two-sided location test functions correctly with different summary functions",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference -- standard deviation for the current seed is about 0.80.
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.8,
      summary_function = stats::sd
    )
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_length(results_1$x_1$confidence_interval, 2L)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.7607229) < 0.001)

    # With posthoc power.
    results_1_pw <- emp.test::location_test(
      x_1 = x_1,
      location = 0.66,
      summary_function = stats::sd,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.5455) < 0.01)

    # Percentile.
    results_2 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.9,
      summary_function = stats::quantile,
      summary_function_args = list("probs" = 0.75)
    )
    testthat::expect_equal(names(results_2), "x_1")
    testthat::expect_length(results_2$x_1$confidence_interval, 2L)
    testthat::expect_true(abs(results_2$x_1$p_value - 0.1786602) < 0.001)
  }
)


# Test without summary statistic.
testthat::test_that(
  "Two-sided location test functions correctly without summary function",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Set summary_function = NULL to actually
    results_1 <- emp.test::location_test(
      x_1 = x_1,
      location = 0.4,
      summary_function = NULL
    )

    mu <- mean(x_1)
    sigma <- stats::sd(x_1)
    t <- (mu - 0.4) / sigma
    p <- 2.0 * stats::pt(q = -abs(t), df = length(x_1) - 1L)

    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_length(results_1$x_1$confidence_interval, 2L)

    # Difference is larger than for tests using sample means, since x_1 is not fully normally distributed.
    testthat::expect_lte(abs(results_1$x_1$p_value - p), 0.10)
    testthat::expect_true(abs(results_1$x_1$p_value - 0.8076146) < 0.001)

    # With posthoc power.
    results_1_pw <- emp.test::location_test(
      x_1 = x_1,
      location = 1.5,
      summary_function = NULL,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.398) < 0.01)
  }
)
