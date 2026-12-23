
testthat::test_that(
  "Two-sided paired two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # With difference.
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      paired = TRUE
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_2,
      paired = TRUE
    )
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.002403888) < 0.001)

    # With posthoc power
    results_1_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.07 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L),
      paired = TRUE,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.3295) < 0.001)

    # No difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1,
      paired = TRUE
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1,
      paired = TRUE
    )
    testthat::expect_true(is.na(results_1$`x_1 - x_2`$p_value[[1L]]))
    testthat::expect_true(is.na(results_2$p.value))
  }
)



testthat::test_that(
  "Lower-tail paired two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # With positive difference.
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      alternative = "less",
      paired = TRUE
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_2,
      alternative = "less",
      paired = TRUE
    )
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.001201944) < 0.001)

    # With posthoc power
    results_1_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.061 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L),
      alternative = "less",
      paired = TRUE,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.174) < 0.001)

    # With negative difference
    x_2 <- x_1 - 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      alternative = "less",
      paired = TRUE
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_2,
      alternative = "less",
      paired = TRUE
    )
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.9996667) < 0.001)
  }
)



testthat::test_that(
  "Upper-tail two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # With positive difference.
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      alternative = "greater",
      paired = TRUE
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_2,
      alternative = "greater",
      paired = TRUE
    )
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.9987981) < 0.001)

    # With posthoc power
    results_1_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 - 0.033 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L),
      alternative = "greater",
      paired = TRUE,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$x_1$power)
    testthat::expect_true(abs(results_1_pw$x_1$power - 0.5945) < 0.001)

    # With negative difference
    x_2 <- x_1 - 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      alternative = "greater",
      paired = TRUE
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_2,
      alternative = "greater",
      paired = TRUE
    )
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.001)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.0003332778) < 0.001)
  }
)


# Test on multiple groups.
testthat::test_that(
  "Two-sample difference test functions correctly with multiple groups",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    x_3 <- x_1 + 0.05 + emp.test:::.rnorm(50L, sd = 0.2, seed = 21L)
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      x_3 = x_3,
      paired = TRUE
    )
    results_2a <- stats::t.test(
      x = x_1,
      y = x_2,
      paired = TRUE
    )
    results_2b <- stats::t.test(
      x = x_1,
      y = x_3,
      paired = TRUE
    )
    results_2c <- stats::t.test(
      x = x_2,
      y = x_3,
      paired = TRUE
    )
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2a$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.002403888) < 0.001)

    testthat::expect_length(results_1$`x_1 - x_3`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_3`$p_value - results_2b$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_3`$p_value - 0.005563418) < 0.001)

    testthat::expect_length(results_1$`x_2 - x_3`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_2 - x_3`$p_value - results_2c$p.value), 0.05)
    testthat::expect_true(abs(results_1$`x_2 - x_3`$p_value - 0.8443393) < 0.001)
  }
)


# Test with different summary statistic.
testthat::test_that(
  "Two-sided two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Standard deviation.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      summary_function = stats::sd,
      paired = TRUE
    )
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.0006665556) < 0.001)

    # Percentile.
    results_2 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      summary_function = stats::quantile,
      summary_function_args = list("probs" = 0.75)
    )
    testthat::expect_length(results_2$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_true(abs(results_2$`x_1 - x_2`$p_value - 0.001256165) < 0.001)
  }
)


# Test without summary statistic.
testthat::test_that(
  "Two-sided two-sample test functions correctly without summary function",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Set summary_function = NULL to actually
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_2,
      summary_function = NULL,
      paired = TRUE
    )

    mu <- mean(x_1 - x_2)
    sigma <- stats::sd(x_1 - x_2)
    t <- (mu) / sigma
    p <- 2.0 * stats::pt(q = -abs(t), df = length(x_1) - 1L)

    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - p), 0.1)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.6062998) < 0.001)
  }
)
