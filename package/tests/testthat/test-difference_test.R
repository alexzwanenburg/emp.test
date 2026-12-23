
testthat::test_that(
  "Two-sided two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.1
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 0.1
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.05)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.5075633) < 0.001)

    # With posthoc power
    results_1_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.3,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$`x_1 - x_2`$power)
    testthat::expect_true(abs(results_1_pw$`x_1 - x_2`$power - 0.6185) < 0.001)

    # No difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.05)
    testthat::expect_equal(results_2$p.value, 1.00)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.9696166) < 0.001)

    # Medium difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.4
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 0.4
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.05)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.004499239) < 0.001)

    # Large difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 1.0
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 1.0
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.0006665556) < 0.001)
  }
)



testthat::test_that(
  "Lower-tail two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.1,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 0.1,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.02)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.2537817) < 0.001)

    # With posthoc power
    results_1_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.25,
      alternative = "less",
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$`x_1 - x_2`$power)
    testthat::expect_true(abs(results_1_pw$`x_1 - x_2`$power - 0.5585) < 0.001)

    # No difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.02)
    testthat::expect_equal(results_2$p.value, 0.50)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.4848083) < 0.001)

    # Medium difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.4,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 0.4,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.02)
    testthat::expect_lte(results_2$p.value, 0.05)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.00224962) < 0.001)

    # Medium negative difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 - 0.4,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 - 0.4,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_gte(results_2$p.value, 0.95)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.9928018) < 0.001)

    # Large difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 1.0,
      alternative = "less"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 1.0,
      alternative = "less"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.0003332778) < 0.001)
  }
)



testthat::test_that(
  "Upper-tail two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Small difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 - 0.1,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 - 0.1,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.2671071) < 0.001)

    # With posthoc power
    results_1_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 - 0.27,
      alternative = "greater",
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$`x_1 - x_2`$power)
    testthat::expect_true(abs(results_1_pw$`x_1 - x_2`$power - 0.7915) < 0.001)

    # No difference.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.02)
    testthat::expect_equal(results_2$p.value, 0.50)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.5151917) < 0.001)

    # Medium difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 - 0.4,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 - 0.4,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_2$p.value, 0.01)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.007198191) < 0.001)

    # Medium negative difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.4,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 + 0.4,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.01)
    testthat::expect_gte(results_2$p.value, 0.99)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.9977504) < 0.001)

    # Large difference
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 - 1.0,
      alternative = "greater"
    )
    results_2 <- stats::t.test(
      x = x_1,
      y = x_1 - 1.0,
      alternative = "greater"
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2$p.value), 0.001)
    testthat::expect_lte(results_2$p.value, 0.001)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.0003332741) < 0.001)
  }
)


# Test on multiple groups.
testthat::test_that(
  "Two-sample difference test functions correctly with multiple groups",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.2,
      x_3 = x_1 + 0.6
    )
    results_2a <- stats::t.test(
      x = x_1,
      y = x_1 + 0.2
    )
    results_2b <- stats::t.test(
      x = x_1,
      y = x_1 + 0.6
    )
    results_2c <- stats::t.test(
      x = x_1 + 0.2,
      y = x_1 + 0.6
    )
    testthat::expect_setequal(names(results_1), c("x_1 - x_2", "x_1 - x_3", "x_2 - x_3"))
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_2`$p_value - results_2a$p.value), 0.02)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.1922046) < 0.001)

    testthat::expect_length(results_1$`x_1 - x_3`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_1 - x_3`$p_value - results_2b$p.value), 0.02)
    testthat::expect_lte(results_2b$p.value, 0.001)
    testthat::expect_true(abs(results_1$`x_1 - x_3`$p_value - 0.0006665556) < 0.001)

    testthat::expect_length(results_1$`x_2 - x_3`$confidence_interval, 2L)
    testthat::expect_lte(abs(results_1$`x_2 - x_3`$p_value - results_2c$p.value), 0.02)
    testthat::expect_lte(results_2c$p.value, 0.02)
    testthat::expect_true(abs(results_1$`x_2 - x_3`$p_value - 0.01237677) < 0.001)
  }
)


# Test with different summary statistic.
testthat::test_that(
  "Two-sided two-sample test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)

    # Standard deviation.
    results_1 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.1,
      summary_function = stats::sd
    )
    testthat::expect_equal(names(results_1), "x_1 - x_2")
    testthat::expect_length(results_1$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_true(abs(results_1$`x_1 - x_2`$p_value - 0.977775) < 0.001)

    # Percentile.
    results_2 <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.1,
      summary_function = stats::quantile,
      summary_function_args = list("probs" = 0.75)
    )
    testthat::expect_equal(names(results_2), "x_1 - x_2")
    testthat::expect_length(results_2$`x_1 - x_2`$confidence_interval, 2L)
    testthat::expect_true(abs(results_2$`x_1 - x_2`$p_value - 0.6160296) < 0.001)

    # With posthoc power
    results_2_pw <- emp.test::difference_test(
      x_1 = x_1,
      x_2 = x_1 + 0.4,
      summary_function = stats::quantile,
      summary_function_args = list("probs" = 0.75),
      posthoc_power = TRUE
    )
    testthat::expect_null(results_2$`x_1 - x_2`$power)
    testthat::expect_true(abs(results_2_pw$`x_1 - x_2`$power - 0.0955) < 0.001)
  }
)
