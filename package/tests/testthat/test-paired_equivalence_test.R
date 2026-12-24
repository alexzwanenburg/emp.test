testthat::test_that(
  "Paired equivalence test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Two one-sided test procedure.
    ## Compute pooled standard deviation.
    # sd_pooled <- sqrt(stats::sd(x_1)^2.0 + stats::sd(x_2)^2.0) / length(x_1)
    sd_pooled <- stats::sd(x_1 - x_2)

    ## Degrees of freedom
    df <- length(x_1) - 1L

    ## t-statistics
    t_lower <- (mean(x_1 - x_2) - (-0.1)) / (sd_pooled / sqrt(length(x_1)))
    t_upper <- (mean(x_1 - x_2) - (0.1)) / (sd_pooled / sqrt(length(x_1)))

    ## p-values
    p_lower <- stats::pt(t_lower, df, lower.tail = FALSE)
    p_upper <- stats::pt(t_upper, df, lower.tail = TRUE)
    p_value <- max(p_lower, p_upper)

    # Comparison with two one-sided test procedure.
    results_1 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.1,
      paired = TRUE
    )

    testthat::expect_lte(abs(results_1$`x_2 - x_1`$p_value - p_value), 0.01)
    testthat::expect_true(abs(results_1$`x_2 - x_1`$p_value - 0.2865) < 0.01)

    # With posthoc power
    results_1_pw <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.132,
      paired = TRUE,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$`x_2 - x_1`$power)
    testthat::expect_true(abs(results_1_pw$`x_2 - x_1`$power - 0.293) < 0.01)

    # Larger tolerance --> lower p-value
    results_2 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.3,
      paired = TRUE
    )
    testthat::expect_gt(results_1$`x_2 - x_1`$p_value, results_2$`x_2 - x_1`$p_value)
    testthat::expect_true(abs(results_2$`x_2 - x_1`$p_value - 0.0) < 0.01)

    # With two tolerances.
    results_3 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = c(-0.3, 0.1),
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_3$`x_2 - x_1`$p_value)

    # Tolerance using a function -- in this case the same tolerance as above.
    tol_fun <- function(x1, x2) (return(c(-0.3, 0.1)))
    results_4 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_4$`x_2 - x_1`$p_value)

    # Tolerance using a function with extra arguments.
    tol_fun <- function(x1, x2, flag) (if (flag) return(c(-0.3, 0.1)) else return(c(-0.05, 0.05)))
    results_5 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      tolerance_function_args = list("flag" = TRUE),
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_5$`x_2 - x_1`$p_value)

    results_6 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      tolerance_function_args = list("flag" = FALSE),
      paired = TRUE
    )
    testthat::expect_gt(results_6$`x_2 - x_1`$p_value, results_5$`x_2 - x_1`$p_value)

    # Tolerance using a function that returns a single value
    tol_fun <- function(x1, x2) (return(0.1))
    results_7 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_7$`x_2 - x_1`$p_value)
  }
)


testthat::test_that(
  "Non-inferiority test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 - 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Comparison with two one-sided test procedure.
    results_1 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = -0.1,
      alternative = "not_inferior",
      paired = TRUE
    )

    testthat::expect_true(abs(results_1$`x_2 - x_1`$p_value - 0.7135) < 0.001)

    results_1_pw <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = -0.16,
      alternative = "not_inferior",
      paired = TRUE,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$`x_2 - x_1`$power)
    testthat::expect_true(abs(results_1_pw$`x_2 - x_1`$power - 0.0545) < 0.001)

    # Larger tolerance --> lower p-value
    results_2 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = -0.2,
      alternative = "not_inferior",
      paired = TRUE
    )
    testthat::expect_gt(results_1$`x_2 - x_1`$p_value, results_2$`x_2 - x_1`$p_value)
    testthat::expect_true(abs(results_2$`x_2 - x_1`$p_value - 0.001) < 0.01)

    # With two tolerances (technically not ok)
    results_3 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = c(-0.1, 0.3),
      alternative = "not_inferior",
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_3$`x_2 - x_1`$p_value)

    # Tolerance using a function -- in this case the same tolerance as above.
    tol_fun <- function(x1, x2) (return(-0.1))
    results_4 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      alternative = "not_inferior",
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_4$`x_2 - x_1`$p_value)

    # Tolerance using a function with extra arguments.
    tol_fun <- function(x1, x2, flag) (if (flag) return(-0.1) else return(-0.05))
    results_5 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      tolerance_function_args = list("flag" = TRUE),
      alternative = "not_inferior",
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_5$`x_2 - x_1`$p_value)

    results_6 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      tolerance_function_args = list("flag" = FALSE),
      alternative = "not_inferior",
      paired = TRUE
    )
    testthat::expect_gt(results_6$`x_2 - x_1`$p_value, results_5$`x_2 - x_1`$p_value)
  }
)


testthat::test_that(
  "Non-superiority test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Comparison with two one-sided test procedure.
    results_1 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.1,
      alternative = "not_superior",
      paired = TRUE
    )

    testthat::expect_true(abs(results_1$`x_2 - x_1`$p_value- 0.2865) < 0.001)

    results_1_pw <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.132,
      alternative = "not_superior",
      paired = TRUE,
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1$`x_2 - x_1`$power)
    testthat::expect_true(abs(results_1_pw$`x_2 - x_1`$power - 0.293) < 0.001)

    # Larger tolerance --> lower p-value
    results_2 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.3,
      alternative = "not_superior",
      paired = TRUE
    )
    testthat::expect_gt(results_1$`x_2 - x_1`$p_value, results_2$`x_2 - x_1`$p_value)
    testthat::expect_true(abs(results_2$`x_2 - x_1`$p_value - 0.00) < 0.001)

    # With two tolerances (technically not ok)
    results_3 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = c(-0.1, 0.1),
      alternative = "not_superior",
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_3$`x_2 - x_1`$p_value)

    # Tolerance using a function -- in this case the same tolerance as above.
    tol_fun <- function(x1, x2) (return(0.1))
    results_4 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      alternative = "not_superior",
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_4$`x_2 - x_1`$p_value)

    # Tolerance using a function with extra arguments.
    tol_fun <- function(x1, x2, flag) (if (flag) return(c(0.1)) else return(c(0.05)))
    results_5 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      tolerance_function_args = list("flag" = TRUE),
      alternative = "not_superior",
      paired = TRUE
    )
    testthat::expect_equal(results_1$`x_2 - x_1`$p_value, results_5$`x_2 - x_1`$p_value)

    results_6 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = tol_fun,
      tolerance_function_args = list("flag" = FALSE),
      alternative = "not_superior",
      paired = TRUE
    )
    testthat::expect_gt(results_6$`x_2 - x_1`$p_value, results_5$`x_2 - x_1`$p_value)
  }
)



testthat::test_that(
  "Equivalence test functions correctly with more than 2 variables",
  {
    .two_one_sided_test <- function(x_1, x_2) {
      # Two one-sided test procedure.
      ## Compute standard deviation.
      sd_pooled <- stats::sd(x_1 - x_2)

      ## Degrees of freedom
      df <- length(x_1) - 1L

      ## t-statistics
      t_lower <- (mean(x_1 - x_2) - (-0.1)) / (sd_pooled / sqrt(length(x_1)))
      t_upper <- (mean(x_1 - x_2) - (0.1)) / (sd_pooled / sqrt(length(x_1)))

      ## p-values
      p_lower <- stats::pt(t_lower, df, lower.tail = FALSE)
      p_upper <- stats::pt(t_upper, df, lower.tail = TRUE)
      p_value <- max(p_lower, p_upper)

      return(p_value)
    }

    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)
    x_3 <- 1.5 * x_1

    # Comparison with two one-sided test procedure.
    results_1 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      x_3 = x_3,
      tolerance = 0.1,
      paired = TRUE
    )

    results_2a <- .two_one_sided_test(x_1, x_2)
    results_2b <- .two_one_sided_test(x_1, x_3)
    results_2c <- .two_one_sided_test(x_2, x_3)

    testthat::expect_lte(abs(results_1$`x_2 - x_1`$p_value - results_2a), 0.01)
    testthat::expect_true(abs(results_1$`x_2 - x_1`$p_value - 0.2865) < 0.001)

    testthat::expect_lte(abs(results_1$`x_3 - x_1`$p_value - results_2b), 0.02)
    testthat::expect_true(abs(results_1$`x_3 - x_1`$p_value - 0.2725) < 0.001)

    testthat::expect_lte(abs(results_1$`x_3 - x_2`$p_value - results_2c), 0.03)
    testthat::expect_true(abs(results_1$`x_3 - x_2`$p_value - 0.1125) < 0.001)
  }
)



# Test with different summary statistic.
testthat::test_that(
  "Equivalence test functions correctly with different summary function",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Standard deviation.
    results_1 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.05,
      summary_function = stats::sd,
      paired = TRUE
    )
    testthat::expect_true(abs(results_1$`x_2 - x_1`$p_value - 0.149) < 0.001)

    # Percentile.
    results_2 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.1,
      summary_function = stats::quantile,
      summary_function_args = list("probs" = 0.75),
      paired = TRUE
    )
    testthat::expect_true(abs(results_2$`x_2 - x_1`$p_value - 0.138) < 0.001)
  }
)


# Test without summary statistic.
testthat::test_that(
  "Paired equivalence test functions correctly without a summary statistic.",
  {
    x_1 <- emp.test:::.rnorm(50L, seed = 19L)
    x_2 <- x_1 + 0.1 + emp.test:::.rnorm(50L, sd = 0.2, seed = 20L)

    # Standard deviation.
    results_1 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.10,
      summary_function = NULL,
      paired = TRUE
    )
    results_2 <- emp.test::equivalence_test(
      x_1 = x_1,
      x_2 = x_2,
      tolerance = 0.10,
      paired = TRUE
    )
    testthat::expect_true(abs(results_1$`x_2 - x_1`$p_value - 0.42) < 0.001)

    # The direct difference should have a higher p-value than the difference of
    # the means.
    testthat::expect_gt(results_1$`x_2 - x_1`$p_value, results_2$`x_2 - x_1`$p_value)
  }
)
