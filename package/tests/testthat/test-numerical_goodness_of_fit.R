testthat::test_that(
  "Numerical goodness of fit test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, mean = 1.0, sd = 1.0, seed = 19L)
    x_2 <- emp.test:::.rnorm(45L, mean = 0.8, sd = 1.2, seed = 20L)

    # Test with two different samples against the joint empirical distribution.
    results_1_ks <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      x_2,
      test_statistic = "kolmogorov-smirnov"
    )

    ref_cdf <- emp.test:::.empirical_cdf(c(x_1, x_2))
    results_2 <- stats::ks.test(x_1, ref_cdf)

    testthat::expect_length(results_1_ks, 2L)
    testthat::expect_setequal(names(results_1_ks), c("x_1", "x_2"))
    testthat::expect_lte(abs(results_1_ks$x_1$p_value - results_2$p.value), 0.04)
    testthat::expect_lte(results_1_ks$x_1$p_value, 0.25)
    testthat::expect_gte(results_1_ks$x_1$p_value, 0.15)
    testthat::expect_true(abs(results_1_ks$x_1$test_statistic_observed - 0.1410526) < 0.01)
    testthat::expect_true(abs(results_1_ks$x_1$p_value - 0.2090485) < 0.01)

    # With posthoc power.
    results_1_ks_2 <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      x_2,
      test_statistic = "kolmogorov-smirnov",
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1_ks$x_1$power)
    testthat::expect_true(abs(results_1_ks_2$x_1$power - 0.350) < 0.01)


    # With numeric values as expected.
    results_1 <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      expected = x_2,
      test_statistic = "kolmogorov-smirnov"
    )

    ref_cdf <- emp.test:::.empirical_cdf(x_2)  # For
    results_2 <- stats::ks.test(x_1, ref_cdf)

    testthat::expect_length(results_1, 1L)
    testthat::expect_equal(names(results_1), "x_1")
    testthat::expect_lte(abs(results_1$x_1$p_value - results_2$p.value), 0.01)
    testthat::expect_lte(results_1$x_1$p_value, 0.01)

    # With quantile function as expected. This is then used to infer the
    # continuous cdf.
    results_1_qf <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      x_2,
      expected = stats::qnorm,
      expected_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = "kolmogorov-smirnov"
    )

    testthat::expect_length(results_1_qf, 2L)
    testthat::expect_setequal(names(results_1_qf), c("x_1", "x_2"))
    testthat::expect_gt(results_1_qf$x_1$p_value, results_1_qf$x_2$p_value)
    testthat::expect_gte(results_1_qf$x_1$p_value, 0.4)
    testthat::expect_lte(results_1_qf$x_2$p_value, 0.1)

    results_1_qf_2 <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      x_2,
      qf = stats::qnorm,
      qf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = "kolmogorov-smirnov"
    )

    testthat::expect_length(results_1_qf_2, 2L)
    testthat::expect_setequal(names(results_1_qf_2), c("x_1", "x_2"))
    testthat::expect_gt(results_1_qf_2$x_1$p_value, results_1_qf_2$x_2$p_value)
    testthat::expect_gte(results_1_qf_2$x_1$p_value, 0.4)
    testthat::expect_lte(results_1_qf_2$x_2$p_value, 0.1)

    # Inference of quantile function from the cumulative density function or
    # vice versa should lead to similar results.
    testthat::expect_true(abs(results_1_qf$x_1$p_value - results_1_qf_2$x_1$p_value) < 0.01)
    testthat::expect_true(abs(results_1_qf$x_2$p_value - results_1_qf_2$x_2$p_value) < 0.01)

    # With cumulative distribution function and NULL as expected --> infer
    # quantile function and set as expected.
    results_1_cdf <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      x_2,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = "kolmogorov-smirnov"
    )
    testthat::expect_length(results_1_cdf, 2L)
    testthat::expect_setequal(names(results_1_cdf), c("x_1", "x_2"))
    testthat::expect_gt(results_1_cdf$x_1$p_value, results_1_cdf$x_2$p_value)
    testthat::expect_lte(results_1_cdf$x_1$p_value, 0.47)
    testthat::expect_gte(results_1_cdf$x_1$p_value, 0.43)
    testthat::expect_true(abs(results_1_cdf$x_1$test_statistic_observed - 0.1172064) < 0.1)
    testthat::expect_lte(results_1_cdf$x_2$p_value, 0.08)
    testthat::expect_gte(results_1_cdf$x_2$p_value, 0.04)
    testthat::expect_true(abs(results_1_cdf$x_2$test_statistic_observed - 0.1891115) < 0.1)

    # Inference of quantile function from the cumulative density function or
    # vice versa should lead to similar results.
    testthat::expect_true(abs(results_1_qf$x_1$p_value - results_1_cdf$x_1$p_value) < 0.01)
    testthat::expect_true(abs(results_1_qf$x_2$p_value - results_1_cdf$x_2$p_value) < 0.01)

    # With numeric values as expected and a cumulative distribution --> error.
    testthat::expect_error(
      emp.test::numerical_goodness_of_fit_test(
        x_1,
        x_2,
        expected = c(x_1, x_2),
        cdf = stats::pnorm,
        cdf_args = list("mean" = 1.0, "sd" = 1.0),
        test_statistic = "kolmogorov-smirnov"
      ),
      regexp = "Cumulative density function cdf cannot be combined with numeric expected",
      class = "input_argument_error"
    )

    # With kuiper's test statistic.
    results_1_kuiper <- emp.test::numerical_goodness_of_fit_test(
      x_1,
      x_2,
      test_statistic = "kuiper"
    )
    testthat::expect_length(results_1_kuiper, 2L)
    testthat::expect_setequal(names(results_1_kuiper), c("x_1", "x_2"))
    testthat::expect_true(abs(results_1_kuiper$x_1$p_value - 0.3366106) < 0.01)
    testthat::expect_true(abs(results_1_kuiper$x_2$p_value - 0.2485419) < 0.01)

    # With Cramér-von Mises test statistic.
    results_1_cvm <- emp.test:::numerical_goodness_of_fit_test(
      x_1,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = "cramer_von_mises"
    )

    # Compare with the Cramér-von Mises test computed using the goftest package.
    # This yields: p-value: 0.3665383; test-statistic: 0.1581652.
    # results_2 <- goftest::cvm.test(
    #   x = x_1,
    #   null = stats::pnorm,
    #   mean = 1.0,
    #   sd = 1.0
    # )
    testthat::expect_length(results_1_cvm, 1L)
    testthat::expect_equal(names(results_1_cvm), "x_1")
    testthat::expect_lte(results_1_cvm$x_1$p_value, 0.37)
    testthat::expect_gte(results_1_cvm$x_1$p_value, 0.30)
    testthat::expect_true(abs(results_1_cvm$x_1$test_statistic_observed - 0.1581652) < 1E-7)
    testthat::expect_true(abs(results_1_cvm$x_1$p_value - 0.339828) < 0.01)

    # With Anderson-Darling test statistic.
    results_1_ad <- emp.test:::numerical_goodness_of_fit_test(
      x_1,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = "anderson_darling"
    )

    # Compare with the Anderson-Darling test computed using the goftest package.
    # This yields: p-value: 0.322665; test-statistic: 1.069003.
    # results_2 <- goftest::ad.test(
    #   x = x_1,
    #   null = stats::pnorm,
    #   mean = 1.0,
    #   sd = 1.0
    # )
    testthat::expect_length(results_1_ad, 1L)
    testthat::expect_equal(names(results_1_ad), "x_1")
    testthat::expect_lte(results_1_ad$x_1$p_value, 0.33)
    testthat::expect_gte(results_1_ad$x_1$p_value, 0.28)
    testthat::expect_true(abs(results_1_ad$x_1$test_statistic_observed - 1.069003) < 1E-6)
    testthat::expect_true(abs(results_1_ad$x_1$p_value - 0.2879729) < 1E-6)

    # Test using mean residual error.
    results_1_mre <- emp.test:::numerical_goodness_of_fit_test(
      x_1,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = "mean_residual_error"
    )
    testthat::expect_length(results_1_mre, 1L)
    testthat::expect_equal(names(results_1_mre), "x_1")
    testthat::expect_lte(results_1_mre$x_1$p_value, 0.31)
    testthat::expect_gte(results_1_mre$x_1$p_value, 0.29)
    testthat::expect_true(abs(results_1_mre$x_1$test_statistic_observed - 0.1900305) < 0.1)
    testthat::expect_true(abs(results_1_mre$x_1$p_value - 0.3009371) < 0.01)

    # Test using custom test-statistic.
    test_fun <- function(x_sample, reference_qf, ...) {
      x <- sort(x_sample)
      y <- reference_qf(emp.test:::.empirical_cdf_type_8_quantiles(x))

      return(mean(abs(x - y)))
    }

    results_1_mre_2 <- emp.test:::numerical_goodness_of_fit_test(
      x_1,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = test_fun
    )
    testthat::expect_length(results_1_mre_2, 1L)
    testthat::expect_equal(names(results_1_mre_2), "x_1")
    testthat::expect_lte(results_1_mre_2$x_1$p_value, 0.31)
    testthat::expect_gte(results_1_mre_2$x_1$p_value, 0.29)
    testthat::expect_true(abs(results_1_mre_2$x_1$test_statistic_observed - 0.1900305) < 0.1)
    testthat::expect_true(abs(results_1_mre_2$x_1$test_statistic_observed - results_1_mre$x_1$test_statistic_observed) < 0.01)

    # Test using custom test-statistic and custom arguments
    test_fun <- function(x_sample, reference_qf, func = stats::median, ...) {
      x <- sort(x_sample)
      y <- reference_qf(emp.test:::.empirical_cdf_type_8_quantiles(x))

      return(func(abs(x - y)))
    }

    results_1_mre_3 <- emp.test:::numerical_goodness_of_fit_test(
      x_1,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0),
      test_statistic = test_fun,
      test_statistic_args = list("func" = mean)
    )
    testthat::expect_length(results_1_mre_3, 1L)
    testthat::expect_equal(names(results_1_mre_3), "x_1")
    testthat::expect_lte(results_1_mre_3$x_1$p_value, 0.31)
    testthat::expect_gte(results_1_mre_3$x_1$p_value, 0.29)
    testthat::expect_true(abs(results_1_mre_3$x_1$test_statistic_observed - 0.1900305) < 0.1)
    testthat::expect_true(abs(results_1_mre_3$x_1$test_statistic_observed - results_1_mre$x_1$test_statistic_observed) < 0.01)
  }
)



testthat::test_that(
  "Numerical goodness of fit test functions correctly",
  {
    x_1 <- emp.test:::.rnorm(50L, mean = 1.0, sd = 1.0, seed = 19L)
    x_2 <- emp.test:::.rnorm(45L, mean = 0.8, sd = 1.2, seed = 20L)

    # Test with two different samples against the joint empirical distribution.
    results_1 <- emp.test::pointwise_numerical_goodness_of_fit_test(
      x_1,
      x_2
    )

    testthat::expect_length(results_1, 2L)
    testthat::expect_setequal(names(results_1), c("x_1", "x_2"))
    testthat::expect_length(results_1$x_1$pointwise_tests, length(x_1))
    testthat::expect_length(results_1$x_2$pointwise_tests, length(x_2))
    testthat::expect_true(abs(results_1$x_1$p_value - 0.2682271) < 0.01)
    testthat::expect_true(abs(results_1$x_2$p_value - 0.2536248) < 0.01)

    # Test with provided cumulative distribution function.
    results_1_cdf <- emp.test::pointwise_numerical_goodness_of_fit_test(
      x_1,
      cdf = stats::pnorm,
      cdf_args = list("mean" = 1.0, "sd" = 1.0)
    )

    testthat::expect_length(results_1, 2L)
    testthat::expect_equal(names(results_1_cdf), "x_1")
    testthat::expect_length(results_1_cdf$x_1$pointwise_tests, length(x_1))
    testthat::expect_true(abs(results_1_cdf$x_1$p_value - 0.7380244) < 0.01)


    # Test with provided quantile function as expected.
    results_1_qf <- emp.test::pointwise_numerical_goodness_of_fit_test(
      x_1,
      expected = stats::qnorm,
      expected_args = list("mean" = 1.0, "sd" = 1.0)
    )

    testthat::expect_length(results_1_qf, 1L)
    testthat::expect_equal(names(results_1_qf), "x_1")
    testthat::expect_length(results_1_qf$x_1$pointwise_tests, length(x_1))
    testthat::expect_true(abs(results_1_qf$x_1$p_value - 0.7380244) < 0.01)


    # Test with provided quantile function.
    results_1_qf_2 <- emp.test::pointwise_numerical_goodness_of_fit_test(
      x_1,
      qf = stats::qnorm,
      qf_args = list("mean" = 1.0, "sd" = 1.0)
    )

    testthat::expect_length(results_1_qf_2, 1L)
    testthat::expect_equal(names(results_1_qf_2), "x_1")
    testthat::expect_length(results_1_qf_2$x_1$pointwise_tests, length(x_1))
    testthat::expect_true(abs(results_1_qf_2$x_1$p_value - 0.7380244) < 0.01)

    # Test with power computations
    results_1_qf_3 <- emp.test::pointwise_numerical_goodness_of_fit_test(
      x_1,
      qf = stats::qnorm,
      qf_args = list("mean" = 1.0, "sd" = 1.0),
      posthoc_power = TRUE
    )
    testthat::expect_null(results_1_qf_2$x_1$power)
    testthat::expect_true(abs(results_1_qf_3$x_1$power - 0.226) < 0.01)
    testthat::expect_true(abs(results_1_qf_3$x_1$p_value - results_1_qf_2$x_1$p_value) < 1E-6)
  }
)
