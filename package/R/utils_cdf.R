.quantile_from_cdf <- function(
    cdf_func,
    x0 = 0,
    eps = 1e-9,
    tol_p = 1e-5,
    max_iter = 20
) {
  # Initial version using Gemini 4 Hydrogen.

  # Stage 1: Exponential bracketing to find [x_min, x_max]
  step <- 1.0
  x_min <- x0
  while (cdf_func(x_min) > eps) {
    x_min <- x0 - step
    step <- step * 2.0
    if (step > 1e100) stop("Lower tail does not converge to 0.")
  }

  step <- 1.0
  x_max <- x0
  while (cdf_func(x_max) < 1.0 - eps) {
    x_max <- x0 + step
    step <- step * 2.0
    if (step > 1e100) stop("Upper tail does not converge to 1.")
  }

  # Stage 2: Initial coarse grid + adaptive midpoint refinement
  x <- seq(x_min, x_max, length.out = 257L)
  f <- cummax(pmin(pmax(cdf_func(x), 0.0), 1.0))

  for (iter in seq_len(max_iter)) {
    df <- diff(f)
    dx <- diff(x)

    # Identify intervals where probability mass is too large (df > tol_p)
    # and the x-interval hasn't collapsed to machine precision
    split_idx <- which(df > tol_p & dx > 1e-12 * (1.0 + abs(x[-length(x)])))
    if (length(split_idx) == 0L) break

    # Insert midpoints into flagged intervals
    mids <- 0.5 * (x[split_idx] + x[split_idx + 1L])
    f_mids <- cdf_func(mids)

    x <- c(x, mids)
    f <- c(f, f_mids)
    ord <- order(x)
    x <- x[ord]
    f <- cummax(pmin(pmax(f[ord], 0.0), 1.0))
  }

  return(stats::approxfun(f, x, method = "linear", rule = 2, ties = min))
}



.cdf_from_quantile <- function(
    q_func,
    n_grid = 2000L,
    lower_p = 1e-12,
    upper_p = 1.0 - 1e-12,
    tail_fraction = 0.35,
    tail_cutoff = 1e-3,
    method = "linear",
    yleft = 0.0,
    yright = 1.0,
    ties = "ordered"
) {
  # Initial version using Gemini 4 Hydrogen.
  stopifnot(
    n_grid >= 10L,
    lower_p > 0.0,
    upper_p < 1.0,
    lower_p < upper_p,
    tail_fraction >= 0.0,
    tail_fraction < 0.5,
    tail_cutoff > lower_p,
    tail_cutoff < 0.5
  )

  n_tail <- as.integer(round(n_grid * tail_fraction))
  n_mid <- max(2L, as.integer(n_grid) - 2L * n_tail)

  # Dense log-spaced lower tail: [lower_p, tail_cutoff]
  lower_grid <- if (n_tail > 0L) {
    exp(seq(log(lower_p), log(tail_cutoff), length.out = n_tail))
  } else {
    numeric(0)
  }

  # Middle region between tail_cutoff and 1 - tail_cutoff
  mid_start <- max(lower_p, tail_cutoff)
  mid_end <- min(upper_p, 1 - tail_cutoff)
  mid_grid <- if (mid_start < mid_end) {
    seq(mid_start, mid_end, length.out = n_mid)
  } else {
    numeric(0)
  }

  # Dense log-spaced upper tail via symmetry (1 - p)
  upper_cutoff <- 1 - tail_cutoff
  upper_grid <- if (n_tail > 0L && upper_cutoff < upper_p) {
    rev(1 - exp(seq(log(1 - upper_p), log(1 - upper_cutoff), length.out = n_tail)))
  } else {
    numeric(0)
  }

  probs <- sort(unique(c(lower_grid, mid_grid, upper_grid)))
  quantiles <- q_func(probs)

  # Keep only finite quantile pairs so approxfun() never sees Inf/-Inf/NA
  keep <- is.finite(quantiles) & is.finite(probs)
  probs <- probs[keep]
  quantiles <- quantiles[keep]

  # Include exact support endpoints if finite and available
  q0 <- tryCatch(q_func(0.0), error = function(e) NA_real_)
  q1 <- tryCatch(q_func(1.0), error = function(e) NA_real_)
  if (length(q0) == 1L && is.finite(q0)) {
    probs <- c(0.0, probs)
    quantiles <- c(q0, quantiles)
  }
  if (length(q1) == 1L && is.finite(q1)) {
    probs <- c(probs, 1.0)
    quantiles <- c(quantiles, q1)
  }

  return(stats::approxfun(
    x = quantiles,
    y = probs,
    method = method,
    yleft = yleft,
    yright = yright,
    ties = ties
  ))
}



.empirical_cdf <- function(x, method = "constant", yleft = 0.0, yright = 1.0, ...) {
  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.")
  }

  x <- x[!is.na(x)]
  if (length(x) == 0L) {
    stop("`x` must contain at least one non-missing value.")
  }

  # Average ranks handle ties consistently with standard empirical CDFs
  x_sorted <- sort(x)
  probs <- .empirical_cdf_type_1_quantiles(x_sorted)

  # Collapse duplicate x values to keep strictly increasing knots for
  # approxfun().
  unique_idx <- !duplicated(x_sorted, fromLast = TRUE)

  return(stats::approxfun(
    x = x_sorted[unique_idx],
    y = probs[unique_idx],
    method = method,
    rule = 2L,
    yleft = yleft,
    yright = yright,
    ...
  ))
}



.empirical_cdf_type_1_quantiles <- function(x) {
  if (is.unsorted(x)) {
    stop("x should be sorted")
  }

  probs <- rank(x, ties.method = "max") / length(x)
  return(probs)
}



.empirical_cdf_type_8_quantiles <- function(x) {
  if (is.unsorted(x)) {
    stop("x should be sorted")
  }

  probs <- (rank(x, ties.method = "average") - 1.0 / 3.0) / (length(x) + 1.0 /3.0)
  return(probs)
}
