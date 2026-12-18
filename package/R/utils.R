paste_s <- function(...) {
  # Function to collapse a series of strings into a summation in the form
  # "element_1, element_2, ..., and element_n". Originally from the familiar
  # package.
  dots <- c(...)

  if (length(dots) > 2L) {
    # For more than 2 elements, split into an initial and final section.
    initial_string <- paste0(
      head(dots, n = length(dots) - 2L),
      collapse = ", "
    )

    final_string <- paste0(
      tail(dots, n = 2L),
      collapse = " and "
    )

    return(paste0(c(initial_string, final_string), collapse = ", "))

  } else if (length(dots) == 2L) {
    # For exactly 2 elements, combine with "and".
    return(paste0(dots, collapse = " and "))

  } else {
    # For only one element, return as is.
    return(paste0(dots))
  }
}



aggregate_results <- function(x) {
  # Flatten list (is chunked by sets of bootstraps).
  x <- unlist(x, recursive = FALSE)

  # Identify groups.
  groups <- names(x[[1L]])
  group_list <- list()

  for (group in groups) {
    group_results <- lapply(x, function(x, group) (x[[group]]), group = group)
    element_list <- list()

    for (element in names(group_results[[1L]])) {
      element_data <- sapply(group_results, function(x, element) (x[[element]]), element = element)
      if (is.matrix(element_data)) element_data <- t(element_data)
      element_list[[element]] <- element_data
    }
    group_list[[group]] <- element_list
  }

  return(group_list)
}



match_function_name <- function(fun) {
  # Function that can be used to look-up the function provided as the summary
  # function.

  # Escape for primitive functions (which cannot be identified).
  if (is.null(environment(fun))) return(NULL)

  # Identify the function through look-up in the environment where the function
  # exists.
  function_name <- names(which(
    sapply(
      ls(envir = environment(fun)),
      function(x, fun) {
        obj <- tryCatch(
          get(x),
          error = identity
        )
        if (inherits(obj, "error")) return(FALSE)
        if (!is.function(obj)) return(FALSE)
        if (identical(obj, fun)) return(TRUE)
        return(FALSE)
      },
      fun = fun
    )
  ))

  return(function_name)
}


.p_point <- function(ii, n) {
  return((ii - 1.0 / 3.0) / (n + 1.0 /3.0))
}



.median <- function(x) {
  n <- length(x)
  half <- (n + 1L)%/%2L
  if (n%%2L == 1L) {
    return(x[half])

  } else {
    return(mean(x[half + 0L:1L]))
  }
}



.lin_approx_p <- function(
    x,
    xout
) {
  n <- length(x)

  # Check ties first.
  x_index <- x == xout
  n_ties <- sum(x_index)
  if (n_ties == 1L) {
    return(.p_point(which(x_index), n))

  } else if (n_ties > 1L) {
    return(mean(.p_point(which(x_index), n)))
  }

  x_index <- x >= xout
  if (all(!x_index)) {
    # x_out is larger than the largest value in x.
    return(.p_point(n, n))

  } else if (all(x_index)) {
    # x_out is smaller than all values in x.
    return(.p_point(1L, n))
  }

  # Find the x_index corresponding to the first value in x that is greater or
  # equal to xout.
  ii_1 <- head(which(x_index), n = 1L)
  if (ii_1 == 1L) return(.p_point(1L, n))

  ii_0 <- ii_1 - 1L
  y_0 <- .p_point(ii_0, n)
  y_1 <- .p_point(ii_1, n)
  x_0 <- x[ii_0]
  x_1 <- x[ii_1]

  return(y_0 + (y_1 - y_0) * (xout - x_0) / (x_1 - x_0))
}

