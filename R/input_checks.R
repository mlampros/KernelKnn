
#' TRUE if a matrix or data frame has an Inf or -Inf value (factor and character columns are skipped)
#'
#' @keywords internal

has_infinite = function(x) {

  if (is.data.frame(x)) {
    return(any(vapply(x, function(col) is.numeric(col) && any(is.infinite(col)), logical(1))))
  }

  is.numeric(x) && any(is.infinite(x))
}


#' Stop if k (k + 2 if extrema = TRUE) exceeds the number of neighbours available
#'
#' @keywords internal

check_k_neighbours = function(k, extrema, n_neighbours, where) {

  k_used = if (extrema) k + 2 else k

  if (k_used > n_neighbours) {
    stop(sprintf("%s is %g, but only %d neighbours are available (%s)",
                 if (extrema) "k + 2 (extrema = TRUE)" else "k", k_used, n_neighbours, where), call. = FALSE)
  }

  invisible(NULL)
}
