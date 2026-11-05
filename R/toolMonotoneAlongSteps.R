#' @title toolMonotoneAlongSteps
#' @description Makes MAC curves non-decreasing along their price steps (the last sub-dimension of the third
#' dimension), by a running maximum over the steps in numeric order. Used after time smoothing, which acts on each
#' step separately and can otherwise make abatement fall slightly as the price rises.
#' @param x magpie object whose last sub-dimension of dimension 3 holds the price steps (names that read as numbers)
#' @return magpie object of the same shape, non-decreasing along the steps
#' @author Michael Crawford
#' @seealso [calcMACCsN2O()], [calcMACCsCH4()]
toolMonotoneAlongSteps <- function(x) {
  stepDim <- as.numeric(paste0("3.", ndim(x, dim = 3)))
  steps <- getItems(x, dim = stepDim)
  if (anyNA(suppressWarnings(as.numeric(steps)))) {
    stop("toolMonotoneAlongSteps: the last sub-dimension of dimension 3 does not hold numeric price steps")
  }
  steps <- steps[order(as.numeric(steps))]
  for (k in seq_along(steps)[-1]) {
    prev <- x[, , steps[k - 1]]
    cur <- x[, , steps[k]]
    getItems(prev, dim = stepDim) <- steps[k]
    x[, , steps[k]] <- pmax(cur, prev)
  }
  return(x)
}
