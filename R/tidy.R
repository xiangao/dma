#' Tidy a dma_result object
#'
#' Suppose we have a dma_result and want to make a table. We can put the
#' estimates, standard errors and confidence intervals in a tidy data frame.
#'
#' @param x An object of class \code{dma_result}.
#' @param ... Additional arguments (ignored).
#'
#' @return A data.frame with columns: term, estimate, std.error, conf.low, conf.high.
#' @importFrom generics tidy
#' @exportS3Method generics::tidy
#' @export tidy.dma_result
tidy.dma_result <- function(x, ...) {
	rows <- lapply(names(x$estimates), function(nm) {
		est <- x$estimates[[nm]]
		data.frame(
			term = nm,
			estimate = est@x,
			std.error = est@std_error,
			conf.low = est@conf_int[1],
			conf.high = est@conf_int[2],
			stringsAsFactors = FALSE
		)
	})
	do.call(rbind, rows)
}
