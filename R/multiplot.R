##' plot multiple ggplot objects in one page
##'
##'
##' @title multiplot
##' @param ... plots
##' @param plotlist plot list
##' @param ncol set the number of column to display the plots
##' @param widths the width of each plot
##' @param labels set labels for labeling the plots
##' @param label_size set font size of the label
##' @return plot
##' @importFrom grid grid.newpage
##' @importFrom grid unit
##' @importFrom grid viewport
##' @importFrom grid pushViewport
##' @importFrom grid grid.layout
##' @export
##' @author Guangchuang Yu
multiplot <- function(..., plotlist=NULL, ncol, widths = rep_len(1, ncol), labels=NULL, label_size=5) {
    plots <- c(list(...), plotlist)

    n <- length(plots)
    layout <- matrix(seq(1, ncol * ceiling(n/ncol)),
                     ncol = ncol, nrow = ceiling(n/ncol))

    grid.newpage()
    pushViewport(viewport(layout = grid.layout(nrow(layout), ncol(layout), widths=unit(widths, "null"))))
    for (i in 1:n) {
        ii <- as.data.frame(which(layout == i, arr.ind = TRUE))
        p <- plots[[i]]

        if (!is.null(labels)) {
            ## Place the label in the panel corner. Tree plots carry x/y in
            ## p$data; for arbitrary ggplot objects fall back to the built
            ## panel range instead of min(NULL)/max(NULL) (Inf/-Inf).
            x <- if (!is.null(p$data) && "x" %in% names(p$data) && length(p$data$x))
                     suppressWarnings(min(p$data$x, na.rm = TRUE)) else NA_real_
            y <- if (!is.null(p$data) && "y" %in% names(p$data) && length(p$data$y))
                     suppressWarnings(max(p$data$y, na.rm = TRUE)) else NA_real_
            if (!is.finite(x) || !is.finite(y)) {
                b <- tryCatch(ggplot2::ggplot_build(p), error = function(e) NULL)
                if (!is.null(b) && length(b$layout$panel_params) > 0L) {
                    pp <- b$layout$panel_params[[1]]
                    xr <- tryCatch(pp$x.range, error = function(e) NULL)
                    yr <- tryCatch(pp$y.range, error = function(e) NULL)
                    if (!is.null(xr) && !is.null(yr)) {
                        if (!is.finite(x)) x <- min(xr, na.rm = TRUE)
                        if (!is.finite(y)) y <- max(yr, na.rm = TRUE)
                    }
                }
            }
            if (is.finite(x) && is.finite(y)) {
                p <- p + annotate("text", x=x, y=y, label=labels[i], size=label_size, fontface='bold', hjust=-.5, vjust=-.5)
            }
        }
        print(p, vp = viewport(layout.pos.row = ii$row,
                               layout.pos.col = ii$col)
              )
    }
}

