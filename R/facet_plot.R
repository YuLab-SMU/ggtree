##' plot tree associated data in an additional panel
##'
##'
##' 'facet_plot()' automatically re-arranges the input 'data' according to the tree structure,
##' visualizes the 'data' on specific 'panel' using the 'geom' function with aesthetic 'mapping' and other parameters,
##' and align the graph with the tree 'p' side by side. 'geom_facet' is a 'ggplot2' layer version of 'facet_plot'
##'
##' Use [xlim_tree()] or [xlim_expand()] rather than a plain `xlim()` to control the
##' x axis of a plot that has annotation panels. `xlim()` applies to *every* panel, so
##' it clips the annotation data too. (With ggplot2 <= 4.0.3 this is worse than
##' cosmetic: when an entire annotation layer is dropped, the build aborts with
##' `argument must be coercible to non-negative integer`,
##' see <https://github.com/YuLab-SMU/ggtree/issues/658>.)
##' @title facet_plot
##' @rdname facet-plot
##' @param p tree view
##' @param mapping aes mapping for 'geom' 
##' @param data data to plot by 'geom', first column should be matched with tip label of tree
##' @param geom geom function to plot the data
##' @param panel panel name for plot of input data
##' @param align one of `"y"` (default) or `"x"`. `"y"` aligns the data panel
##'   to the tree tips (same y, free x), which is the classic `facet_plot()`
##'   behaviour. `"x"` shares the x axis with the tree panel (free y) and stacks
##'   the panel below the tree, which suits a time-series or any other data that
##'   is on the same x scale as a time-scaled tree. In `"x"` mode `data` is used
##'   as is and is not rearranged by the tree.
##' @param ... additional parameters for 'geom'
##' @return ggplot object
##' @examples
##' tr <- rtree(10)
##' dd = data.frame(id=tr$tip.label, value=abs(rnorm(10)))
##' p <- ggtree(tr)
##' facet_plot(p, 'Trait', data = dd, geom=geom_point, mapping=aes(x=value))
##' @export
##' @author Guangchuang Yu
##' @references G Yu, TTY Lam, H Zhu, Y Guan (2018). Two methods for mapping and visualizing associated data
##' on phylogeny using ggtree. Molecular Biology and Evolution, 35(2):3041-3043.
##' <https://doi.org/10.1093/molbev/msy194>
facet_plot <- function(p, mapping=NULL, data, geom, panel, ..., align = c("y", "x")) {
    p + geom_facet(panel = panel, data = data,
                   geom = geom, mapping = mapping, ..., align = align)
}

##' @rdname facet-plot
##' @export
geom_facet <- function(mapping=NULL, data, geom, panel, ..., align = c("y", "x")) {
    align <- match.arg(align)
    params <- list(...)
    structure(list(panel = panel, data = data,
                   geom = geom, mapping = mapping,
                   params = params, align = align), class = 'facet_plot')
}


##' extract data used in `facet_plot` or `geom_facet`
##'
##' 
##' @title facet_data
##' @param tree_view ggtree object
##' @param panel data plotted in specific panel. If only one dataset used in the panel, return the data frame, else return a list of data frames.
##' @return data frame or a list of data frames
##' @export
##' @author Guangchuang Yu
##' @references G Yu, TTY Lam, H Zhu, Y Guan (2018). Two methods for mapping and visualizing associated data
##' on phylogeny using ggtree. Molecular Biology and Evolution, 35(2):3041-3043.
##' <https://doi.org/10.1093/molbev/msy194>
facet_data <- function(tree_view, panel) {
    n <- length(tree_view$layers)
    j <- which(vapply(1:n, function(i) {
        d <- tree_view$layers[[i]]$data
        if(is.null(d$.panel))
            return(FALSE)
        d$.panel[1] == panel
    }, logical(1)))

    d <- tree_view$data
    res <- lapply(j, function(i) {        
        d2 <- tree_view$layers[[i]]$data

        lb <- which(names(d2) == 'label')
        v <- which(!names(d2) %in% names(d))
        ## Keep the panel data as-is when the only columns are shared with the
        ## tree data (e.g. `x` supplied by the user): those values are what the
        ## panel draws.
        sel <- c(lb, v)
        if (length(sel) <= 1L) {
            sel <- seq_along(d2)
        }
        out <- d2[, sel, drop = FALSE]
        ## `order(rownames(.))` sorts row names as strings; restore the panel
        ## row order (by numeric row name, then by y when available).
        rn <- suppressWarnings(as.numeric(rownames(out)))
        if ("y" %in% names(out)) {
            out[order(out$y), , drop = FALSE]
        } else if (!anyNA(rn)) {
            out[order(rn), , drop = FALSE]
        } else {
            out
        }
    })
    if (length(j) == 1)
        return(res[[1]])
    return(res)
}
