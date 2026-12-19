## Network plotting for explicit tidynetwork objects.
##
## Coordinates come from treelayout::network_layout(); this file only wires the
## two tables it returns (nodes and edges) into the ggplot layer system. The
## backbone is drawn with the existing geom_tree() and the geometry-only
## hybrid-minor edges are drawn as curves by geom_hybrid_edge().

#' Create a ggplot for a phylogenetic network
#'
#' `ggnetwork()` lays out an explicit `tidytree::tidynetwork` with
#' `treelayout::network_layout()` and returns a buildable ggplot. The backbone
#' (all `tree` and `hybrid_major` edges) is drawn with [geom_tree()] in the
#' rectangular layout; the geometry-only `hybrid_minor` edges are drawn as
#' curved links by `geom_hybrid_edge()`.
#'
#' The node coordinates are the plot data and the edge geometry table is stored
#' on the plot, so `geom_hybrid_edge()` can be added again later (for example to
#' restyle the reticulation edges) without supplying `data`.
#'
#' @param model an explicit `tidytree::tidynetwork` object. Split networks are
#'   rejected by `treelayout::network_layout()`.
#' @param mapping aesthetic mapping; merged with the default `aes(x, y)`.
#' @param layout layout name. Only `"rectangular"` is supported for networks.
#' @param branch.length either `"length"` (default) or `"none"` (cladogram).
#' @param ... further arguments passed to `treelayout::network_layout()`, e.g.
#'   `ladderize` or `right`.
#' @return a ggplot object of class `"ggnetwork"` that still inherits from
#'   `"ggplot"`, so ggtree geoms and `ggplot2::ggplot_build()` work as usual.
#' @export
#' @examples
#' \dontrun{
#' p <- ggnetwork(net)
#' p + geom_tiplab()
#' p + geom_hybrid_edge(colour = "red", curvature = 0.3)
#' }
ggnetwork <- function(model, mapping = NULL, layout = "rectangular",
                      branch.length = "length", ...) {
    net_layout <- treelayout::network_layout(model,
                                             layout = layout,
                                             branch.length = branch.length,
                                             ...)

    base_mapping <- ggplot2::aes(x = !!rlang::sym("x"),
                                 y = !!rlang::sym("y"))
    if (is.null(mapping)) {
        mapping <- base_mapping
    } else {
        mapping <- modifyList(base_mapping, mapping)
    }

    p <- ggplot2::ggplot(net_layout$nodes, mapping)
    p <- p + geom_tree(layout = "rectangular")
    p <- p + geom_hybrid_edge(data = net_layout$edges)
    p <- p + theme_tree()

    ## Make the layout visible to the existing ggtree geoms (they read
    ## attr(plot$data, "layout")) and keep the edge geometry available for a
    ## later geom_hybrid_edge() with no `data` argument. Both attributes survive
    ## the usual `+ layer` / `+ theme` additions.
    attr(p$data, "layout") <- attr(net_layout, "layout")
    attr(p$data, "network_edges") <- net_layout$edges
    attr(p, "network_edges") <- net_layout$edges

    class(p) <- c("ggnetwork", class(p))
    p
}

#' Add curved hybrid edges to a network plot
#'
#' `geom_hybrid_edge()` draws the `hybrid_minor` edges of a phylogenetic network
#' as curved links. On a plot created by `ggnetwork()` the edge geometry table
#' is retrieved from the plot automatically, so no `data` argument is needed;
#' supplying `data` overrides the stored table.
#'
#' If the table has an `edge_type` column, only rows whose value is
#' `"hybrid_minor"` are drawn. A table with zero such rows is valid and yields
#' an empty layer.
#'
#' @param mapping aesthetic mapping. Defaults to
#'   `aes(x = from_x, y = from_y, xend = to_x, yend = to_y)`; user mappings are
#'   merged with this default.
#' @param data an edge geometry table with `from_x`, `from_y`, `to_x` and
#'   `to_y` columns (as returned in `network_layout()$edges`). When `NULL`, the
#'   table stored on a `ggnetwork()` plot is used.
#' @param curvature numeric passed to [ggplot2::geom_curve()]; negative values
#'   bend the other way. Defaults to `0.2`.
#' @param ... further arguments passed to [ggplot2::geom_curve()], e.g.
#'   `colour`, `linetype`, `linewidth`, `alpha` or `ncp`.
#' @return a layer object to be added to a ggplot with `+`.
#' @export
#' @examples
#' \dontrun{
#' ggnetwork(net) + geom_hybrid_edge(colour = "red", curvature = 0.3)
#' }
geom_hybrid_edge <- function(mapping = NULL, data = NULL, curvature = 0.2, ...) {
    default_mapping <- ggplot2::aes(x = !!rlang::sym("from_x"),
                                    y = !!rlang::sym("from_y"),
                                    xend = !!rlang::sym("to_x"),
                                    yend = !!rlang::sym("to_y"))
    if (is.null(mapping)) {
        mapping <- default_mapping
    } else {
        mapping <- modifyList(default_mapping, mapping)
    }

    params <- list(inherit.aes = FALSE, curvature = curvature, ...)
    structure(list(data = data, mapping = mapping, params = params),
              class = "hybrid_edge")
}

#' @method ggplot_add hybrid_edge
#' @export
ggplot_add.hybrid_edge <- function(object, plot, object_name, ...) {
    edges <- object$data
    if (is.null(edges)) {
        edges <- attr(plot$data, "network_edges")
        if (is.null(edges)) edges <- attr(plot, "network_edges")
        if (is.null(edges))
            stop("`geom_hybrid_edge()` could not find an edge table: use it ",
                 "on a `ggnetwork()` plot or supply `data = `.", call. = FALSE)
    }

    if ("edge_type" %in% names(edges))
        edges <- edges[edges$edge_type == "hybrid_minor", , drop = FALSE]

    params <- c(list(data = edges, mapping = object$mapping), object$params)
    layer <- do.call(ggplot2::geom_curve, params)
    ggplot_add(layer, plot, object_name, ...)
}
