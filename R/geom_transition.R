#' Draw discrete state transitions along branches
#'
#' Draws an arrow along each branch whose state differs between the parent
#' node and the child node. Internal nodes must carry the state as well as the
#' tips, for example from ancestral state reconstruction or from the node
#' attributes of a Nextstrain JSON tree.
#'
#' The layer supports the rectangular, circular, fan and inward circular
#' layouts.
#'
#' @param trait name of the column in the tree data with the discrete state.
#' @param mapping optional ggplot2 aesthetic mapping. The data has columns
#'   `.from` and `.to` which can be mapped, e.g. `aes(color = .from)`.
#'   When `prob` is supplied, `.support` is also available. Coordinates
#'   `x`, `xend`, `y`, `yend` are always supplied.
#' @param ... additional arguments passed to [ggplot2::geom_segment()] or
#'   [ggplot2::geom_curve()].
#' @param geom one of `"segment"` (default) or `"curve"`.
#' @param curvature curvature of the curve when `geom = "curve"`.
#' @param arrow arrow specification, see [grid::arrow()]. Use `NULL` for no
#'   arrow head.
#' @param prob optional name of a column in the tree data with the support or
#'   probability of the state at each node. Only transitions with
#'   `prob >= min_prob` are drawn.
#' @param min_prob minimum support when `prob` is supplied.
#' @param label logical; annotate the new state at the end of each transition.
#' @param label_args optional list of additional arguments passed to
#'   [ggplot2::geom_text()].
#' @return a layer that can be added to a `ggtree` plot.
#' @export
#' @examples
#' set.seed(1)
#' tree <- ape::rtree(6)
#' p <- ggtree(tree)
#' p$data$state <- rep(c("A", "B"), length.out = nrow(p$data))
#' p + geom_transition("state")
#' p + geom_transition("state", geom = "curve", label = TRUE)
geom_transition <- function(trait, mapping = NULL, ...,
                            geom = c("segment", "curve"), curvature = 0.2,
                            arrow = grid::arrow(length = grid::unit(0.15, "cm"),
                                                type = "closed"),
                            prob = NULL, min_prob = 0,
                            label = FALSE, label_args = list()) {
    geom <- match.arg(geom)
    structure(list(trait = trait, mapping = mapping,
                   params = list(...), geom = geom, curvature = curvature,
                   arrow = arrow, prob = prob, min_prob = min_prob,
                   label = label, label_args = label_args),
              class = "transition_layer")
}

#' @method ggplot_add transition_layer
#' @export
#' @importFrom ggplot2 ggplot_add
#' @importFrom rlang .data
ggplot_add.transition_layer <- function(object, plot, object_name, ...) {
    layout <- tryCatch(get_layout(plot), error = function(e) NULL)
    layouts <- c("rectangular", "circular", "fan", "inward_circular")
    if (!is.null(layout) && !layout %in% layouts) {
        stop("geom_transition() supports rectangular, circular, fan and inward_circular layouts",
             call. = FALSE)
    }
    d <- plot$data
    if (is.null(d) || !is.data.frame(d)) {
        stop("`plot` should be a ggtree plot object", call. = FALSE)
    }
    trait <- object$trait
    if (!trait %in% names(d)) {
        stop("column `", trait, "` was not found in the tree data", call. = FALSE)
    }
    state <- d[[trait]]
    if (".id" %in% names(d) && length(unique(d$.id)) > 1L) {
        parent_index <- seq_len(nrow(d))
        for (id in unique(d$.id)) {
            idx <- which(d$.id == id)
            parent_index[idx] <- idx[match(d$parent[idx], d$node[idx])]
        }
    } else {
        parent_index <- match(d$parent, d$node)
    }
    parent_state <- state[parent_index]
    root <- is.na(parent_index) | d$parent == d$node
    changed <- !root &
               !is.na(state) & !is.na(parent_state) &
               as.character(state) != as.character(parent_state)
    changed_idx <- which(changed)
    support <- NULL
    if (!is.null(object$prob)) {
        if (!object$prob %in% names(d)) {
            stop("column `", object$prob, "` was not found in the tree data",
                 call. = FALSE)
        }
        support_all <- d[[object$prob]][changed_idx]
        keep <- !is.na(support_all) & support_all >= object$min_prob
        changed_idx <- changed_idx[keep]
        support <- support_all[keep]
    }
    if (!length(changed_idx)) {
        return(plot)
    }
    seg <- data.frame(
        x = d$x[parent_index[changed_idx]],
        xend = d$x[changed_idx],
        y = d$y[changed_idx],
        yend = d$y[changed_idx],
        .from = parent_state[changed_idx],
        .to = state[changed_idx],
        stringsAsFactors = FALSE
    )
    if (!is.null(support)) {
        seg$.support <- support
    }
    if (".id" %in% names(d)) {
        seg$.id <- d$.id[changed_idx]
    }
    if (".panel" %in% names(d)) {
        seg$.panel <- factor("Tree", levels = levels(d$.panel))
    }
    mapping <- ggplot2::aes(x = .data$x, xend = .data$xend,
                            y = .data$y, yend = .data$yend)
    if (is.null(object$mapping)) {
        mapping <- ggplot2::aes(x = .data$x, xend = .data$xend,
                                y = .data$y, yend = .data$yend,
                                color = .data$.to)
    } else {
        mapping <- utils::modifyList(mapping, object$mapping)
    }
    geom_fun <- if (object$geom == "curve") {
        ggplot2::geom_curve
    } else {
        ggplot2::geom_segment
    }
    params <- c(list(data = seg, mapping = mapping, arrow = object$arrow),
                object$params)
    if (object$geom == "curve") {
        params$curvature <- object$curvature
    }
    layer <- do.call(geom_fun, params)
    res <- ggplot2::ggplot_add(layer, plot, object_name, ...)
    if (isTRUE(object$label)) {
        lab_map <- ggplot2::aes(x = .data$xend, y = .data$yend,
                                label = .data$.to)
        lab_params <- list(size = 3, vjust = -0.5, hjust = 0,
                           inherit.aes = FALSE)
        if (length(object$label_args)) {
            lab_params <- utils::modifyList(lab_params, object$label_args)
        }
        lab_layer <- do.call(ggplot2::geom_text,
                             c(list(data = seg, mapping = lab_map), lab_params))
        res <- ggplot2::ggplot_add(lab_layer, res, object_name, ...)
    }
    res
}
