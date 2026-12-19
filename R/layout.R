##' rotate circular tree in a certain angle
##'
##' 
##' @title rotate_tree
##' @param treeview tree view in circular layout
##' @param angle the angle of rotation
##' @return updated tree view
##' @export
##' @examples
##' tree <- rtree(15)
##' p <- ggtree(tree) + geom_tiplab()
##' p2 <- open_tree(p, 180)
##' rotate_tree(p2, 180)
##' @author Guangchuang Yu
rotate_tree <- function(treeview, angle) {
    treeview <- treeview + coord_polar(theta='y', start=(angle-90)/180*pi, -1)
    if ("angle" %in% names(treeview$data)) {
        treeview$data$angle <- treeview$data$angle + angle
    }
    for (i in seq_along(treeview$layers)) {
        layer <- treeview$layers[[i]]
        data <- layer$data
        if (is.data.frame(data) &&
            all(c(".ggtree_horizontal", ".ggtree_auto_angle", "angle") %in% names(data))) {
            auto <- !is.na(data$.ggtree_auto_angle)
            data$.ggtree_auto_angle[auto] <- (data$.ggtree_auto_angle[auto] + angle) %% 360
            data$angle[auto] <- mapply(adjust_cladelabel_angle,
                                       data$.ggtree_auto_angle[auto],
                                       data$.ggtree_horizontal[auto])
            treeview$layers[[i]] <- local({
                old_layer <- layer
                ggplot2::ggproto(NULL, old_layer, data = data)
            })
        }
    }
    treeview$plot_env <- build_new_plot_env(treeview$plot_env)
    assign("layout", "circular", envir = treeview$plot_env)
    return(treeview)
}

##' Smooth minimum of `u` and `cap`: a normalized p-norm (power mean) that
##' maps `u = 1` exactly to `cap`. Higher `p` bends closer to `min(u, cap)`.
##' Expects `u` in `(0, 1]` and `cap` in `(0, 1)`.
##' @noRd
pnorm_smooth_min <- function(u, cap, p) {
    cap_excess <- expm1(-p * log(cap))
    u / (1 + cap_excess * u^p)^(1 / p)
}

##' Widest y gap between adjacent displayed terminals, taken per tree.
##'
##' A displayed terminal is a row with a y coordinate and no child that has
##' one, so a collapsed clade counts as a single terminal.
##' @noRd
fan_seam_gap <- function(df) {
    shown <- !is.na(df$y)
    id <- if (".id" %in% names(df)) df$.id else rep(1L, nrow(df))
    node_key <- paste(id, df$node)
    parent_key <- paste(id, df$parent)[shown & df$parent != df$node]
    terminal <- shown & !node_key %in% parent_key
    gaps <- lapply(split(df$y[terminal], id[terminal]),
                   function(y) diff(sort(y)))
    max(unlist(gaps))
}

##' Polar y-axis limits for a fan with the given opening angle.
##'
##' `pnorm_smooth_min()` maps the requested span `360 - open.angle` so open
##' fans nearly match it, while the seam from the last to the first terminal
##' stays at least as wide as the widest gap between adjacent terminals, and
##' equals it at `open.angle = 0`. With `p = 24`, fans up to 270 degrees stay
##' close to the requested span.
##' @noRd
fan_y_limits <- function(df, open.angle, p = 24) {
    if (!is.numeric(open.angle) || length(open.angle) != 1L ||
        is.na(open.angle) || open.angle < 0 || open.angle >= 360) {
        stop("Fan opening angle must be a single number in [0, 360).", call. = FALSE)
    }
    yrange <- range(df$y, na.rm = TRUE)
    y_span <- diff(yrange)
    if (y_span <= 0) {
        return(c(yrange[1], yrange[1] + 1))
    }
    ## scaleClade() can widen some gaps. multiPhylo trees share one polar
    ## axis, so a smaller tree gets a wider seam.
    cap <- y_span / (y_span + fan_seam_gap(df))
    span_frac <- pnorm_smooth_min((360 - open.angle) / 360, cap, p)
    c(yrange[1], yrange[1] + y_span / span_frac)
}

##' Compute polar node angles (in degrees) from y-coordinates and y-axis limits.
##' @noRd
fan_node_angles <- function(y, y_limits) {
    360 * (y - y_limits[1]) / diff(y_limits)
}

##' transform a tree in either rectangular or circular layout into the fan layout
##' that opens with a specific angle
##'
##'
##' @title open_tree
##' @param treeview tree view in rectangular/circular layout
##' @param angle opening angle of the fan in degrees, a single number in
##' `[0, 360)`. The tips span about `360 - angle` degrees. The opening is
##' never narrower than the widest gap between adjacent displayed terminals
##' (for an ordinary n-tip tree, `360/n` degrees), so a smaller opening is
##' widened to that minimum and the first and last tips stay apart.
##' @return updated tree view
##' @importFrom ggplot2 scale_y_continuous
##' @export
##' @examples
##' tree <- rtree(15)
##' p <- ggtree(tree) + geom_tiplab()
##' open_tree(p, 180)
##' @author Guangchuang Yu
open_tree <- function(treeview, angle) {
    p <- treeview + layout_circular()
    y_limits <- fan_y_limits(p$data, angle)
    ## Keep highlight padding past the first and last tips instead of
    ## censoring it. Polar coordinates wrap it.
    p <- p + scale_y_continuous(limits = y_limits, expand = c(0, 0),
                                oob = scales::oob_keep)
    if ("angle" %in% names(p$data)) {
        p$data$angle <- fan_node_angles(p$data$y, y_limits)
    }
    p$plot_env <- build_new_plot_env(p$plot_env)
    assign("layout", "fan", envir = p$plot_env)
    assign("open.angle", angle, envir = p$plot_env)
    return(p)
}

##' transform circular/fan layout to rectangular layout
##'
##' 
##' @title layout_rectangular
##' @rdname tree-layout
##' @export
##' @examples
##' tree <- rtree(20)
##' p <- ggtree(tree, layout = "circular") + layout_rectangular()
layout_rectangular <- function() {
    layout_ggtree('rectangular')
}

##' transform rectangular layout to circular layout
##'
##' 
##' @title layout_circular
##' @rdname tree-layout
##' @export
##' @examples
##' tree <- rtree(20)
##' p <- ggtree(tree)
##' p + layout_circular()
layout_circular <- function() {
    layout_ggtree('circular')
}

##' transform rectangular/circular layout to inward circular layout
##'
##' 
##' @title layout_inward_circular
##' @param xlim setting x limits, which will affect the center space of the tree
##' @rdname tree-layout
##' @export
##' @examples
##' tree <- rtree(20)
##' p <- ggtree(tree)
##' p + layout_inward_circular(xlim=4) + geom_tiplab(hjust=1)
layout_inward_circular <- function(xlim = NULL) {
    if (!is.null(xlim) && length(xlim) == 1) {
        xlim <- c(xlim, 0)
    }
    layout_ggtree(layout = "inward_circular", xlim = xlim)
}

##' transform rectangular/circular layout to fan layout
##'
##' 
##' @title layout_fan
##' @rdname tree-layout
##' @param angle opening angle of the fan in degrees, a single number in
##' `[0, 360)`. See [open_tree()] for how the opening is bounded by the widest
##' gap between adjacent tips.
##' @export
##' @examples
##' tree <- rtree(20)
##' p <- ggtree(tree)
##' p + layout_fan(angle=90)
layout_fan <- function(angle = 180) {
    layout_ggtree('fan', angle = angle)
}

##' transform rectangular layout to dendrogram layout
##'
##'
##' @title layout_dendrogram
##' @rdname tree-layout
##' @export
##' @examples
##' tree <- rtree(20)
##' p <- ggtree(tree)
##' p + p + layout_dendrogram()
##' @author Guangchuang Yu
layout_dendrogram <- function() {
    layout_ggtree('dendrogram')
}

layout_ggtree <- function(layout = 'rectangular', angle = 180, xlim = NULL) {
    structure(list(layout = layout, angle = angle, xlim = xlim),
              class = 'layout_ggtree')
}

##' rotate a tree view in Cartesian coordinates
##'
##' `layout_rotate()` turns the tree and every annotation layer by `angle`
##' degrees counter-clockwise around the centre of the plot. Label angles are
##' turned by the same amount, so they keep pointing along the branches.
##' Unlike [rotate_tree()] it does not switch to polar coordinates, hence it
##' works for rectangular and unrooted (e.g. `daylight`, `equal_angle`)
##' layouts alike.
##'
##' @title layout_rotate
##' @param angle angle in degrees to rotate counter-clockwise
##' @return a `layout_ggtree` object to be added to a tree view
##' @export
##' @examples
##' tree <- ape::rtree(20)
##' p <- ggtree(tree, layout = "daylight") + geom_tiplab(aes(angle = angle))
##' p + layout_rotate(90)
layout_rotate <- function(angle = 90) {
    layout_ggtree("rotate", angle = angle)
}

##' flip the x and y axes of a tree view
##'
##' `layout_flip()` swaps the x and y coordinates of the tree and of every
##' annotation layer. It is the data-level counterpart of `coord_flip()` that
##' also turns the label angles, so the labels follow the flipped tree.
##'
##' @title layout_flip
##' @return a `layout_ggtree` object to be added to a tree view
##' @export
##' @examples
##' tree <- ape::rtree(20)
##' p <- ggtree(tree, layout = "daylight") + geom_tiplab(aes(angle = angle))
##' p + layout_flip()
layout_flip <- function() {
    layout_ggtree("flip")
}
