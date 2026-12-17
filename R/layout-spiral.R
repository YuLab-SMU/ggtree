## move a label angle from the circular theta to the spiral theta.
## ggtree/treelayout store theta as  360 * (y - ymin + 1) / (yr + 1);
## keeping the difference preserves offsets such as the +90 of tangent text.
reangle <- function(angle, y, ymin, yr, turns, start = -pi/2, direction = 1) {
    th_old <- 360 * (y - ymin + 1) / (yr + 1)
    ## screen angle of the outward radius at the tip: the point sits at
    ## polar angle th = 2*pi*turns*t*direction + start, so its radius
    ## points to atan2(cos(th), sin(th)) = 90 - th in degrees
    th_new <- (90 - (360 * turns * (y - ymin) / yr * direction +
                     start * 180 / pi)) %% 360
    (angle - th_old + th_new) %% 360
}

## ggtree stores the polar angle of a node in the `angle` column.  Built-in
## label layers (geom_tiplab(), geom_cladelab(), geom_strip()) now derive their
## angle from the geometry at draw time, so they follow the spiral without
## help.  The column is still rewritten here when it is present so that user
## layers that map `angle` explicitly (e.g. `aes(angle = angle)`) keep
## matching the drawing.
reangle_plot <- function(p, ymin, yr, turns, start = -pi/2, direction = 1) {
    fix <- function(d) {
        if (!is.data.frame(d) || !"y" %in% names(d))
            return(d)
        if (!"angle" %in% names(d))
            return(d)
        d$angle <- reangle(d$angle, d$y, ymin, yr, turns,
                           start = start, direction = direction)
        d
    }
    p$data <- fix(p$data)
    p$layers <- lapply(p$layers, function(layer) {
        d <- layer$data
        if (is.data.frame(d) && "y" %in% names(d)) {
            d <- fix(d)
            ## layers are environments: write into a child, not into the
            ## caller's layer.  The parent must be a separate binding: ggproto()
            ## resolves `_inherit` lazily in this frame, so overwriting `layer`
            ## would make the child inherit from itself.
            parent <- layer
            layer <- ggplot2::ggproto(NULL, parent)
            layer$data <- d
        }
        layer
    })
    p
}

##' @title Put a tree view on a multi-revolution spiral
##'
##' @description
##' `spiralize()` reads the coordinate ranges from a tree view and adds
##' [ggfun::coord_spiral()] with `theta = "y"`, so any ggtree plot
##' (rectangular, circular, fan) is drawn on an Archimedean spiral.  It is a
##' plot-level transform in the spirit of [open_tree()] and [rotate_tree()]:
##' layers stay untouched, and the spiral mapping (including the subdivision
##' of straight edges) happens when the plot is drawn.
##'
##' The tree's own ranges are pinned in the coordinate (`theta.range` from the
##' tip order and `r.range` from the depth), so the layout of a tree does not
##' depend on the scale expansion of the plot.
##'
##' The `angle` column of the tree data (and of layers that carry their own
##' data) is rewritten so that user layers which map that column explicitly
##' follow the spiral; coordinates and every other column are left as they
##' are.  `geom_tiplab()`, `geom_cladelab()` and `geom_strip()` derive their
##' angle from the geometry when the plot is drawn, so they do not depend on
##' this column.
##'
##' @param p a tree view, e.g. the output of [ggtree()]
##' @param turns number of revolutions, defaults to 3
##' @param pitch radial distance gained per revolution, in units of the tree
##'   height; defaults to 1.15
##' @param direction 1 or -1, winding direction
##' @param start starting angle in radians
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return the tree view drawn on a spiral
##' @export
##' @seealso [ggfun::coord_spiral()], [layout_spiral()]
##' @examples
##' library(ape)
##' tr <- rtree(30)
##' p <- ggtree(tr, layout = "circular") + geom_tiplab()
##' p |> spiralize(turns = 3)
spiralize <- function(p, turns = 3, pitch = 1.15, direction = 1,
                      start = -pi/2, clip = "off") {
    d <- p$data
    if (is.null(d) || !all(c("x", "y") %in% names(d)))
        stop("`p` must be a tree view with `x` and `y` columns")
    ymin <- min(d$y, na.rm = TRUE)
    yr   <- diff(range(d$y, na.rm = TRUE))
    rmin <- min(d$x, na.rm = TRUE)
    rmax <- max(d$x, na.rm = TRUE)

    if (inherits(p$coordinates, "CoordSpiral"))
        stop("the tree view is already on a spiral")
    if (!is.numeric(turns) || length(turns) != 1 || turns <= 0)
        stop("`turns` must be a single positive number")
    if (!is.numeric(pitch) || length(pitch) != 1 || pitch < 0)
        stop("`pitch` must be a single non-negative number")

    p <- reangle_plot(p, ymin, yr, turns, start = start, direction = direction)
    p <- p + ggfun::coord_spiral(theta = "y", turns = turns, pitch = pitch,
                                 start = start, direction = direction,
                                 clip = clip,
                                 theta.range = c(ymin, ymin + yr),
                                 r.range = c(rmin, rmax))

    if (!is.null(p$plot_env)) {
        p$plot_env <- build_new_plot_env(p$plot_env)
        assign("layout", "spiral", envir = p$plot_env)
    }
    p
}

##' @title layout_spiral
##'
##' @description
##' `layout_spiral()` is the layer form of [spiralize()], so a tree view can be
##' turned into a spiral in the same way as with [layout_circular()] or
##' [layout_fan()].  The winding itself is done by
##' [ggfun::coord_spiral()] with `theta = "y"`.
##'
##' @param turns number of revolutions, defaults to 3
##' @param pitch radial distance gained per revolution, in units of the tree
##'   height; defaults to 1.15
##' @param start starting angle in radians
##' @param direction 1 or -1, winding direction
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return a `layout_spiral` object to be added to a tree view
##' @export
##' @seealso [ggfun::coord_spiral()], [spiralize()]
##' @examples
##' library(ape)
##' tr <- rtree(30)
##' p <- ggtree(tr) + geom_tiplab()
##' p + layout_spiral(turns = 3)
layout_spiral <- function(turns = 3, pitch = 1.15, start = -pi/2,
                          direction = 1, clip = "off") {
    structure(list(turns = turns, pitch = pitch, start = start,
                   direction = direction, clip = clip),
              class = "layout_spiral")
}

##' @method ggplot_add layout_spiral
##' @export
ggplot_add.layout_spiral <- function(object, plot, object_name, ...) {
    spiralize(plot, turns = object$turns, pitch = object$pitch,
              start = object$start, direction = object$direction,
              clip = object$clip)
}
