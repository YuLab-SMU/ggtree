##' @title Spiral coordinate
##'
##' @description
##' `coord_spiral()` is a polar coordinate that keeps winding after one turn,
##' so that a tree is drawn on an Archimedean spiral instead of a circle:
##'
##' \deqn{\theta = 2\pi \cdot turns \cdot t}{theta = 2*pi*turns*t}
##' \deqn{r = depth + pitch \cdot \theta / 2\pi}{r = depth + pitch*theta/(2*pi)}
##'
##' where `t` is the position of a tip in the tip order (ggtree's `y`) rescaled
##' to `[0, 1]` and `depth` is the distance from the root (ggtree's `x`).
##' `pitch` is the radial distance gained per revolution, in units of the tree
##' height, so it has to be of the same order as 1 for the whorls not to overlap.
##'
##' The coordinate maps straight-edge geoms correctly: `coord_spiral()` reports
##' its own `distance()`, which ggplot2's `coord_munch()` uses to subdivide
##' segments, rectangles and polygons into short pieces, so branches, highlight
##' rectangles and clade bars all follow the spiral without touching the layer
##' data. Geoms that compute their own geometry in `draw_panel()` (such as
##' `geom_hilight_encircle2()`) are only transformed vertex by vertex.
##'
##' `coord_spiral()` is normally not called directly: use `spiralize()`,
##' `layout_spiral()` or `ggtree(tr, layout = "spiral")`, which read the range of
##' the coordinates from the plot and pass it on.
##'
##' @param turns number of revolutions, a positive number
##' @param pitch radial distance gained per revolution, in units of the tree
##' height (`max(x) - min(x)`); 1 puts one tree height between two whorls
##' @param ymin,yr range of the tip order (`y`) used to compute the angle
##' @param rmin,rmax range of the depth (`x`) used to normalise the radius
##' @param start starting angle in radians, as in [ggplot2::coord_polar()]
##' @param direction 1 or -1, winding direction
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return a `CoordSpiral` object to be added to a plot
##' @seealso [spiralize()], [layout_spiral()]
##' @export
##' @examples
##' library(ape)
##' tr <- rtree(30)
##' p <- ggtree(tr) + geom_tiplab()
##' p + coord_spiral(turns = 3, pitch = 1.2,
##'                  ymin = min(p$data$y), yr = diff(range(p$data$y)),
##'                  rmin = min(p$data$x), rmax = max(p$data$x))
coord_spiral <- function(turns = 3, pitch = 1, ymin = 0, yr = 1,
                         rmin = 0, rmax = 1, start = -pi/2, direction = 1,
                         clip = "off") {
    if (!is.numeric(turns) || length(turns) != 1 || turns <= 0)
        stop("`turns` must be a single positive number")
    if (!is.numeric(pitch) || length(pitch) != 1 || pitch < 0)
        stop("`pitch` must be a single non-negative number")
    if (!is.numeric(yr) || length(yr) != 1 || yr <= 0)
        stop("`yr` must be a single positive number")
    ggproto(NULL, CoordSpiral, theta = "y", r = "x", clip = clip,
            turns = turns, pitch = pitch, direction = sign(direction),
            ymin = ymin, yr = yr, rmin = rmin, rmax = rmax, start = start)
}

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

##' @importFrom ggplot2 ggproto
CoordSpiral <- ggproto("CoordSpiral", ggplot2::CoordPolar,
    turns = 3,
    pitch = 1,
    direction = 1,
    start = -pi/2,
    ymin = 0,
    yr = 1,
    rmin = 0,
    rmax = 1,

    ## the drawing happens in the unit square that transform() writes into,
    ## so the panel ranges are fixed; the scales only drive guides and labels
    setup_panel_params = function(self, scale_x, scale_y, params = list()) {
        parent <- ggplot2::ggproto_parent(ggplot2::CoordPolar, self)
        out <- parent$setup_panel_params(scale_x, scale_y, params)
        out$x.range <- c(0, 1)
        out$y.range <- c(0, 1)
        out
    },

    transform = function(self, data, panel_params) {
        if (inherits(data$x, "AsIs") && inherits(data$y, "AsIs")) return(data)

        data$r     <- data$x
        data$theta <- data$y
        t  <- (data$theta - self$ymin) / self$yr
        th <- 2 * pi * self$turns * t * self$direction
        R  <- (data$r - self$rmin) / (self$rmax - self$rmin)
        re <- (R + self$pitch * abs(self$turns * t)) / (1 + self$pitch * self$turns)
        re <- pmax(re, 0)

        ## keep `r` (0..0.4, like CoordPolar's donut) and `theta` (radians);
        ## geom_taxalink() and other geoms read them back from here
        data$r     <- 0.4 * re
        data$theta <- th + self$start
        data$x <- data$r * sin(data$theta) + 0.5
        data$y <- data$r * cos(data$theta) + 0.5
        data
    },

    ## arc length in panel space.  coord_munch() subdivides a segment into
    ## `distance()/0.01` pieces, so this is what makes straight-edge geoms
    ## follow the curve.  Each segment is sampled: the straight chord between
    ## two far apart points underestimates a spiral arc badly.
    distance = function(self, x, y, details, ...) {
        n <- length(x)
        if (n < 2) return(numeric(0))
        k  <- 16L
        tt <- seq(0, 1, length.out = k + 1L)
        xs <- outer(x[-n], 1 - tt) + outer(x[-n + 1L], tt)
        ys <- outer(y[-n], 1 - tt) + outer(y[-n + 1L], tt)
        tr <- self$transform(data.frame(x = as.vector(xs), y = as.vector(ys)),
                             details)
        px <- matrix(tr$x, nrow = n - 1L, ncol = k + 1L, byrow = TRUE)
        py <- matrix(tr$y, nrow = n - 1L, ncol = k + 1L, byrow = TRUE)
        rowSums(sqrt((px[, -1L, drop = FALSE] - px[, -k - 1L, drop = FALSE])^2 +
                     (py[, -1L, drop = FALSE] - py[, -k - 1L, drop = FALSE])^2))
    }
)

## ggtree stores the polar angle of a node in the `angle` column, which
## `geom_cladelab()`/`geom_strip()` (and other text layers) still read.  Those
## consumers evaluate `subset = angle < 90 | angle > 270` on the layer data
## *before* the coordinate is applied, so the spiral angle has to be written
## into the data, not into transform(): only then do the drawn rotation and
## the flip decision agree.  `geom_tiplab()` no longer depends on this column.
reangle_plot <- function(p, ymin, yr, turns, start = -pi/2, direction = 1) {
    fix <- function(d) {
        if (!is.data.frame(d) || !"y" %in% names(d))
            return(d)
        if (!"angle" %in% names(d))
            d$angle <- 360 * (d$y - ymin + 1) / (yr + 1)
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
##' [coord_spiral()], so any ggtree plot (rectangular, circular, fan) is drawn
##' on an Archimedean spiral. It is a plot-level transform in the spirit of
##' [open_tree()] and [rotate_tree()]: layers stay untouched, and the spiral
##' mapping (including the subdivision of straight edges) happens when the plot
##' is drawn.
##'
##' The `angle` column of the tree data (and of layers that carry their own
##' data) is rewritten so that text layers which read that column (such as
##' `geom_cladelab()` and `geom_strip()`) are rotated along the spiral;
##' coordinates and every other column are left as they are. `geom_tiplab()`
##' derives its angle from the geometry when the plot is drawn, so it does not
##' depend on this column.
##'
##' @param p a tree view, e.g. the output of [ggtree()]
##' @param turns number of revolutions, defaults to 3
##' @param pitch radial distance gained per revolution, in units of the tree
##' height; defaults to 1.15
##' @param direction 1 or -1, winding direction
##' @param start starting angle in radians
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return the tree view drawn on a spiral
##' @export
##' @seealso [coord_spiral()], [layout_spiral()]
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
    p <- p + coord_spiral(turns = turns, pitch = pitch, ymin = ymin, yr = yr,
                          rmin = rmin, rmax = rmax, start = start,
                          direction = direction, clip = clip)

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
##' [layout_fan()].
##'
##' @param turns number of revolutions, defaults to 3
##' @param pitch radial distance gained per revolution, in units of the tree
##' height; defaults to 1.15
##' @param start starting angle in radians
##' @param direction 1 or -1, winding direction
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return a `layout_spiral` object to be added to a tree view
##' @export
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
