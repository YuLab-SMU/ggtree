##' @title Semicircular crown coordinate
##'
##' @description
##' `coord_crown()` maps a rectangular tree onto an arch-shaped layout with two
##' vertical flanks and a semicircular crown.  The tip order (`y`) is stretched
##' over the perimeter of the arch, from the left flank through the crown to the
##' right flank, while the tree depth (`x`) becomes the distance from the
##' central spine: branches are horizontal on the flanks and radial in the
##' crown.
##'
##' Let `H` be the height of the arch in the unit panel (0.7, leaving room for
##' labels and external layers), `R = crown.ratio * H` the crown radius,
##' `h = H - R` the flank height, and `L = 2h + pi * R` the perimeter length.
##' A point with scaled tip order `s` in `[0, L]` is on the left flank when
##' `s < h`, in the crown when `h <= s <= h + pi * R`, and on the right flank
##' otherwise.  Labels on the flanks are horizontal while labels in the crown
##' are radial.
##'
##' `coord_crown()` reports a `distance()` so that ggplot2 subdivides
##' straight-edge geoms into short pieces; branches, highlight rectangles and
##' clade bars therefore follow the flanks and the crown without changing the
##' layer data.
##'
##' `coord_crown()` is normally not called directly: use `crownize()`,
##' `layout_crown()` or `ggtree(tr, layout = "crown")`, which read the ranges
##' of the coordinates from the plot and pass them on.
##'
##' @param crown.ratio fraction of the layout height taken by the crown radius
##'   (default 0.3)
##' @param ymin,yr range of the tip order (`y`) used to compute `s`
##' @param rmin,rmax range of the depth (`x`) used to normalise the radius
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return a `CoordCrown` object to be added to a plot
##' @seealso [crownize()], [layout_crown()]
##' @export
##' @examples
##' library(ape)
##' tr <- rtree(20)
##' p <- ggtree(tr) + geom_tiplab()
##' p + coord_crown(crown.ratio = 0.3,
##'                 ymin = min(p$data$y), yr = diff(range(p$data$y)),
##'                 rmin = min(p$data$x), rmax = max(p$data$x))
coord_crown <- function(crown.ratio = 0.3, ymin = 0, yr = 1,
                        rmin = 0, rmax = 1, clip = "off") {
    if (!is.numeric(crown.ratio) || length(crown.ratio) != 1 ||
        is.na(crown.ratio) || crown.ratio <= 0 || crown.ratio >= 1)
        stop("`crown.ratio` must be a single number between 0 and 1")
    if (!is.numeric(yr) || length(yr) != 1 || yr <= 0)
        stop("`yr` must be a single positive number")
    if (!is.numeric(ymin) || !is.numeric(rmin) || !is.numeric(rmax))
        stop("`ymin`, `rmin` and `rmax` must be numbers")
    ggplot2::ggproto(NULL, CoordCrown,
        crown.ratio = crown.ratio, ymin = ymin, yr = yr,
        rmin = rmin, rmax = rmax, clip = clip)
}

##' @importFrom ggplot2 ggproto
CoordCrown <- ggplot2::ggproto("CoordCrown", ggplot2::CoordFixed,
    crown.ratio = 0.3,
    height = 0.7,
    ratio = 1,
    clip = "off",
    ymin = 0,
    yr = 1,
    rmin = 0,
    rmax = 1,

    ## the drawing happens in the unit square that transform() writes into
    is_linear = function(self) FALSE,

    setup_panel_params = function(self, scale_x, scale_y, params = list()) {
        parent <- ggplot2::ggproto_parent(ggplot2::CoordFixed, self)
        out <- parent$setup_panel_params(scale_x, scale_y, params)
        out$x.range <- c(0, 1)
        out$y.range <- c(0, 1)
        out
    },

    transform = function(self, data, panel_params) {
        if (inherits(data$x, "AsIs") && inherits(data$y, "AsIs")) return(data)

        H <- self$height
        R <- self$crown.ratio * H
        h <- H - R
        L <- 2 * h + pi * R

        dr <- self$rmax - self$rmin
        if (!is.finite(dr) || dr <= 0) dr <- 1
        r <- (data$x - self$rmin) / dr
        r <- ifelse(r < 0, 0, r) * R
        s <- (data$y - self$ymin) / self$yr * L

        n <- length(s)
        X <- rep(NA_real_, n)
        Y <- rep(NA_real_, n)
        ## keep non-finite inputs (guide keys use +/-Inf) out of the NA branch;
        ## otherwise all axis-guide positions collapse to NA
        ok <- !is.na(r) & !is.na(s)

        left <- ok & s < h
        X[left] <- -r[left]
        Y[left] <- s[left]

        crown <- ok & s >= h & s <= h + pi * R
        t <- (s[crown] - h) / R
        X[crown] <- -r[crown] * cos(t)
        Y[crown] <- h + r[crown] * sin(t)

        right <- ok & s > h + pi * R
        X[right] <- r[right]
        Y[right] <- L - s[right]

        data$x <- X + 0.5
        data$y <- Y + (1 - H) / 2
        data
    },

    ## arc length in panel space.  coord_munch() subdivides a segment into
    ## distance()/0.01 pieces, so this is what makes straight edges follow the
    ## flanks and the crown.
    distance = function(self, x, y, details, ...) {
        n <- length(x)
        if (n < 2) return(numeric(0))
        k <- 32L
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

##' @title Put a tree view in a semicircular crown layout
##'
##' @description
##' `crownize()` reads the coordinate ranges from a tree view and adds
##' [coord_crown()], so any ggtree plot (rectangular, circular, fan) is drawn
##' on an arch with two horizontal flanks and a radial semicircular crown.  It
##' is a plot-level transform in the spirit of [spiralize()]: layers stay
##' untouched, and the layout mapping (including the subdivision of straight
##' edges) happens when the plot is drawn.
##'
##' @param p a tree view, e.g. the output of [ggtree()]
##' @param crown.ratio fraction of the layout height taken by the crown radius
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return the tree view drawn with the crown layout
##' @export
##' @seealso [coord_crown()], [layout_crown()]
##' @examples
##' library(ape)
##' tr <- rtree(20)
##' p <- ggtree(tr) + geom_tiplab()
##' p |> crownize(crown.ratio = 0.3)
crownize <- function(p, crown.ratio = 0.3, clip = "off") {
    d <- p$data
    if (is.null(d) || !all(c("x", "y") %in% names(d)))
        stop("`p` must be a tree view with `x` and `y` columns")
    if (inherits(p$coordinates, "CoordCrown"))
        stop("the tree view is already in a crown layout")

    ymin <- min(d$y, na.rm = TRUE)
    yr   <- diff(range(d$y, na.rm = TRUE))
    rmin <- min(d$x, na.rm = TRUE)
    rmax <- max(d$x, na.rm = TRUE)
    if (!is.finite(yr) || yr <= 0)
        stop("the tree needs at least two distinct tip positions")

    p <- p + coord_crown(crown.ratio = crown.ratio, ymin = ymin, yr = yr,
                         rmin = rmin, rmax = rmax, clip = clip)

    if (!is.null(p$plot_env)) {
        p$plot_env <- build_new_plot_env(p$plot_env)
        assign("layout", "crown", envir = p$plot_env)
    }
    p
}

##' @title layout_crown
##'
##' @description
##' `layout_crown()` is the layer form of [crownize()], so a tree view can be
##' turned into a semicircular crown layout in the same way as with
##' [layout_circular()] or [layout_fan()].
##'
##' @param crown.ratio fraction of the layout height taken by the crown radius
##' @param clip should drawing be clipped to the panel, defaults to `"off"`
##' @return a `layout_crown` object to be added to a tree view
##' @export
##' @examples
##' library(ape)
##' tr <- rtree(20)
##' p <- ggtree(tr) + geom_tiplab()
##' p + layout_crown()
layout_crown <- function(crown.ratio = 0.3, clip = "off") {
    structure(list(crown.ratio = crown.ratio, clip = clip),
              class = "layout_crown")
}

##' @method ggplot_add layout_crown
##' @export
ggplot_add.layout_crown <- function(object, plot, object_name, ...) {
    crownize(plot, crown.ratio = object$crown.ratio, clip = object$clip)
}
