## ---------------------------------------------------------------------------
## Label orientation for tip labels
##
## The angle of a tip label is the screen direction of the branch segment that
## ends at the node.  It is derived at draw time from the coordinates and the
## coordinate system, so one geom serves every layout:
##
##   * "elbow" layouts (rectangular family and the spiral) draw the branch
##     reaching a node from (x_parent, y_node) to (x, y),
##   * the slanted / unrooted family draws one segment from the parent's
##     (x_parent, y_parent) to (x, y).
##
## When no parent coordinates are available (custom label data, the root, or a
## zero-length branch) the direction of increasing x is used instead, which is
## the derivative of the coordinate transform along x.
## ---------------------------------------------------------------------------

## does the tree layer of this plot draw the tip branch as an elbow?
## The layout name is not reliable (e.g. "radial" records itself as
## "circular"), so look at the stat the tree layers use instead.
layout_elbow <- function(plot) {
    if (inherits(plot, "ggtree") || inherits(plot, "ggplot")) {
        stats <- lapply(plot$layers, `[[`, "stat")
        if (any(vapply(stats, function(s) {
                inherits(s, "StatTreeHorizontal") || inherits(s, "StatTreeVertical")
            }, logical(1))))
            return(TRUE)
        if (any(vapply(stats, function(s) inherits(s, "StatTree"), logical(1))))
            return(FALSE)
        layout <- tryCatch(get_layout(plot), error = function(e) NULL)
        return(!is.character(layout) ||
               layout %in% c("rectangular", "dendrogram", "fan", "circular",
                             "inward_circular", "tidy", "spiral"))
    }
    if (!is.character(plot) || length(plot) != 1L) return(TRUE)
    plot %in% c("rectangular", "dendrogram", "fan", "circular",
                "inward_circular", "tidy", "spiral")
}

## screen direction (degrees, [0, 360)) of the vector from (x0, y0) to (x1, y1)
panel_direction <- function(coord, panel_params, x0, y0, x1, y1) {
    p0 <- coord$transform(data.frame(x = x0, y = y0), panel_params)
    p1 <- coord$transform(data.frame(x = x1, y = y1), panel_params)
    (atan2(p1$y - p0$y, p1$x - p0$x) * 180 / pi) %% 360
}

## reference point of the last branch segment for every row
tiplab_add_from <- function(data, elbow) {
    x0 <- y0 <- rep(NA_real_, nrow(data))
    if (all(c("node", "parent") %in% names(data))) {
        i <- match(data$parent, data$node)
        x0 <- data$x[i]
        y0 <- if (elbow) data$y else data$y[i]
    }
    data$x_from <- x0
    data$y_from <- y0
    data
}

## rotate the labels onto the branch direction and flip the ones that would
## read backwards (turn them 180 degrees and mirror hjust)
tiplab_set_angle <- function(data, panel_params, coord) {
    n <- nrow(data)
    x0 <- data$x_from
    y0 <- data$y_from
    if (is.null(x0) || is.null(y0)) {
        ok <- rep(FALSE, n)
        x0 <- y0 <- rep(NA_real_, n)
    } else {
        ok <- !is.na(x0) & !is.na(y0) & !is.na(data$x) & !is.na(data$y) &
              (x0 != data$x | y0 != data$y)
    }
    ang <- rep(NA_real_, n)
    if (any(ok)) {
        ang[ok] <- panel_direction(coord, panel_params,
                                   x0[ok], y0[ok], data$x[ok], data$y[ok])
    }
    if (any(!ok)) {
        r <- range(data$x, na.rm = TRUE)
        eps <- if (diff(r) > 0) diff(r) / 1e6 else 1e-6
        ang[!ok] <- panel_direction(coord, panel_params,
                                    data$x[!ok], data$y[!ok],
                                    data$x[!ok] + eps, data$y[!ok])
    }
    flip <- ang >= 90 & ang <= 270
    hjust <- data$hjust
    if (is.null(hjust)) hjust <- 0
    data$angle <- ifelse(flip, ang + 180, ang)
    data$hjust <- ifelse(flip, 1 - hjust, hjust)
    data
}

## wrap a text-like geom so that it orients its labels along the branch
tiplab_geom <- function(parent, elbow = TRUE, auto_angle = TRUE) {
    parent_geom <- parent
    default_aes <- parent_geom$default_aes
    default_aes[["parent"]] <- NA_real_   # known aesthetic: no "ignoring" warning
    ggplot2::ggproto(NULL, parent_geom,
        tiplab_elbow = elbow,
        tiplab_auto_angle = auto_angle,
        default_aes = default_aes,
        setup_data = function(self, data, params) {
            data <- tiplab_add_from(data, isTRUE(self$tiplab_elbow))
            parent_geom$setup_data(data, params)
        },
        draw_panel = function(self, data, panel_params, coord, ...) {
            if (isTRUE(self$tiplab_auto_angle)) {
                data <- tiplab_set_angle(data, panel_params, coord)
            }
            parent_geom$draw_panel(data, panel_params, coord, ...)
        }
    )
}

## whether the data the layer will be built from carries `node` and `parent`
tiplab_has_parent <- function(object, plot) {
    d <- object$data
    if (is.null(d)) d <- plot$data
    is.data.frame(d) && all(c("node", "parent") %in% names(d))
}
