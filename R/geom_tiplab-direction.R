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
                             "inward_circular", "tidy", "spiral", "crown"))
    }
    if (!is.character(plot) || length(plot) != 1L) return(TRUE)
    plot %in% c("rectangular", "dendrogram", "fan", "circular",
                "inward_circular", "tidy", "spiral", "crown")
}

## screen direction (degrees, [0, 360)) of the vector from (x0, y0) to (x1, y1)
panel_direction <- function(coord, panel_params, x0, y0, x1, y1) {
    p0 <- coord$transform(data.frame(x = x0, y = y0), panel_params)
    p1 <- coord$transform(data.frame(x = x1, y = y1), panel_params)
    (atan2(p1$y - p0$y, p1$x - p0$x) * 180 / pi) %% 360
}

## reference point of the last branch segment for every row
tiplab_add_from <- function(data, elbow, vertical = FALSE) {
    x0 <- y0 <- rep(NA_real_, nrow(data))
    if (all(c("node", "parent") %in% names(data))) {
        i <- if ("PANEL" %in% names(data)) {
            match(paste(data$PANEL, data$parent, sep = "\r"),
                  paste(data$PANEL, data$node, sep = "\r"))
        } else {
            match(data$parent, data$node)
        }
        if (isTRUE(elbow) && isTRUE(vertical)) {
            ## Rotated/flipped elbow layout: the branch reaching the tip is the
            ## vertical segment from (tip x, parent y) to (tip x, tip y).
            x0 <- data$x
            y0 <- data$y[i]
        } else {
            x0 <- data$x[i]
            y0 <- if (elbow) data$y else data$y[i]
        }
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
tiplab_geom <- function(parent, elbow = TRUE, auto_angle = TRUE, align = FALSE,
                        elbow_vertical = FALSE) {
    parent_geom <- parent
    default_aes <- parent_geom$default_aes
    default_aes[["parent"]] <- NA_real_   # known aesthetic: no "ignoring" warning
    ggplot2::ggproto("GeomTiplabWrapper", parent_geom,
        tiplab_elbow = elbow,
        tiplab_auto_angle = auto_angle,
        tiplab_align = align,
        tiplab_elbow_vertical = elbow_vertical,
        default_aes = default_aes,
        setup_data = function(self, data, params) {
            vertical <- isTRUE(self$tiplab_elbow_vertical) ||
                        isTRUE(params$tiplab_vertical) ||
                        isTRUE(attr(data, "tiplab_vertical"))
            data <- tiplab_add_from(data, isTRUE(self$tiplab_elbow), vertical)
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

## ---------------------------------------------------------------------------
## Draw-time angle for clade / strip labels with `angle = "auto"`
##
## The auto angle is the direction of the radius at the label anchor, i.e. the
## direction in which x (the depth) increases through `coord`.  The `angle`
## column is only used for labels that carry an explicit angle
## (`.ggtree_auto_angle` NA).
## ---------------------------------------------------------------------------

adjust_cladelabel_angle_vec <- function(angle, horizontal) {
    ifelse(horizontal, angle,
           ifelse(angle > 180, angle + 90, angle + 270))
}

## vectorized finite-difference direction of increasing x at the anchor
anchor_direction_x <- function(coord, panel_params, x, y) {
    r <- range(x, na.rm = TRUE)
    eps <- if (is.finite(diff(r)) && diff(r) > 0) diff(r) / 1e6 else 1e-6
    panel_direction(coord, panel_params, x, y, x + eps, y)
}

cladelabel_set_angle <- function(data, panel_params, coord, flip = FALSE) {
    n <- nrow(data)
    ang <- data$angle
    auto <- rep(FALSE, n)
    if (".ggtree_auto_angle" %in% names(data))
        auto <- !is.na(data$.ggtree_auto_angle)
    horizontal <- rep(TRUE, n)
    if (".ggtree_horizontal" %in% names(data))
        horizontal <- data$.ggtree_horizontal
    if (any(auto)) {
        phi <- anchor_direction_x(coord, panel_params, data$x[auto], data$y[auto])
        ang[auto] <- adjust_cladelabel_angle_vec(phi, horizontal[auto])
    }
    if (isTRUE(flip)) {
        f <- horizontal & ang >= 90 & ang <= 270
        ang <- ifelse(f, ang + 180, ang)
        hjust <- data$hjust
        if (is.null(hjust)) hjust <- 0
        data$hjust <- ifelse(f, 1, hjust)
    }
    data$angle <- ang
    data
}

cladelabel_geom <- function(parent, flip = FALSE) {
    parent_geom <- parent
    ggplot2::ggproto(NULL, parent_geom,
        cladelabel_flip = flip,
        draw_panel = function(self, data, panel_params, coord, ...) {
            data <- cladelabel_set_angle(data, panel_params, coord,
                                         flip = isTRUE(self$cladelabel_flip))
            parent_geom$draw_panel(data, panel_params, coord, ...)
        }
    )
}
