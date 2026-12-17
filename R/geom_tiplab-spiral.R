## ---------------------------------------------------------------------------
## Tip labels on a spiral (coord_spiral())
## ---------------------------------------------------------------------------

## Screen angle (degrees) of the outward radius at a tip on a spiral.
## A point at data y sits at polar angle  th = 2*pi*turns*t*direction + start
## with position  (r*sin(th), r*cos(th)); the outward radius is therefore the
## direction  atan2(cos(th), sin(th))  from the +x axis.
spiral_tip_angle <- function(y, turns, yr, ymin, start, direction) {
    t   <- (y - ymin) / yr
    th  <- 2 * pi * turns * t * direction + start
    (atan2(cos(th), sin(th)) * 180 / pi) %% 360
}

## rotate every label onto the outward radius of the spiral, flipping the ones
## on the left half so that the text always reads away from the tree
spiral_label_angle <- function(data, coord) {
    if (!inherits(coord, "CoordSpiral") || !"y" %in% names(data))
        return(data)
    ang  <- spiral_tip_angle(data$y, coord$turns, coord$yr, coord$ymin,
                             coord$start, coord$direction)
    flip <- ang >= 90 & ang <= 270
    hjust <- data$hjust
    if (is.null(hjust)) hjust <- 0
    data$angle <- ifelse(flip, ang + 180, ang)
    data$hjust <- ifelse(flip, 1 - hjust, hjust)
    data
}

##' @importFrom ggplot2 ggproto
GeomSpiralTextGGtree <- ggproto("GeomSpiralTextGGtree", GeomTextGGtree,
    draw_panel = function(data, panel_params, coord, parse = FALSE,
                          na.rm = TRUE, check_overlap = FALSE, ...) {
        data <- spiral_label_angle(data, coord)
        GeomTextGGtree$draw_panel(data, panel_scales = panel_params,
                                  coord = coord, parse = parse,
                                  na.rm = na.rm,
                                  check_overlap = check_overlap)
    }
)

GeomSpiralLabelGGtree <- ggproto("GeomSpiralLabelGGtree", GeomLabelGGtree,
    draw_panel = function(data, panel_params, coord, ...) {
        data <- spiral_label_angle(data, coord)
        GeomLabelGGtree$draw_panel(data, panel_params, coord, ...)
    }
)

GeomInteractiveSpiralTextGGtree <- ggproto(
    "GeomInteractiveSpiralTextGGtree", GeomInteractiveTextGGtree,
    draw_panel = function(data, panel_params, coord, ..., .ipar = IPAR_NAMES) {
        data <- spiral_label_angle(data, coord)
        GeomInteractiveTextGGtree$draw_panel(data, panel_params, coord, ...,
                                             .ipar = .ipar)
    }
)

GeomInteractiveSpiralLabelGGtree <- ggproto(
    "GeomInteractiveSpiralLabelGGtree", GeomInteractiveLabelGGtree,
    draw_panel = function(data, panel_params, coord, ..., .ipar = IPAR_NAMES) {
        data <- spiral_label_angle(data, coord)
        GeomInteractiveLabelGGtree$draw_panel(data, panel_params, coord, ...,
                                              .ipar = .ipar)
    }
)

geom_spiral_text2_interactive <- function(...) {
    layer_interactive(geom_text2,
                      interactive_geom = GeomInteractiveSpiralTextGGtree, ...)
}

geom_spiral_label2_interactive <- function(...) {
    layer_interactive(geom_label2,
                      interactive_geom = GeomInteractiveSpiralLabelGGtree, ...)
}

##' @title geom_tiplab3
##'
##' @description
##' Add tip labels to a tree drawn on a spiral (see [coord_spiral()] and
##' `layout = "spiral"` in [ggtree()]). Unlike [geom_tiplab2()], which reads a
##' pre-computed `angle` column, the label angle is derived from the spiral
##' itself when the plot is drawn: every label is rotated onto the outward
##' radius of the spiral at its tip and flipped so that it always reads away
##' from the tree, for any number of turns and either winding direction.
##' The labels are therefore correct even if the `angle` column of the plot
##' still holds the circular angles.
##'
##' @param mapping aes mapping
##' @param hjust horizontal adjustment, defaults to 0
##' @param offset horizontal adjustment to nudge tip labels, defaults to 0
##' @param align if TRUE, align all tip labels to the longest tip, defaults to FALSE
##' @param linetype set linetype of the line if align = TRUE, defaults to "dotted"
##' @param linesize set line width if align = TRUE, defaults to 0.5
##' @param geom one of "text" and "label"
##' @param node one of "external", "internal" and "all"
##' @param ... additional parameter, see [geom_tiplab()]
##' @return tip label layer
##' @export
##' @seealso [geom_tiplab()], [geom_tiplab2()], [coord_spiral()]
##' @examples
##' library(ape)
##' tr <- rtree(30)
##' ggtree(tr, layout = "spiral") + geom_tiplab3()
geom_tiplab3 <- function(mapping = NULL, hjust = 0, offset = 0,
                         align = FALSE, linetype = "dotted", linesize = 0.5,
                         geom = "text", node = "external", ...) {
    structure(list(mapping = mapping,
                   hjust = hjust,
                   align = align,
                   linetype = linetype,
                   linesize = linesize,
                   geom = geom,
                   offset = offset,
                   node = node,
                   ...),
              class = "tiplab3")
}

##' @method ggplot_add tiplab3
##' @export
ggplot_add.tiplab3 <- function(object, plot, object_name, ...) {
    object$as_ylab <- NULL
    object$spiral <- TRUE
    ly <- do.call(geom_tiplab_rectangular, object)
    ggplot_add(ly, plot, object_name, ...)
}
