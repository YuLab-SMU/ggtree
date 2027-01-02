##' add tip label layer for a tree
##'
##' 'geom_tiplab' not only supports using text or label geom to display tip labels, 
##' but also supports image geom to label tip with image files or phylopics.
##'     
##' Tip labels are rotated along the branch that reaches each tip, whatever the
##' layout (rectangular, circular, fan, spiral, unrooted, ...): the angle is
##' derived from the geometry at draw time, and labels on the left half are
##' flipped so they always read away from the tree. Giving `angle` explicitly
##' disables this. 'geom_tiplab2' is kept as a deprecated alias.
##'
##' Long labels can extend beyond the plot panel. Use `ggplot2::xlim()`
##' to add space based on the plotted tree width. With `branch.length = "none"`, the x
##' coordinates describe the tree layout instead of branch lengths, so use
##' the x range of that plot when choosing the added space.
##'
##'
##' @title geom_tiplab
##' @param mapping aes mapping
##' @param hjust horizontal adjustment, defaults to 0
##' @param offset tiplab offset, horizontal 
##' adjustment to nudge tip labels, defaults to 0
##' @param align if TRUE, align all tip labels to the longest tip by adding padding characters 
##' to the left side of tip labels, defaults to "FALSE"
##' with a line connecting each tip and its corresponding label, defaults to "FALSE"
##' @param linetype set linetype of the line if align = TRUE, defaults to "dotted"
##' @param linesize set line width if align = TRUE, defaults to 0.5
##' @param geom one of 'text', 'label', 'shadowtext', 'image' and 'phylopic'
##' @param as_ylab display tip labels as y-axis label, 
##' only works for rectangular and dendrogram layouts, defaults to "FALSE"
##' @param ... additional parameter
##'
##' additional parameters can refer the following parameters. 
##'
##' The following parameters for geom="text".
##'
##' * `size`: control the size of tip labels, defaults to 3.88.
##' * `colour`: control the colour of tip labels, defaults to "black".
##' * `angle`: control the angle of tip labels, defaults to 0.
##' * `vjust`: A numeric vector specifying vertical justification, defaults to 0.5.
##' * `alpha`: the transparency of text, defaults to NA.
##' * `family`: the family of text, defaults to 'sans'.
##' * `fontface`: the font face of text, defaults to 1 (plain), others are 2 (bold), 3 (italic), 4 (bold.italic).
##' * `lineheight`: The height of a line as a multiple of the size of text, defaults to 1.2.
##' * `nudge_x`: horizontal adjustment to nudge labels, defaults to 0.
##' * `nudge_y`: vertical adjustment to nudge labels, defaults to 0.
##' * `check.overlap`: if TRUE, text that overlaps previous text in the same layer will not be plotted.
##' * `parse`: if TRUE, the labels will be parsed into expressions, if it is 'emoji', the labels will be parsed into emojifont.
##'
##'
##' The following parameters for geom="label".
##'
##' * `size`: the size of tip labels, defaults to 3.88.
##' * `colour`: the colour of tip labels, defaults to "black".
##' * `fill`: the colour of rectangular box of labels, defaults to "white".
##' * `vjust`: numeric vector specifying vertical justification, defaults to 0.5.
##' * `alpha`: the transparency of labels, defaults to NA.
##' * `family`: the family of text, defaults to 'sans'.
##' * `fontface`: the font face of text, defaults to 1 (plain), others are 2 (bold), 3 (italic), 4 (bold.italic).
##' * `lineheight`: The height of a line as a multiple of the size of text, defaults to 1.2.
##' * `nudge_x`: horizontal adjustment to nudge labels, defaults to 0.
##' * `nudge_y`: vertical adjustment, defaults to 0.
##' * `check.overlap`: if TRUE, text that overlaps previous text in the same layer will not be plotted.
##' * `parse`: if TRUE, the labels will be parsed into expressions, if it is 'emoji', the labels will be parsed into emojifont.
##' * `label.padding`: Amount of padding around label, defaults to 'unit(0.25, "lines")'.
##' * `label.r`: Radius of rounded corners, defaults to 'unit(0.15, "lines")'.
##' * `label.size`: Size of label border, in mm, defaults to 0.25.
##'
##'
##' The following parameters for geom="shadowtext", some parameters are like to geom="text".
##'
##' * `bg.colour`: the background colour of text, defaults to "black".
##' * `bg.r`: the width of background of text, defaults to 0.1.
##'
##' The following parameters for geom="image" or geom="phylopic".
##'
##' * `image`: the image file path for geom='image', but when geom='phylopic', it should be the uid of phylopic databases.
##' * `size`: the image size, defaults to 0.05.
##' * `colour`: the color of image, defaults to NULL.
##' * `alpha`: the transparency of image, defaults to 0.8.
##'
##' The following parameters for the line when align = TRUE.
##'
##' * `colour`: the colour of line, defaults to 'black'.
##' * `alpha`: the transparency of line, defaults to NA.
##' * `arrow`: specification for arrow heads, as created by arrow(), defaults to NULL.
##' * `arrow.fill`: fill color to usse for the arrow head (if closed), defaults to 'NULL', meaning use 'colour' aesthetic.
##'
##' @return tip label layer
##' @importFrom ggplot2 geom_text
##' @importFrom utils modifyList
##' @export
##' @author Guangchuang Yu
##' @examples
##' require(ape)
##' tr <- rtree(10)
##' ggtree(tr) + geom_tiplab()
##'
##' set.seed(123)
##' tr <- rtree(5)
##' tr$tip.label <- paste("A long tip label for", tr$tip.label)
##' p <- ggtree(tr, branch.length = "none")
##' xrange <- range(p$data$x, na.rm = TRUE)
##' p + geom_tiplab(aes(label = paste("Sample", label))) +
##'     ggplot2::xlim(xrange[1], xrange[2] + 0.5 * diff(xrange))
##' @references 
##'  For more detailed demonstration, please refer to chapter 4.3.3 of 
##' *Data Integration, Manipulation and Visualization of Phylogenetic Trees*
##' <http://yulab-smu.top/treedata-book/index.html> by Guangchuang Yu.
geom_tiplab <- function(mapping=NULL, hjust = 0,  align = FALSE, linetype = "dotted",
                        linesize=0.5, geom="text",  offset=0, as_ylab = FALSE, ...) {
    structure(list(mapping = mapping,
                   hjust = hjust,
                   align = align,
                   linetype = linetype,
                   linesize = linesize,
                   geom = geom,
                   offset = offset,
                   as_ylab = as_ylab,
				   node = "external",
                   ...),
              class = "tiplab")
}

geom_tiplab_as_ylab <- function(hjust = 0, position = "right", ...) {
    structure(list(hjust = hjust,
                   position = position,
                   ...),
              class =  "tiplab_ylab"
              )
}

## Build x/y mapping quosures for a tip-label layer. Without a Cartesian
## rotate/flip transform the historical expressions are used. After a
## transform, the outward offset must follow the transformed branch direction
## instead of the original x axis.
.tiplab_xy_quos <- function(xy_ops = list(), align = FALSE) {
    if (is.null(xy_ops)) xy_ops <- list()
    if (length(xy_ops) == 0L) {
        if (align) {
            return(list(x = quote(max(x, na.rm = TRUE) + diff(range(x, na.rm = TRUE))/200),
                        y = quote(y)))
        }
        return(list(x = quote(x + diff(range(x, na.rm = TRUE))/200),
                    y = quote(y)))
    }
    v <- .xy_ops_vector(xy_ops)
    ox <- v[1]; oy <- v[2]
    eps <- 1e-8
    if (align) {
        if (abs(oy) > abs(ox)) {
            y <- if (oy > 0) quote(max(y, na.rm = TRUE) + diff(range(y, na.rm = TRUE))/200)
                 else quote(min(y, na.rm = TRUE) - diff(range(y, na.rm = TRUE))/200)
            return(list(x = quote(x), y = y))
        }
        x <- if (ox > 0) quote(max(x, na.rm = TRUE) + diff(range(x, na.rm = TRUE))/200)
             else quote(min(x, na.rm = TRUE) - diff(range(x, na.rm = TRUE))/200)
        return(list(x = x, y = quote(y)))
    }
    if (abs(ox - 1) < eps && abs(oy) < eps)
        return(list(x = quote(x + diff(range(x, na.rm = TRUE))/200), y = quote(y)))
    if (abs(ox + 1) < eps && abs(oy) < eps)
        return(list(x = quote(x - diff(range(x, na.rm = TRUE))/200), y = quote(y)))
    if (abs(oy - 1) < eps && abs(ox) < eps)
        return(list(x = quote(x), y = quote(y + diff(range(y, na.rm = TRUE))/200)))
    if (abs(oy + 1) < eps && abs(ox) < eps)
        return(list(x = quote(x), y = quote(y - diff(range(y, na.rm = TRUE))/200)))
    list(x = bquote(x + .(ox) * diff(range(x, na.rm = TRUE))/200),
         y = bquote(y + .(oy) * diff(range(y, na.rm = TRUE))/200))
}

.tiplab_align_segment_quos <- function(xy_ops = list()) {
    if (is.null(xy_ops)) xy_ops <- list()
    if (length(xy_ops) == 0L) {
        return(list(x = quote(max(x, na.rm = TRUE)),
                    xend = quote(x + diff(range(x, na.rm = TRUE))/200),
                    y = quote(y), yend = quote(y)))
    }
    v <- .xy_ops_vector(xy_ops)
    ox <- v[1]; oy <- v[2]
    if (abs(oy) > abs(ox)) {
        yt <- if (oy > 0) quote(max(y, na.rm = TRUE)) else quote(min(y, na.rm = TRUE))
        ye <- if (oy > 0) quote(y + diff(range(y, na.rm = TRUE))/200)
              else quote(y - diff(range(y, na.rm = TRUE))/200)
        return(list(x = quote(x), xend = quote(x), y = yt, yend = ye))
    }
    xt <- if (ox > 0) quote(max(x, na.rm = TRUE)) else quote(min(x, na.rm = TRUE))
    xe <- if (ox > 0) quote(x + diff(range(x, na.rm = TRUE))/200)
          else quote(x - diff(range(x, na.rm = TRUE))/200)
    list(x = xt, xend = xe, y = quote(y), yend = quote(y))
}

.tiplab_rewrite_mapping <- function(mapping, ops, align = FALSE) {
    q <- .tiplab_xy_quos(ops, align = align)
    env <- tryCatch({
        if (!is.null(mapping) && length(mapping) > 0L)
            rlang::quo_get_env(mapping[[1]])
        else rlang::caller_env()
    }, error = function(e) rlang::caller_env())
    if (is.null(mapping)) {
        mapping <- aes()
    } else {
        mapping <- mapping[setdiff(names(mapping), c("x", "y"))]
    }
    mapping$x <- rlang::new_quosure(q$x, env)
    mapping$y <- rlang::new_quosure(q$y, env)
    mapping
}

geom_tiplab_rectangular <- function(mapping=NULL, hjust = 0,  align = FALSE, 
                                    linetype = "dotted", linesize=0.5, geom="text",  
                                    offset=0, #family = "", fontface = "plain", 
                                    node="external", elbow = TRUE, from_parent = TRUE,
                                    per_id = FALSE, xy_ops = list(), ...) {
    params <- list(...)
    ## The documented parameter is `check.overlap`; ggplot2's geom uses
    ## `check_overlap`. Accept both spellings.
    if ("check.overlap" %in% names(params) && !"check_overlap" %in% names(params)) {
        names(params)[names(params) == "check.overlap"] <- "check_overlap"
    }
    if ("nudge_x" %in% names(params)){
        if (offset != 0){
            cli_alert_warning("Both {.code nudge_x} and {.code offset} arguments are provided.
                         Because they all adjust the horizontal offset of labels,
                         and the {.code nudge_x} is consistent with {.code ggplot2}. The
                         {.code offset} will be deprecated here and only the {.code nudge_x} will be used.", 
                         wrap = TRUE)
        }
        offset <- params$nudge_x
        params$nudge_x <- NULL
    }
    geom <- match.arg(geom, c("text", "label", "shadowtext", "image", "phylopic"))
    if (geom == "text") {
        label_geom <- geom_text2_interactive
    } else if (geom == "label") {
        label_geom <- geom_label2_interactive
    } else if (geom == 'shadowtext') {
        check_installed("shadowtext", "for `geom_tiplab()` with geom = 'shadowtext'.")
        label_geom <- get_fun_from_pkg("shadowtext", "geom_shadowtext_interactive")
        #label_geom <- geom_shadowtext_interactive
    } else if (geom == "image") {
        check_installed('ggimage', "for `geom_tiplab()` with geom = 'image'.")
        label_geom <- get_fun_from_pkg("ggimage", "geom_image_interactive")
        #label_geom <- geom_image_interactive
    } else if (geom == "phylopic") {
        check_installed('ggimage', "for `geom_tiplab()` with geom = 'phylopic'.")
        label_geom <- get_fun_from_pkg("ggimage", "geom_phylopic_interactive")
        #label_geom <- geom_phylopic_interactive
    }

    nodelab <- node
    x <- y <- label <- isTip <- node <- NULL
    ## For multi-tree plots each tree (`.id`) must align to its own longest
    ## tip; use a per-id max/range instead of the global one.
    if (isTRUE(per_id)) {
        .max_x <- quote(ave(x, .id, FUN = function(v) max(v, na.rm = TRUE)))
        .rng_x <- quote(ave(x, .id, FUN = function(v) diff(range(v, na.rm = TRUE))))
    } else {
        .max_x <- quote(max(x, na.rm = TRUE))
        .rng_x <- quote(diff(range(x, na.rm = TRUE)))
    }
    if (length(xy_ops) == 0L) {
        if (align == TRUE) {
            self_mapping <- aes(x = !! .max_x + !! .rng_x/200, y = y,
                                label = label, node = node)#, subset = isTip)
        }
        else {
            self_mapping <- aes(x = x + !! .rng_x/200, y= y,
                                label = label, node = node)#, subset = isTip)
        }
    } else {
        q <- .tiplab_xy_quos(xy_ops, align = align)
        self_mapping <- aes(x = !!q$x, y = !!q$y, label = label, node = node)
    }
    subset <- switch(nodelab,
                     internal = aes(subset = !isTip),
                     external = aes(subset = isTip),
                     all = aes(subset = NULL)
                )
    self_mapping <- modifyList(self_mapping, subset)
    if (is.null(mapping)) {
        text_mapping <- self_mapping
    } else {
        if (!is.null(mapping$subset) && nodelab != "all"){
            newsubset <- aes(subset=!!subset_quosure(mapping, paste0(get_aes_var(mapping, "subset"),
                                              '&',
                                              get_aes_var(subset, "subset"))))
            self_mapping <- modifyList(self_mapping, newsubset)
            mapping$subset <- NULL
        }
        text_mapping <- modifyList(self_mapping, mapping)
    }
    show_segment <- FALSE
    if (align && (!is.na(linetype) && !is.null(linetype))) {
        show_segment <- TRUE
        seg_nudge_y <- params$nudge_y
        if (is.null(seg_nudge_y)) seg_nudge_y <- 0
        if (length(xy_ops) == 0L) {
            segment_mapping <- aes(x = !! .max_x,
                                   xend = x + !! .rng_x/200,
                                   y = y, yend = y + !!seg_nudge_y,
                                   node = node,
                                   label = label,
                                   subset = isTip)
        } else {
            sq <- .tiplab_align_segment_quos(xy_ops)
            segment_mapping <- aes(x = !!sq$x, xend = !!sq$xend,
                                   y = !!sq$y, yend = !!sq$yend,
                                   node = node,
                                   label = label,
                                   subset = isTip)
        }
        if (!is.null(text_mapping))
            segment_mapping <- modifyList(segment_mapping, text_mapping)
    }
    imageparams <- list(mapping=text_mapping, hjust = hjust, nudge_x = offset, stat = StatTreeData)
    imageparams <- extract_params(imageparams, params, c("data", "size", "alpha", "color", "colour", "image", 
                                                         "angle", "position", "inherit.aes", "by", "show.legend",
                                                         "image_fun", ".fun", "asp", "nudge_y", "height", "na.rm", IPAR_NAMES))
     
    labelparams <- list(mapping=text_mapping, hjust = hjust, nudge_x = offset, stat = StatTreeData)
    labelparams <- extract_params(labelparams, params, 
                                  c("data", "size", "alpha", "vjust", "color", "colour", "angle", "alpha", "family", "fontface",
                                    "lineheight", "fill", "position", "nudge_y", "show.legend", "check_overlap",
                                    "parse", "inherit.aes", "na.rm", "label.r", "label.size", "label.padding",
                                    "bg.colour", "bg.r", IPAR_NAMES))
    auto_angle <- !("angle" %in% names(params)) &&
                  !(!is.null(mapping) && "angle" %in% names(mapping))
    label_layer <- if (geom %in% c("image", "phylopic")) {
        do.call(label_geom, imageparams)
    } else {
        do.call(label_geom, labelparams)
    }
    if (geom %in% c("text", "label", "shadowtext")) {
        if (isTRUE(from_parent)) {
            ## added after layer() so that geoms with their own aesthetic list
            ## (shadowtext) do not warn about an unknown aesthetic
            label_layer$mapping <- modifyList(label_layer$mapping,
                                              aes(parent = parent))
        }
        ev <- if (length(xy_ops) > 0L) {
            v <- .xy_ops_vector(xy_ops)
            abs(v[2]) > abs(v[1])
        } else FALSE
        label_layer$geom <- tiplab_geom(label_layer$geom, elbow = elbow,
                                        auto_angle = auto_angle,
                                        align = isTRUE(align),
                                        elbow_vertical = ev)
    }
    list(
        if (show_segment){
            lineparams <- list(mapping = segment_mapping, linetype=linetype, nudge_x = offset, linewidth = linesize, stat = StatTreeData)
            lineparams <- extract_params(lineparams, params, c("data", "color", "colour", "alpha", "show.legend", "na.rm",
                                                               "inherit.aes", "arrow", "arrow.fill", "lineend", IPAR_NAMES)) 
            do.call("geom_segment2_interactive", lineparams)
        }
       ,
        label_layer
    )
}


##' add tip label for circular layout
##'
##' Deprecated: [geom_tiplab()] now works for circular layouts (and every other
##' layout) by itself.
##'
##' @title geom_tiplab2
##' @param mapping aes mapping
##' @param hjust horizontal adjustment, defaults to 0
##' @param ... additional parameter, see geom_tiplab
##' @return tip label layer
##' @export
##' @author Guangchuang Yu
##' @examples 
##' library(ggtree)
##' set.seed(123)
##' tr <- rtree(10)
##' ggtree(tr, layout = "circular") + geom_tiplab2()
##' @seealso [geom_tiplab]
geom_tiplab2 <- function(mapping=NULL, hjust=0, ...) {
    geom_tiplab(mapping = mapping, hjust = hjust, ...)
}

geom_tiplab_circular <- geom_tiplab2



#' Padding taxa labels
#'
#' This function adds padding characters to the left side of taxa labels, adjust their length to the longest label.
#' @param label taxa label 
#' @param justify should a character vector be right-justified (default), left-justified, centred or left alone.
#' @param pad padding character (defaults to dots)
#'
#' @return Taxa labels with padding characters added
#' @export
#' @author Guangchuang Yu and Yonghe Xia
#' @references <https://groups.google.com/g/bioc-ggtree/c/INJ0Nfkq3b0/m/lXefnfV5AQAJ>
#' @examples
#' library(ggtree)
#' set.seed(2015-12-21)
#' tree <- rtree(5)
#' tree$tip.label[2] <- "long string for test"
#' label_pad(tree$tip.label)
label_pad <- function(label, justify = "right", pad = "\u00B7") {
    x <- format(label, 
                width = max(nchar(label)),
                justify = justify)
    len <- vapply(gregexpr("^\\s+", x),
                  attr, "match.length",
                  FUN.VALUE = numeric(1))
    len[len<0] <- 0
    
    y <- vapply(len, 
                function(i) paste0(rep(pad, each=i), collapse = ''),
                FUN.VALUE = character(1))
    paste0(y, label)
}


extract_params <- function(originparam, inputparam, defaultparam){
    if (any(defaultparam %in% names(inputparam))){
        args <- intersect(defaultparam, names(inputparam))
        originparam <- c(originparam, inputparam[names(inputparam) %in% args])
    }
    
    return (originparam)

}
