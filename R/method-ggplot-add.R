##' @importFrom rlang quo_name
##' @importFrom ggplot2 ggplot_add
##' @method ggplot_add facet_xlim
##' @export
ggplot_add.facet_xlim <- function(object, plot, object_name, ...) {
    var <- panel_col_var(plot)
    free_x <- plot$facet$params$free$x
    if (!is.null(free_x)) {
        if (!free_x)
            message('If you want to adjust xlim for specific panel, ',
                    'you need to set `scales = "free_x"`')
    }

    dummy <- data.frame(x = object$x, .panel = object$panel)
    if (!is.null(var)) {
        names(dummy)[2] <- var
    }

    obj <- geom_blank(aes(x = !!sym("x")), dummy, inherit.aes = FALSE)
    ggplot_add(obj, plot, object_name, ...)
}

##' @method ggplot_add zoom_clade
##' @export
ggplot_add.zoom_clade <- function(object, plot, object_name, ...) {
    zoomClade(plot, object$node, xexpand=object$xexpand)
}

## ##' @method ggplot_add axisAlign
## ##' @importFrom ggplot2 scale_x_discrete
## ##' @importFrom ggplot2 scale_y_discrete
## ##' @export
## ggplot_add.axisAlign <- function(object, plot, object_name) {
##     limits <- object$limits

##     ## expand_limits <- object$expand_limits
##     ## limits[1] <- limits[1] + (limits[1] * expand_limits[1]) - expand_limits[2]
##     ## limits[2] <- limits[2] + (limits[2] * expand_limits[3]) + expand_limits[4]

##     if (is.numeric(limits)) {
##         lim_x <- scale_x_continuous(limits=limits, expand=c(0,0))
##         lim_y <- scale_y_continuous(limits = limits, expand = c(0, 0))
##     } else {
##         lim_x <- scale_x_discrete(limits=limits, expand = c(0, 0.6))
##         lim_y <- scale_y_discrete(limits = limits, expand = c(0, 0.6))
##     }

##     if (object$axis == 'x') {
##         ## if (object$by == "x") {
##         if (is(plot$coordinates, "CoordFlip")) {
##             message("the plot was flipped and the x limits will be applied to y-axis")
##             scale_lim <- lim_y
##         } else {
##             scale_lim <- lim_x
##         }
##         ## } else {
##         ##     if (is(plot$coordinates, "CoordFlip")) {
##         ##         message("the plot was flipped and the x limits will be applied to x-axis")
##         ##         scale_lim <- scale_x_continuous(limits=limits, expand=c(0,0))
##         ##     } else {
##         ##         scale_lim <- scale_y_continuous(limits=limits, expand=c(0,0))
##         ##     }
##         ## }
##     } else { ## axis == 'y'
##         ## if (object$by == "x") {
##         ##     if (is(plot$coordinates, "CoordFlip")) {
##         ##         message("the plot was flipped and the y limits will be applied to y-axis")
##         ##         scale_lim <- scale_y_continuous(limits = limits, expand = c(0, 0))
##         ##     } else {
##         ##         scale_lim <- scale_x_continuous(limits = limits, expand = c(0, 0))
##         ##     }
##         ## } else {
##         if (is(plot$coordinates, "CoordFlip")) {
##             message("the plot was flipped and the y limits will be applied to x-axis")
##             scale_lim <- lim_x
##         } else {
##             scale_lim <- lim_y
##         }
##         ## }
##     }
##     ggplot_add(scale_lim, plot, object_name)
## }

##' @method ggplot_add geom_range
##' @export
ggplot_add.geom_range <- function(object, plot, object_name, ...) {
    obj <- do.call(geom_range_internal, object)
    assign(x = "range_range", value = object$range, envir = plot$plot_env)
    assign(x = "range_center", value = object$center, envir = plot$plot_env)
    ggplot_add(obj, plot, object_name, ...)
}

## Rotate the nodes and the materialised annotation layers of a plot in
## Cartesian coordinates. `flip` transposes x and y, otherwise the points
## turn by `angle` degrees around the centre of the tree.
.turn_df_xy <- function(df, angle = 0, flip = FALSE, cx = 0, cy = 0) {
    if (!is.data.frame(df)) return(df)
    a <- angle * pi / 180
    xy <- function(x, y) {
        if (flip) return(list(x = y, y = x))
        list(x = cx + (x - cx)*cos(a) - (y - cy)*sin(a),
             y = cy + (x - cx)*sin(a) + (y - cy)*cos(a))
    }
    for (pair in list(c("x", "y"), c("xend", "yend"))) {
        if (all(pair %in% names(df))) {
            p <- xy(df[[pair[1]]], df[[pair[2]]])
            df[[pair[1]]] <- p$x
            df[[pair[2]]] <- p$y
        }
    }
    ## geom_hilight keeps a rectangle as four bounds; turn the corners
    ## and keep the axis-aligned box that contains them.
    if (all(c("xmin", "xmax", "ymin", "ymax") %in% names(df))) {
        xs <- list(df$xmin, df$xmin, df$xmax, df$xmax)
        ys <- list(df$ymin, df$ymax, df$ymin, df$ymax)
        tx <- ty <- vector("list", 4)
        for (j in seq_along(tx)) {
            p <- xy(xs[[j]], ys[[j]])
            tx[[j]] <- p$x
            ty[[j]] <- p$y
        }
        df$xmin <- do.call(pmin, tx)
        df$xmax <- do.call(pmax, tx)
        df$ymin <- do.call(pmin, ty)
        df$ymax <- do.call(pmax, ty)
    }
    ## `branch` is the x of a branch midpoint drawn at the node y, so a
    ## scalar rotation of it is wrong once the branch no longer lies
    ## horizontally: recompute it from the turned parent/node below.
    if (all(c("branch.x", "branch.y") %in% names(df))) {
        p <- xy(df$branch.x, df$branch.y)
        df$branch.x <- p$x
        df$branch.y <- p$y
    }
    if ("angle" %in% names(df)) {
        df$angle <- if (flip) 90 - df$angle else (df$angle + angle) %% 360
    }
    ## theta_label is the clade-label angle in half-rotation units (180°)
    if ("theta_label" %in% names(df)) {
        df$theta_label <- if (flip) (0.5 - df$theta_label) %% 2 else
                                  (df$theta_label + angle/180) %% 2
    }
    if (".ggtree_auto_angle" %in% names(df)) {
        auto <- !is.na(df$.ggtree_auto_angle)
        df$.ggtree_auto_angle[auto] <-
            if (flip) 90 - df$.ggtree_auto_angle[auto] else
                (df$.ggtree_auto_angle[auto] + angle) %% 360
        if ("angle" %in% names(df) && ".ggtree_horizontal" %in% names(df)) {
            df$angle[auto] <- mapply(adjust_cladelabel_angle,
                                     df$.ggtree_auto_angle[auto],
                                     df$.ggtree_horizontal[auto])
        }
    }
    df
}

.xy_ops_apply_df <- function(df, ops) {
    for (op in ops) {
        df <- .turn_df_xy(df, angle = op$angle, flip = isTRUE(op$flip),
                          cx = op$cx, cy = op$cy)
    }
    df
}

.xy_ops_vector <- function(ops) {
    vx <- 1; vy <- 0
    for (op in ops) {
        if (isTRUE(op$flip)) {
            tmp <- vx; vx <- vy; vy <- tmp
        } else {
            a <- op$angle * pi / 180
            nx <- vx*cos(a) - vy*sin(a)
            ny <- vx*sin(a) + vy*cos(a)
            vx <- nx; vy <- ny
        }
    }
    c(vx, vy)
}

.xy_ops_get <- function(plot) {
    get0("xy_ops", envir = plot$plot_env, inherits = FALSE)
}

.xy_orig_data_get <- function(plot) {
    get0("xy_orig_data", envir = plot$plot_env, inherits = FALSE)
}

## Apply the recorded xy transform ops to a list of freshly computed layers.
.xy_transform_layers <- function(layers, ops) {
    lapply(layers, function(layer) {
        if (!is.null(layer$data) && is.data.frame(layer$data)) {
            layer$data <- .xy_ops_apply_df(layer$data, ops)
        }
        layer
    })
}

rotate_plot_xy <- function(plot, angle = 0, flip = FALSE) {
    d <- plot$data
    if (!"x" %in% names(d) || !"y" %in% names(d)) return(plot)

    cx <- mean(range(d$x, na.rm = TRUE))
    cy <- mean(range(d$y, na.rm = TRUE))
    ops <- .xy_ops_get(plot)
    if (is.null(ops)) ops <- list()
    orig <- .xy_orig_data_get(plot)
    if (is.null(orig)) orig <- d
    ops <- c(ops, list(list(angle = angle, flip = isTRUE(flip), cx = cx, cy = cy)))

    plot$data <- .turn_df_xy(d, angle = angle, flip = flip, cx = cx, cy = cy)
    ## `aes(x = branch)` labels sit on branch midpoints. The midpoint is the
    ## average of the turned parent and node, not a rotation of the old `x`
    ## value (the branch no longer lies horizontally after a turn).
    if ("branch" %in% names(plot$data) && "parent" %in% names(plot$data)) {
        pid <- match(plot$data$parent, plot$data$node)
        plot$data$branch.x <- (plot$data$x + plot$data$x[pid])/2
        plot$data$branch.y <- (plot$data$y + plot$data$y[pid])/2
    }
    ## layers are ggproto environments: replace them instead of updating in
    ## place, otherwise the plot passed in would be modified as well.
    for (i in seq_along(plot$layers)) {
        old <- plot$layers[[i]]
        plot$layers[[i]] <- local({
            layer <- old
            mapping <- layer$mapping
            x_name <- tryCatch(if (!is.null(mapping) && "x" %in% names(mapping))
                                   rlang::as_name(mapping$x) else NULL,
                               error = function(e) NULL)
            is_branch_mapping <- identical(x_name, "branch") &&
                all(c("branch.x", "branch.y") %in% names(plot$data))
            if (is_branch_mapping) {
                mapping$x <- rlang::quo(branch.x)
                mapping$y <- rlang::quo(branch.y)
            }
            ## Tip-label layers compute their offset in data space; rewrite it
            ## for the transformed axes and drop the elbow assumption.
            new_data <- .turn_df_xy(layer$data, angle = angle,
                                    flip = flip, cx = cx, cy = cy)
            if (isTRUE(layer$geom$tiplab_auto_angle) && !is_branch_mapping) {
                mapping <- .tiplab_rewrite_mapping(mapping, ops,
                                                   align = isTRUE(layer$geom$tiplab_align))
                if (!is.data.frame(new_data)) {
                    new_data <- plot$data
                }
                v <- .xy_ops_vector(ops)
                layer$geom_params$tiplab_vertical <- abs(v[2]) > abs(v[1])
            }
            ggplot2::ggproto(NULL, layer, data = new_data, mapping = mapping)
        })
    }
    plot$plot_env <- build_new_plot_env(plot$plot_env)
    assign("xy_ops", ops, envir = plot$plot_env)
    assign("xy_orig_data", orig, envir = plot$plot_env)
    plot
}

##' @method ggplot_add layout_ggtree
##' @importFrom ggplot2 expansion
##' @export
ggplot_add.layout_ggtree <- function(object, plot, object_name, ...) {
    if (object$layout == 'rotate') {
        return(rotate_plot_xy(plot, angle = object$angle))
    }
    if (object$layout == 'flip') {
        return(rotate_plot_xy(plot, flip = TRUE))
    }

    if(object$layout == 'fan') {
        return(open_tree(plot, object$angle))
    }

    if (object$layout == 'dendrogram') {
        mrsd <- get0("mrsd", envir = plot$plot_env)
        date_x <- !is.null(mrsd) && inherits(plot$data$x, "Date")
        plot <- revts(plot)
        labels <- if (is.null(mrsd)) {
            function(x) -x
        } else if (date_x) {
            function(x) format(as.Date(mrsd) + x, "%Y")
        } else {
            function(x) round(Date2decimal(mrsd) + x)
        }
        ## The source rectangular layout installed a y expansion; drop it so a
        ## transformed plot matches ggtree(tr, layout = "dendrogram").
        if (!is.null(plot$scales$get_scales("y"))) {
            plot$scales$scales <- Filter(function(sc) {
                !("y" %in% sc$aesthetics)
            }, plot$scales$scales)
        }
        obj <- list(scale_x_reverse(labels = labels),
                    coord_flip(clip = 'off')
                    )
    } else if (object$layout == 'circular' || object$layout == "inward_circular") {
        ## refer to: https://github.com/GuangchuangYu/ggtree/issues/6
        ## and also have some space for tree scale (legend)
        obj <- list(coord_polar(theta='y', start=-pi/2, -1, clip = 'off'),
                    scale_y_continuous(limits = c(0, NA), expand = expansion(0, 0.6))
                    )
        if (object$layout == 'inward_circular') {
            obj[[3]] <- scale_x_reverse(limits = object$xlim)
        }
    } else { ## rectangular
        ## circular/fan/inward_circular installed a y scale with limits and
        ## expansion; remove it so the transformed plot matches the direct
        ## rectangular layout.
        if (!is.null(plot$scales$get_scales("y"))) {
            plot$scales$scales <- Filter(function(sc) {
                !("y" %in% sc$aesthetics)
            }, plot$scales$scales)
        }
        obj <- list(coord_cartesian(clip = 'off'),
                    scale_y_continuous(expand = expansion(0, 0.6))
                    )
    }
    plot <- ggplot_add(obj, plot, object_name, ...)
    plot$plot_env <- build_new_plot_env(plot$plot_env)
    assign("layout", object$layout, envir = plot$plot_env)
    return(plot)
}



##' @method ggplot_add range_xaxis
##' @export
ggplot_add.range_xaxis <- function(object, plot, object_name, ...) {
    d <- plot$data
    center <- get("range_center", envir = plot$plot_env)
    if (center == "auto") {
        range <- get("range_range", envir = plot$plot_env)
        center_value <- range_center(d[[range]])
        i <- which(!is.na(center_value))[1]
        cc <- center_value[i]
    } else {
        i <- which(!is.na(d[[center]]))[1]
        cc <- as.numeric(d[[center]][i])
    }

    diff <- cc - d$x[i]
    obj <- scale_x_continuous(sec.axis = ~. + diff)
    ggplot_add(obj, plot, object_name, ...)
}

##' @method ggplot_add ggexpand
##' @export
ggplot_add.ggexpand <- function(object, plot, object_name, ...) {
    side <- object$side
    obj <- NULL
    if (side == 'h' || side == 'hv') {
        lim <- ggexpand_internal(plot, object$ratio, object$direction, 'x')
        obj <- ggplot2::expand_limits(x = lim)
    }

    if (side == 'v' || side == 'hv') {
        lim <- ggexpand_internal(plot, object$ratio, object$direction, 'y')
        obj <- list(obj, ggplot2::expand_limits(y = lim))
    }
    ggplot_add(obj, plot, object_name, ...)
}

ggexpand_internal <- function(plot, ratio, direction, var) {
    r <- ggfun::ggrange(plot, var)
    rr <- diff(r)
    if (direction == 1) {
        res <- r[2] + rr * ratio
    } else if (direction == -1) {
        res <- r[1] - rr * ratio
    } else {
        stop("direction should be 1 or -1")
    }

    return(res)
}



##' @method ggplot_add tree_inset
##' @export
ggplot_add.tree_inset <- function(object, plot, object_name, ...) {
    object$tree_view <- plot
    do.call(inset, object)
}

##' @method ggplot_add facet_plot
##' @export
ggplot_add.facet_plot <- function(object, plot, object_name, ...) {
    align <- if (is.null(object$align)) "y" else object$align
    plot <- add_panel(plot, object$panel, align = align)
    if (align == "x") {
        df <- object$data
        if (is.function(df)) {
            df <- df(plot$data)
        }
        if (!is.data.frame(df)) {
            stop("Data function must return a data.frame")
        }
        df <- as.data.frame(df)
        df[[".panel"]] <- factor(object$panel, levels = levels(plot$data$.panel))
    } else {
        df <- plot %+>% object$data
    }
    params <- c(list(data = df, mapping = object$mapping),
                object$params)
    obj <- do.call(object$geom, params)
    ggplot_add(obj, plot, object_name, ...)
}

##' @method ggplot_add tiplab
##' @export
ggplot_add.tiplab <- function(object, plot, object_name, ...) {
    layout <- get_layout(plot)
    if (object$as_ylab) {
        if (layout != "rectangular" && layout != "dendrogram") {
            stop("displaying tiplab as y labels only supports rectangular layout")
        }
        ## remove parameters that are not useful
        fontsize <- object$size
        object$size <- 0
        object$as_ylab <- NULL
        ly <- do.call(geom_tiplab_rectangular, object)
        plot <- ggplot_add(ly, plot, object_name)
        object$size <- fontsize
        #object$mapping <- NULL
        object$align <- NULL
        object$linetype <- NULL
        object$linesize <- NULL
        #object$geom <- NULL
        object$offset <- NULL
        object$nodelab <- NULL
        res <- ggplot_add.tiplab_ylab(object, plot, object_name, ...)
        return(res)
    }

    object$as_ylab <- NULL
    ## the label angle is derived from the branch at draw time; `elbow` tells
    ## the geom which end of the last branch segment to use, and `from_parent`
    ## whether the data carries the `parent` column needed for it
    xy_ops <- .xy_ops_get(plot)
    if (is.null(xy_ops)) xy_ops <- list()
    object$elbow <- layout_elbow(plot)
    object$from_parent <- tiplab_has_parent(object, plot)
    object$per_id <- isTRUE(".id" %in% names(plot$data))
    object$xy_ops <- xy_ops
    ly <- do.call(geom_tiplab_rectangular, object)
    ggplot_add(ly, plot, object_name, ...)
}

##' @importFrom ggiraph geom_text_interactive
##' @method ggplot_add tiplab_ylab
##' @export
ggplot_add.tiplab_ylab <- function(object, plot, object_name, ...) {
    layout <- get_layout(plot)
    if (is.null(object$position)) {
        if (layout == "rectangular") {
            object$position <- "right"
        } else if (layout == "dendrogram") {
            object$position <- "left"
        }
    }

    df <- plot$data
    if ('label' %in% names(object$mapping)){
        if (object$geom == 'text'){
            xx <- do.call('geom_text_interactive', list(mapping=object$mapping))
            xx$computed_mapping <- c(xx$mapping, plot$mapping[setdiff(names(plot$mapping), names(xx$mapping))])
            class(xx$computed_mapping) <- "uneval"
            if (!is.null(object$data)){
                df <- object$data
            }else{
                df <- df[df$isTip,]
            }
            df <- suppressWarnings(xx$compute_aesthetics(data=df, plot=plot))
        }else{
            message('The geom is not text, as_ylab will use original tip labels of tree')
            df <- df[df$isTip, ]
        }
    }else{
        df <- df[df$isTip, ]
    }
    yscale <- scale_y_continuous(breaks = df$y, labels = df$label,
                                 position = object$position, expand = expansion(0, 0.6))

    object$position <- NULL
    object$mapping <- NULL
    object$geom <- NULL
    object$node <- NULL
    ytext <- do.call(element_text, object)

    if (is.null(object$position)) {
        if (layout == "rectangular") {
            thm <- theme(axis.text.y = ytext)
        } else if (layout == "dendrogram") {
            thm <- theme(axis.text.x = ytext)
        }
    }
    plot + yscale + thm
}


## If the plot carries a recorded Cartesian rotate/flip transform, run an
## annotation add method on the untransformed data and transform the freshly
## computed layers back. This keeps annotations added after layout_rotate()/
## layout_flip() consistent with annotations added before.
.xy_orig_plot <- function(plot) {
    ops <- .xy_ops_get(plot)
    if (is.null(ops) || length(ops) == 0L) return(NULL)
    orig <- .xy_orig_data_get(plot)
    if (is.null(orig)) return(NULL)
    env2 <- build_new_plot_env(plot$plot_env)
    assign(".xy_in_orig", TRUE, envir = env2)
    p2 <- plot
    p2$data <- orig
    p2$plot_env <- env2
    list(plot = p2, ops = ops)
}

.xy_orig_wrap <- function(fun, object, plot, object_name, ...) {
    if (isTRUE(get0(".xy_in_orig", envir = plot$plot_env, inherits = FALSE))) {
        return(NULL)
    }
    w <- .xy_orig_plot(plot)
    if (is.null(w)) return(NULL)
    n_old <- length(plot$layers)
    res_orig <- fun(object, w$plot, object_name, ...)
    if (length(res_orig$layers) <= n_old) return(plot)
    new_layers <- res_orig$layers[(n_old + 1L):length(res_orig$layers)]
    new_layers <- .xy_transform_layers(new_layers, w$ops)
    res <- plot
    res$layers <- c(res$layers, new_layers)
    res
}

##' @method ggplot_add cladelabel
##' @export
ggplot_add.cladelabel <- function(object, plot, object_name, ...) {
    wrapped <- .xy_orig_wrap(ggplot_add.cladelabel, object, plot, object_name, ...)
    if (!is.null(wrapped)) return(wrapped)
    layout <- get_layout(plot)
    if (!is.character(layout)) {
        layout <- "rectangular"
    }

    if (!length(object$node) || !length(object$label)) {
        abort("node and label can't be NULL simultaneously.")
    }

    object$mapping <- NULL
    ## Extra parameters passed through `...` to `geom_cladelabel()` live on the
    ## object itself; keep them so documented `fill` and other ggplot2
    ## parameters are not silently dropped.
    known <- c("node", "label", "offset", "offset.text", "extend", "align",
               "barsize", "fontsize", "angle", "geom", "hjust", "color", "fill",
               "family", "parse", "horizontal", "mapping", "params", "data",
               "class")
    extra_params <- object[setdiff(names(object), known)]
    object$params <- extra_params

    if (!is.null(object$color)) {
        if (length(object$color) > 2) {
            stop("color should be of length 1 or 2")
        }
        if (length(object$color) == 1) {
            barcolor <- object$color
            labelcolor <- object$color
        } else {
            barcolor <- object$color[1]
            labelcolor <- object$color[2]
        }
    } else {
        barcolor <- "black"
        labelcolor <- "black"
    }

    clade_items <- data.frame(
        node = object$node,
        label = object$label,
        offset = rep(object$offset, length(object$node)),
        offset.text = rep(object$offset + object$offset.text, length(object$node)),
        align = rep(object$align, length(object$node)),
        angle = rep(object$angle, length(object$node)),
        horizontal = rep(object$horizontal, length(object$node)),
        stringsAsFactors = FALSE
    )
    clade_items$extend <- rep(list(object$extend), nrow(clade_items))
    group_cols_cl <- .detect_tree_group_cols(plot$data, plot = plot)
    clade_items <- .prepare_multitree_clade_items(plot$data, clade_items,
                                                  group_cols = group_cols_cl, plot = plot)

    if (layout %in% c("unrooted", "daylight", "ape", "equal_angle", "tree_and_leaf")) {
        textdata <- .partition_clade_build(plot$data, clade_items, function(tr_sub, it_sub) {
            build_cladelabel_df2(
                trdf = tr_sub,
                nodeids = it_sub$node,
                label = it_sub$label,
                offset = it_sub$offset.text,
                align = it_sub$align,
                angle = it_sub$angle,
                horizontal = it_sub$horizontal,
                row_ids = it_sub$.__clade_row_id__
            )
        }, group_cols = group_cols_cl)
        bardata <- .partition_clade_build(plot$data, clade_items, function(tr_sub, it_sub) {
            build_cladebar_df2(
                trdf = tr_sub,
                nodeids = it_sub$node,
                offset = it_sub$offset,
                align = it_sub$align,
                row_ids = it_sub$.__clade_row_id__
            )
        }, group_cols = group_cols_cl)
    } else {
        built_pair <- .partition_clade_build(plot$data, clade_items, function(tr_sub, it_sub) {
            b_sub <- .compute_clade_bounds_bulk(tr_sub, it_sub$node)
            td <- build_cladelabel_df(
                trdf = tr_sub,
                nodeids = it_sub$node,
                label = it_sub$label,
                offset = it_sub$offset.text,
                align = it_sub$align,
                angle = it_sub$angle,
                horizontal = it_sub$horizontal,
                row_ids = it_sub$.__clade_row_id__,
                bounds = b_sub
            )
            bd <- build_cladebar_df(
                trdf = tr_sub,
                nodeids = it_sub$node,
                offset = it_sub$offset,
                align = it_sub$align,
                extend = it_sub$extend,
                row_ids = it_sub$.__clade_row_id__,
                bounds = b_sub
            )
            td$.__bar_x__ <- bd$x
            td$.__bar_xend__ <- bd$xend
            td$.__bar_y__ <- bd$y
            td$.__bar_yend__ <- bd$yend
            td
        }, group_cols = group_cols_cl)
        keep_bar_cols <- unique(c(".__bar_x__", ".__bar_xend__", ".__bar_y__", ".__bar_yend__",
                                  "angle", ".ggtree_auto_angle", "node", group_cols_cl, ".id", ".panel"))
        bardata <- built_pair[, intersect(keep_bar_cols, colnames(built_pair)), drop = FALSE]
        names(bardata)[match(c(".__bar_x__", ".__bar_xend__", ".__bar_y__", ".__bar_yend__"),
                             names(bardata))] <- c("x", "xend", "y", "yend")
        textdata <- built_pair[, setdiff(colnames(built_pair),
                                         c(".__bar_x__", ".__bar_xend__", ".__bar_y__", ".__bar_yend__")),
                               drop = FALSE]
    }
    if (!is.null(textdata) && any(clade_items$angle == "auto", na.rm = TRUE)) {
        row_pos <- match(textdata$.__clade_row_id__, clade_items$.__clade_row_id__)
        textdata$.ggtree_horizontal <- clade_items$horizontal[row_pos]
    }
    textdata$.__clade_row_id__ <- NULL
    bardata$.__clade_row_id__ <- NULL

    object$color <- labelcolor
    text_params <- list(fontsize = object$fontsize, family = object$family, textcolour = labelcolor, hjust = object$hjust)
    if (!is.null(object$fill) && object$geom == "label") {
        text_params$fill <- object$fill
    }
    annot_obj <- build_text_layer(data = textdata, object = object, params = text_params, layout = layout)

    bar_obj <- list(
        data = bardata,
        mapping = aes(x = !!sym("x"), xend = !!sym("xend"), y = !!sym("y"), yend = !!sym("yend")),
        linewidth = object$barsize,
        colour = barcolor,
        linetype = 1,
        alpha = NA,
        inherit.aes = FALSE,
        show.legend = NA
    )
    if (layout %in% c("unrooted", "daylight", "equal_angle", "ape", "tree_and_leaf")) {
        bar_obj$curvature <- .5
        bar_obj$ncp <- 5
        bar_layer <- do.call(ggplot2::geom_curve, bar_obj)
    } else {
        bar_layer <- do.call(geom_segment, bar_obj)
    }

    ggplot_add(list(bar_layer, annot_obj), plot, object_name, ...)
}

##' @method ggplot_add cladelab
##' @export
ggplot_add.cladelab <- function(object, plot, object_name, ...){
    wrapped <- .xy_orig_wrap(ggplot_add.cladelab, object, plot, object_name, ...)
    if (!is.null(wrapped)) return(wrapped)
    layout <- get_layout(plot)
    if (is.null(object$mapping) && (is.null(object$node) || is.null(object$label))){
        abort("mapping and node or label can't be NULL simultaneously, we can't get the
              data to be displayed in this layer, please provide a data or subset, node 
              and label in mapping, we will extract the node and label from tree data,
              or provide node and label!")
    }
    group_cols <- .detect_tree_group_cols(plot$data, plot = plot)
    if (!is.null(object$mapping)){
        if (!"node" %in% names(object$mapping) || !"label" %in% names(object$mapping)){
            abort("when mapping is not NULL, the node and label should be set in mapping!")
        }
        if (is.null(object$data)){
            if (!is.null(object$mapping$subset)){
                object$data <- .eval_subset_quosure(plot$data, object$mapping$subset)
                object$mapping <- object$mapping[names(object$mapping)!="subset"]
            }else{
                abort("data and aesthetics subset in mapping are NULL simultaneously,
                       we can't get the data to be displayed in this layer, please provide a data or
                       set subset (we will extract the data from tree data.)")
            }
        }else{
            if (is.function(object$data)){
                object$data <- object$data(plot$data)
                if (!is.data.frame(object$data)){
                    abort("Data function must return a data.frame")
                }
            }else{
                node_col <- as_name(object$mapping$node)
                shared_gcols <- intersect(group_cols, colnames(object$data))
                join_x <- c(shared_gcols, node_col)
                join_y <- c(shared_gcols, "node")
                samevars <- Reduce(intersect, list(extract_all_aes_var(object$mapping),
                                                   setdiff(colnames(plot$data), unique(c(group_cols, "node"))),
                                                   setdiff(colnames(object$data), join_x)))
                object$data <- .merge_clade_userdata(object$data, plot$data,
                                                     node_col = node_col,
                                                     group_cols = group_cols)
                if (length(samevars) > 0){
                    cli_alert_warning(text=c('The "', paste(samevars, collapse=", ") ,'" has(have) been found in tree data. You might need to 
                                 rename the variable(s) in the data of "geom_cladelab" to avoid this warning!'),
                                 wrap = TRUE)
                    object$mapping <- remapping(mapping=object$mapping, samevars=samevars)
                }
            }
            if (!is.null(object$mapping$subset)){
                object$data <- .eval_subset_quosure(object$data, object$mapping$subset)
                object$mapping <- object$mapping[names(object$mapping)!="subset"]
            }
        }
        da_node_label <- data.frame(
            node = as.vector(object$data[[as_name(object$mapping$node)]]),
            label = as.vector(object$data[[as_name(object$mapping$label)]]),
            stringsAsFactors = FALSE
        )
        for (gc in intersect(group_cols, colnames(object$data))) {
            da_node_label[[gc]] <- object$data[[gc]]
        }
    }else{
        da_node_label <- data.frame(node=object$node, label=object$label, stringsAsFactors = FALSE)
    }
    default_raw_aes <- list(offset=0, offset.text=0, align=FALSE, angle=0, extend=0, horizontal=TRUE)
    default_raw_aes <- reset_params(defaultp=default_raw_aes, inputp=object$params, type="other")
    bar_params <- list(barsize=0.5, barcolour = "black")
    bar_params <- reset_params(defaultp=bar_params, inputp=object$params, type="bar")
    text_params <- list(fontsize= 3.88, family = "sans", textcolour="black", hjust=0)
    text_params <- reset_params(defaultp=text_params, inputp=object$params, type="text")
    image_params <- list(imagesize=0.05, alpha=0.8, imagecolour=NULL)
    image_params <- reset_params(defaultp=image_params, inputp=object$params, type="image")
    da_node_label <- transform_df(data=da_node_label, object=object, default_aes=default_raw_aes)
    object$mapping <- object$mapping[!names(object$mapping)%in%names(default_raw_aes)]
    object$params <- object$params[!names(object$params) %in% c("angle", "size", "color", "colour", "hjust")]

    if (nrow(da_node_label) == 0L) {
        return(plot)
    }
    da_node_label <- .prepare_multitree_clade_items(plot$data, da_node_label,
                                                    group_cols = group_cols, plot = plot)

    if (layout %in% c("unrooted", "daylight", "ape", "equal_angle", "tree_and_leaf")){
        textdata <- .partition_clade_build(plot$data, da_node_label, function(tr_sub, it_sub) {
            build_cladelabel_df2(trdf=tr_sub,
                                 nodeids=it_sub$node,
                                 label=it_sub$label,
                                 offset=it_sub$offset.text,
                                 align=it_sub$align,
                                 angle=it_sub$angle,
                                 horizontal=it_sub$horizontal,
                                 row_ids=it_sub$.__clade_row_id__)
        }, group_cols = group_cols)
        bardata <- .partition_clade_build(plot$data, da_node_label, function(tr_sub, it_sub) {
            build_cladebar_df2(trdf=tr_sub,
                               nodeids=it_sub$node,
                               offset=it_sub$offset,
                               align=it_sub$align,
                               row_ids=it_sub$.__clade_row_id__)
        }, group_cols = group_cols)
    }else{
        ## Compute subtree bounds ONCE per tree and emit both textdata & bardata in a single pass
        built_pair <- .partition_clade_build(plot$data, da_node_label, function(tr_sub, it_sub) {
            b_sub <- .compute_clade_bounds_bulk(tr_sub, it_sub$node)
            td <- build_cladelabel_df(trdf=tr_sub,
                                      nodeids=it_sub$node,
                                      label=it_sub$label,
                                      offset=it_sub$offset.text,
                                      align=it_sub$align,
                                      angle=it_sub$angle,
                                      horizontal=it_sub$horizontal,
                                      row_ids=it_sub$.__clade_row_id__,
                                      bounds=b_sub)
            bd <- build_cladebar_df(trdf=tr_sub,
                                    nodeids=it_sub$node,
                                    offset=it_sub$offset,
                                    align=it_sub$align,
                                    extend=it_sub$extend,
                                    row_ids=it_sub$.__clade_row_id__,
                                    bounds=b_sub)
            td$.__bar_x__ <- bd$x
            td$.__bar_xend__ <- bd$xend
            td$.__bar_y__ <- bd$y
            td$.__bar_yend__ <- bd$yend
            td
        }, group_cols = group_cols)
        keep_bar_cols <- unique(c(".__bar_x__", ".__bar_xend__", ".__bar_y__", ".__bar_yend__",
                                  "angle", ".ggtree_auto_angle", "node", ".__clade_row_id__",
                                  group_cols, ".id", ".panel"))
        bardata <- built_pair[, intersect(keep_bar_cols, colnames(built_pair)), drop = FALSE]
        names(bardata)[match(c(".__bar_x__", ".__bar_xend__", ".__bar_y__", ".__bar_yend__"),
                             names(bardata))] <- c("x", "xend", "y", "yend")
        textdata <- built_pair[, setdiff(colnames(built_pair),
                                         c(".__bar_x__", ".__bar_xend__", ".__bar_y__", ".__bar_yend__")),
                               drop = FALSE]
    }
    if (!is.null(textdata) && any(da_node_label$angle == "auto", na.rm = TRUE)) {
        ## marker for the draw-time angle computation, aligned by .__clade_row_id__
        row_pos <- match(textdata$.__clade_row_id__, da_node_label$.__clade_row_id__)
        textdata$.ggtree_horizontal <- da_node_label$horizontal[row_pos]
    }
    if (!is.null(object$data) && !is.null(object$mapping)){
        drop_cols <- c("x", "xend", "y", "yend", "label", "angle")
        textdata <- .bind_clade_item_attrs(textdata, object$data, drop_cols = drop_cols)
        bardata <- .bind_clade_item_attrs(bardata, object$data, drop_cols = drop_cols)
        object$mapping <- object$mapping[!names(object$mapping) %in% c("node", "label")]
    } else {
        if (!is.null(textdata)) textdata$.__clade_row_id__ <- NULL
        if (!is.null(bardata)) bardata$.__clade_row_id__ <- NULL
    }
    annot_obj <- switch(object$geom,
                        text=build_text_layer(data=textdata, object=object, params=text_params, layout=layout),
                        label=build_text_layer(data=textdata, object=object, params=text_params, layout=layout),
                        image=build_image_layer(data=textdata, object=object, params=image_params),
                        phylopic=build_image_layer(data=textdata, object=object, params=image_params),
                        shadowtext=build_text_layer(data=textdata, object=object, params=text_params, layout=layout),
                       )
    bar_obj <- list()
    bar_obj$data <- bardata
    bar_default_aes <- list(barcolour="black", barcolor="black", barsize=0.5, colour="black", size=0.5, 
                            linetype=1, alpha=NA, inherit.aes=FALSE, show.legend=NA)
    if (layout %in% c("unrooted", "daylight", "equal_angle", "ape", "tree_and_leaf")){
        bar_default_aes <- c(bar_default_aes, list(curvature = .5, ncp = 5))
    }
    bar_obj$mapping <- reset_mapping(defaultm=bar_default_aes, inputm=object$mapping)
    ifelse(is.null(bar_obj$mapping),bar_obj$mapping <- aes(x=!!sym("x"), xend=!!sym("xend"), y=!!sym("y"), yend=!!sym("yend")),
           bar_obj$mapping <- modifyList(bar_obj$mapping, aes(x=!!sym("x"), xend=!!sym("xend"), y=!!sym("y"), yend=!!sym("yend"))))
    bar_dot_params <- reset_dot_params(mapping=bar_obj$mapping, 
                                       defaultp=bar_params, 
                                       default_aes=bar_default_aes,
                                       params=object$params)
    bar_obj <- c(bar_obj, bar_dot_params)
    if (layout %in% c("unrooted", "daylight", "equal_angle", "ape", "tree_and_leaf")){
        bar_obj <- do.call(ggplot2::geom_curve, bar_obj)
    }else{
        bar_obj <- do.call("geom_segment", bar_obj)
    }
    obj <- list(annot_obj, bar_obj)
    ggplot_add(obj, plot, object_name, ...)
}

##' @method ggplot_add hilight
##' @importFrom rlang quo_name
##' @export
ggplot_add.hilight <- function(object, plot, object_name, ...){
    wrapped <- .xy_orig_wrap(ggplot_add.hilight, object, plot, object_name, ...)
    if (!is.null(wrapped)) return(wrapped)
    layout <- get_layout(plot)
    if (!is.character(layout)) layout <- "rectangular"
    if (is.null(object$mapping) && is.null(object$node)){
        abort("mapping and node can't be NULL simultaneously, we can't get the 
              data to be displayed in this layer, please provide a data or subset 
              (we will extract the data from tree data.), or provide node!")
    }
    flag_names <- c("parent", "node", "branch.length", "label", "isTip", "x", "y", "branch", "angle")
    flag_tbl_tree <- all(flag_names %in% names(object$data))
    ## Clade bounds must be computed from the full tree, not from an
    ## annotation data.frame that happens to be a subset carrying the tree
    ## columns.
    if (flag_tbl_tree && nrow(object$data) >= nrow(plot$data)) {
        framedat <- object$data
    } else {
        framedat <- plot$data
    }
    group_cols <- .detect_tree_group_cols(framedat, plot = plot)
    if (!is.null(object$mapping)){
        if (is.null(object$data)){
             if (!is.null(object$mapping$subset)){
                 object$data <- .eval_subset_quosure(plot$data, object$mapping$subset)
                 object$mapping <- modifyList(object$mapping, aes(node=!!sym("node")))
                 object$mapping <- object$mapping[names(object$mapping)!="subset"]
                 clade_node <- as.vector(object$data[["node"]])
             }else{
                 abort("data and aesthetics subset in mapping are NULL simultaneously,
                       we can't get the data to be displayed in this layer, please provide a data or
                       set subset (we will extract the data from tree data.)")
             }
        }else{
             if (is.function(object$data)){
                 object$data <- object$data(plot$data)
                 if (!is.data.frame(object$data)){
                     abort("Data function must return a data.frame")
                 }
             }else{            
                 if (!flag_tbl_tree){
                     node_col <- as_name(object$mapping$node)
                     shared_gcols <- intersect(group_cols, colnames(object$data))
                     join_x <- c(shared_gcols, node_col)
                     samevars <- Reduce(intersect, list(extract_all_aes_var(object$mapping),
                                                        setdiff(colnames(plot$data), unique(c(group_cols, "node"))),
                                                        setdiff(colnames(object$data), join_x)))
                     object$data <- .merge_clade_userdata(object$data, plot$data,
                                                          node_col = node_col,
                                                          group_cols = group_cols)
                     if (length(samevars) > 0){
                         cli_alert_warning(text=c('The "', paste(samevars, collapse=", ") ,'" has(have) been found in tree data. You might need to 
                                      rename the variable(s) in the data of "geom_hilight" to avoid this warning!'),
                                      wrap = TRUE
                                     )
                         object$mapping <- remapping(mapping=object$mapping, samevars=samevars)
                     }
                 }
             }
             if (!is.null(object$mapping$subset)){
                 object$data <- .eval_subset_quosure(object$data, object$mapping$subset)
                 object$mapping <- object$mapping[names(object$mapping)!="subset"]
             }
             clade_node <- as.vector(object$data[[as_name(object$mapping$node)]])
        }
    }else{
        clade_node <- object$node
    }

    if (length(clade_node) == 0L) {
        return(plot)
    }
    hi_items <- data.frame(node = clade_node, stringsAsFactors = FALSE)
    if (!is.null(object$data) && is.data.frame(object$data)) {
        for (gc in intersect(group_cols, colnames(object$data))) {
            hi_items[[gc]] <- object$data[[gc]]
        }
    }
    hi_items <- .prepare_multitree_clade_items(framedat, hi_items,
                                               group_cols = group_cols, plot = plot)

    use_encircle <- if (layout %in% c("unrooted", "daylight", "equal_angle", "ape", "tree_and_leaf")) {
        object$type %in% c("auto", "encircle")
    } else {
        identical(object$type, "encircle")
    }

    data <- .partition_clade_build(framedat, hi_items, function(tr_sub, it_sub) {
        if (use_encircle) {
            build_cladeids_df(trdf = tr_sub, nodeids = it_sub$node, row_ids = it_sub$.__clade_row_id__)
        } else {
            build_cladeids_df2(trdf = tr_sub, nodeids = it_sub$node, row_ids = it_sub$.__clade_row_id__)
        }
    }, group_cols = group_cols)

    if (!is.null(object$data) && !is.null(object$mapping)){
        node_var <- as_name(object$mapping$node)
        drop_cols <- if (flag_tbl_tree) setdiff(flag_names, node_var) else character()
        data <- .bind_clade_item_attrs(data, object$data, drop_cols = drop_cols)
        if (!is.null(data)) {
            data[[node_var]] <- as.vector(data$clade_root_node)
        }
        object$data <- data
        object$mapping <- object$mapping[!names(object$mapping) %in% c("node")]
    }else{
        if (!is.null(data)) data$.__clade_row_id__ <- NULL
        object$data <- data
    }
    if (layout %in% c("unrooted", "daylight", "equal_angle", "ape", "tree_and_leaf")){
        ly <- switch(object$type,
                     auto = choose_hilight_layer(object = object, type = "encircle"),
                     rect = choose_hilight_layer(object = object, type = "rect"),
                     encircle = choose_hilight_layer(object = object, type = "encircle"),
                     gradient = choose_hilight_layer(object = object, type = "gradient"),
                     roundrect = choose_hilight_layer(object = object, type = "roundrect")
                  )
    }else{
        ly <- switch(object$type,
                     auto = choose_hilight_layer(object = object, type = "rect"),
                     rect = choose_hilight_layer(object = object, type = "rect"),
                     encircle = choose_hilight_layer(object = object, type = "encircle"),
                     gradient = choose_hilight_layer(object = object, type = "gradient"),
                     roundrect = choose_hilight_layer(object = object, type = "roundrect")	 
                  )
    }
    plot <- ggplot_add(ly, plot, object_name, ...)
    if (object$to.bottom){
        idx <- length(plot$layers)
        plot$layers <- c(plot$layers[idx], plot$layers[-idx])
    }
    plot    
}


##' @method ggplot_add striplabel
##' @export
ggplot_add.striplabel <- function(object, plot, object_name, ...) {
    d <- plot$data
    group_cols <- .detect_tree_group_cols(d, plot = plot)
    taxa_present_in <- function(tr_slice, tx) {
        if (is.numeric(tx)) all(tx %in% tr_slice$node) else all(as.character(tx) %in% as.character(tr_slice$label))
    }

    build_strip_slices <- function(off_val) {
        if (length(group_cols) == 0L) {
            if (!taxa_present_in(d, c(object$taxa1, object$taxa2))) {
                bad <- c(object$taxa1, object$taxa2)[
                    !vapply(c(object$taxa1, object$taxa2),
                            function(x) taxa_present_in(d, x), logical(1))]
                abort(paste0("The taxa id: ", paste(bad, collapse=", "),
                             " can not be found in tree data."))
            }
            res <- get_striplabel_position(d, object$taxa1, object$taxa2,
                                           off_val, object$align,
                                           object$extend, adjustRatio = 1.02)
            return(.attach_tree_panel_cols(res, d, group_cols))
        }
        gkey <- .tree_group_key(d, group_cols)
        parts <- list()
        for (gk in unique(gkey)) {
            tr_sub <- d[gkey == gk, , drop = FALSE]
            if (taxa_present_in(tr_sub, c(object$taxa1, object$taxa2))) {
                res_k <- get_striplabel_position(tr_sub, object$taxa1, object$taxa2,
                                                 off_val, object$align,
                                                 object$extend, adjustRatio = 1.02)
                res_k <- .attach_tree_panel_cols(res_k, tr_sub, group_cols)
                parts[[length(parts) + 1L]] <- res_k
            }
        }
        if (!length(parts)) {
            abort("ERROR: Requested taxa pair does not co-occur within any single tree.")
        }
        do.call("rbind", parts)
    }

    strip_df <- build_strip_slices(object$offset)
    ly_bar <- geom_segment(aes(x = !!sym("x"), xend = !!sym("xend"),
                                y = !!sym("y"), yend = !!sym("yend")),
                           data = strip_df, linewidth = object$barsize,
                           color = object$color, inherit.aes = FALSE)

    if (is.null(object$label) || is.na(object$label)) {
        return(ggplot_add(ly_bar, plot, object_name, ...))
    }

    strip_text_df <- build_strip_slices(object$offset + object$offset.text)
    strip_text_df$y <- 0.5 * (strip_text_df$y + strip_text_df$yend)
    strip_text_df$label <- object$label

    ## `angle = "auto"` is resolved at draw time from the geometry (see
    ## cladelabel_set_angle()), like geom_cladelab(); the angle column is only
    ## a placeholder for those rows. #629
    horizontal <- object$params$horizontal
    horizontal <- if (is.null(horizontal)) TRUE else horizontal
    auto_angle <- is.character(object$angle) && length(object$angle) == 1L &&
                  object$angle == "auto"
    strip_text_df$angle <- if (auto_angle) 0 else object$angle
    if (auto_angle) {
        strip_text_df$.ggtree_auto_angle <- 0
        strip_text_df$.ggtree_horizontal <- horizontal
    }

    if(object$geom == 'text') {
        ly_text <- geom_text(aes(x = !!sym("x"), y = !!sym("y"),
                                 label = !!sym("label"), angle = !!sym("angle")),
                             data = strip_text_df, size = object$fontsize,
                             family = object$family,
                             hjust = object$hjust, parse = object$parse,
                             color = object$color, inherit.aes = FALSE
                             )
    } else {
        ly_text <- geom_label(aes(x = !!sym("x"), y = !!sym("y"),
                                  label = !!sym("label"), angle = !!sym("angle")),
                              data = strip_text_df, size = object$fontsize,
                              family = object$family,
                              hjust = object$hjust, parse = object$parse,
                              color = object$color, fill = object$fill, inherit.aes = FALSE
                              )
    }
    if (auto_angle) {
        ly_text$mapping <- modifyList(ly_text$mapping,
                                      aes(.ggtree_auto_angle = .ggtree_auto_angle,
                                          .ggtree_horizontal = .ggtree_horizontal))
        ly_text$geom <- cladelabel_geom(ly_text$geom, flip = horizontal)
    }

    ggplot_add(list(ly_bar, ly_text), plot, object_name, ...)
}

##' @method ggplot_add striplab
##' @export
ggplot_add.striplab <- function(object, plot, object_name, ...){
    layout <- get_layout(plot) 
    if (is.null(object$data) && is.null(object$taxa1) && is.null(object$taxa2) && is.null(object$label)){
        abort("data and taxa1, taxa2, label can't be NULL simultaneously!")
    }
    group_cols <- .detect_tree_group_cols(plot$data, plot = plot)
    if (!is.null(object$data)){
        if (is.null(object$mapping) || 
            is.null(object$mapping$taxa1) || 
            is.null(object$mapping$taxa2) || 
            is.null(object$mapping$label)){
            abort("when data is provided, the mapping also should be provided, 
                  and taxa1, taxa2, label are required aesthetics.")
        }else{
            if (!is.null(object$mapping$subset)){
                object$data <- .eval_subset_quosure(object$data, object$mapping$subset)
                object$mapping <- object$mapping[names(object$mapping)!="subset"]
            }
            da_taxa_label <- data.frame(
                taxa1 = as.vector(object$data[[as_name(object$mapping$taxa1)]]),
                taxa2 = as.vector(object$data[[as_name(object$mapping$taxa2)]]),
                label = as.vector(object$data[[as_name(object$mapping$label)]]),
                stringsAsFactors = FALSE
            )
            for (gc in intersect(group_cols, colnames(object$data))) {
                da_taxa_label[[gc]] <- object$data[[gc]]
            }
        }
    }else{
        da_taxa_label <- data.frame(taxa1 = object$taxa1, taxa2 = object$taxa2, label = object$label,
                                    stringsAsFactors = FALSE)
    }    

    default_raw_aes <- list(offset=0, offset.text=0, align=TRUE, angle=0, extend=0, horizontal=TRUE)
    default_raw_aes <- reset_params(defaultp=default_raw_aes, inputp=object$params, type="other")
    bar_params <- list(barsize=0.5, barcolour = "black")
    bar_params <- reset_params(defaultp=bar_params, inputp=object$params, type="bar")
    text_params <- list(fontsize= 3.88, family = "sans", textcolour="black", hjust=0)
    text_params <- reset_params(defaultp=text_params, inputp=object$params, type="text")
    image_params <- list(imagesize=0.05, alpha=0.8, imagecolour=NULL)
    image_params <- reset_params(defaultp=image_params, inputp=object$params, type="image")
    da_taxa_label <- transform_df(data = da_taxa_label, object = object, default_aes = default_raw_aes)
    object$mapping <- object$mapping[!names(object$mapping)%in%names(default_raw_aes)]
    object$params <- object$params[!names(object$params) %in% c("angle", "size", "color", "colour", "hjust")]

    if (nrow(da_taxa_label) == 0L) {
        return(plot)
    }
    da_taxa_label$.__clade_row_id__ <- seq_len(nrow(da_taxa_label))

    check_taxa_valid <- function(tx_vec, tr_df) {
        if (is.numeric(tx_vec)) {
            tx_vec %in% tr_df$node
        } else {
            as.character(tx_vec) %in% as.character(tr_df$label) |
                suppressWarnings(!is.na(as.numeric(tx_vec)) & as.numeric(tx_vec) %in% tr_df$node)
        }
    }
    ok1 <- check_taxa_valid(da_taxa_label$taxa1, plot$data)
    ok2 <- check_taxa_valid(da_taxa_label$taxa2, plot$data)
    if (any(!ok1) || any(!ok2)){
        bad <- unique(c(as.character(da_taxa_label$taxa1[!ok1]),
                        as.character(da_taxa_label$taxa2[!ok2])))
        abort(paste0("ERROR: The taxa id: ", paste(bad, collapse='; ')," can not be found in tree data."))
    }

    if (length(group_cols) > 0L) {
        da_taxa_label <- .expand_tree_items(
            da_taxa_label, plot$data, group_cols,
            pair_match = function(tree) {
                check_taxa_valid(da_taxa_label$taxa1, tree) &
                    check_taxa_valid(da_taxa_label$taxa2, tree)
            }
        )
    }

    textdata <- .partition_clade_build(plot$data, da_taxa_label, function(tr_sub, it_sub) {
        build_striplabel_df(trdf = tr_sub,
                            taxa1 = it_sub$taxa1,
                            taxa2 = it_sub$taxa2,
                            label = it_sub$label,
                            offset = it_sub$offset.text,
                            align = it_sub$align,
                            angle = it_sub$angle,
                            horizontal = it_sub$horizontal,
                            row_ids = it_sub$.__clade_row_id__)
    }, group_cols = group_cols)
    bardata <- .partition_clade_build(plot$data, da_taxa_label, function(tr_sub, it_sub) {
        build_stripbar_df(trdf = tr_sub,
                          taxa1 = it_sub$taxa1,
                          taxa2 = it_sub$taxa2,
                          offset = it_sub$offset,
                          align = it_sub$align,
                          extend = it_sub$extend,
                          row_ids = it_sub$.__clade_row_id__)
    }, group_cols = group_cols)

    if (!is.null(textdata) && any(da_taxa_label$angle == "auto", na.rm = TRUE)) {
        row_pos <- match(textdata$.__clade_row_id__, da_taxa_label$.__clade_row_id__)
        textdata$.ggtree_horizontal <- da_taxa_label$horizontal[row_pos]
    }

    if (!is.null(object$data) && !is.null(object$mapping)){
        drop_cols <- c("x", "xend", "y", "yend", "label", "angle", "taxa1", "taxa2")
        textdata <- .bind_clade_item_attrs(textdata, object$data, drop_cols = drop_cols)
        bardata <- .bind_clade_item_attrs(bardata, object$data, drop_cols = drop_cols)
        object$mapping <- object$mapping[!names(object$mapping) %in% c("taxa1", "taxa2", "node", "label")]
    } else {
        if (!is.null(textdata)) textdata$.__clade_row_id__ <- NULL
        if (!is.null(bardata)) bardata$.__clade_row_id__ <- NULL
    }
    annot_obj <- switch(object$geom,
                        text = build_text_layer(data=textdata, object=object, params=text_params, layout=layout),
                        label = build_text_layer(data=textdata, object=object, params=text_params, layout=layout),
                        image = build_image_layer(data=textdata, object=object, params=image_params),
                        phylopic = build_image_layer(data=textdata, object=object, params=image_params),
                        shadowtext = build_text_layer(data=textdata, object=object, params=text_params, layout=layout),
                       )
    bar_obj <- list()
    bar_obj$data <- bardata
    bar_default_aes <- list(barcolour="black", barcolor="black", barsize=0.5, colour="black", size=0.5,
                            linetype=1, alpha=NA, inherit.aes=FALSE, show.legend=NA)
    bar_obj$mapping <- reset_mapping(defaultm=bar_default_aes, inputm=object$mapping)
    ifelse(is.null(bar_obj$mapping),
           bar_obj$mapping <- aes(x=!!sym("x"), xend=!!sym("xend"), y=!!sym("y"), yend=!!sym("yend")), 
           bar_obj$mapping <- modifyList(bar_obj$mapping, aes(x=!!sym("x"), xend=!!sym("xend"), y=!!sym("y"), yend=!!sym("yend"))))    
    bar_dot_params <- reset_dot_params(mapping=bar_obj$mapping,
                                       defaultp=bar_params,
                                       default_aes=bar_default_aes,
                                       params=object$params)
    bar_obj <- c(bar_obj, bar_dot_params)
    bar_obj <- do.call("geom_segment", bar_obj)
    obj <- list(annot_obj, bar_obj)
    ggplot_add(obj, plot, object_name, ...)
}

##' @importFrom ggplot2 scale_x_continuous
##' @importFrom ggplot2 scale_x_date
##' @method ggplot_add scale_ggtree
##' @export
ggplot_add.scale_ggtree <- function(object, plot, object_name, ...) {
    mrsd <- get0("mrsd", envir = plot$plot_env, inherits = FALSE)
    if (!is.null(mrsd) && inherits(plot$data$x, "Date")) {
        x <- Date2decimal(plot$data$x)
    } else {
        x <- plot$data$x
    }

    breaks <- object$breaks
    labels <- object$labels

    if (length(breaks) == 0) {
        breaks <- graphics::hist(x, breaks=5, plot=FALSE)$breaks
    }
    m <- attr(plot, "data_axis")
    if (is.null(m)) m <- attr(plot, "mapping")
    if (!is.null(m) && !all(c("from", "to") %in% names(m))) m <- NULL

    if (!is.null(m)) {
        to <- m$to
        if (!is.null(mrsd) && inherits(to, "Date")) {
            to <- Date2decimal(to)
        }
        idx <- which(vapply(breaks, function(b) any(b > to), logical(1)))
        if (length(idx)) {
            breaks <- breaks[-idx]
        }
    } else {
        to <- numeric(0)
    }

    if (length(labels) == 0) {
        labels <- breaks
    }

    if (length(breaks) != length(labels)) {
        stop("breaks and labels should be in equal length.")
    }

    if (!is.null(m)) {
        breaks <- c(breaks, to)
        labels <- c(labels, gsub("\\.", "", as.character(m$from)))
    }

    if (!is.null(mrsd) && inherits(plot$data$x, "Date")) {
        obj <- scale_x_date(breaks=decimal2Date(breaks), labels)
    } else {
        obj <- scale_x_continuous(breaks=breaks, labels=labels)
    }
    ggplot_add(obj, plot, object_name, ...)
}

##' @importFrom rlang abort as_name
##' @export
ggplot_add.taxalink <- function(object, plot, object_name, ...){
    #layout <- get("layout", envir = plot$plot_env)
    layout <- get_layout(plot)
    if (object$outward=="auto"){
       if(layout=="inward_circular"){
           object$outward <- FALSE
       }else{
           object$outward <- TRUE
       }
    }
    if (is.null(object$data) && is.null(object$taxa1) && is.null(object$taxa2)){
        abort("data and taxa1, taxa2 can't be NULL simultaneously!")
    }
    if (!is.null(object$data)){
        if (is.null(object$mapping) || is.null(object$mapping$taxa1) || is.null(object$mapping$taxa2)){
            abort("when data is provided, the mapping also should be provided, and taxa1, taxa2 are required aesthetics.")
        }else{
            taxa1 <- as.vector(object$data[[as_name(object$mapping$taxa1)]])
            taxa2 <- as.vector(object$data[[as_name(object$mapping$taxa2)]])
        }
    }else{
        taxa1 <- as.vector(object$taxa1)
        taxa2 <- as.vector(object$taxa2)
    }
    d_all <- plot$data
    multi <- ".id" %in% names(d_all) && length(unique(d_all$.id)) > 1L
    if (multi) {
        rows <- list()
        for (id in unique(d_all$.id)) {
            sub <- d_all[d_all$.id == id, , drop = FALSE]
            sub_tree <- structure(as.data.frame(sub),
                                  class = c("tbl_tree", class(as.data.frame(sub))))
            n1 <- taxa2node(sub_tree, taxa1)
            n2 <- taxa2node(sub_tree, taxa2)
            if (any(is.na(n1)) || any(is.na(n2)) ||
                !all(n1 %in% sub$node) || !all(n2 %in% sub$node)) {
                missingtaxa <- c(taxa1[is.na(n1) | !n1 %in% sub$node],
                                 taxa2[is.na(n2) | !n2 %in% sub$node])
                abort(paste0("The taxa: ", paste(unique(missingtaxa), collapse=", "),
                             " can not be found."))
            }
            i1 <- match(n1, sub$node); i2 <- match(n2, sub$node)
            if (!is.null(object$offset)) {
                tmpshift <- object$offset * (max(sub$x, na.rm=TRUE) - min(sub$x, na.rm=TRUE))
            } else tmpshift <- 0
            rows[[length(rows) + 1L]] <- data.frame(
                x = sub$x[i1] + tmpshift, xend = sub$x[i2] + tmpshift,
                y = sub$y[i1], yend = sub$y[i2],
                .id = sub$.id[1], stringsAsFactors = FALSE)
        }
        dat <- do.call(rbind, rows)
    } else {
        node1 <- taxa2node(d_all, taxa1)
        node2 <- taxa2node(d_all, taxa2)
        bad1 <- is.na(node1) | !node1 %in% d_all$node
        bad2 <- is.na(node2) | !node2 %in% d_all$node
        if (any(bad1) || any(bad2)){
            missingtaxa <- c(taxa1[bad1], taxa2[bad2])
            abort(paste0("The taxa: ", paste(missingtaxa, collapse=", "), " can not be found."))
        }
        i1 <- match(node1, d_all$node); i2 <- match(node2, d_all$node)
        x <- d_all$x
        y <- d_all$y
        if (!is.null(object$offset)){
            tmpshift <- object$offset * (max(x, na.rm=TRUE)-min(x, na.rm=TRUE))
            dat <- data.frame(x    = x[i1] + tmpshift,
                              xend = x[i2] + tmpshift,
                              y    = y[i1],
                              yend = y[i2])
        }else{
            dat <- data.frame(x    = x[i1],
                              xend = x[i2],
                              y    = y[i1],
                              yend = y[i2])
        }
    }
    if (!is.null(object$data) && !is.null(object$mapping)){
        object$data <- cbind(object$data, dat)
        object$mapping <- object$mapping[!names(object$mapping) %in% c("taxa1", "taxa2")]
        object$mapping <- modifyList(object$mapping, aes(x=!!sym("x"), y=!!sym("y"), xend=!!sym("xend"), yend=!!sym("yend")))
    }else{
        object$data <- dat
        object$mapping <- aes(x=!!sym("x"), y=!!sym("y"), xend=!!sym("xend"), yend=!!sym("yend"))
    }
    params <- c(list(data=object$data, mapping=object$mapping, outward=object$outward), object$params)
    if (inherits(plot$coordinates, "CoordSpiral")) {
        ## a curved link does not survive the multi-turn mapping: its bezier is
        ## built from the wrapped angular difference. On a spiral the link is a
        ## plain segment, which ggplot2 subdivides into the spiral arc.
        params <- params[!names(params) %in% c("outward", "angle", "ncp",
                                               "curvature", "hratio",
                                               "curveangle", "square")]
        obj <- do.call(ggplot2::geom_segment, params)
    } else {
        obj <- do.call("geom_curvelink_interactive", params)
    }
    ggplot_add(obj, plot, object_name, ...)
}

