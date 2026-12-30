##' Relabel column strips, or row strips when there are no column facets.
##'
##' 
##' @title facet_labeller
##' @param p ggplot or ggtree object
##' @param label named character vector mapping original facet values to new labels before strip formatting
##' @return ggplot object
##' @importFrom ggplot2 as_labeller
##' @export
##' @author Guangchuang Yu
facet_labeller <- function(p, label) {
    params <- p$facet$params
    if (!length(params$cols) && !length(params$rows) && !length(params$facets))
        return(p)

    lbs <- attr(p, "facet_labels")
    label <- label[!is.na(names(label)) & nzchar(names(label))]
    if (!length(label)) return(p)
    lbs[names(label)] <- as.character(label)

    ## Work on the evaluated strip values, including layer-only and computed
    ## facets. Keep the original formatter and avoid chaining replacements.
    original <- params$labeller
    if (!is.null(attr(original, "ggtree_original")))
        original <- attr(original, "ggtree_original")
    columns_only <- length(params$cols) > 0L
    relabel <- function(labels) {
        if (columns_only && identical(attr(labels, "type"), "rows"))
            return(ggplot2::label_value(labels))
        for (i in seq_along(labels)) {
            values <- as.character(labels[[i]])
            key <- match(values, names(lbs))
            hit <- !is.na(key)
            if (any(hit)) {
                values[hit] <- lbs[key[hit]]
                labels[[i]] <- values
            }
        }
        original(labels)
    }
    class(relabel) <- "labeller"
    attr(relabel, "ggtree_original") <- original
    params$labeller <- relabel
    ## Facets are shared ggproto environments. Override only this plot's params.
    parent <- p$facet
    p$facet <- ggplot2::ggproto(NULL, parent, params = params)
    attr(p, "facet_labels") <- lbs
    p
}

##' set relative widths (for column only) of facet plots
##'
##' 
##' @title facet_widths
##' @param p ggplot or ggtree object
##' @param widths relative widths of facet panels
##' @return ggplot object by redrawing the figure (not a modified version of input object)
##' @author Guangchuang Yu
##' @export
##' @importFrom ggplot2 ggplot_gtable
##' @importFrom rlang check_installed
facet_widths <- function(p, widths) {
    if (!is.null(names(widths))) {
        ## if (is.ggtree(p) && !is.null(names(widths))) {
        ## .panel <- levels(p$data$.panel)
        .panel <- panel_col_levels(p)
        w <- rep(1, length=length(.panel))
        names(w) <- .panel
        w[names(widths)] <- widths
        widths <- w
    }
    gt  <- ggplot_gtable(ggplot_build(p))
    ## for(i in seq_along(widths)) {
    ##     j <- gt$layout$l[grep(paste0('panel-1-', i), gt$layout$name)]
    ##     gt$widths[j] = widths[i] * gt$widths[j]
    ## }
    ## j <- gt$layout$l[grep('panel-', gt$layout$name)]
    ## issue: https://github.com/YuLab-SMU/ggtree/issues/459
    j <- gt$layout$l[grep('panel-1-', gt$layout$name)]    
    gt$widths[j] <- gt$widths[j] * widths
    check_installed('ggplotify', 'for `facet_widths()`.')
    return(ggplotify::as.ggplot(gt))
}

panel_col_var <- function(p) {
    m <- p$facet$params$cols[[1]]
    if (is.null(m) && !is.null(p$facet$params$facets)) {
        m <- p$facet$params$facets[[1]]
    }
    if (is.null(m))
        return(NULL)

    # Collapse multi-line quo_text output so long factor(..., levels = ...) expressions
    # do not wrap at 60 characters.
    txt <- paste(rlang::quo_text(m, width = 500L), collapse = " ")
    txt |>
        sub(",.*", "", x = _) |>
        sub(".*\\(", "", x = _) |>
        sub("\\).*", "", x = _) |>
        sub("\\.data\\$", "", x = _) |>
        trimws()
}

panel_col_levels <- function(p) {
    levels(p$data[[panel_col_var(p)]])
}

##' @importFrom ggplot2 facet_grid vars
##' @importFrom rlang .data
add_panel <- function(p, panel, align = c("y", "x")) {
    align <- match.arg(align)
    prev_lbs <- attr(p, "facet_labels")
    df <- p$data
    if (is.null(df[[".panel"]])) {
        df[[".panel"]] <- factor(rep("Tree", nrow(df)))
    }
    if (!panel %in% levels(df$.panel)) {
        levels(df$.panel) <- c(levels(df$.panel), panel)
    }
    lv_now <- levels(df$.panel)
    p$data <- df
    p <- .add_panel_for_another_layers(p, panel)

    lab_arg <- "label_value"
    if (!is.null(prev_lbs)) {
        lbs_merged <- stats::setNames(lv_now, lv_now)
        keep_prev <- intersect(names(prev_lbs), lv_now)
        lbs_merged[keep_prev] <- prev_lbs[keep_prev]
        lab_arg <- as_labeller(lbs_merged)
    }

    ## Fixed-aspect coordinates (e.g. unrooted trees) cannot use
    ## independent position scales. Keep their coordinate system intact.
    scales <- if (!p$coordinates$is_free()) {
        "fixed"
    } else if (align == "y") {
        "free_x"
    } else {
        "free_y"
    }
    res <- if (align == "y") {
        p + .tree_facet_grid(cols = vars(factor(.data$.panel, levels = lv_now)),
                       scales = scales, labeller = lab_arg)
    } else {
        p + .tree_facet_grid(rows = vars(factor(.data$.panel, levels = lv_now)),
                       scales = scales, labeller = lab_arg)
    }
    if (!is.null(prev_lbs)) {
        attr(res, "facet_labels") <- lbs_merged
    }
    res
}


.add_panel_for_another_layers <- function(p, panel){
    flag <- rep(TRUE, length(p$layers))
    if (!is.null(names(p$layers))) flag <- !grepl("^stat_tree", names(p$layers))
    if (any(flag)){
        p <- .add_panel_to_data(p, which(flag), panel)
    }
    return(p)
}


## ggplot2 computes geom widths across split(PANEL, drop = FALSE).
## An unused factor level contributes a spurious resolution of one.
## Use actual integer panel IDs during computation (droplevels would
## renumber them), then restore the layout factor before drawing.
.tree_facet_grid <- function(...) {
    grid <- facet_grid(...)
    ggplot2::ggproto(NULL, grid,
        map_data = function(data, layout, params) {
            data <- ggplot2::FacetGrid$map_data(data, layout, params)
            if (is.factor(data$PANEL)) data$PANEL <- as.integer(data$PANEL)
            data
        },
        finish_data = function(data, layout, x_scales, y_scales, params) {
            if (length(data$PANEL)) {
                data$PANEL <- layout$PANEL[match(data$PANEL, layout$PANEL)]
            }
            data
        }
    )
}

.add_panel_to_data <- function(p, index, panel){
    for (idx in index) {
        ly <- p$layers[[idx]]
        lys_data <- ly$data
        if (is.data.frame(lys_data)) {
            if (is.null(lys_data[[".panel"]])) {
                lys_data[[".panel"]] <- factor(rep("Tree", nrow(lys_data)))
            }
            if (!panel %in% levels(lys_data$.panel)) {
                levels(lys_data$.panel) <- c(levels(lys_data$.panel), panel)
            }
            ## Keep layer-local fields available without mutating the source.
            fields <- as.list(ly, inherit = FALSE)
            fields$data <- lys_data
            ly_clone <- do.call(ggplot2::ggproto, c(list(NULL, ly), fields), quote = TRUE)
            p$layers[[idx]] <- ly_clone
        }
    }
    return(p)
}
