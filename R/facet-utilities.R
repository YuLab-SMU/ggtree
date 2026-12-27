##' function to relable selected panels created by 'geom_facet' or 'facet-plot'
##'
##' 
##' @title facet_labeller
##' @param p facet_plot output
##' @param label new labels of facet panels
##' @return ggplot object
##' @importFrom ggplot2 as_labeller
##' @export
##' @author Guangchuang Yu
facet_labeller <- function(p, label) {
    lbs_orig <- levels(p$data$.panel)
    if (is.null(lbs_orig)) {
        lbs_orig <- panel_col_levels(p)
    }
    lbs <- lbs_orig
    names(lbs) <- lbs
    label <- label[names(label) %in% lbs]
    lbs[names(label)] <- label

    is_row_facet <- !is.null(p$facet$params$rows) &&
        length(p$facet$params$rows) > 0L &&
        (is.null(p$facet$params$cols) || length(p$facet$params$cols) == 0L)

    if (is_row_facet) {
        p + facet_grid(rows = vars(factor(.data$.panel, levels = lbs_orig)),
                       scales = "free_y", labeller = as_labeller(lbs))
    } else {
        p + facet_grid(cols = vars(factor(.data$.panel, levels = lbs_orig)),
                       scales = "free_x", labeller = as_labeller(lbs))
    }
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
    if (!is.numeric(widths) || length(widths) == 0L ||
            any(!is.finite(widths) | widths <= 0)) {
        stop("`widths` must be a vector of positive finite numbers.", call. = FALSE)
    }
    if (!is.null(names(widths))) {
        .panel <- panel_col_levels(p)
        if (!is.null(.panel) && length(.panel) > 0L) {
            w <- rep(1, length = length(.panel))
            names(w) <- .panel
            hit <- intersect(names(widths), .panel)
            w[hit] <- widths[hit]
            widths <- unname(w)
        } else {
            widths <- unname(widths)
        }
    }
    gt <- ggplot_gtable(ggplot_build(p))
    ## ggplot2 < 3.5 named grid panels `panel-<ROW>-<COL>`, whereas ggplot2 >= 3.5 / 4.0
    ## names them `panel-<COL>-<ROW>` (#685). Unique sorted gtable `l` positions of all
    ## `panel-*` cells give the exact left-to-right facet column indices across all
    ## ggplot2 versions, multi-row facet_grid, and facet_wrap layouts.
    panel_idx <- grep("^panel(-[0-9]+)+$", gt$layout$name)
    j <- sort(unique(gt$layout$l[panel_idx]))
    if (length(j) == 0L) {
        stop("No facet panel columns found in plot gtable.", call. = FALSE)
    }
    if (length(widths) != length(j) && length(widths) != 1L) {
        stop("Length of `widths` (", length(widths),
             ") must match the number of facet columns (", length(j), ").",
             call. = FALSE)
    }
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
    v <- panel_col_var(p)
    if (is.null(v) || !v %in% names(p$data)) {
        return(levels(p$data$.panel))
    }
    col <- p$data[[v]]
    lv <- levels(col)
    if (!is.null(lv)) lv else as.character(sort(unique(col)))
}

##' @importFrom ggplot2 facet_grid vars
##' @importFrom rlang .data
add_panel <- function(p, panel, align = c("y", "x")) {
    align <- match.arg(align)
    df <- p$data
    if (is.null(df[[".panel"]])) {
        df[[".panel"]] <- factor("Tree")
    }
    if (!panel %in% levels(df$.panel)) {
        levels(df$.panel) <- c(levels(df$.panel), panel)
    }
    p$data <- df
    p <- .add_panel_for_another_layers(p, panel)
    if (align == "y") {
        p + facet_grid(cols = vars(factor(.data$.panel, levels = levels(df$.panel))),
                       scales = "free_x")
    } else {
        p + facet_grid(rows = vars(factor(.data$.panel, levels = levels(df$.panel))),
                       scales = "free_y")
    }
}


.add_panel_for_another_layers <- function(p, panel){
    flag <- !grepl("^stat_tree", names(p$layers))
    if (any(flag)){
        p <- .add_panel_to_data(p, which(flag), panel)
    }
    return(p)
}


.add_panel_to_data <- function(p, index, panel){
    for (idx in index) {
        ly <- p$layers[[idx]]
        lys_data <- ly$data
        if (is.data.frame(lys_data)) {
            if (is.null(lys_data[[".panel"]])) {
                lys_data[[".panel"]] <- factor("Tree")
            }
            if (!panel %in% levels(lys_data$.panel)) {
                levels(lys_data$.panel) <- c(levels(lys_data$.panel), panel)
            }
            ## Shallow-clone the LayerInstance environment so reusing a base
            ## plot `p0` does not mutate `p0$layers` in place while keeping
            ## direct `.subset2(layer, ...)` fields intact.
            ly_clone <- structure(
                list2env(as.list.environment(ly, all.names = TRUE),
                         parent = parent.env(ly)),
                class = class(ly)
            )
            ly_clone$data <- lys_data
            p$layers[[idx]] <- ly_clone
        }
    }
    return(p)
}
