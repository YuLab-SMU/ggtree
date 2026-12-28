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
    has_panel_col <- is.data.frame(p$data) && !is.null(p$data[[".panel"]])
    lbs_orig <- if (has_panel_col) {
        if (is.factor(p$data$.panel)) levels(p$data$.panel) else unique(as.character(p$data$.panel))
    } else {
        panel_col_levels(p)
    }
    if (is.null(lbs_orig) || length(lbs_orig) == 0L) {
        return(p)
    }
    prev_lbs <- attr(p, "facet_labels")
    lbs <- stats::setNames(lbs_orig, lbs_orig)
    if (!is.null(prev_lbs)) {
        keep_prev <- intersect(names(prev_lbs), lbs_orig)
        lbs[keep_prev] <- prev_lbs[keep_prev]
    }
    label <- label[names(label) %in% lbs_orig]
    lbs[names(label)] <- label

    safe_labeller <- as_labeller(function(x) {
        chr <- as.character(x)
        hit <- match(chr, names(lbs))
        ifelse(is.na(hit), chr, unname(lbs[hit]))
    })

    is_row_facet <- !is.null(p$facet$params$rows) &&
        length(p$facet$params$rows) > 0L &&
        (is.null(p$facet$params$cols) || length(p$facet$params$cols) == 0L)

    if (has_panel_col) {
        res <- if (is_row_facet) {
            p + facet_grid(rows = vars(factor(.data$.panel, levels = lbs_orig)),
                           scales = "free_y", labeller = safe_labeller)
        } else {
            p + facet_grid(cols = vars(factor(.data$.panel, levels = lbs_orig)),
                           scales = "free_x", labeller = safe_labeller)
        }
        attr(res, "facet_labels") <- lbs
        return(res)
    }

    sc_mode <- if (isTRUE(p$facet$params$free$x) && isTRUE(p$facet$params$free$y)) {
        "free"
    } else if (isTRUE(p$facet$params$free$x)) {
        "free_x"
    } else if (isTRUE(p$facet$params$free$y)) {
        "free_y"
    } else {
        "fixed"
    }
    res <- if (inherits(p$facet, "FacetWrap")) {
        p + ggplot2::facet_wrap(
            facets = p$facet$params$facets,
            nrow = p$facet$params$nrow,
            ncol = p$facet$params$ncol,
            scales = sc_mode,
            labeller = safe_labeller
        )
    } else {
        p + facet_grid(
            rows = p$facet$params$rows,
            cols = p$facet$params$cols,
            scales = sc_mode,
            labeller = safe_labeller
        )
    }
    attr(res, "facet_labels") <- lbs
    res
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
    built <- ggplot_build(p)
    gt <- ggplot_gtable(built)
    ## ggplot2 < 3.5 named grid panels `panel-<ROW>-<COL>`, whereas ggplot2 >= 3.5 / 4.0
    ## names them `panel-<COL>-<ROW>` (#685). Unique sorted gtable `l` positions of all
    ## `panel-*` cells give the exact left-to-right facet column indices across all
    ## ggplot2 versions, multi-row facet_grid, and facet_wrap layouts.
    panel_idx <- grep("^panel(-[0-9]+)+$", gt$layout$name)
    j <- sort(unique(gt$layout$l[panel_idx]))
    if (length(j) == 0L) {
        stop("No facet panel columns found in plot gtable.", call. = FALSE)
    }

    if (!is.null(names(widths))) {
        lay <- built$layout$layout
        if (inherits(p$facet, "FacetWrap") && !is.null(lay) &&
                "ROW" %in% names(lay) && max(lay$ROW) > 1L) {
            stop("Named `widths` cannot target individual panels of a multi-row `facet_wrap()` ",
                 "where multiple panels share a column; pass an unnamed numeric vector of length ",
                 length(j), ".", call. = FALSE)
        }
        .panel <- panel_col_levels(p)
        ## Fall back to built$layout$layout when p$data is empty (layer-only data)
        ## or when faceting uses a computed expression (e.g. `facet_grid(~ paste0("G", cyl))`)
        if (is.null(.panel) || length(.panel) != length(j)) {
            f_cols <- setdiff(names(lay), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))
            if (!is.null(lay) && "COL" %in% names(lay) && length(f_cols) > 0L) {
                cols_seq <- sort(unique(lay$COL))
                for (fc in rev(f_cols)) {
                    per_col <- lapply(cols_seq, function(cid) unique(as.character(lay[[fc]][lay$COL == cid])))
                    if (all(lengths(per_col) == 1L) && length(unique(unlist(per_col))) == length(j)) {
                        .panel <- unlist(per_col, use.names = FALSE)
                        break
                    }
                }
            }
        }
        if (!is.null(.panel) && length(.panel) == length(j)) {
            unknown_nms <- setdiff(names(widths), .panel)
            if (length(unknown_nms) > 0L) {
                warning("Unknown facet panel name(s) in `widths` ignored: ",
                        paste(unknown_nms, collapse = ", "), call. = FALSE)
            }
            w <- rep(1, length = length(.panel))
            names(w) <- .panel
            hit <- intersect(names(widths), .panel)
            w[hit] <- widths[hit]
            widths <- unname(w)
        } else {
            widths <- unname(widths)
        }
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
    if (is.null(v) || !is.data.frame(p$data) || !v %in% names(p$data)) {
        return(if (is.data.frame(p$data)) levels(p$data$.panel) else NULL)
    }
    col <- p$data[[v]]
    lv <- levels(col)
    if (!is.null(lv)) lv else as.character(sort(unique(col)))
}

##' @importFrom ggplot2 facet_grid vars
##' @importFrom rlang .data
add_panel <- function(p, panel, align = c("y", "x")) {
    align <- match.arg(align)
    prev_lbs <- attr(p, "facet_labels")
    df <- p$data
    if (is.null(df[[".panel"]])) {
        df[[".panel"]] <- factor("Tree")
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

    res <- if (align == "y") {
        p + facet_grid(cols = vars(factor(.data$.panel, levels = lv_now)),
                       scales = "free_x", labeller = lab_arg)
    } else {
        p + facet_grid(rows = vars(factor(.data$.panel, levels = lv_now)),
                       scales = "free_y", labeller = lab_arg)
    }
    if (!is.null(prev_lbs)) {
        attr(res, "facet_labels") <- lbs_merged
    }
    res
}


.add_panel_for_another_layers <- function(p, panel){
    flag <- !grepl("^stat_tree", names(p$layers))
    if (any(flag)){
        p <- .add_panel_to_data(p, which(flag), panel)
    }
    return(p)
}


.sanitize_facet_layer <- function(obj) {
    if (is.list(obj) && !is.object(obj)) {
        return(lapply(obj, .sanitize_facet_layer))
    }
    if (!inherits(obj, "LayerInstance")) {
        return(obj)
    }
    ly_clone <- structure(
        list2env(as.list.environment(obj, all.names = TRUE),
                 parent = parent.env(obj)),
        class = class(obj)
    )
    if (!isTRUE(.subset2(ly_clone, ".ggtree_panel_safe"))) {
        orig_inner <- environment(obj$compute_geom_1)$f
        if (is.function(orig_inner)) {
            ly_clone$compute_geom_1 <- function(self, data) {
                if (is.data.frame(data) && nrow(data) > 0L && is.factor(data$PANEL)) {
                    orig_lv <- levels(data$PANEL)
                    if (length(orig_lv) > length(unique(data$PANEL))) {
                        data$PANEL <- droplevels(data$PANEL)
                        res <- orig_inner(data = data, self = self)
                        if (is.data.frame(res) && "PANEL" %in% names(res)) {
                            res$PANEL <- factor(as.character(res$PANEL), levels = orig_lv)
                        }
                        return(res)
                    }
                }
                orig_inner(data = data, self = self)
            }
            ly_clone$.ggtree_panel_safe <- TRUE
        }
    }
    ly_clone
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
            ly_clone <- .sanitize_facet_layer(ly)
            ly_clone$data <- lys_data
            p$layers[[idx]] <- ly_clone
        }
    }
    return(p)
}
