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
        if (!columns_only || !identical(attr(labels, "type"), "rows")) {
            for (i in seq_along(labels)) {
                values <- as.character(labels[[i]])
                key <- match(values, names(lbs))
                hit <- !is.na(key)
                if (any(hit)) {
                    values[hit] <- lbs[key[hit]]
                    labels[[i]] <- values
                }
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
##' @param widths positive width multipliers in display order. For a single column variable, names can select original facet values. Use unnamed widths for multi-row wraps or multiple column variables.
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
        ## COL reflects the actual display order after evaluation, dropping
        ## unused levels and applying the wrap direction.
        vars <- if (inherits(p$facet, "FacetWrap")) p$facet$params$facets else p$facet$params$cols
        keys <- intersect(names(vars), names(lay))
        if (length(keys) != 1L || length(unique(lay$COL)) != length(j)) {
            stop("Named widths require one facet column variable. Use unnamed widths.", call. = FALSE)
        }
        .panel <- as.character(lay[[keys]][match(sort(unique(lay$COL)), lay$COL)])
        if (anyDuplicated(.panel)) {
            stop("Facet column names must be unique. Use unnamed widths.", call. = FALSE)
        }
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
        p + facet_grid(cols = vars(factor(.data$.panel, levels = lv_now)),
                       scales = scales, labeller = lab_arg)
    } else {
        p + facet_grid(rows = vars(factor(.data$.panel, levels = lv_now)),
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
                lys_data[[".panel"]] <- factor(rep("Tree", nrow(lys_data)))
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
