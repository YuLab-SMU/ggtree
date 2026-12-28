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
    is_row_facet <- length(p$facet$params$rows) > 0L &&
        length(p$facet$params$cols) == 0L
    has_panel_col <- !is.null(p$data[[".panel"]])

    lbs <- if (has_panel_col) {
        if (is.factor(p$data$.panel)) levels(p$data$.panel) else unique(as.character(p$data$.panel))
    } else {
        panel_col_levels(p)
    }
    if (is.null(lbs) || length(lbs) == 0L) {
        return(p)
    }
    names(lbs) <- lbs
    label <- label[names(label) %in% lbs]
    lbs[names(label)] <- label
    safe_labeller <- as_labeller(function(x) {
        chr <- as.character(x)
        hit <- match(chr, names(lbs))
        ifelse(is.na(hit), chr, unname(lbs[hit]))
    })

    if (has_panel_col) {
        lvls <- if (is.factor(p$data$.panel)) levels(p$data$.panel) else names(lbs)
        if (is_row_facet) {
            return(p + facet_grid(
                rows = vars(factor(.data$.panel, levels = lvls)),
                scales = "free_y",
                labeller = safe_labeller
            ))
        }
        return(p + facet_grid(
            cols = vars(factor(.data$.panel, levels = lvls)),
            scales = "free_x",
            labeller = safe_labeller
        ))
    }

    if (inherits(p$facet, "FacetWrap")) {
        return(p + ggplot2::facet_wrap(
            facets = p$facet$params$facets,
            nrow = p$facet$params$nrow,
            ncol = p$facet$params$ncol,
            scales = if (isTRUE(p$facet$params$free$x) && isTRUE(p$facet$params$free$y)) "free"
                     else if (isTRUE(p$facet$params$free$x)) "free_x"
                     else if (isTRUE(p$facet$params$free$y)) "free_y" else "fixed",
            labeller = safe_labeller
        ))
    }

    p + facet_grid(
        rows = p$facet$params$rows,
        cols = p$facet$params$cols,
        scales = if (isTRUE(p$facet$params$free$x) && isTRUE(p$facet$params$free$y)) "free"
                 else if (isTRUE(p$facet$params$free$x)) "free_x"
                 else if (isTRUE(p$facet$params$free$y)) "free_y" else "fixed",
        labeller = safe_labeller
    )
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
        any(is.na(widths)) || any(!is.finite(widths)) || any(widths <= 0)) {
        cli::cli_abort("{.arg widths} must be a non-empty numeric vector of positive finite values.")
    }

    gb <- ggplot_build(p)
    gt <- ggplot_gtable(gb)
    panel_cols <- sort(unique(gt$layout$l[grepl("^panel-", gt$layout$name)]))
    n_cols <- length(panel_cols)
    if (n_cols == 0L) {
        cli::cli_abort("No facet panels found in {.arg p}.")
    }

    if (!is.null(names(widths))) {
        .panel <- .resolve_facet_col_names(p, gb, n_cols)
        if (is.null(.panel) || length(.panel) != n_cols) {
            cli::cli_abort("Cannot resolve {n_cols} facet column name(s) for named {.arg widths}.")
        }
        w <- rep(1, n_cols)
        names(w) <- .panel
        nms <- names(widths)
        valid_nms <- nms[!is.na(nms) & nzchar(nms) & nms %in% .panel]
        unknown_nms <- setdiff(nms[!is.na(nms) & nzchar(nms)], .panel)
        if (length(unknown_nms) > 0L) {
            cli::cli_warn("Ignored unknown facet panel name(s) in {.arg widths}: {.val {unknown_nms}}.")
        }
        if (length(valid_nms) > 0L) {
            w[valid_nms] <- widths[match(valid_nms, nms)]
        }
        widths <- unname(w)
    } else if (length(widths) != n_cols) {
        cli::cli_abort(
            "{.arg widths} has length {length(widths)}, must match the number of facet columns ({n_cols})."
        )
    }

    gt$widths[panel_cols] <- gt$widths[panel_cols] * widths
    check_installed('ggplotify', 'for `facet_widths()`.')
    return(ggplotify::as.ggplot(gt))
}

.resolve_facet_col_names <- function(p, gb, n_cols) {
    lay <- gb$layout$layout
    if (is.data.frame(lay) && "COL" %in% names(lay)) {
        row_vars <- unique(c(
            names(p$facet$params$rows),
            vapply(p$facet$params$rows, function(q) {
                rlang::quo_text(q) |>
                    sub(",.*", "", x = _) |>
                    sub(".*\\(", "", x = _) |>
                    sub("\\)", "", x = _) |>
                    sub("^\\.data\\$", "", x = _)
            }, character(1))
        ))
        meta_cols <- c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD", row_vars)
        col_vars <- setdiff(names(lay), meta_cols)
        if (length(col_vars) > 0L) {
            ord <- order(lay$COL, lay$ROW)
            lay <- lay[ord, , drop = FALSE]
            row_labels <- if (length(col_vars) == 1L) {
                as.character(lay[[col_vars]])
            } else {
                apply(lay[, col_vars, drop = FALSE], 1L,
                      function(r) paste(as.character(r), collapse = "_"))
            }
            by_col <- split(row_labels, lay$COL)
            if (length(by_col) == n_cols) {
                ambiguous <- vapply(by_col, function(v) length(unique(v)) > 1L, logical(1))
                if (any(ambiguous)) {
                    cli::cli_abort(
                        "Named {.arg widths} cannot target individual panels of a multi-row {.fn facet_wrap} where multiple panels share a column; pass an unnamed numeric vector of length {n_cols}."
                    )
                }
                return(vapply(by_col, function(v) v[1L], character(1), USE.NAMES = FALSE))
            }
        }
    }
    lvls <- panel_col_levels(p)
    if (!is.null(lvls) && length(lvls) == n_cols) {
        return(as.character(lvls))
    }
    NULL
}

panel_col_var <- function(p) {
    m <- p$facet$params$cols[[1]]
    if (is.null(m) && !is.null(p$facet$params$facets) && length(p$facet$params$facets) > 0L) {
        m <- p$facet$params$facets[[1]]
    }
    if (is.null(m))
        return(m)

    # quo_name() works for most of the cases, but fails for cases like `factor(.data$Species)`.
    
    ## rlang::quo_name(m)
    rlang::quo_text(m) |>
        sub(",.*", "", x=_) |>
        sub(".*\\(", "", x=_) |>
        sub("\\)", "", x=_) |>
        sub("^\\.data\\$", "", x=_)
}

panel_col_levels <- function(p) {
    var <- panel_col_var(p)
    if (is.null(var) || is.null(p$data) || !var %in% names(p$data)) {
        return(NULL)
    }
    col <- p$data[[var]]
    if (is.factor(col)) {
        return(levels(col))
    }
    sort(unique(as.character(col[!is.na(col)])))
}

##' @importFrom ggplot2 facet_grid vars
##' @importFrom rlang .data
add_panel <- function(p, panel, align = c("y", "x")) {
    align <- match.arg(align)
    df <- p$data
    if (is.null(df[[".panel"]])) {
        df[[".panel"]] <- factor("Tree")
    } else if (!is.factor(df[[".panel"]])) {
        df[[".panel"]] <- factor(df[[".panel"]])
    }
    new_lvls <- unique(c(levels(df$.panel), panel))
    df$.panel <- factor(as.character(df$.panel), levels = new_lvls)
    p$data <- df
    p <- .add_panel_for_another_layers(p, panel, new_lvls)
    if (align == "y") {
        #p + facet_grid(.~.panel, scales="free_x")
        p + facet_grid(cols=vars(factor(.data$.panel, levels=levels(df$.panel))),
                       scales="free_x")
    } else {
        p + facet_grid(rows=vars(factor(.data$.panel, levels=levels(df$.panel))),
                       scales="free_y")
    }
}


.add_panel_for_another_layers <- function(p, panel, new_lvls = NULL){
    flag <- !grepl("^stat_tree", names(p$layers))
    if (any(flag)){
        p <- .add_panel_to_data(p, which(flag), panel, new_lvls)
    }
    return(p)
}


.add_panel_to_data <- function(p, index, panel, new_lvls = NULL){
    lys <- p$layers[index]
    for (i in seq_along(lys)){
        lys_data <- lys[[i]]$data
        if (is.data.frame(lys_data)){
            if (is.null(lys_data[[".panel"]])){
                lys_data[[".panel"]] <- factor("Tree")
            } else if (!is.factor(lys_data[[".panel"]])) {
                lys_data[[".panel"]] <- factor(lys_data[[".panel"]])
            }
            lvls <- if (!is.null(new_lvls)) unique(c(levels(lys_data$.panel), new_lvls)) else unique(c(levels(lys_data$.panel), panel))
            lys_data$.panel <- factor(as.character(lys_data$.panel), levels = lvls)
            p$layers[index][[i]]$data <- lys_data 
        }
    }
    return(p)
}

