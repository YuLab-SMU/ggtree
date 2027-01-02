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
    ## .panel <- panel_col_var(p)
    ## lbs <- panel_col_levels(p)
    lbs  <-  levels(p$data$.panel)
    names(lbs)  <-  lbs
    label <- label[names(label) %in% lbs]
    lbs[names(label)]  <-  label

    panel_labeller <- function(variable, value) {
        return(lbs[value])
    }

    ## Preserve the existing facet layout: facet_plot(align = "x") stacks the
    ## panel below the tree (rows = .panel, free y), align = "y" puts it to the
    ## right (cols = .panel, free x). Only relabel, do not move panels.
    f <- p$facet
    has_rows <- !is.null(f$params$rows) && length(f$params$rows) > 0L
    has_cols <- !is.null(f$params$cols) && length(f$params$cols) > 0L
    if (has_rows && !has_cols) {
        p + facet_grid(rows=vars(factor(.data$.panel, levels=levels(p$data$.panel))),
                       scales="free_y", labeller = as_labeller(lbs))
    } else if (has_cols && !has_rows) {
        p + facet_grid(cols=vars(factor(.data$.panel, levels=levels(p$data$.panel))),
                       scales="free_x", labeller = as_labeller(lbs))
    } else {
        p + facet_grid(cols=vars(factor(.data$.panel, levels=levels(p$data$.panel))),
                       scales="free_x", labeller = as_labeller(lbs))
    }
}



##' set relative widths (for column only) of facet plots
##'
##' 
##' @title facet_widths
##' @param p ggplot or ggtree object
##' @param widths positive relative column widths in display order. For a single column variable, names can select original facet values. Use unnamed widths for multi-row wraps or multiple column variables.
##' @return ggplot object with editable facets and relative panel widths
##' @author Guangchuang Yu
##' @export
##' @importFrom ggplot2 ggplot_gtable
##' @importFrom rlang check_installed
facet_widths <- function(p, widths) {
    if (!is.numeric(widths) || length(widths) == 0L ||
            any(!is.finite(widths) | widths <= 0)) {
        stop("`widths` must be a vector of positive finite numbers.", call. = FALSE)
    }
    lay <- ggplot_build(p)$layout$layout
    cols <- sort(unique(lay$COL))
    n <- length(cols)
    if (!is.null(names(widths))) {
        if (inherits(p$facet, "FacetWrap") && max(lay$ROW) > 1L) {
            stop("Named `widths` cannot target individual panels of a multi-row `facet_wrap()` ",
                 "where multiple panels share a column; pass an unnamed numeric vector of length ",
                 n, ".", call. = FALSE)
        }
        ## COL reflects the actual display order after evaluation, dropping
        ## unused levels and applying the wrap direction.
        vars <- if (inherits(p$facet, "FacetWrap")) p$facet$params$facets else p$facet$params$cols
        keys <- intersect(names(vars), names(lay))
        if (length(keys) != 1L) {
            stop("Named widths require one facet column variable. Use unnamed widths.", call. = FALSE)
        }
        .panel <- as.character(lay[[keys]][match(cols, lay$COL)])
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

    if (length(widths) != n && length(widths) != 1L) {
        stop("Length of `widths` (", length(widths),
             ") must match the number of facet columns (", n, ").",
             call. = FALSE)
    }
    p + ggplot2::theme(panel.widths = grid::unit(widths, "null"))
}

panel_col_var <- function(p) {
    m <- p$facet$params$cols[[1]]
    if (is.null(m))
        return(m)

    # quo_name() works for most of the cases, but fails for cases like `factor(.data$Species)`.
    
    ## rlang::quo_name(m)
    rlang::quo_text(m) |>
        sub(",.*", "", x=_) |>
        sub(".*\\(", "", x=_) |>
        sub("\\)", "", x=_) |>
        sub(".data\\$", "", x=_)
}

##' @importFrom ggplot2 facet_grid vars
##' @importFrom rlang .data
add_panel <- function(p, panel, align = c("y", "x")) {
    align <- match.arg(align)
    df <- p$data
    if (is.null(df[[".panel"]])) {
        df[[".panel"]] <- factor("Tree")
    }
    levels(df$.panel) %<>% c(., panel)
    p$data <- df
    p <- .add_panel_for_another_layers(p, panel)
    if (align == "y") {
        #p + facet_grid(.~.panel, scales="free_x")
        p + facet_grid(cols=vars(factor(.data$.panel, levels=levels(df$.panel))),
                       scales="free_x")
    } else {
        p + facet_grid(rows=vars(factor(.data$.panel, levels=levels(df$.panel))),
                       scales="free_y")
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
    lys <- p$layers[index]
    for (i in seq(length(lys))){
        lys_data <- lys[[i]]$data
        if (!is.null(lys_data)){
            if(is.null(lys_data[[".panel"]])){
                lys_data[[".panel"]] <- factor("Tree")
            }
            levels(lys_data$.panel) %<>% c(., panel)
            p$layers[index][[i]]$data <- lys_data 
        }
    }
    return(p)
}

