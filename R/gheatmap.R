##' append a heatmap of a matrix to the right side of a phylogenetic tree
##'
##'
##' @title gheatmap
##' @param p tree view
##' @param data matrix or data.frame
##' @param offset set offset of the heatmap to tree
##' @param width total width of heatmap, compare to width of tree, defaults to 1,
##' which means they are of the same length
##' @param low set color of the lowest value, defaults to "green"
##' @param high set color of the highest value, defaults to "red"
##' @param color set color of heatmap cell border, defaults to "white"
##' @param colnames logical, whether to add matrix colnames, defaults to "TRUE"
##' @param colnames_position set the position of the colnames, one of 'bottom' (default) or 'top'
##' @param colnames_angle set the angle of colnames
##' @param colnames_level set levels of colnames
##' @param colnames_offset_x set x offset for colnames
##' @param colnames_offset_y set y offset for colnames
##' @param font.size set font size of matrix colnames
##' @param family font of matrix colnames, can be any supported font
##' @param hjust adjust horizonal position of column names (0: align left, 0.5: align center (default), 1: align righ)
##' @param legend_title title of fill legend
##' @param custom_column_labels instead of using the colnames from the input matrix/data.frame, 
##' input a custom vector to be set as column labels
##' @return tree view
##' @importFrom ggplot2 geom_tile
##' @importFrom ggplot2 geom_text
##' @importFrom ggplot2 theme
##' @importFrom ggplot2 element_blank
##' @importFrom ggplot2 guides
##' @importFrom ggplot2 guide_legend
##' @importFrom ggplot2 scale_fill_gradient
##' @importFrom ggplot2 scale_fill_discrete
##' @importFrom ggplot2 scale_y_continuous
##' @importFrom dplyr filter
##' @importFrom dplyr select
##' @export
##' @author Guangchuang Yu
##' @references
##' For demonstration of this function, please refer to chapter 7.3 of 
##' *Data Integration, Manipulation and Visualization of Phylogenetic Trees*
##' <http://yulab-smu.top/treedata-book/index.html> by Guangchuang Yu.
gheatmap <- function(p, data, offset=0, width=1, low="green", high="red", color="white",
                     colnames=TRUE, colnames_position="bottom", colnames_angle=0, colnames_level=NULL,
                     colnames_offset_x = 0, colnames_offset_y = 0, font.size=4, family="",
                     hjust=0.5, legend_title = "value", custom_column_labels = NULL) {

    colnames_position %<>% match.arg(c("bottom", "top"))
    variable <- value <- lab <- y <- NULL

    ## if (is.null(width)) {
    ##     width <- (p$data$x %>% range %>% diff)/30
    ## }

    ## convert width to width of each cell
    width <- width * (p$data$x %>% range(na.rm=TRUE) %>% diff) / ncol(data)

    isTip <- x <- from <- to <- custom_labels <- NULL

    ## handle the display of heatmap on collapsed nodes
    ## https://github.com/GuangchuangYu/ggtree/issues/242
    ## extract data on leaves (& on collapsed internal nodes) 
    ## (the latter is extracted only when the input data has data on collapsed
    ## internal nodes)
    df <- p$data
    na_x <- is.na(df$x)
    if (any(na_x)) {
        nodeCo <- intersect(c(df$parent[na_x], df$node[na_x]),
                            c(df$parent[!na_x], df$node[!na_x]))
        labCo <- df$label[df$node %in% nodeCo]
        selCo <- intersect(labCo, rownames(data))
        isSel <- df$label %in% selCo
        df <- df[df$isTip | isSel, , drop = FALSE]
    } else {
        df <- df[df$isTip, , drop = FALSE]
    }
    start <- max(df$x, na.rm = TRUE) + offset

    if (is.null(rownames(data))) {
        stop("`data` must have row names that match tree tip labels.", call. = FALSE)
    }
    warn_unaligned_tip_y(p, "gheatmap")
    i <- order(df$y)

    ## handle collapsed tree
    ## https://github.com/GuangchuangYu/ggtree/issues/137
    i <- i[!is.na(df$y[i])]

    lab <- df$label[i]
    y_sorted <- df$y[i]
    ## https://github.com/GuangchuangYu/ggtree/issues/182
    matched_rows <- match(lab, rownames(data))
    if (anyNA(matched_rows)) {
        missing_labels <- unique(lab[is.na(matched_rows)])
        warning(
            paste0(
                "The following tree labels are missing from `data` row names and will be filled with NA: ",
                paste(missing_labels, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    n_tips_hm <- length(lab)
    m_cols_hm <- ncol(data)
    col_nms <- colnames(data)
    if (is.null(col_nms)) {
        col_nms <- paste0("V", seq_len(m_cols_hm))
    }

    ## Vectorized column-major expansion (avoids rbind filler, `[.data.frame`, tidyr::gather,
    ## and O(N*M) unique(data_axis) deduplication). Note R indexing with NA in `matched_rows`
    ## natively yields NA values while preserving exact column types.
    if (is.matrix(data)) {
        sub_mat <- data[matched_rows, , drop = FALSE]
        vals <- as.vector(sub_mat)
    } else {
        all_num <- all(vapply(seq_len(m_cols_hm), function(k) is.numeric(data[[k]]), logical(1)))
        if (all_num) {
            dd_cols <- lapply(seq_len(m_cols_hm), function(k) as.numeric(data[[k]][matched_rows]))
        } else {
            dd_cols <- lapply(seq_len(m_cols_hm), function(k) as.character(data[[k]][matched_rows]))
        }
        vals <- unlist(dd_cols, use.names = FALSE)
    }
    if (is.character(vals)) {
        empty_idx <- which(vals == "")
        if (length(empty_idx) > 0L) {
            vals[empty_idx] <- NA_character_
        }
    }

    var_levels <- if (is.null(colnames_level)) col_nms else colnames_level
    col_var_fac <- factor(col_nms, levels = var_levels)
    col_to <- start + as.numeric(col_var_fac) * width

    ## Order `data_axis` by visual left-to-right column position (`col_var_fac`)
    ## so both unnamed and named `custom_column_labels` map onto the exact columns
    ## even when `colnames_level` reorders or subsets columns.
    valid_axis <- which(!is.na(col_var_fac))
    ord_axis <- valid_axis[order(as.integer(col_var_fac[valid_axis]))]
    data_axis <- data.frame(
        from = col_var_fac[ord_axis],
        to = col_to[ord_axis]
    )

    tree_panel_lv <- if (".panel" %in% names(p$data) && !is.null(levels(p$data$.panel))) {
        levels(p$data$.panel)
    } else {
        "Tree"
    }
    panel_tree <- factor("Tree", levels = tree_panel_lv)

    n_total <- n_tips_hm * m_cols_hm
    V2 <- rep(col_to, each = n_tips_hm)

    dd <- structure(
        list(
            y = rep.int(y_sorted, m_cols_hm),
            lab = rep.int(lab, m_cols_hm),
            variable = factor(rep(col_nms, each = n_tips_hm), levels = var_levels),
            value = vals,
            x = V2,
            width = rep.int(width, n_total),
            .panel = rep(panel_tree, n_total)
        ),
        class = "data.frame",
        row.names = .set_row_names(n_total)
    )
    if (is.null(color)) {
        p2 <- p + geom_tile(data=dd, aes(x, y, fill=value), width=width, inherit.aes=FALSE)
    } else {
        p2 <- p + geom_tile(data=dd, aes(x, y, fill=value), width=width, color=color, inherit.aes=FALSE)
    }
    if (is(dd$value,"numeric")) {
        p2 <- p2 + scale_fill_gradient(low=low, high=high, na.value=NA, name = legend_title) # "white")
    } else {
        p2 <- p2 + scale_fill_discrete(na.value=NA, name = legend_title) #"white")
    }

    if (colnames) {
        if (colnames_position == "bottom") {
            y <- 0
        } else {
            y <- max(p$data$y) + 1
        }
        data_axis$y <- y
        data_axis[[".panel"]] <- panel_tree
        # if custom column annotations are provided
        if (!is.null(custom_column_labels)) {
            # assess the type of input for the custom column annotation
            # either a vector or a named vector with positions for specific names
            if (is.null(names(custom_column_labels))) {
                if (length(custom_column_labels) > nrow(data_axis)) {
                    warning(paste("Input column label vector has more elements than there are columns.",
                                  "\n", "Using the first ", nrow(data_axis)," elements as labels", sep=""))
                    data_axis[["custom_labels"]] <- as.character(custom_column_labels[1:nrow(data_axis)])
                 } else if (length(custom_column_labels) < nrow(data_axis)) {
                        warning(paste("Input column label vector has fewer elements than there are columns.",
                                   "\n", "Using all available labels, n = ",
                                   length(custom_column_labels), sep=""))
                        data_axis[["custom_labels"]] <- as.character(c(custom_column_labels,
                                rep("", nrow(data_axis) - length(custom_column_labels))))
                 } else {
                     data_axis[["custom_labels"]] <- custom_column_labels
                    }
            } else {
                vector_order <- as.character(data_axis$from)
                label_map <- stats::setNames(names(custom_column_labels), as.character(custom_column_labels))
                matched_labels <- label_map[vector_order]
                replacement <- !is.na(matched_labels)
                vector_order[replacement] <- matched_labels[replacement]
                data_axis[["custom_labels"]] <- vector_order
            }
            p2 <- p2 + geom_text(data=data_axis, aes(x=to, y = y, label=custom_labels),
                                 size=font.size, family=family, inherit.aes = FALSE, angle=colnames_angle,
                                 nudge_x=colnames_offset_x, nudge_y = colnames_offset_y, hjust=hjust)
        } else {
            p2 <- p2 + geom_text(data=data_axis, aes(x=to, y = y, label=from), size=font.size, family=family,
                                 inherit.aes = FALSE, angle=colnames_angle,
                                 nudge_x=colnames_offset_x, nudge_y = colnames_offset_y, hjust=hjust)
        }
    }
    p2 <- p2 + theme(legend.position="right")
    ## p2 <- p2 + guides(fill = guide_legend(override.aes = list(colour = NULL)))

    if (!colnames) {
        ## https://github.com/GuangchuangYu/ggtree/issues/204
        p2 <- p2 + scale_y_continuous(expand = c(0,0))
    }

    attr(p2, "data_axis") <- data_axis
    return(p2)
}

