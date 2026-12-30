##' update tree
##'
##' This operator apply the visualization directives in ggtree object (lhs)
##' to visualize another tree object (rhs), that is similar to Format Painter.
##'
##'
##' @rdname ggtree-format-painter
##' @title %<%
##' @param pg ggtree object
##' @param x tree object
##' @return updated ggplot object
##' @export
##' @examples
##' library("ggplot2")
##' nwk <- system.file("extdata", "sample.nwk", package="treeio")
##' tree <- read.tree(nwk)
##' p <- ggtree(tree) + geom_tippoint(color="#b5e521", alpha=1/4, size=10)
##' p %<% rtree(30)
##' @author Guangchuang Yu
`%<%` <- function(pg, x) {
    if (! is.tree(x)) {
        stop("input should be a tree object...")
    }
    pg %place% x
}

# ##' add annotation data to a tree
# ##'
# ##' This operator attaches annotation data to a ggtree graphic object
# ##'
# ##' @rdname attacher
# ##' @title %<+%
# ##' @param pg ggplot2 object
# ##' @param data annotation data that contains a column of “node” , or the first column of taxa labels
# ##' @return ggplot object with annotation data added
# ##' @export
# ##' @author Guangchuang Yu
# ##' @seealso geom_facet
# ##' @examples
# ##' nwk <- system.file("extdata", "sample.nwk", package="treeio")
# ##' tree <- read.tree(nwk)
# ##' p <- ggtree(tree)
# ##' dd <- data.frame(taxa=LETTERS[1:13],
# ##'    		 place=c(rep("GZ", 5), rep("HK", 3), rep("CZ", 4), NA),
# ##'              value=round(abs(rnorm(13, mean=70, sd=10)), digits=1))
# ##' row.names(dd) <- NULL
# ##' p %<+% dd + geom_text(aes(color=place, label=label), hjust=-0.5)
# ##' @references G Yu, TTY Lam, H Zhu, Y Guan (2018). Two methods for mapping and visualizing associated data
# ##' on phylogeny using ggtree. Molecular Biology and Evolution, 35(2):3041-3043.
# ##' <https://doi.org/10.1093/molbev/msy194>
# `%<+%` <- function(pg, data) {
#     if (! is.data.frame(data)) {
#         stop("input should be a data.frame...")
#     }
#     pg %add% data
# }

`%place%` <- function(pg, tree) {

    mrsd      <- get("mrsd", envir=pg$plot_env)
    layout    <- get("layout", envir = pg$plot_env)
    yscale    <- get("yscale", envir = pg$plot_env)
    ladderize <- get("ladderize", envir = pg$plot_env)
    right     <- get("right", envir = pg$plot_env)
    branch.length <- get("branch.length", envir = pg$plot_env)

    pg$data <- fortify(tree,
                       layout        = layout,
                       yscale        = yscale,
                       ladderize     = ladderize,
                       right         = right,
                       branch.length = branch.length,
                       mrsd          = mrsd)
    return(pg)
}


# `%add%` <- function(p, data) {
#     p$data <- p$data %add2% data
#     return(p)
# }
# 
# ##' @importFrom dplyr rename
# ##' @importFrom dplyr left_join
# `%add2%` <- function(d1, d2) {
#     if ("node" %in% colnames(d2)) {
#         cn <- colnames(d2)
#         ii <- which(cn %in% c("node", cn[!cn %in% colnames(d1)]))
#         d2 <- d2[, ii]
#         dd <- dplyr::left_join(d1, d2, by="node")
#     } else {
#         d2[,1] <- as.character(unlist(d2[,1])) ## `unlist` to work with tbl_df
#         d2 <- dplyr::rename(d2, label = 1) ## rename first column name to 'label'
#         dd <- dplyr::left_join(d1, d2, by="label")
#     }
#     dd <- dd[match(d1$node, dd$node),]
#     return(dd)
# }

##' update data with tree info (y coordination and panel)
##'
##' add tree information to an input data.
##' This function will setup y coordination and panel info
##' for data used in facet_plot and geom_faceet
##'
##' @rdname add_TREEINFO
##' @title %+>%
##' @param p tree view
##' @param .data data.frame
##' @return updated data.frame
##' @importFrom methods is
##' @export
##' @references G Yu, TTY Lam, H Zhu, Y Guan (2018). Two methods for mapping and visualizing associated data
##' on phylogeny using ggtree. Molecular Biology and Evolution, 35(2):3041-3043.
##' <https://doi.org/10.1093/molbev/msy194>
##' @author Guangchuang Yu
`%+>%` <- function(p, .data) {
    df <- p$data
    lv <- if (".panel" %in% names(df)) levels(df[[".panel"]]) else NULL
    panel_val <- if (is.null(lv) || length(lv) == 0L) {
        factor("Tree", levels = "Tree")
    } else {
        factor(lv[length(lv)], levels = lv)
    }

    if (inherits(.data, "GRanges") || inherits(.data, "GRangesList")) {
        valid_tree <- which(!is.na(df$label))
        m_gr <- match(names(.data), df$label[valid_tree])
        keep_gr <- which(!is.na(names(.data)) & !is.na(m_gr))
        .data <- .data[keep_gr]
        y_gr <- df$y[valid_tree[m_gr[keep_gr]]]
        names(.data) <- as.character(y_gr)
        res <- .data[order(y_gr)]
        mcols <- get_fun_from_pkg("GenomicRanges", "mcols")
        `mcols<-` <- get_fun_from_pkg("GenomicRanges", "`mcols<-`")
        mcols(res)$.panel <- panel_val
    } else if (is(.data, "data.frame") || is(.data, "tbl_df")) {
        .data <- as.data.frame(.data)
        ## Prefer annotation data for shared variables, keeping the tree's
        ## label and y coordinates for alignment.
        data_rest_nms <- names(.data)[-1L]
        shared <- setdiff(data_rest_nms, c("label", "y", ".panel"))
        tree_cols <- setdiff(names(df), c("node", "parent", "x", "branch", "angle", shared))
        df_sub <- as.data.frame(df)[, tree_cols, drop = FALSE]

        ## Exclude NA keys on both sides so unmapped NA metadata rows never
        ## Cartesian-join against NA-labeled internal tree nodes.
        valid_tree <- which(!is.na(df_sub$label))
        valid_data <- which(!is.na(.data[[1L]]))
        t_key <- as.character(df_sub$label[valid_tree])
        d_key <- as.character(.data[[1L]][valid_data])

        has_name_collision <- any(data_rest_nms %in% c("label", "y"))
        if (!has_name_collision && anyDuplicated(t_key) == 0L) {
            ## O(N + M) hash-indexed join & direct column construction (avoids base::merge string sort)
            m_idx <- match(d_key, t_key)
            hit <- which(!is.na(m_idx))
            t_rows <- valid_tree[m_idx[hit]]
            d_rows <- valid_data[hit]

            ord_y <- order(df_sub$y[t_rows])
            t_rows <- t_rows[ord_y]
            d_rows <- d_rows[ord_y]
            n_out <- length(t_rows)

            rem_tree <- setdiff(tree_cols, "label")
            data_clean_nms <- setdiff(data_rest_nms, ".panel")
            out_nms <- if (".panel" %in% rem_tree) {
                c("label", rem_tree, data_clean_nms)
            } else {
                c("label", rem_tree, data_clean_nms, ".panel")
            }
            out <- vector("list", length(out_nms))
            names(out) <- out_nms
            out[["label"]] <- df_sub[["label"]][t_rows]
            for (cn in setdiff(rem_tree, ".panel")) {
                out[[cn]] <- df_sub[[cn]][t_rows]
            }
            for (k in seq_along(data_rest_nms)) {
                cn_d <- data_rest_nms[k]
                if (cn_d != ".panel") {
                    out[[cn_d]] <- .data[[k + 1L]][d_rows]
                }
            }
            out[[".panel"]] <- rep(panel_val, n_out)
            res <- structure(out, class = "data.frame", row.names = .set_row_names(n_out))
        } else {
            res <- merge(
                df_sub[valid_tree, , drop = FALSE],
                .data[valid_data, , drop = FALSE],
                by.x = "label", by.y = 1
            )
            res[[".panel"]] <- rep(panel_val, nrow(res))
            res <- res[order(res$y), , drop = FALSE]
        }
    } else if (is.function(.data)){
        res <- .data(df)
        if (!is.data.frame(res)){
            rlang::abort("Data function must return a data.frame")
        }
        res[[".panel"]] <- rep(panel_val, nrow(res))
        res %<>% dplyr::filter(.data$isTip)
        res <- res[order(res$y), , drop = FALSE]
    } else {
        stop("input 'data' is not supported...")
    }

    return(res)
}


