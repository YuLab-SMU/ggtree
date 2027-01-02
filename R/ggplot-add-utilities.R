## Rebuild a `subset` aesthetic from its deparsed text.
##
## ggtree merges a user supplied `aes(subset = )` with its own condition
## (e.g. `& isTip`) by deparsing and re-parsing the expression. Re-parsing
## yields a bare expression that carries no environment, so the quosure
## environment has to be restored explicitly. Without it only columns of the
## plot data and objects reachable from `globalenv()` resolve, and any helper
## variable defined in the calling frame fails with `object 'x' not found`.
## see #705
##' @importFrom rlang is_quosure quo_get_env new_quosure parse_expr
subset_quosure <- function(mapping, expr_txt) {
    env <- parent.frame()
    q <- mapping[["subset"]]
    if (!is.null(q) && is_quosure(q)) {
        env <- quo_get_env(q)
    }
    new_quosure(parse_expr(expr_txt), env = env)
}

.extract_facet_var_names <- function(plot) {
    if (is.null(plot) || is.null(plot$facet) || is.null(plot$facet$params)) {
        return(character())
    }
    fp <- plot$facet$params
    quos <- c(fp$cols, fp$rows, fp$facets)
    if (length(quos) == 0L) return(character())
    vars <- unlist(lapply(quos, function(q) {
        if (rlang::is_quosure(q)) {
            all.vars(rlang::quo_get_expr(q))
        } else if (is.language(q)) {
            all.vars(q)
        } else {
            character()
        }
    }), use.names = FALSE)
    setdiff(unique(vars), c(".data", ".panel"))
}

.tree_group_key <- function(df, group_cols) {
    if (length(group_cols) == 0L || nrow(df) == 0L) {
        return(rep("", nrow(df)))
    }
    # Length prefixes distinguish missing values from "NA" and keep
    # composite keys unambiguous even when a value contains a separator.
    keys <- lapply(group_cols, function(col) {
        value <- as.character(df[[col]])
        paste0(nchar(value, keepNA = TRUE), ":", value)
    })
    do.call(paste0, keys)
}

.detect_tree_group_cols <- function(trdf, plot = NULL) {
    if (is.null(trdf) || !is.data.frame(trdf) || nrow(trdf) == 0L || !"node" %in% colnames(trdf)) {
        return(character())
    }
    cols <- character()
    if (".id" %in% colnames(trdf)) {
        cols <- c(cols, ".id")
    }
    fvars <- intersect(.extract_facet_var_names(plot), colnames(trdf))
    cols <- unique(c(cols, fvars))

    valid_nd <- !is.na(trdf$node)
    if (!any(valid_nd)) return(cols)
    sub_df <- trdf[valid_nd, , drop = FALSE]

    dup_count <- function(gcols) {
        if (length(gcols) == 0L) {
            sum(duplicated(sub_df$node))
        } else {
            sum(duplicated(paste(.tree_group_key(sub_df, gcols), sub_df$node, sep = "\r")))
        }
    }

    rem_dups <- dup_count(cols)
    if (rem_dups > 0L) {
        tree_core <- c("parent", "node", "branch.length", "label", "isTip",
                       "x", "y", "branch", "angle", ".panel", cols)
        cand <- setdiff(colnames(sub_df), tree_core)
        cand <- cand[vapply(cand, function(cn) {
            v <- sub_df[[cn]]
            (is.character(v) || is.factor(v) || is.numeric(v) || is.logical(v)) &&
                length(unique(v)) > 1L && length(unique(v)) < nrow(sub_df)
        }, logical(1))]

        ## A partial key can still contain several trees. Each slice must
        ## retain the parents and enough roots for every repeated node.
        preserves_trees <- function(key) {
            if (!"parent" %in% names(sub_df)) return(FALSE)
            groups <- .tree_group_key(sub_df, key)
            all(vapply(split(seq_along(groups), match(groups, unique(groups))), function(i) {
                nodes <- sub_df$node[i]
                parents <- sub_df$parent[i]
                roots <- sum(nodes == parents, na.rm = TRUE)
                all(parents %in% nodes) &&
                    roots == max(tabulate(match(nodes, unique(nodes))))
            }, logical(1)))
        }

        ## Prefer a single column that completely disambiguates node IDs
        solved <- FALSE
        for (cn in cand) {
            if (dup_count(c(cols, cn)) == 0L && preserves_trees(c(cols, cn))) {
                cols <- c(cols, cn)
                rem_dups <- 0L
                solved <- TRUE
                break
            }
        }
        if (!solved && length(cand) > 1L) {
            for (cn in cand) {
                d_new <- dup_count(c(cols, cn))
                if (d_new < rem_dups && preserves_trees(c(cols, cn))) {
                    cols <- c(cols, cn)
                    rem_dups <- d_new
                    if (rem_dups == 0L) break
                }
            }
        }
    }
    unique(cols)
}

.eval_subset_quosure <- function(df, subset_quo) {
    if (is.null(subset_quo) || is.null(df) || nrow(df) == 0L) {
        return(df)
    }
    mask <- tryCatch(
        rlang::eval_tidy(subset_quo, data = df),
        error = function(e) {
            eval(parse(text = rlang::quo_name(subset_quo)), envir = df, enclos = parent.frame())
        }
    )
    mask <- !is.na(mask) & as.logical(mask)
    df[mask, , drop = FALSE]
}

.expand_tree_items <- function(items, trees, group_cols, node_col = "node",
                               pair_match = NULL, keep_unmatched = FALSE) {
    shared <- intersect(group_cols, names(items))
    missing_cols <- setdiff(group_cols, shared)
    if (!length(missing_cols) && is.null(pair_match)) return(items)

    tree_key <- .tree_group_key(trees, group_cols)
    item_key <- .tree_group_key(items, shared)
    shared_key <- .tree_group_key(trees, shared)
    matched <- logical(nrow(items))
    parts <- list()
    for (key in unique(tree_key)) {
        rows <- which(tree_key %in% key)
        eligible <- item_key %in% shared_key[rows[1L]]
        valid <- if (is.null(pair_match)) {
            items[[node_col]] %in% trees$node[rows]
        } else {
            pair_match(trees[rows, , drop = FALSE])
        }
        hit <- which(eligible & valid)
        if (!length(hit)) next
        matched[hit] <- TRUE
        part <- items[hit, , drop = FALSE]
        for (col in missing_cols) {
            part[[col]] <- rep(trees[[col]][rows[1L]], length(hit))
        }
        parts[[length(parts) + 1L]] <- part
    }
    if (keep_unmatched && !all(matched)) {
        # A subset may refer to joined tree columns. Preserve unmatched
        # rows until .prepare_multitree_clade_items validates the survivors.
        part <- items[!matched, , drop = FALSE]
        for (col in missing_cols) {
            part[[col]] <- trees[[col]][rep(NA_integer_, nrow(part))]
        }
        parts[[length(parts) + 1L]] <- part
    } else if (!all(matched)) {
        if (!is.null(pair_match)) {
            abort("ERROR: Requested taxa pair does not co-occur within any single tree.")
        }
        bad <- unique(items[[node_col]][!matched])
        abort(paste0("ERROR: clade node id ", paste(bad, collapse = "; "),
                     " can not be found in tree data."))
    }
    if (!length(parts)) {
        for (col in missing_cols) items[[col]] <- trees[[col]][0L]
        return(items)
    }
    out <- do.call(rbind, parts)
    rownames(out) <- NULL
    out
}

.merge_clade_userdata <- function(user_df, tree_df, node_col, group_cols = character()) {
    t_df <- as.data.frame(tree_df, stringsAsFactors = FALSE)
    u_df <- .expand_tree_items(as.data.frame(user_df), t_df, group_cols, node_col,
                               keep_unmatched = TRUE)
    join_x <- c(group_cols, node_col)
    join_y <- c(group_cols, "node")

    u_key <- if (length(join_x) == 1L) {
        as.character(u_df[[node_col]])
    } else {
        paste(.tree_group_key(u_df, join_x[-length(join_x)]), as.character(u_df[[node_col]]), sep = "\r")
    }
    t_key <- if (length(join_y) == 1L) {
        as.character(t_df[["node"]])
    } else {
        paste(.tree_group_key(t_df, join_y[-length(join_y)]), as.character(t_df[["node"]]), sep = "\r")
    }

    idx <- match(u_key, t_key)
    t_extra_cols <- setdiff(colnames(t_df), join_y)
    overlap_cols <- intersect(setdiff(colnames(u_df), join_x), t_extra_cols)

    u_out <- u_df
    t_matched <- t_df[idx, t_extra_cols, drop = FALSE]
    if (length(overlap_cols) > 0L) {
        names(u_out)[names(u_out) %in% overlap_cols] <- paste0(names(u_out)[names(u_out) %in% overlap_cols], ".x")
        names(t_matched)[names(t_matched) %in% overlap_cols] <- paste0(names(t_matched)[names(t_matched) %in% overlap_cols], ".y")
    }
    rownames(u_out) <- NULL
    rownames(t_matched) <- NULL
    cbind(u_out, t_matched)
}

.attach_tree_panel_cols <- function(df, trdf, group_cols = character()) {
    if (is.null(df) || nrow(df) == 0L) return(df)
    keep_cols <- unique(c(group_cols, intersect(c(".id", ".panel"), colnames(trdf))))
    for (cn in keep_cols) {
        if (cn %in% colnames(trdf) && !cn %in% colnames(df)) {
            u_val <- unique(trdf[[cn]])
            if (length(u_val) == 1L) {
                df[[cn]] <- rep(trdf[[cn]][1L], nrow(df))
            }
        }
    }
    df
}

.prepare_multitree_clade_items <- function(trdf, item_df, group_cols = NULL, plot = NULL) {
    if (is.null(group_cols)) {
        group_cols <- .detect_tree_group_cols(trdf, plot = plot)
    }
    item_df$.__clade_row_id__ <- seq_len(nrow(item_df))
    if (length(group_cols) == 0L) {
        flagnode <- match(item_df$node, trdf$node)
        if (anyNA(flagnode)) {
            bad <- unique(item_df$node[is.na(flagnode)])
            abort(paste0("ERROR: clade node id ", paste(bad, collapse = "; "),
                         " can not be found in tree data."))
        }
        attr(item_df, "tree_group_cols") <- character()
        return(item_df)
    }

    shared_gcols <- intersect(group_cols, colnames(item_df))
    if (length(shared_gcols) == length(group_cols)) {
        tr_keys <- paste(.tree_group_key(trdf, group_cols), trdf$node, sep = "\r")
        it_keys <- paste(.tree_group_key(item_df, group_cols), item_df$node, sep = "\r")
        miss <- is.na(match(it_keys, tr_keys))
        if (any(miss)) {
            bad <- unique(item_df$node[miss])
            abort(paste0("ERROR: clade node id ", paste(bad, collapse = "; "),
                         " can not be found in tree data."))
        }
        for (gc in group_cols) {
            if (is.factor(trdf[[gc]]) && !is.factor(item_df[[gc]])) {
                item_df[[gc]] <- factor(as.character(item_df[[gc]]), levels = levels(trdf[[gc]]))
            }
        }
        attr(item_df, "tree_group_cols") <- group_cols
        return(item_df)
    }

    out <- .expand_tree_items(item_df, trdf, group_cols)
    attr(out, "tree_group_cols") <- group_cols
    out
}

.partition_clade_build <- function(trdf, item_df, build_fn, group_cols = NULL) {
    if (is.null(item_df) || nrow(item_df) == 0L) {
        return(NULL)
    }
    if (is.null(group_cols)) {
        group_cols <- attr(item_df, "tree_group_cols")
        if (is.null(group_cols)) {
            group_cols <- .detect_tree_group_cols(trdf)
        }
    }
    if (length(group_cols) == 0L) {
        res <- build_fn(trdf, item_df)
        return(.attach_tree_panel_cols(res, trdf, group_cols))
    }
    it_gkey <- .tree_group_key(item_df, group_cols)
    tr_gkey <- .tree_group_key(trdf, group_cols)
    u_keys <- unique(it_gkey)
    out_list <- vector("list", length(u_keys))
    for (k in seq_along(u_keys)) {
        gk <- u_keys[k]
        it_sub <- item_df[it_gkey == gk, , drop = FALSE]
        tr_sub <- trdf[tr_gkey == gk, , drop = FALSE]
        res_k <- build_fn(tr_sub, it_sub)
        if (!is.null(res_k) && nrow(res_k) > 0L) {
            for (gc in group_cols) {
                res_k[[gc]] <- rep(it_sub[[gc]][1L], nrow(res_k))
            }
            res_k <- .attach_tree_panel_cols(res_k, tr_sub, group_cols)
        }
        out_list[[k]] <- res_k
    }
    res <- do.call("rbind", out_list)
    if (!is.null(res) && nrow(res) > 1L && ".__clade_row_id__" %in% colnames(res)) {
        res <- res[order(res$.__clade_row_id__), , drop = FALSE]
        rownames(res) <- NULL
    }
    res
}

.bind_clade_item_attrs <- function(geom_df, item_data, drop_cols = character()) {
    if (is.null(geom_df)) return(NULL)
    row_idx <- geom_df$.__clade_row_id__
    geom_df$.__clade_row_id__ <- NULL
    if (is.null(item_data) || is.null(row_idx)) {
        return(geom_df)
    }
    extra_cols <- setdiff(colnames(item_data), c(drop_cols, colnames(geom_df), ".__clade_row_id__"))
    if (length(extra_cols) > 0L) {
        extra_df <- item_data[row_idx, extra_cols, drop = FALSE]
        rownames(extra_df) <- NULL
        rownames(geom_df) <- NULL
        geom_df <- cbind(geom_df, extra_df)
    }
    geom_df
}

## O(N + K) vectorized clade coordinate bounds across K clades on a single tree
.compute_clade_bounds_bulk <- function(trdf, nodeids, bulk = NULL) {
    k <- length(nodeids)
    if (is.null(bulk)) {
        bulk <- offspring_bulk(trdf, nodes = unique(nodeids))
    }
    nd_int <- suppressWarnings(as.integer(trdf$node))
    use_direct_lut <- !anyNA(nd_int) && all(nd_int >= 1L) &&
        max(nd_int) <= max(100000L, 8L * nrow(trdf))
    if (use_direct_lut) {
        max_nd <- max(nd_int)
        id_to_row <- integer(max_nd)
        id_to_row[nd_int] <- seq_len(nrow(trdf))
    }

    x_all <- trdf$x
    y_all <- trdf$y
    has_br <- "branch" %in% colnames(trdf)
    br_all <- if (has_br) trdf$branch else NULL

    xmin_vec <- numeric(k)
    xmax_vec <- numeric(k)
    ymin_vec <- numeric(k)
    ymax_vec <- numeric(k)
    bmin_vec <- if (has_br) numeric(k) else NULL
    root_row <- integer(k)

    for (i in seq_len(k)) {
        nd <- nodeids[i]
        sp <- bulk[[as.character(nd)]]
        ids <- if (length(sp) > 0L) c(nd, sp) else nd
        if (use_direct_lut) {
            ids_i <- as.integer(ids)
            ids_i <- ids_i[!is.na(ids_i) & ids_i >= 1L & ids_i <= max_nd]
            rows <- id_to_row[ids_i]
            rows <- rows[rows > 0L]
            nd_i <- as.integer(nd)
            root_row[i] <- if (!is.na(nd_i) && nd_i >= 1L && nd_i <= max_nd) id_to_row[nd_i] else NA_integer_
        } else {
            rows <- match(unique(ids), trdf$node)
            rows <- rows[!is.na(rows)]
            root_row[i] <- match(nd, trdf$node)
        }
        xi <- x_all[rows]
        yi <- y_all[rows]
        xmin_vec[i] <- min(xi, na.rm = TRUE)
        xmax_vec[i] <- max(xi, na.rm = TRUE)
        ymin_vec[i] <- min(yi, na.rm = TRUE)
        ymax_vec[i] <- max(yi, na.rm = TRUE)
        if (has_br) {
            bmin_vec[i] <- min(br_all[rows], na.rm = TRUE)
        }
    }

    list(
        xmin = xmin_vec,
        xmax = xmax_vec,
        ymin = ymin_vec,
        ymax = ymax_vec,
        bmin = bmin_vec,
        root_row = root_row,
        max_tree_x = max(x_all, na.rm = TRUE)
    )
}

.unpack_extend_pairs <- function(extend, k) {
    ext1 <- numeric(k)
    ext2 <- numeric(k)
    if (is.list(extend)) {
        ext_rep <- rep_len(extend, k)
        for (i in seq_len(k)) {
            ei <- ext_rep[[i]]
            if (length(ei) >= 2L) {
                ext1[i] <- ei[1L]
                ext2[i] <- ei[2L]
            } else if (length(ei) == 1L) {
                ext1[i] <- ei
                ext2[i] <- ei
            }
        }
    } else {
        ext_v <- rep_len(as.numeric(extend), k)
        ext1 <- ext_v
        ext2 <- ext_v
    }
    list(ext1 = ext1, ext2 = ext2)
}

build_cladeids_df <- function(trdf, nodeids, row_ids = seq_along(nodeids), bulk = NULL){
    if (length(nodeids) == 0L) return(NULL)
    if (is.null(bulk)) {
        bulk <- offspring_bulk(trdf, nodes = unique(nodeids))
    }
    dat <- lapply(seq_along(nodeids), function(i){
        nd <- nodeids[i]
        ids <- unique(c(nd, bulk[[as.character(nd)]]))
        dt <- trdf[trdf$node %in% ids, , drop = FALSE]
        dt$clade_root_node <- nd
        dt$.__clade_row_id__ <- row_ids[i]
        return(dt)
    })
    return(do.call("rbind", dat))
}

## Half the branch length of the root of each clade, used to extend highlight
## boxes to the middle of the root branch. Under `branch.length = "none"` the
## x coordinate is a topological depth, so the raw branch length column does
## not describe the plotted geometry; use the x distance instead.
.bl_half_x <- function(trdf, root_rows) {
    if (isTRUE(attr(trdf, "bl_none"))) {
        r <- trdf[root_rows, , drop = FALSE]
        pidx <- match(r$parent, trdf$node)
        return(abs(r$x - trdf$x[pidx]) / 2)
    }
    trdf[["branch.length"]][root_rows] / 2
}

build_cladeids_df2 <- function(trdf, nodeids, row_ids = seq_along(nodeids), bulk = NULL){
    if (length(nodeids) == 0L) return(NULL)
    flagreverse <- check_reverse(data = trdf)
    b <- .compute_clade_bounds_bulk(trdf, nodeids, bulk = bulk)
    if ("branch.length" %in% colnames(trdf)) {
        bl_half <- .bl_half_x(trdf, b$root_row)
        bl_half[is.na(bl_half)] <- 0
        if (flagreverse) {
            xmin <- b$xmin
            xmax <- b$xmax + bl_half
        } else {
            xmin <- b$xmin - bl_half
            xmax <- b$xmax
        }
    } else {
        xmin <- if (!is.null(b$bmin)) b$bmin else b$xmin
        xmax <- b$xmax
    }
    w <- getOption("clade_width_extend", default = 0.5)
    dat <- data.frame(
        xmin = xmin,
        xmax = xmax,
        ymin = b$ymin - w,
        ymax = b$ymax + w,
        clade_root_node = nodeids,
        .__clade_row_id__ = row_ids
    )
    if (getOption("clade_align", default = FALSE)) {
        dat$xmin <- min(dat$xmin)
        dat$xmax <- max(dat$xmax)
    }
    dat <- .attach_tree_panel_cols(dat, trdf)
    return(dat)
}

check_reverse <- function(data){
    # extract tip point data
    tiptab <- data[data$isTip,]
    # extract the corresponding parent point data, it might generate NA.
    nodetab <- data[match(tiptab$parent, data$node),]
    # remove the NA, and if all x values of tip are smaller than 
    # corresponding parent x values, the x of tree is reversed.
    if (all(tiptab$x <= nodetab$x, na.rm=TRUE)){
        return(TRUE)
    }else{
        return(FALSE)
    }
}

choose_hilight_layer <- function(object, type){
    if (type=="encircle"){
        default_aes1 <- aes(x=!!sym("x"), y=!!sym("y"), clade_root_node=!!sym("clade_root_node"))
        if (!is.null(object$mapping)){
            object$mapping <- modifyList(object$mapping, default_aes1)
        }else{
            object$mapping <- default_aes1
        }
        params <- c(list(data=object$data, mapping=object$mapping), object$params)
        ly <- do.call("geom_hilight_encircle2_interactive", params)
    }else{
        default_aes2 <- aes(xmin=!!sym("xmin"), xmax=!!sym("xmax"), 
                            ymin=!!sym("ymin"), ymax=!!sym("ymax"), 
                            clade_root_node=!!sym("clade_root_node"))
        if (!is.null(object$mapping)){
            object$mapping <- modifyList(object$mapping, default_aes2)
        }else{
            object$mapping <- default_aes2
        }
        params <- c(list(data=object$data, mapping=object$mapping), object$params)
        if (type == "gradient"){
            params$gradient <- TRUE
            params$roundrect <- FALSE		
        }
        if (type == "roundrect"){
            params$gradient <- FALSE
            params$roundrect <- TRUE
        }
        ly <- do.call("geom_hilight_rect2_interactive", params)
    }
    return (ly)
}

extract_all_aes_var <- function(mapping, rmvar=c(c("node", "subset"), IPAR_NAMES)){
    unlist(lapply(names(mapping)[!names(mapping) %in% rmvar], 
                  function(i) get_aes_var(mapping, i)))
}

#' @importFrom rlang quo
remapping <- function(mapping, samevars){
    allvars <- extract_all_aes_var(mapping, rmvar=NULL)
    samevars <- allvars[allvars %in% samevars]
    tmpmap <- lapply(samevars, function(i) quo(!!sym(paste0(i, ".x"))))
    tmpmap <- do.call("aes", tmpmap)
    names(tmpmap) <- names(mapping)[allvars %in% samevars]
    mapping <- modifyList(mapping, tmpmap)
    return(mapping)
}

build_striplabel_df <- function(trdf, taxa1, taxa2, label, offset, align, angle, horizontal,
                                row_ids = seq_along(taxa1)){
    if (length(taxa1) == 0L) return(NULL)
    dat <- mapply(get_striplab_position,
                     taxa1 = taxa1,
                     taxa2 = taxa2,
                     offset = offset,
                     angle = angle,
                     align = align,
                     horizontal = horizontal,
                  MoreArgs = list(
                     data = trdf,
                     adjustRatio = 1.03
                  ),
                  SIMPLIFY = FALSE
           )
    dat <- do.call("rbind", dat)
    dat$y <- 0.5 * (dat$y + dat$yend)
    dat$taxa1 <- taxa1
    dat$taxa2 <- taxa2
    dat$label <- label
    dat$.__clade_row_id__ <- row_ids
    dat <- .attach_tree_panel_cols(dat, trdf)
    return(dat)
}

build_stripbar_df <- function(trdf, taxa1, taxa2, offset, align, extend,
                              row_ids = seq_along(taxa1)){
    if (length(taxa1) == 0L) return(NULL)
    dat <- mapply(get_striplab_position,
                     taxa1 = taxa1,
                     taxa2 = taxa2,
                     offset = offset,
                     align = align,
                     extend = extend,
                  MoreArgs = list(
                     data = trdf,
                     angle = 0,
                     adjustRatio = 1.02
                  ),
                  SIMPLIFY = FALSE
           )
    dat <- do.call("rbind", dat)
    dat$taxa1 <- taxa1
    dat$taxa2 <- taxa2
    dat$.__clade_row_id__ <- row_ids
    dat <- .attach_tree_panel_cols(dat, trdf)
    return(dat)
}

build_cladelabel_df <- function(trdf, nodeids, label, offset, align, angle, horizontal,
                                row_ids = seq_along(nodeids), bulk = NULL, bounds = NULL){
    k <- length(nodeids)
    if (k == 0L) return(NULL)
    b <- if (!is.null(bounds)) bounds else .compute_clade_bounds_bulk(trdf, nodeids, bulk = bulk)
    align_v <- rep_len(as.logical(align), k)
    offset_v <- rep_len(as.numeric(offset), k)
    base_x <- ifelse(align_v, b$max_tree_x, b$xmax)
    mx <- base_x * 1.03 + offset_v

    ang_raw <- rep_len(angle, k)
    ang_chr <- as.character(ang_raw)
    is_auto <- !is.na(ang_chr) & ang_chr == "auto"
    auto_col <- ifelse(is_auto, 0, NA_real_)
    ang_num <- numeric(k)
    if (any(!is_auto)) {
        ang_num[!is_auto] <- suppressWarnings(as.numeric(ang_raw[!is_auto]))
    }

    dat <- data.frame(
        x = mx,
        xend = mx,
        y = 0.5 * (b$ymin + b$ymax),
        yend = b$ymax,
        angle = ang_num,
        .ggtree_auto_angle = auto_col,
        label = label,
        node = nodeids,
        .__clade_row_id__ = row_ids,
        stringsAsFactors = FALSE
    )
    dat <- .attach_tree_panel_cols(dat, trdf)
    return(dat)
}

build_cladebar_df <- function(trdf, nodeids, offset, align, extend,
                              row_ids = seq_along(nodeids), bulk = NULL, bounds = NULL){
    k <- length(nodeids)
    if (k == 0L) return(NULL)
    b <- if (!is.null(bounds)) bounds else .compute_clade_bounds_bulk(trdf, nodeids, bulk = bulk)
    align_v <- rep_len(as.logical(align), k)
    offset_v <- rep_len(as.numeric(offset), k)
    ext <- .unpack_extend_pairs(extend, k)
    base_x <- ifelse(align_v, b$max_tree_x, b$xmax)
    mx <- base_x * 1.02 + offset_v

    dat <- data.frame(
        x = mx,
        xend = mx,
        y = b$ymin - ext$ext2,
        yend = b$ymax + ext$ext1,
        angle = rep(0, k),
        .ggtree_auto_angle = rep(NA_real_, k),
        node = nodeids,
        .__clade_row_id__ = row_ids,
        stringsAsFactors = FALSE
    )
    dat <- .attach_tree_panel_cols(dat, trdf)
    return(dat)
}

#build_striplabel_df2 <- function(trdf, taxa1, taxa2, label, offset, align, angle, horizontal){
#    dat <- mapply(get_striplab_position2,
#                           taxa1 = taxa1,
#                           taxa2 = taxa2,
#                           offset = offset,
#                           align = align,
#                           angle = angle,
#                           horizontal = horizontal,
#                           MoreArgs = list(
#                               datai = trdf,
#                               adjustRatio = 1.2
#                           ),
#                  SIMPLIFY=FALSE)
#    dat <- do.call("rbind", dat)
#    dat$taxa1 <- taxa1
#    dat$taxa2 <- taxa2
#    dat$label <- label
#    return (dat)
#}
#
#build_stripbar_df2 <- function(trdf, taxa1, taxa2, offset, align){
#    dat <- mapply(get_striplab_position_bar,
#                    taxa1 = taxa1,
#                    taxa2 = taxa2,
#                    offset = offset,
#                    align = align,
#                  MoreArgs = list(
#                    data = trdf,
#                    adjustRatio = 1.1),
#               SIMPLIFY = FALSE
#           )
#    dat <- do.call("rbind", dat)
#    colnames(dat) <- c("x", "y", "xend", "yend")
#    dat$taxa1 <- taxa1
#    dat$taxa2 <- taxa2
#    return(dat)
#}

build_cladelabel_df2 <- function(trdf, nodeids, label, offset, align, angle, horizontal,
                                 row_ids = seq_along(nodeids)){
    if (length(nodeids) == 0L) return(NULL)
    dat <- mapply(get_cladelabel2_position_label,
                           node=nodeids,
                           offset=offset, 
                           align=align, 
                           angle=angle,
                           horizontal=horizontal,
                           MoreArgs=list(
                               data=trdf,
                               adjustRatio = 1.2
                           ),
                  SIMPLIFY=FALSE)
    dat <- do.call("rbind", dat)
    dat$label <- label
    dat$node <- nodeids
    dat$.__clade_row_id__ <- row_ids
    dat <- .attach_tree_panel_cols(dat, trdf)
    return (dat)
}

build_cladebar_df2 <- function(trdf, nodeids, offset, align,
                               row_ids = seq_along(nodeids)){
    if (length(nodeids) == 0L) return(NULL)
    dat <- mapply(get_cladelabel2_position_bar,
                    node=nodeids, 
                    offset=offset, 
                    align=align, 
                  MoreArgs=list(
                    data=trdf,
                    adjustRatio=1.1),
               SIMPLIFY=FALSE
           )
    dat <- do.call("rbind", dat)
    colnames(dat) <- c("x", "y", "xend", "yend")
    dat$node <- nodeids
    dat$.__clade_row_id__ <- row_ids
    dat <- .attach_tree_panel_cols(dat, trdf)
    return(dat)
}

reset_params <- function(defaultp, inputp, type){
    if ("color" %in% names(inputp)){
        inputp$colour <- inputp$color
        inputp <- inputp[names(inputp) != "color"]
    }
    if ("barcolor" %in% names(inputp)){
        inputp$barcolour <- inputp$barcolor
        inputp <- inputp[names(inputp) != "barcolor"]
    }
    if ("textcolor" %in% names(inputp)){
        inputp$textcolour <- inputp$textcolor
        inputp <- inputp[names(inputp) != "textcolor"]
    }
    if ("imagecolor" %in% names(inputp)){
        inputp$imagecolour <- inputp$imagecolor
        inputp <- inputp[names(inputp) != "imagecolor"]
    }
    intdi <- intersect(names(inputp), names(defaultp))
    setd <- setdiff(names(defaultp), names(inputp))
    intdi <- inputp[match(intdi, names(inputp))]
    setd <- defaultp[match(setd, names(defaultp))]
    newp <- c(intdi, setd)
    if (type=="bar"){
        names(newp)[grepl("barsize",names(newp))] <- "linewidth"
        names(newp)[grepl("barcolour", names(newp))] <- "colour"
    }else if (type=="text"){
        names(newp)[grepl("fontsize", names(newp))] <- "size"
        names(newp)[grepl("textcolour", names(newp))] <- "colour"
    }else if (type=="image"){
        names(newp)[grepl("imagesize", names(newp))] <- "size"
        names(newp)[grepl("imagecolour", names(newp))] <- "colour"
    }
    return(newp)
}

transform_df <- function(data, object, default_aes){
    data <- tibble::as_tibble(data)
    if (!is.null(object$mapping)){
        for (i in names(default_aes)){
            if (i %in% names(object$mapping)){
                data[[i]] <- object$data[[as_name(object$mapping[[i]])]]
            }else{
                if (i == "extend" && length(default_aes[[i]]) == 2){
                    data[[i]] <- rep(list(default_aes[[i]]), nrow(data))
                }else{
                    data[[i]] <- default_aes[[i]]
                }
            }
        }
    }else{
        for ( i in names(default_aes)){
            if (i == "extend" && length(default_aes[[i]]) == 2){
                data[[i]] <- rep(list(default_aes[[i]]), nrow(data))
            }else{
                data[[i]] <- default_aes[[i]]
            }
        }
    }
    if ("offset.text" %in% names(object$mapping)){
        data[["offset.text"]] <- data$offset + object$data[[as_name(object$mapping[["offset.text"]])]]
    }else{
        data[["offset.text"]] <- data$offset + default_aes$offset.text
    }
    return(data)
}

reset_mapping <- function(defaultm, inputm){
    ids <- intersect(names(inputm), names(defaultm))
    return(inputm[match(ids, names(inputm))])
}

reset_dot_params <- function(mapping, defaultp, default_aes, params){
    setidx <- intersect(names(default_aes), names(params))
    defaultidx <- setdiff(names(defaultp), names(mapping))
    setidx <- params[match(setidx, names(params))]
    defaultidx <- defaultp[match(defaultidx, names(defaultp))]
    defaultidxs <- setdiff(names(defaultidx), names(setidx))
    setidxs <- setdiff(names(setidx), names(defaultidx))
    defaultidx2 <- intersect(names(defaultidx), names(setidx))
    dot_params <- c(defaultidx[defaultidx2], setidx[setidxs], defaultidx[defaultidxs])
    size_params <- c("barsize", "textsize", "fontsize", "imagesize")
    color_params <- c("barcolor", "textcolor", "fontcolor", "imagecolor")
    colour_params <- c("barcolour", "textcolour", "fontcolour", "imagecolour")
    if (any(size_params %in% names(dot_params))){
        has_barsize <- "barsize" %in% names(dot_params)
        dot_params <- dot_params[names(dot_params)!="size"]
        if (has_barsize) {
            dot_params <- dot_params[names(dot_params)!="linewidth"]
            names(dot_params)[names(dot_params) == "barsize"] <- "linewidth"
        }
        names(dot_params) <- gsub(".*size", "size", names(dot_params))
    }
    if (any(color_params %in% names(dot_params))){
        dot_params <- dot_params[names(dot_params)!="colour"]
        names(dot_params) <- gsub(".*color", "colour", names(dot_params))
    }
    if (any(colour_params %in% names(dot_params))){
        dot_params <- dot_params[names(dot_params)!="colour"]
        names(dot_params) <- gsub(".*colour", "colour", names(dot_params))
    }
    return(dot_params)
}

build_image_layer <- function(data, object, params){
    image_obj <- list()
    check_installed('ggimage', "for `geom_cladelab()` or `geom_striplab()` with geom='image' or geom='phylopic'.")
    label_geom <- switch(object$geom,
                        # image = geom_image_interactive,
                        # phylopic = geom_phylopic_interactive
                        image=get_fun_from_pkg("ggimage", "geom_image_interactive"),
                        phylopic=get_fun_from_pkg("ggimage", "geom_phylopic_interactive")
                        )
    image_obj$data <- data
    image_default_aes <- list(image=NULL,imagesize=0.05, imagecolour=NULL, imagecolor=NULL,
                              size=0.05, colour = NULL, angle = 0, alpha=1, inherit.aes=FALSE,
                              nudge_x=0, nudge_y=0, na.rm = FALSE, by = "width", na.rm = FALSE,position = "identity",
                              stat = "identity", .fun = NULL, image_fun = NULL, hjust = 0.5)
    image_obj$mapping <- reset_mapping(defaultm=image_default_aes,
                                      inputm=object$mapping)
    ifelse(is.null(image_obj$mapping), 
           image_obj$mapping <- aes(x=!!sym("x"), y=!!sym("y")),
           image_obj$mapping <- modifyList(image_obj$mapping, aes(x=!!sym("x"), y=!!sym("y"))))
    image_dot_params <- reset_dot_params(mapping=image_obj$mapping,
                                         defaultp=params,
                                         default_aes=image_default_aes,
                                         params=object$params)
    image_obj <- c(image_obj, image_dot_params)
    image_obj <- do.call("label_geom", image_obj)
    return(image_obj)
}

IPAR_DEFAULTS <- getFromNamespace("IPAR_DEFAULTS", "ggiraph")
IPAR_NAMES <- names(IPAR_DEFAULTS)

build_text_layer <- function(data, object, params, layout){
    text_obj <- list()
    text_obj$data <- data
    if (object$geom=="shadowtext"){
        check_installed('shadowtext', "for `geom_cladelab()` or `geom_striplab()` with geom='shadowtext'.")
        label_geom <- get_fun_from_pkg("shadowtext", "geom_shadowtext_interactive")
        #label_geom <- geom_shadowtext_interactive
    }
    text_default_aes <- list(textcolour="white", textcolor="white", textsize=3.88, 
                             fontsize=3.88, fontcolor="white", fontcolour="white", 
                             colour="white", size=3.88, angle=0, hjust=0.5, vjust=0.5,
                             alpha=NA, family="", fontface=1, lineheight=1.2, inherit.aes=FALSE,
                             nudge_x=0, nudge_y=0, check_overlap=FALSE, show.legend=NA, na.rm=FALSE,
                             stat="identity", position="identity")
    text_default_aes <- c(text_default_aes, IPAR_DEFAULTS)

    shadowtext_default_aes <- c(text_default_aes, list(bg.colour="black", bg.r=0.1))
    label_default_aes <- c(text_default_aes, list(fill="white", label.padding = unit(0.25, "lines"),
                                                  label.r = unit(0.15, "lines"), label.size = 0.25))
    text_obj$mapping <- switch(object$geom,
                              text=reset_mapping(defaultm=text_default_aes, inputm=object$mapping),
                              label=reset_mapping(defaultm=label_default_aes, inputm=object$mapping),
                              shadowtext=reset_mapping(defaultm=shadowtext_default_aes, inputm=object$mapping)
                              )
    if(length(text_obj$mapping)==0){
        text_obj$mapping <- aes(x=!!sym("x"), y=!!sym("y"), label=!!sym("label"), angle=!!sym("angle"))
    }else{
        text_obj$mapping <- modifyList(text_obj$mapping, aes(x=!!sym("x"), y=!!sym("y"), label=!!sym("label"), angle=!!sym("angle")))
    }
    text_dot_params <- switch(object$geom,
                             text= reset_dot_params(mapping=text_obj$mapping,
                                            defaultp=params,
                                            default_aes=text_default_aes,
                                            params=object$params),
                             label=reset_dot_params(mapping=text_obj$mapping,
                                                    defaultp=params,
                                                    default_aes=label_default_aes,
                                                    params=object$params),
                             shadowtext=reset_dot_params(mapping=text_obj$mapping,
                                                         defaultp=params,
                                                         default_aes=shadowtext_default_aes,
                                                         params=object$params)
                             )
    if (object$parse=="emoji"){
        check_installed('emojifont', "for `geom_cladelab()` or `geom_striplab()` with parse='emoji'.")
        emojifont <- "emojifont"
        emoji <- get_fun_from_pkg("emojifont", "emoji")
        require(emojifont, character.only = TRUE) %>% suppressMessages()
        text_obj$data$label <- emoji(text_obj$data$label)
        text_dot_params$family <- "EmojiOne"
        object$parse <- FALSE
    }
    ## `parse` is a parameter of the geom, not an aesthetic, so it has to be
    ## handed over explicitly. Otherwise ggplot2 falls back to the geom's own
    ## `parse` default (FALSE) and `geom_cladelab(parse = TRUE)` silently
    ## renders the label as a literal string. #709
    if (is.null(text_dot_params$parse)) {
        text_dot_params$parse <- if (is.null(object$parse)) FALSE else object$parse
    }
    if (utils::packageVersion("ggplot2") >= "4.0.0" &&
        "label.size" %in% names(text_dot_params)) {
        if (is.null(text_dot_params$linewidth)) {
            text_dot_params$linewidth <- text_dot_params$label.size
        }
        text_dot_params$label.size <- NULL
    }
    text_obj <- c(text_obj, text_dot_params)
    ## circular-like layouts rotate the label along the radius; the flip for
    ## labels that would read backwards and the `angle = "auto"` direction are
    ## worked out at draw time (see cladelabel_geom())
    circular_like <- layout %in% c("circular", "radial", "daylight", "fan",
                                   "unrooted", "ape", "inward_circular",
                                   "equal_angle", "tree_and_leaf", "spiral",
                                   "crown")
    horizontal <- object$params$horizontal
    flip <- circular_like && (is.null(horizontal) || isTRUE(horizontal))
    label_layer <- switch(object$geom,
                          text = do.call("geom_text2_interactive", text_obj),
                          label = do.call("geom_label2_interactive", text_obj),
                          shadowtext = do.call("label_geom", text_obj),
                          NULL)
    if (!is.null(label_layer)) {
        d <- label_layer$data
        m <- label_layer$mapping
        if (is.data.frame(d)) {
            if (".ggtree_auto_angle" %in% names(d) &&
                any(!is.na(d$.ggtree_auto_angle)))
                m <- modifyList(m, aes(.ggtree_auto_angle = .ggtree_auto_angle))
            if (".ggtree_horizontal" %in% names(d))
                m <- modifyList(m, aes(.ggtree_horizontal = .ggtree_horizontal))
        }
        label_layer$mapping <- m
        label_layer$geom <- cladelabel_geom(label_layer$geom, flip = flip)
        text_obj <- list(label_layer)
    }
    return(text_obj)
}
