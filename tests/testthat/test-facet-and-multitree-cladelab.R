test_that("facet_widths scales unnamed and named column widths on ggplot2 4.0+ without warnings (#685)", {
    skip_if_not_installed("ggplotify")

    set.seed(123)
    tr <- ape::rtree(12)
    p <- ggtree(tr, branch.length = "none") + geom_tiplab()
    d1 <- data.frame(id = tr$tip.label, a = runif(12))
    d2 <- data.frame(id = tr$tip.label, b = runif(12) * 10)

    p3 <- p +
        geom_facet(panel = "Bar", data = d1, geom = ggplot2::geom_col,
                   mapping = ggplot2::aes(x = a), orientation = "y", width = 0.7) +
        geom_facet(panel = "Dot", data = d2, geom = ggplot2::geom_point,
                   mapping = ggplot2::aes(x = b))

    ## Inspect the underlying scaled gtable via ggplot_gtable() vs facet_widths()
    gt_raw <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(p3))
    pcols <- sort(unique(gt_raw$layout$l[grepl("^panel-", gt_raw$layout$name)]))
    expect_length(pcols, 3L)

    ## 1. Unnamed widths vector
    expect_no_error({
        pw_unnamed <- facet_widths(p3, widths = c(2.5, 0.8, 1.4))
    })
    expect_s3_class(pw_unnamed, "gg")

    ## Extract embedded gtable from ggplotify annotation_custom layer (layer 2)
    gt_scaled <- pw_unnamed$layers[[2]]$geom_params$grob
    expect_s3_class(gt_scaled, "gtable")
    nums <- as.numeric(gt_scaled$widths[pcols])
    expect_equal(nums / nums[1], c(2.5, 0.8, 1.4) / 2.5, tolerance = 1e-8)

    ## 2. Partial named widths vector (unmentioned panels default to 1)
    pw_named <- facet_widths(p3, widths = c(Dot = 3, Tree = 2))
    gt_named <- pw_named$layers[[2]]$geom_params$grob
    expect_s3_class(gt_named, "gtable")
    nums_n <- as.numeric(gt_named$widths[pcols])
    expect_equal(nums_n / nums_n[2], c(2, 1, 3), tolerance = 1e-8)

    ## 3. Unknown panel name warns cleanly without corrupting vector length
    expect_warning(
        pw_unk <- facet_widths(p3, widths = c(Tree = 2, NonExistent = 5)),
        "Ignored unknown facet panel"
    )
    expect_s3_class(pw_unk, "gg")

    ## 4. Invalid lengths or non-positive values abort with clear messages
    expect_error(facet_widths(p3, widths = c(1, 2)), "must match the number of facet columns")
    expect_error(facet_widths(p3, widths = c(1, -1, 2)), "positive finite")
})

test_that("facet_widths handles multi-row x multi-col facet_grid and character facet_wrap", {
    skip_if_not_installed("ggplotify")

    p_grid <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
        ggplot2::geom_point() +
        ggplot2::facet_grid(am ~ cyl)

    pw_grid <- facet_widths(p_grid, widths = c("4" = 1, "6" = 2, "8" = 3))
    gt_g <- pw_grid$layers[[2]]$geom_params$grob
    pcols_g <- sort(unique(gt_g$layout$l[grepl("^panel-", gt_g$layout$name)]))
    expect_length(pcols_g, 3L)
    expect_equal(as.numeric(gt_g$widths[pcols_g]), c(1, 2, 3), tolerance = 1e-8)

    ## Character facet_wrap (e.g. .id on multiPhylo)
    trs <- c(Alpha = ape::rtree(4), Beta = ape::rtree(5))
    p_wrap <- ggtree(trs) + ggplot2::facet_wrap(~.id)
    pw_wrap <- facet_widths(p_wrap, widths = c(Alpha = 1.5, Beta = 2.5))
    gt_w <- pw_wrap$layers[[2]]$geom_params$grob
    pcols_w <- sort(unique(gt_w$layout$l[grepl("^panel-", gt_w$layout$name)]))
    expect_equal(as.numeric(gt_w$widths[pcols_w]), c(1.5, 2.5), tolerance = 1e-8)
})

test_that("facet_labeller preserves align = 'x' row orientation as well as align = 'y' columns", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr)
    d <- data.frame(x = c(0.5, 1.0, 1.8), y = c(10, 20, 15))
    q_x <- facet_plot(p, panel = "series", data = d, geom = ggplot2::geom_line,
                      mapping = ggplot2::aes(x = x, y = y), align = "x")
    q_xlab <- facet_labeller(q_x, c(Tree = "Phylogeny", series = "Cases"))
    b_x <- ggplot2::ggplot_build(q_xlab)
    expect_equal(b_x$layout$layout$ROW, c(1L, 2L))
    expect_equal(b_x$layout$layout$COL, c(1L, 1L))
})

test_that("geom_cladelab and geom_hilight facet cleanly on treedataList without infinite loop or Cartesian join (#603)", {
    set.seed(0)
    lg <- tidytree::full_join(
        by = "node",
        ape::rtree(5),
        data.frame(node = c(7L, 9L), clade = c("Clade_A", "Clade_B"), grp = c("G1", "G2"))
    )
    sm <- tidytree::full_join(
        by = "node",
        ape::rtree(3),
        data.frame(node = 5L, clade = "Clade_C", grp = "G3")
    )
    ## Third tree with colliding node ID 7 AND fourth tree with zero clade labels!
    same_id <- tidytree::full_join(
        by = "node",
        ape::rtree(5),
        data.frame(node = 7L, clade = "Clade_D_sameNode7", grp = "G4")
    )
    empty_tr <- tidytree::full_join(
        by = "node",
        ape::rtree(4),
        data.frame(node = integer(0), clade = character(0), grp = character(0))
    )
    trs <- structure(
        list(lg = lg, sm = sm, same_id = same_id, empty_tr = empty_tr),
        class = "treedataList"
    )

    p <- ggtree(trs) +
        geom_hilight(
            data = td_filter(!is.na(clade)),
            mapping = ggplot2::aes(node = node, fill = grp),
            alpha = 0.25
        ) +
        geom_cladelab(
            data = td_filter(!is.na(clade)),
            mapping = ggplot2::aes(node = node, label = clade, colour = grp)
        ) +
        ggplot2::facet_wrap(~.id, scales = "free")

    b <- ggplot2::ggplot_build(p)

    ## Verify all 4 facet panels exist and exactly 4 clade labels (no 2x2 Cartesian product on node 7!)
    expect_equal(nrow(b$layout$layout), 4L)
    lbl_layers <- Filter(function(df) "label" %in% names(df) && any(grepl("^Clade_", df$label)), b$data)
    expect_length(lbl_layers, 1L)
    lbl_df <- lbl_layers[[1]]
    expect_equal(nrow(lbl_df), 4L)
    expect_setequal(lbl_df$label, c("Clade_A", "Clade_B", "Clade_C", "Clade_D_sameNode7"))
    ## Clade_A and Clade_D_sameNode7 (both node 7!) must sit in different facet panels
    panel_A <- lbl_df$PANEL[lbl_df$label == "Clade_A"]
    panel_D <- lbl_df$PANEL[lbl_df$label == "Clade_D_sameNode7"]
    expect_false(identical(panel_A, panel_D))

    ## Verify single-tree coordinates match per-panel coordinates identically (zero overfitting)
    b_lg <- ggplot2::ggplot_build(
        ggtree(lg) + geom_cladelab(data = td_filter(!is.na(clade)),
                                   mapping = ggplot2::aes(node = node, label = clade))
    )
    single_lg_lbl <- Filter(function(df) "label" %in% names(df) && any(grepl("^Clade_", df$label)), b_lg$data)[[1]]
    facet_lg_lbl <- lbl_df[lbl_df$label %in% c("Clade_A", "Clade_B"), ]
    single_lg_lbl <- single_lg_lbl[order(single_lg_lbl$label), ]
    facet_lg_lbl <- facet_lg_lbl[order(facet_lg_lbl$label), ]
    expect_equal(facet_lg_lbl$x, single_lg_lbl$x)
    expect_equal(facet_lg_lbl$y, single_lg_lbl$y)
})

test_that("geom_cladelab added after geom_facet stays isolated inside the Tree panel", {
    set.seed(42)
    tr <- ape::rtree(6)
    dd <- data.frame(id = tr$tip.label, val = seq_len(6))
    p <- ggtree(tr) +
        geom_facet(panel = "Trait", data = dd, geom = ggplot2::geom_col,
                   mapping = ggplot2::aes(x = val), orientation = "y", width = 0.7) +
        geom_cladelab(node = 8, label = "Subclade")

    b <- ggplot2::ggplot_build(p)
    lbl_df <- Filter(function(df) "label" %in% names(df) && any(df$label == "Subclade", na.rm = TRUE), b$data)[[1]]
    expect_equal(nrow(lbl_df), 1L)
    expect_equal(as.character(lbl_df$PANEL), "1")

    ## Multiple geom_facet layers targeting the SAME panel + prior td_filter() layer must not duplicate factor levels
    p_multi_layer <- ggtree(tr) +
        geom_point(data = td_filter(isTip), size = 1.5) +
        geom_facet(panel = "Trait", data = dd, geom = ggplot2::geom_col,
                   mapping = ggplot2::aes(x = val), orientation = "y", width = 0.7) +
        geom_facet(panel = "Trait", data = dd, geom = ggplot2::geom_point,
                   mapping = ggplot2::aes(x = val))
    expect_equal(levels(p_multi_layer$data$.panel), c("Tree", "Trait"))
    expect_no_error(ggplot2::ggplot_build(p_multi_layer))

    ## Multi-tree geom_tiplab must match parent within each PANEL, never across panels
    t_big <- ape::read.tree(text = "(((t1:0.2,t2:0.2):0.3,(t3:0.25,t4:0.25):0.25):0.4,((t5:0.3,t6:0.3):0.2,(t7:0.35,t8:0.35):0.15):0.4);")
    t_sml <- ape::read.tree(text = "(((s1:0.18,s2:0.22):0.35,s3:0.45):0.3,(s4:0.25,s5:0.25):0.4);")
    p_tip <- ggtree(c(A = t_big, B = t_sml)) + geom_tiplab() + ggplot2::facet_wrap(~.id, scales = "free")
    b_tip <- ggplot2::ggplot_build(p_tip)
    tip_df <- b_tip$data[[length(b_tip$data)]]
    expect_true(all(tip_df$x_from <= tip_df$x, na.rm = TRUE))
})

test_that("multi-tree clade/hilight/striplab work with custom non-.id columns, caller-frame subset, and reverse-ordered data", {
    tr1 <- ape::read.tree(text = "((a1:1,a2:1):1,(a3:1,a4:1):1);")
    tr2 <- ape::read.tree(text = "((b1:1,b2:1):1,(b3:1,b4:1):1);")
    df1 <- fortify(tr1); df1$cohort <- "Cohort_1"
    df2 <- fortify(tr2); df2$cohort <- "Cohort_2"
    stacked <- rbind(df1, df2)  # NO `.id` column at all!

    ## Caller-frame local variable inside aes(subset = ...) + reverse node order in user data
    local_target_nodes <- c(7L, 6L)
    ann_df <- data.frame(
        cohort = c("Cohort_2", "Cohort_1"),
        nd = c(7L, 6L),
        clade_title = c("C2_Node7", "C1_Node6"),
        tag_col = c("SecondTree", "FirstTree"),
        stringsAsFactors = FALSE
    )

    ## Note: geom_cladelab & geom_hilight added BEFORE facet_wrap(~cohort)
    p <- ggtree(stacked) +
        geom_hilight(data = ann_df,
                     mapping = ggplot2::aes(node = nd, fill = tag_col, subset = nd %in% local_target_nodes)) +
        geom_cladelab(data = ann_df,
                      mapping = ggplot2::aes(node = nd, label = clade_title, colour = tag_col,
                                             subset = nd %in% local_target_nodes)) +
        geom_striplab(taxa1 = 1, taxa2 = 2, label = "NumericStrip") +
        ggplot2::facet_wrap(~cohort, scales = "free")

    b <- expect_no_error(ggplot2::ggplot_build(p))
    cl_df <- Filter(function(d) "label" %in% names(d) && any(d$label %in% c("C2_Node7", "C1_Node6")), b$data)[[1]]
    expect_equal(nrow(cl_df), 2L)
    ## Cohort_1 is PANEL 1 -> C1_Node6; Cohort_2 is PANEL 2 -> C2_Node7 (no row-order scrambling!)
    expect_equal(cl_df$label[as.character(cl_df$PANEL) == "1"], "C1_Node6")
    expect_equal(cl_df$label[as.character(cl_df$PANEL) == "2"], "C2_Node7")
    expect_length(unique(cl_df$colour), 2L)

    strip_df <- Filter(function(d) "label" %in% names(d) && any(d$label == "NumericStrip"), b$data)[[1]]
    expect_equal(nrow(strip_df), 2L)
    expect_setequal(as.character(strip_df$PANEL), c("1", "2"))
})

test_that("facet_labeller preserves unmapped 2D facet_grid row strips and facet_widths rejects ambiguous multi-row facet_wrap names", {
    df2d <- data.frame(
        row_g = rep(c("Row1", "Row2"), each = 3L),
        col_g = rep(c("ColA", "ColB", "ColC"), times = 2L),
        x = 1:6, y = 1:6
    )
    p2d <- ggplot2::ggplot(df2d, ggplot2::aes(x, y)) +
        ggplot2::geom_point() +
        ggplot2::facet_grid(row_g ~ col_g)
    p2d_relab <- facet_labeller(p2d, c(ColA = "Renamed_A"))
    gt2d <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(p2d_relab))
    strip_grobs <- gt2d$grobs[grepl("^strip-", gt2d$layout$name)]
    strip_texts <- unlist(lapply(strip_grobs, function(g) {
        vapply(g$grobs, function(sg) {
            ch <- sg$children
            tx <- unlist(lapply(ch, function(c1) c1$children[[1]]$label))
            paste(tx, collapse = "")
        }, character(1))
    }))
    expect_true("Renamed_A" %in% strip_texts)
    expect_true(all(c("Row1", "Row2") %in% strip_texts))

    ## 2x2 facet_wrap where Column 1 stacks T1 and T3 cannot take ambiguous per-panel named widths
    p_wrap2x2 <- ggplot2::ggplot(
        data.frame(p = c("T1", "T2", "T3", "T4"), x = 1:4, y = 1:4),
        ggplot2::aes(x, y)
    ) + ggplot2::geom_point() + ggplot2::facet_wrap(~p, ncol = 2L)
    expect_error(facet_widths(p_wrap2x2, c(T1 = 2, T3 = 0.5)), "multi-row")
    expect_no_error(facet_widths(p_wrap2x2, c(2, 1)))
})
