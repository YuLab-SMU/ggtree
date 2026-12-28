library(ggplot2)
library(ggtree)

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

    expect_equal(nrow(b$layout$layout), 4L)
    lbl_layers <- Filter(function(df) "label" %in% names(df) && any(grepl("^Clade_", df$label)), b$data)
    expect_length(lbl_layers, 1L)
    lbl_df <- lbl_layers[[1]]
    expect_equal(nrow(lbl_df), 4L)
    expect_setequal(lbl_df$label, c("Clade_A", "Clade_B", "Clade_C", "Clade_D_sameNode7"))
    panel_A <- lbl_df$PANEL[lbl_df$label == "Clade_A"]
    panel_D <- lbl_df$PANEL[lbl_df$label == "Clade_D_sameNode7"]
    expect_false(identical(panel_A, panel_D))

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

test_that("geom_cladelab added after geom_facet stays isolated inside the Tree panel and multi-tree tiplab stays within PANEL", {
    set.seed(42)
    tr <- ape::rtree(6)
    dd <- data.frame(id = tr$tip.label, val = seq_len(6))
    p <- ggtree(tr) +
        geom_facet(panel = "Trait", data = dd, geom = ggplot2::geom_col,
                   mapping = ggplot2::aes(x = val), orientation = "y", width = 0.7) +
        geom_cladelab(node = 8, label = "Subclade")

    b <- suppressWarnings(ggplot2::ggplot_build(p))
    lbl_df <- Filter(function(df) "label" %in% names(df) && any(df$label == "Subclade", na.rm = TRUE), b$data)[[1]]
    expect_equal(nrow(lbl_df), 1L)
    expect_equal(as.character(lbl_df$PANEL), "1")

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
    stacked <- rbind(df1, df2)

    local_target_nodes <- c(7L, 6L)
    ann_df <- data.frame(
        cohort = c("Cohort_2", "Cohort_1"),
        nd = c(7L, 6L),
        clade_title = c("C2_Node7", "C1_Node6"),
        tag_col = c("SecondTree", "FirstTree"),
        stringsAsFactors = FALSE
    )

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
    expect_equal(cl_df$label[as.character(cl_df$PANEL) == "1"], "C1_Node6")
    expect_equal(cl_df$label[as.character(cl_df$PANEL) == "2"], "C2_Node7")
    expect_length(unique(cl_df$colour), 2L)

    strip_df <- Filter(function(d) "label" %in% names(d) && any(d$label == "NumericStrip"), b$data)[[1]]
    expect_equal(nrow(strip_df), 2L)
    expect_setequal(as.character(strip_df$PANEL), c("1", "2"))
})
