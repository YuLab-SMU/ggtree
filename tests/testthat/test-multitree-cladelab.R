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

test_that("late 2-D facets preserve whole trees with sparse annotations", {
    trees <- lapply(1:4, function(i) {
        set.seed(i)
        d <- fortify(ape::rtree(4))
        d$clade <- ifelse(d$node == 6L, paste0("Clade_", i), NA_character_)
        d$cohort <- if (i <= 2) "A" else "B"
        d$treat <- if (i %% 2) "T1" else "T2"
        d
    })
    stacked <- do.call(rbind, trees)
    expect_equal(ggtree:::.detect_tree_group_cols(stacked), c("cohort", "treat"))
    layer <- geom_cladelab(node = 6L, label = "X")
    built <- ggplot_build(ggtree(stacked) + layer + facet_grid(cohort ~ treat, scales = "free"))
    for (i in seq_along(trees)) {
        single <- ggplot_build(ggtree(trees[[i]]) + layer)
        for (j in 3:4) {
            panel <- built$data[[j]]
            panel <- panel[as.integer(panel$PANEL) == i, ]
            for (col in intersect(c("x", "y", "xend", "yend"), names(panel))) {
                expect_equal(panel[[col]], single$data[[j]][[col]])
            }
        }
    }

    # A partial key should expand to both treatments of B, and only those.
    ann <- data.frame(cohort = "B", node = 6L, lab = "B only")
    p <- ggtree(stacked) + facet_grid(cohort ~ treat, scales = "free") +
        geom_cladelab(data = ann, mapping = aes(node = node, label = lab),
                      extend = c(0.25, 0.5))
    partial <- ggplot_build(p)
    expect_equal(as.integer(partial$data[[3]]$PANEL), 3:4)
    expect_equal(partial$data[[3]]$label, rep("B only", 2))
    expect_equal(partial$data[[4]]$y, built$data[[4]]$y[3:4] - 0.5)
    expect_equal(partial$data[[4]]$yend, built$data[[4]]$yend[3:4] + 0.25)
})

test_that("partial keys validate each row even when another tree matches the same node", {
    set.seed(42)
    big <- fortify(ape::rtree(5))
    small <- fortify(ape::rtree(3))
    big$cohort <- "C1"
    small$cohort <- "C2"
    big$treat <- small$treat <- "T1"
    p <- ggtree(rbind(big, small)) + facet_grid(cohort ~ treat, scales = "free")
    ann <- data.frame(cohort = c("C1", "C2"), node = c(6L, 8L), lab = c("ok", "bad"))
    mapping <- aes(node = node, label = lab)
    expect_error(p + geom_cladelab(data = function(d) ann, mapping = mapping), "clade node id 8")
    ann$node <- 8L
    expect_error(p + geom_cladelab(data = ann, mapping = mapping), "clade node id 8")
    expect_error(p + geom_hilight(data = ann, mapping = aes(node = node)), "clade node id 8")
    ann$other <- 1L
    expect_error(p + geom_striplab(data = ann, mapping = aes(taxa1 = node, taxa2 = other,
                                                             label = lab)), "does not co-occur")
    ann$node <- c(8L, 4L)
    b <- ggplot_build(p + geom_cladelab(data = function(d) ann, mapping = mapping))
    expect_equal(b$data[[3]]$label, c("ok", "bad"))
    expect_equal(as.integer(b$data[[3]]$PANEL), 1:2)
})

test_that("geom_strip reports taxa split across trees", {
    a <- ape::read.tree(text = "((a1:1,a2:1):1,a3:1);")
    b <- ape::read.tree(text = "((b1:1,b2:1):1,b3:1);")
    trees <- structure(list(A = a, B = b), class = "treedataList")
    expect_error(ggtree(trees) + geom_strip("a1", "b1", label = "x") + facet_wrap(~.id),
                 "Requested taxa pair does not co-occur within any single tree")
})

test_that("subset filters unmatched annotations before clade and highlight validation", {
    set.seed(0)
    trs <- structure(list(A = ape::rtree(5), B = ape::rtree(3)), class = "treedataList")
    ann <- data.frame(node = c(7L, 999L), clade = c("good", "junk"))
    p <- ggtree(trs) + facet_wrap(~.id, scales = "free")
    local_keep <- 7L
    lab <- ggplot_build(p + geom_cladelab(data = ann,
        mapping = aes(node = node, label = clade, subset = node != 999L)))
    expect_equal(lab$data[[3]]$label, "good")
    expect_equal(as.integer(lab$data[[3]]$PANEL), 1L)
    hi <- ggplot_build(p + geom_hilight(data = ann,
        mapping = aes(node = node, subset = node %in% local_keep)))
    expect_equal(as.integer(hi$data[[3]]$PANEL), 1L)
    joined <- ggplot_build(p + geom_cladelab(data = ann,
        mapping = aes(node = node, label = clade, subset = !isTip & node %in% local_keep)))
    expect_equal(joined$data[[3]]$label, "good")
    empty <- p + geom_hilight(data = ann, mapping = aes(node = node, subset = node < 0))
    expect_length(empty$layers, length(p$layers))
    expect_error(p + geom_cladelab(data = ann,
        mapping = aes(node = node, label = clade, subset = node > 0)), "clade node id 999")
    expect_error(p + geom_hilight(data = ann, mapping = aes(node = node)), "clade node id 999")
})

test_that("missing facet values stay distinct from literal NA in single and composite keys", {
    set.seed(727)
    a <- fortify(ape::rtree(4))
    b <- fortify(ape::rtree(4))
    a$cohort <- "C1"
    b$cohort <- NA_character_
    layer <- geom_cladelab(node = 6L, label = "x")
    p <- ggtree(rbind(a, b)) + layer + facet_wrap(~cohort, scales = "free")
    built <- ggplot_build(p)
    expect_equal(as.integer(built$data[[3]]$PANEL), 1:2)
    for (i in 1:2) {
        single <- ggplot_build(ggtree(list(a, b)[[i]]) + layer)
        expect_equal(built$data[[3]]$x[i], single$data[[3]]$x)
        expect_equal(built$data[[4]]$y[i], single$data[[4]]$y)
        expect_equal(built$data[[4]]$yend[i], single$data[[4]]$yend)
    }

    a$cohort <- "NA"
    a$treat <- b$treat <- "T1"
    ann <- data.frame(cohort = c(NA_character_, "NA"), node = 6L, lab = c("missing", "literal"))
    p <- ggtree(rbind(a, b)) + facet_grid(cohort ~ treat) +
        geom_cladelab(data = ann, mapping = aes(node = node, label = lab))
    built <- ggplot_build(p)
    labels <- built$data[[3]]
    groups <- built$layout$layout$cohort[as.integer(labels$PANEL)]
    expect_equal(labels$label[is.na(groups)], "missing")
    expect_equal(labels$label[!is.na(groups)], "literal")
})
