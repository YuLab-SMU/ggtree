library(ggplot2)
library(ggtree)

test_that("%+>% excludes NA internal-node matches, works standalone, and matches merge() on valid keys", {
    set.seed(42)
    tr <- ape::rtree(20)
    p <- ggtree(tr)

    ## Standalone call before add_panel() + NA IDs in metadata
    ann_na <- rbind(
        data.frame(id = tr$tip.label[1:12], val = rnorm(12), grp = rep(c("X", "Y"), 6)),
        data.frame(id = c(NA_character_, NA_character_), val = c(99, 100), grp = c("X", "Y"))
    )
    res_standalone <- p %+>% ann_na
    expect_equal(nrow(res_standalone), 12L)
    expect_true(all(res_standalone$isTip))
    expect_false(any(res_standalone$val >= 99))

    ## 1-to-many join equivalence against non-NA base::merge
    p_fac <- ggtree:::add_panel(p, "Trait")
    ann_multi <- data.frame(
        id = rep(sample(tr$tip.label, 15), each = 6),
        cond = rep(paste0("C", 1:6), 15),
        v = rnorm(90),
        stringsAsFactors = FALSE
    )
    got <- p_fac %+>% ann_multi

    df_tree <- as.data.frame(p_fac$data)
    df_tips <- df_tree[!is.na(df_tree$label), setdiff(names(df_tree), c("node", "parent", "x", "branch", "angle"))]
    ref <- merge(df_tips, ann_multi, by.x = "label", by.y = 1)
    ref$.panel <- factor("Trait", levels = c("Tree", "Trait"))
    ref <- ref[order(ref$y), ]
    rownames(ref) <- NULL
    rownames(got) <- NULL

    ## Within equal `y` (6 rows per tip), order by `cond` to compare deterministically
    got_ord <- got[order(got$y, got$cond), ]
    ref_ord <- ref[order(ref$y, ref$cond), ]
    rownames(got_ord) <- NULL
    rownames(ref_ord) <- NULL
    expect_equal(got_ord, ref_ord)
})

test_that("vectorized gheatmap preserves tile geometry, collapsed-clade rows, and missing-tip NA fill", {
    set.seed(11)
    tr <- ape::rtree(12)
    p <- ggtree(tr)

    ## Matrix with 2 missing tips and custom column levels
    mat <- matrix(rnorm(30), nrow = 10, ncol = 3,
                  dimnames = list(tr$tip.label[1:10], c("M1", "M2", "M3")))
    p_hm <- expect_warning(
        gheatmap(p, mat, colnames_level = c("M3", "M1", "M2")),
        "missing from `data` row names"
    )
    tile_df <- p_hm$layers[[3]]$data
    expect_equal(nrow(tile_df), 12L * 3L)
    expect_equal(levels(tile_df$variable), c("M3", "M1", "M2"))
    expect_equal(sum(is.na(tile_df$value)), 2L * 3L)

    ## Character data.frame with empty string "" converted to NA
    df_chr <- data.frame(
        c1 = c("high", "", rep("low", 10)),
        c2 = rep("mid", 12),
        row.names = tr$tip.label,
        stringsAsFactors = FALSE
    )
    p_chr <- gheatmap(p, df_chr)
    expect_true(anyNA(p_chr$layers[[3]]$data$value))

    ## Reordered `colnames_level` + named `custom_column_labels` aligns labels to exact column x-positions
    mat_full <- matrix(seq_len(36), nrow = 12, ncol = 3,
                       dimnames = list(tr$tip.label, c("M1", "M2", "M3")))
    p_custom_named <- gheatmap(
        p, mat_full,
        colnames_level = c("M3", "M1", "M2"),
        custom_column_labels = c("Marker 1" = "M1", "Marker 3" = "M3", "Marker 2" = "M2")
    )
    ax_n <- attr(p_custom_named, "data_axis")
    expect_equal(as.character(ax_n$from), c("M3", "M1", "M2"))
    expect_equal(ax_n$custom_labels, c("Marker 3", "Marker 1", "Marker 2"))
    expect_true(all(diff(ax_n$to) > 0))

    ## Mixed numeric + factor data.frame converts factors by label, not integer codes
    df_mix <- data.frame(
        num_c = seq_len(12),
        fac_c = factor(rep(c("Alpha", "Beta"), 6)),
        row.names = tr$tip.label
    )
    p_mix <- gheatmap(p, df_mix)
    expect_true(all(c("Alpha", "Beta") %in% p_mix$layers[[3]]$data$value))
})
