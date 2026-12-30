library(ggplot2)
library(ggtree)

measure_pdf_panel_widths <- function(p) {
    tf <- tempfile(fileext = ".pdf")
    grDevices::pdf(tf, width = 9, height = 5)
    on.exit({
        grDevices::dev.off()
        unlink(tf)
    }, add = TRUE)
    grid::grid.newpage()
    grid::grid.draw(ggplot2::ggplotGrob(p))
    grid::grid.force()
    vp <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)
    idx <- which(grepl("^panel-[0-9]+-[0-9]+\\.", vp$name))
    res <- lapply(idx, function(k) {
        grid::downViewport(grid::vpPath(sub("^ROOT::", "", vp$vpPath[k]), vp$name[k]))
        w <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
        grid::upViewport(0)
        data.frame(name = vp$name[k], w = w, stringsAsFactors = FALSE)
    })
    out <- do.call(rbind, res)
    out <- out[!duplicated(out$name), , drop = FALSE]
    col_id <- as.integer(sub("^panel-([0-9]+)-.*$", "\\1", out$name))
    out$w[order(col_id)]
}

test_that("facet_widths sets exact physical column ratios under ggplot2 4.0 (#685)", {

    set.seed(123)
    tr <- ape::rtree(15)
    p <- ggtree(tr, branch.length = "none")
    d_bar <- data.frame(
        id = rep(tr$tip.label, 2),
        grp = rep(c("A", "B"), each = 15),
        val = stats::runif(30)
    )
    d_dot <- data.frame(id = tr$tip.label, fc = stats::rnorm(15))

    p3 <- p +
        geom_facet(panel = "bar", data = d_bar, geom = geom_col,
                   mapping = aes(x = val, fill = grp), orientation = "y") +
        geom_facet(panel = "dot", data = d_dot, geom = geom_point,
                   mapping = aes(x = fc))

    ## Unnamed vector (zero warnings even with geom_col across empty sibling panels!)
    expect_silent(fw_unnamed <- facet_widths(p3, widths = c(1, 2.5, 0.8)))
    w_u <- measure_pdf_panel_widths(fw_unnamed)
    expect_equal(w_u / w_u[1L], c(1, 2.5, 0.8), tolerance = 1e-3)

    ## Named vector (partial & reordered)
    expect_silent(fw_named <- facet_widths(p3, widths = c(dot = 0.6, bar = 2.2)))
    w_n <- measure_pdf_panel_widths(fw_named)
    expect_equal(w_n / w_n[1L], c(1.0, 2.2, 0.6), tolerance = 1e-3)

    ## Plain ggplot with facet_wrap and multi-row facet_grid
    df_plain <- data.frame(
        x = 1:12, y = 1:12,
        col_g = rep(c("C1", "C2", "C3"), 4),
        row_g = rep(c("R1", "R2"), each = 6)
    )
    p_grid <- ggplot(df_plain, aes(x, y)) + geom_point() + facet_grid(row_g ~ col_g)
    fw_grid <- facet_widths(p_grid, c(C1 = 1, C2 = 3, C3 = 1.5))
    w_g <- measure_pdf_panel_widths(fw_grid)
    ## 2 rows x 3 cols -> unique widths per col follow 1 : 3 : 1.5
    expect_equal(w_g[c(1, 3, 5)] / w_g[1L], c(1, 3, 1.5), tolerance = 1e-3)

    ## Validation errors on invalid widths
    expect_error(facet_widths(p3, c(1, 2)), "must match the number of facet columns")
    expect_error(facet_widths(p3, c(1, -1, 1)), "positive finite")
})

test_that("facet_labeller preserves align = 'x' row orientation and non-unit geom_col bar widths stay accurate", {
    tr <- ape::rtree(10)
    p <- ggtree(tr)
    d_x <- data.frame(x = seq(0, 100, by = 10), rate = seq_len(11))

    px <- p + geom_facet(panel = "Rate", data = d_x, geom = geom_col,
                         mapping = aes(x = x, y = rate), align = "x")
    px_lbl <- facet_labeller(px, c(Tree = "Phylogeny", Rate = "Rate Series"))
    expect_silent(bx <- ggplot_build(px_lbl))

    expect_equal(as.integer(bx$layout$layout$ROW), c(1L, 2L))
    expect_equal(as.integer(bx$layout$layout$COL), c(1L, 1L))
    ## Bar width on x = 0, 10, ..., 100 must reflect resolution 10 (width = 9), not empty-panel 1 (0.9)
    bar_built <- bx$data[[length(bx$data)]]
    expect_equal(bar_built$xmax[1L] - bar_built$xmin[1L], 9.0, tolerance = 1e-6)

    ## `x` is shared with `p$data`, leaving only 1 extra column (`rate`) in `facet_data()`
    fd <- facet_data(px, "Rate")
    expect_s3_class(fd, "data.frame")
    expect_equal(nrow(fd), 11L)
    expect_equal(fd$rate, 1:11)
})

test_that("add_panel supports multi-layer same-panel stacking and does not mutate base plot layers", {
    tr <- ape::rtree(8)
    p0 <- ggtree(tr) + xlim_tree(4)
    d <- data.frame(id = tr$tip.label, score = seq_len(8))

    ## Two layers targeting the same panel "Score"
    p_two <- p0 +
        geom_facet(panel = "Score", data = d, geom = geom_col,
                   mapping = aes(x = score), orientation = "y") +
        geom_facet(panel = "Score", data = d, geom = geom_point,
                   mapping = aes(x = score))
    expect_equal(levels(p_two$data$.panel), c("Tree", "Score"))
    expect_silent(ggplot_build(p_two))

    ## Base plot p0 was not mutated in place and can be reused safely
    expect_false(".panel" %in% names(p0$data))
    p_reuse <- p0 + geom_facet(panel = "Score", data = d, geom = geom_point,
                               mapping = aes(x = score))
    expect_equal(levels(p_reuse$data$.panel), c("Tree", "Score"))
})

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

test_that("overlaying geom_facet on an earlier panel, cumulative facet_labeller, and layer-only expression facet_widths work", {

    tr <- ape::rtree(10)
    p0 <- ggtree(tr)
    d1 <- data.frame(id = tr$tip.label, v1 = seq_len(10))
    d2 <- data.frame(id = tr$tip.label, v2 = seq_len(10) * 2)

    ## Trait1 -> facet_labeller -> Trait2 -> second overlay layer targeting Trait1 (not Trait2!)
    p_multi <- p0 +
        geom_facet(panel = "Trait1", data = d1, geom = geom_col,
                   mapping = aes(x = v1), orientation = "y")
    p_multi <- facet_labeller(p_multi, c(Tree = "Phylogeny", Trait1 = "Primary Trait"))
    p_multi <- p_multi +
        geom_facet(panel = "Trait2", data = d2, geom = geom_point,
                   mapping = aes(x = v2)) +
        geom_facet(panel = "Trait1", data = d1, geom = geom_point,
                   mapping = aes(x = v1))

    ## Both Trait1 layers belong to panel "Trait1", while Trait2 has 1 layer
    fd1 <- facet_data(p_multi, "Trait1")
    fd2 <- facet_data(p_multi, "Trait2")
    expect_type(fd1, "list")
    expect_length(fd1, 2L)
    expect_s3_class(fd2, "data.frame")

    ## Custom facet_labeller mappings survived adding Trait2 and Trait1 overlay
    expect_equal(unname(attr(p_multi, "facet_labels")[c("Tree", "Trait1", "Trait2")]),
                 c("Phylogeny", "Primary Trait", "Trait2"))

    ## Layer-only ggplot() (`p$data` is waiver()) + computed expression facet + named facet_widths
    df_layer_only <- data.frame(x = 1:9, y = 1:9, g = rep(1:3, each = 3))
    p_expr_fac <- ggplot() +
        geom_point(data = df_layer_only, aes(x, y)) +
        facet_grid(~ paste0("Grp_", g))
    fw_expr <- facet_widths(p_expr_fac, c(Grp_2 = 2.5, Grp_3 = 0.75))
    w_e <- measure_pdf_panel_widths(fw_expr)
    expect_equal(w_e / w_e[1L], c(1.0, 2.5, 0.75), tolerance = 1e-3)

    ## Unknown panel name in `widths` emits clear warning
    expect_warning(facet_widths(p_expr_fac, c(NonExistent = 2.0)), "Unknown facet panel")

    ## Plain 2D facet_grid preserves unmapped row strips under facet_labeller()
    df2d <- data.frame(
        row_g = rep(c("Row1", "Row2"), each = 3L),
        col_g = rep(c("ColA", "ColB", "ColC"), times = 2L),
        x = 1:6, y = 1:6
    )
    p2d <- ggplot(df2d, aes(x, y)) + geom_point() + facet_grid(row_g ~ col_g)
    p2d_relab <- facet_labeller(p2d, c(ColA = "Renamed_A"))
    gt2d <- ggplot_gtable(ggplot_build(p2d_relab))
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

    ## 2x2 facet_wrap rejects ambiguous per-panel named widths while allowing unnamed column widths
    p_wrap2x2 <- ggplot(
        data.frame(p = c("T1", "T2", "T3", "T4"), x = 1:4, y = 1:4),
        aes(x, y)
    ) + geom_point() + facet_wrap(~p, ncol = 2L)
    expect_error(facet_widths(p_wrap2x2, c(T1 = 2, T3 = 0.5)), "multi-row")
    expect_silent(facet_widths(p_wrap2x2, c(2, 1)))
})

test_that("named widths follow displayed columns after reordering", {
    p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
    grids <- list(
        p + facet_grid(~factor(cyl, levels = c(8, 4, 6))),
        p + facet_wrap(~cyl, nrow = 1, dir = "tr")
    )
    for (g in grids) {
        w <- measure_pdf_panel_widths(facet_widths(g, c("8" = 3)))
        expect_equal(w / min(w), c(3, 1, 1), tolerance = 1e-3)
    }
    expect_error(facet_widths(p + facet_grid(~cyl + gear), c("4" = 2)),
                 "one facet column")
})

test_that("relabel preserves parameters and handles computed layer-only strips", {
    p <- ggplot() + geom_point(data = mtcars, aes(wt, mpg)) +
        facet_wrap(~paste0("C", cyl), nrow = 1, dir = "tr",
                   strip.position = "bottom", drop = FALSE, labeller = label_both)
    old <- p$facet$params
    q <- facet_labeller(facet_labeller(p, c(C8 = "C6")), c(C6 = "Six"))
    expect_identical(p$facet$params, old)
    keep <- setdiff(names(old), "labeller")
    expect_identical(q$facet$params[keep], old[keep])
    labels <- data.frame(cyl = c("C8", "C6", "C4"))
    expect_equal(q$facet$params$labeller(labels),
                 label_both(data.frame(cyl = c("C6", "Six", "C4"))))
    expect_silent(ggplotGrob(q))
})

test_that("matching row and column values do not cause cross-axis renames", {
    p <- ggplot(mtcars, aes(wt, mpg)) + geom_point() +
        facet_grid(gear ~ cyl, switch = "both", as.table = FALSE)
    q <- facet_labeller(p, c("4" = "Four"))
    labels <- data.frame(gear = "4")
    attr(labels, "type") <- "rows"
    expect_identical(q$facet$params$labeller(labels), label_value(labels))
    expect_silent(ggplotGrob(q))
})

test_that("empty layer data and inherited layers can share a facet plot", {
    p <- ggplot(mtcars, aes(wt, mpg)) + geom_point() +
        geom_point(data = mtcars[0, ]) + coord_flip()
    q <- ggtree:::add_panel(p, "extra")
    expect_equal(nrow(q$layers[[2]]$data), 0L)
    expect_false(".panel" %in% names(p$layers[[2]]$data))
    expect_silent(ggplotGrob(q))
})

test_that("fixed aspect coordinates survive adding and relabelling panels", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr) + coord_fixed(ratio = 2)
    d <- data.frame(id = tr$tip.label, score = 1:4)
    for (axis in c("x", "y")) {
        q <- p + geom_facet(panel = "Score", data = d, geom = geom_point,
                            mapping = aes(x = score, y = score), align = axis)
        q <- facet_labeller(q, c(Score = "Value"))
        expect_identical(q$coordinates$ratio, 2)
        expect_false(q$facet$params$free$x || q$facet$params$free$y)
        expect_silent(ggplotGrob(q))
    }
})

test_that("expression facets assign widths to C, A, B in display order", {
    df <- data.frame(g = rep(c("A", "B", "C"), each = 3), x = 1:9, y = 1:9,
                     rank = rep(c(2, 3, 1), each = 3))
    p <- ggplot(df, aes(x, y)) + geom_point()
    for (facet in list(facet_grid(~factor(g, levels = c("C", "A", "B"))),
                       facet_grid(~reorder(g, rank)))) {
        q <- facet_widths(p + facet, c(C = 3, A = 1, B = 2))
        w <- measure_pdf_panel_widths(q)
        expect_equal(w / min(w), c(3, 1, 2), tolerance = 1e-3)
    }
})

test_that("grid and wrap settings survive renaming and row strips stay literal", {
    df <- data.frame(row_g = rep(c("A", "B"), each = 3),
                     col_g = rep(c("A", "B", "C"), 2), x = 1:6, y = 1:6)
    p <- ggplot(df, aes(x, y)) + geom_point()
    for (facet in list(facet_grid(~col_g, space = "free_x", switch = "x",
                                   margins = TRUE, drop = FALSE, axes = "all"),
                       facet_wrap(~col_g, ncol = 2, dir = "v", strip.position = "bottom"))) {
        old <- facet$params
        q <- facet_labeller(p + facet, c(A = "Column A"))
        keep <- setdiff(names(old), "labeller")
        expect_identical(q$facet$params[keep], old[keep])
        expect_silent(ggplotGrob(q))
    }
    q <- facet_labeller(p + facet_grid(row_g ~ col_g), c(A = "Column A"))
    gt <- ggplotGrob(q)
    strip_text <- function(name) {
        strip <- gt$grobs[[match(name, gt$layout$name)]]
        unlist(lapply(strip$grobs[[1]]$children, function(g) g$children[[1]]$label),
               use.names = FALSE)
    }
    expect_equal(strip_text("strip-t-1"), "Column A")
    expect_equal(strip_text("strip-r-1"), "A")
})

test_that("native widths keep tree facets editable", {
    tr <- ape::rtree(8)
    d <- data.frame(id = tr$tip.label, score = 1:8)
    point_panel <- function(name) {
        geom_facet(panel = name, data = d, geom = geom_point, mapping = aes(x = score))
    }
    p <- ggtree(tr) + point_panel("A")
    q <- facet_widths(p, c(A = 2))
    expect_identical(q$facet, p$facet)
    expect_equal(q$theme$panel.widths, grid::unit(c(1, 2), "null"))
    r <- facet_labeller(q, c(A = "First")) + point_panel("B")
    expect_equal(ggplot_build(r)$layout$layout$COL, 1:3)
    expect_equal(sum(grepl("^strip-t-", ggplotGrob(r)$layout$name)), 3L)
})

test_that("direct geom_col ignores unused panels without changing panel IDs", {
    p <- ggtree:::add_panel(ggtree(ape::rtree(8)), "Rate", align = "x")
    df <- data.frame(x = seq(0, 100, by = 10), y = 1:11,
                     .panel = factor("Rate", levels = c("Tree", "Rate")))
    q <- p + geom_col(data = df, aes(x, y), inherit.aes = FALSE)
    expect_silent(b <- ggplot_build(q))
    bars <- b$data[[length(q$layers)]]
    expect_equal(bars$xmax - bars$xmin, rep(9, 11))
    expect_identical(bars$PANEL, rep(b$layout$layout$PANEL[2], 11))
    expect_silent(ggplotGrob(q))
})
