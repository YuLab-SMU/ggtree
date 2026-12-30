library(ggplot2)
library(ggtree)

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

test_that("earlier panels accept overlays and retain cumulative labels", {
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
    expect_silent(ggplot_build(p_multi))
})

test_that("plain grids preserve unmapped row strips", {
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
