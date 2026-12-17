test_that("crown layout maps tips to two flanks and a semicircular crown", {
    set.seed(1)
    tree <- ape::rcoal(20)
    p <- ggtree(tree, layout = "crown")
    expect_s3_class(p$coordinates, "CoordCrown")
    expect_equal(ggtree:::get_layout(p), "crown")

    H <- p$coordinates$height
    R <- p$coordinates$crown.ratio * H
    h <- H - R
    off <- (1 - H) / 2
    L <- 2 * h + pi * R
    d <- p$data
    s <- (d$y - min(d$y)) / diff(range(d$y)) * L
    pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
    xy <- p$coordinates$transform(d[, c("x", "y")], pp)

    tip <- d$isTip
    expect_true(all(xy$x[tip & s < h] < 0.5))
    expect_true(all(xy$x[tip & s > h + pi * R] > 0.5))
    expect_true(all(xy$y[tip & s >= h & s <= h + pi * R] >= off + h - 1e-8))
})

test_that("crown label angles are horizontal on flanks and radial in the crown", {
    set.seed(1)
    tree <- ape::rcoal(16)
    p <- ggtree(tree, layout = "crown") + geom_tiplab(hjust = 0.2)
    b <- ggplot2::ggplot_build(p)
    i <- which(vapply(b$data, function(d) "label" %in% names(d), logical(1)))[1]
    L <- b$data[[i]]
    out <- ggtree:::tiplab_set_angle(L, b$layout$panel_params[[1]],
                                     p$coordinates)

    H <- p$coordinates$height
    R <- p$coordinates$crown.ratio * H
    h <- H - R
    Ltot <- 2 * h + pi * R
    d <- p$data
    idx <- match(L$node, d$node)
    s <- (d$y[idx] - min(d$y)) / diff(range(d$y)) * Ltot

    flank <- s < h | s > h + pi * R
    expect_true(all(abs(out$angle[flank] %% 360) < 1e-6))
    expect_true(all(out$hjust[s < h] > 0.5))
    expect_true(all(out$hjust[s > h + pi * R] < 0.5))
})

test_that("crown layout builds label and annotation layers without angle", {
    set.seed(1)
    tree <- ape::rcoal(16)
    node <- ape::Ntip(tree) + 2L
    p <- ggtree(tree, layout = "crown") + geom_tiplab()
    p$data$angle <- NULL
    q <- p +
        geom_hilight(node = node, fill = "steelblue", alpha = 0.3) +
        geom_cladelab(node = node, label = "clade", angle = "auto") +
        geom_strip(1, 2, label = "strip", angle = "auto")
    expect_no_error(suppressWarnings(ggplot2::ggplot_build(q)))
})

test_that("crownize and layout_crown transform an existing tree view", {
    set.seed(1)
    tree <- ape::rcoal(12)
    p <- ggtree(tree)
    p1 <- p + layout_crown()
    p2 <- crownize(p)

    expect_s3_class(p1$coordinates, "CoordCrown")
    expect_s3_class(p2$coordinates, "CoordCrown")
    expect_equal(ggtree:::get_layout(p1), "crown")
    expect_equal(ggtree:::get_layout(p2), "crown")

    pp1 <- ggplot2::ggplot_build(p1)$layout$panel_params[[1]]
    pp2 <- ggplot2::ggplot_build(p2)$layout$panel_params[[1]]
    expect_equal(p1$coordinates$transform(p$data[, c("x", "y")], pp1),
                 p2$coordinates$transform(p$data[, c("x", "y")], pp2))
})

test_that("crown.ratio changes the crown geometry", {
    set.seed(1)
    tree <- ape::rcoal(12)
    p1 <- ggtree(tree, layout = "crown", crown.ratio = 0.3)
    p2 <- ggtree(tree, layout = "crown", crown.ratio = 0.4)
    pp1 <- ggplot2::ggplot_build(p1)$layout$panel_params[[1]]
    pp2 <- ggplot2::ggplot_build(p2)$layout$panel_params[[1]]
    xy1 <- p1$coordinates$transform(p1$data[, c("x", "y")], pp1)
    xy2 <- p2$coordinates$transform(p2$data[, c("x", "y")], pp2)
    expect_false(isTRUE(all.equal(xy1, xy2)))
    expect_error(coord_crown(crown.ratio = 1), "crown.ratio")
})
