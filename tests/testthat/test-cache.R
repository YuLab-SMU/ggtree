fresh_build <- function(p) {
    class(p) <- setdiff(class(p), "ggtree")
    ggplot2::ggplot_build(p)
}

render_png <- function(plot, file, width = 400, height = 400) {
    grDevices::png(file, width = width, height = height, res = 72)
    on.exit(grDevices::dev.off())
    print(plot)
}

test_that("cached build equals a plain build and is reused", {
    set.seed(1)
    p <- ggtree(ape::rtree(60)) + geom_point2()
    b1 <- ggplot2::ggplot_build(p)
    b2 <- ggplot2::ggplot_build(p)
    expect_identical(b1, b2)
    expect_identical(b1@data, fresh_build(p)@data)
})

test_that("sibling plots sharing the plot environment never share a build", {
    set.seed(1)
    base <- ggtree(ape::rtree(60)) + geom_tippoint()
    a <- base + geom_point2(colour = "red")
    b <- base + geom_tippoint(colour = "blue")
    ba <- ggplot2::ggplot_build(a)
    bb <- ggplot2::ggplot_build(b)
    expect_identical(ba@data, fresh_build(a)@data)
    expect_identical(bb@data, fresh_build(b)@data)
    expect_identical(ggplot2::ggplot_build(a)@data, fresh_build(a)@data)
})

test_that("layer, data, theme and scale changes invalidate the cache", {
    set.seed(1)
    tr <- ape::rtree(60)
    p <- ggtree(tr) + geom_point2()
    invisible(ggplot2::ggplot_build(p))

    q <- p
    k <- length(q@layers)
    q@layers[[k]]$aes_params$colour <- "green"
    expect_identical(ggplot2::ggplot_build(q)@data, fresh_build(q)@data)

    dd <- data.frame(label = p$data$label[p$data$isTip], v = seq_len(sum(p$data$isTip)))
    q <- p %<+% dd
    expect_identical(ggplot2::ggplot_build(q)@data, fresh_build(q)@data)

    q <- p + theme(legend.position = "none")
    expect_identical(ggplot2::ggplot_build(q)@data, fresh_build(q)@data)

    q <- p + scale_x_continuous(limits = c(0, 5))
    expect_identical(ggplot2::ggplot_build(q)@data, fresh_build(q)@data)
})

test_that("incremental build of an appended layer matches a full build", {
    set.seed(1)
    p <- ggtree(ape::rtree(60)) + geom_point2()
    invisible(ggplot2::ggplot_build(p))
    q <- p + geom_tippoint()
    expect_identical(ggplot2::ggplot_build(q)@data, fresh_build(q)@data)
})

test_that("non-position aesthetics and legends fall back correctly", {
    set.seed(1)
    tr <- ape::rtree(60)

    p0 <- ggtree(tr) + geom_point2(aes(colour = factor(node %% 2)))
    invisible(ggplot2::ggplot_build(p0))
    p1 <- p0 + geom_point2(aes(colour = factor(node %% 3)))
    expect_identical(ggplot2::ggplot_build(p1)@data, fresh_build(p1)@data)

    p0 <- ggtree(tr) + geom_point2()
    invisible(ggplot2::ggplot_build(p0))
    p1 <- p0 + geom_point2(aes(x = x, y = y), shape = 3, colour = "red",
                           show.legend = TRUE, inherit.aes = FALSE)
    expect_identical(ggplot2::ggplot_build(p1)@data, fresh_build(p1)@data)
})

test_that("print reuses the cache and matches a plain print", {
    set.seed(1)
    p <- ggtree(ape::rtree(40)) + geom_point2()
    f1 <- tempfile(fileext = ".png")
    f2 <- tempfile(fileext = ".png")
    f3 <- tempfile(fileext = ".png")
    on.exit(unlink(c(f1, f2, f3)), add = TRUE)

    render_png(p, f1)
    render_png(p, f2)
    plain <- p
    class(plain) <- setdiff(class(plain), "ggtree")
    render_png(plain, f3)

    expect_identical(unname(tools::md5sum(f1)), unname(tools::md5sum(f2)))
    expect_identical(unname(tools::md5sum(f1)), unname(tools::md5sum(f3)))
})

test_that("aesthetics that read the calling environment are not cached stale", {
    set.seed(1)
    tr <- ape::rtree(60)
    offset <- 0
    p <- ggtree(tr) + geom_point2(aes(x = x + offset))
    invisible(ggplot2::ggplot_build(p))
    offset <- 2
    expect_identical(ggplot2::ggplot_build(p)@data, fresh_build(p)@data)
})

test_that("the gtable cache follows the device size", {
    set.seed(1)
    p <- ggtree(ape::rtree(40)) + geom_point2()
    plain <- p
    class(plain) <- setdiff(class(plain), "ggtree")
    for (dim in list(c(400, 400), c(300, 500))) {
        f1 <- tempfile(fileext = ".png")
        f2 <- tempfile(fileext = ".png")
        render_png(p, f1, dim[1], dim[2])
        render_png(plain, f2, dim[1], dim[2])
        expect_identical(unname(tools::md5sum(f1)), unname(tools::md5sum(f2)))
        unlink(c(f1, f2))
    }
})

test_that("the cache is actually populated", {
    set.seed(1)
    p <- ggtree(ape::rtree(40)) + geom_point2()
    b <- ggplot2::ggplot_build(p)
    slot <- ggtree:::.ggtree_cache_get(p)
    expect_false(is.null(slot))
    expect_identical(slot$build, b)
})

test_that("random jitter without a seed is not cached", {
    set.seed(1)
    p <- ggtree(ape::rtree(40)) + geom_point2(position = position_jitter(width = 0.1))
    expect_null(ggtree:::.ggtree_plot_state(p))
    invisible(ggplot2::ggplot_build(p))
    expect_null(ggtree:::.ggtree_cache_get(p))
})
