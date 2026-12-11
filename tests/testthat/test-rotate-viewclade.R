## rotate() input validation and viewClade re-application (#373, #652)

test_that("rotate() rejects tip nodes with a clear message", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr) + geom_tiplab()
    expect_error(rotate(p, 1), "tip")
    expect_error(rotate(p, NULL), "internal node")
    expect_error(rotate(p, 999), "not found")
    expect_silent(rotate(p, 5))
})

test_that("rotate() re-applies viewClade so the zoom window follows the data", {
    set.seed(7)
    tr <- ape::rtree(12)
    p <- ggtree(tr) + geom_tiplab()
    v <- viewClade(p + ggplot2::scale_y_reverse(), node = 18)
    before <- v$coordinates$limits$y
    r <- rotate(v, 13)
    expect_true(is.viewClade(r))
    ## the viewed clade moved; its coord limits must move with it
    off <- as.numeric(offspring(r, 18)$node)
    y <- r$data$y[r$data$node %in% off]
    lim <- as.numeric(r$coordinates$limits$y)
    expect_true(all(is.finite(lim)))
    expect_equal(lim[1], min(y, na.rm = TRUE) - 0.5, tolerance = 1e-6)
    expect_equal(lim[2], max(y, na.rm = TRUE) + 0.5, tolerance = 1e-6)
    expect_false(identical(as.numeric(before), lim))
})
