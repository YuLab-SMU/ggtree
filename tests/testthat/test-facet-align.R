test_that("facet_plot(align = 'x') shares the x axis below the tree", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr, mrsd = as.Date("2020-01-01"), as.Date = TRUE)
    d <- data.frame(date = as.Date(c("2018-01-01", "2019-01-01", "2020-01-01")),
                    value = c(1, 3, 2))

    q <- facet_plot(p, panel = "series", data = d, geom = ggplot2::geom_line,
                    mapping = ggplot2::aes(x = date, y = value), align = "x")
    b <- ggplot2::ggplot_build(q)

    expect_length(b$layout$panel_params, 2)
    xr <- lapply(b$layout$panel_params, function(z) z$x$continuous_range)
    expect_equal(xr[[1]], xr[[2]])
    expect_equal(levels(q$data$.panel), c("Tree", "series"))
})

test_that("facet_plot(align = 'x') does not reorder data by tree", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr)
    d <- data.frame(x = 1:3, y = c(30, 10, 20), id = c("z", "y", "x"))

    q <- facet_plot(p, panel = "series", data = d, geom = ggplot2::geom_point,
                    mapping = ggplot2::aes(x = x, y = y), align = "x")
    layer <- ggplot2::ggplot_build(q)$data[[length(q$layers)]]
    expect_equal(layer$x, d$x)
    expect_equal(layer$y, d$y)
})
