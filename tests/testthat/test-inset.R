inset_example_plot <- function() {
    ggplot2::ggplot(data.frame(x = 1:2, y = 1:2), ggplot2::aes(x, y)) +
        ggplot2::geom_point(colour = "red") +
        ggplot2::theme_void()
}

test_that("inset() uses ggpp and centres the inset in cartesian and polar layouts", {
    skip_if_not_installed("ggpp")
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    ins <- inset_example_plot()

    for (layout in c("rectangular", "circular", "fan")) {
        p <- ggtree(tr, layout = layout)
        q <- inset(p, stats::setNames(list(ins), "6"), width = 0.2, height = 0.2)
        b <- ggplot2::ggplot_build(q)
        layer <- b$data[[length(b$data)]]
        expect_equal(nrow(layer), 1)
        expect_equal(layer$vp.width, 0.2)
        expect_equal(layer$vp.height, 0.2)
        expect_equal(layer$hjust, 0.5)
        expect_equal(layer$vjust, 0.5)
        expect_s3_class(ggplot2::ggplotGrob(q), "gtable")
    }
})

test_that("inset() draws only in the Tree panel of a faceted plot", {
    skip_if_not_installed("ggpp")
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    ins <- inset_example_plot()
    p <- ggtree(tr)
    md <- data.frame(label = tr$tip.label, score = 1:4)
    p <- facet_plot(p, panel = "trait", data = md,
                    geom = ggplot2::geom_point,
                    mapping = ggplot2::aes(x = score))
    q <- inset(p, stats::setNames(list(ins), "6"), width = 0.2, height = 0.2)
    b <- ggplot2::ggplot_build(q)
    layer <- b$data[[length(b$data)]]
    expect_equal(nrow(layer), 1)
    expect_equal(as.character(layer$PANEL), "1")
    expect_equal(levels(q$data$.panel), c("Tree", "trait"))
})

test_that("inset() works with multiple insets", {
    skip_if_not_installed("ggpp")
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    ins <- inset_example_plot()
    p <- ggtree(tr)
    q <- inset(p, stats::setNames(list(ins, ins), c("5", "6")),
               width = 0.15, height = 0.15)
    b <- ggplot2::ggplot_build(q)
    expect_equal(nrow(b$data[[length(b$data)]]), 2)
})
