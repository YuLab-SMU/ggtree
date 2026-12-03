context("geom_hilight")

set.seed(102)
tree <- ape::rtree(60)
dat <- data.frame(id = c(62, 88), type = c("A", "B"))

test_that("geom_hilight support gradient color", {
    p <- ggtree(tree) +
         geom_hilight(
             data = dat,
             mapping = aes(node = id, fill = type),
             gradient = TRUE,
             alpha = 0.68
         )
    expect_true(ggplot2::is_ggplot(p))
    expect_silent(ggplot2::ggplot_build(p))
})

test_that("geom_hilight support round rectangular layer", {
    p <- ggtree(tree) +
         geom_hilight(
             data = dat,
             mapping = aes(node = id, fill = type),
             roundrect = TRUE
         )
    expect_true(ggplot2::is_ggplot(p))
    expect_silent(ggplot2::ggplot_build(p))
})


test_that("dendrogram highlight gradients follow the root-to-tip axis", {
    tree <- ape::read.tree(text = "((a:1,b:1):1,c:1.5);")
    p <- ggtree(tree) + layout_dendrogram()
    xr <- range(p$data$x)
    yr <- range(p$data$y)
    dat <- data.frame(xmin=xr[1], xmax=xr[2], ymin=yr[1], ymax=yr[2])
    p <- p + ggplot2::geom_rect(
        data=dat, inherit.aes=FALSE, aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax),
        fill="black", colour=NA, alpha=1, linewidth=1, linetype=1
    )
    built <- ggplot2::ggplot_build(p)
    data <- built$data[[length(built$data)]]
    data$extend <- 0
    data$clade_root_node <- tree$edge[1, 1]
    layout <- built$layout
    draw_gradient <- function(direction) {
        GeomHilightRect$draw_panel(data=data, panel_params=layout$panel_params[[1]],
                                  coord=layout$coord, gradient=TRUE,
                                  gradient.direction=direction)$children[[1]]
    }
    rt <- draw_gradient("rt")
    tr <- draw_gradient("tr")
    expect_equal(as.numeric(rt$gp$fill$y1), 1)
    expect_equal(as.numeric(rt$gp$fill$y2), 0)
    expect_identical(rt$gp$fill$colours, rev(tr$gp$fill$colours))
    expect_gt(as.numeric(rt$height), 0)
})
