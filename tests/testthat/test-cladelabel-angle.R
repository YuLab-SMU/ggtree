## clade / strip label auto angles are computed from the geometry at draw time

test_that("geom_cladelab(angle = 'auto') follows the radius at draw time", {
    set.seed(42); tr <- ape::rcoal(20)
    for (lay in c("circular", "spiral", "fan")) {
        p <- suppressWarnings(ggtree(tr, layout = lay) +
                              geom_cladelab(node = 25, label = "C",
                                            angle = "auto"))
        b <- ggplot2::ggplot_build(p)
        li <- which(vapply(b$data, function(d) "label" %in% names(d),
                           logical(1)))[1]
        d <- b$data[[li]]
        pp <- b$layout$panel_params[[1]]
        phi <- ggtree:::anchor_direction_x(p$coordinates, pp, d$x, d$y)
        out <- ggtree:::cladelabel_set_angle(d, pp, p$coordinates, flip = TRUE)
        f <- phi >= 90 & phi <= 270
        expect_equal(out$angle, ifelse(f, phi + 180, phi), tolerance = 1e-6)
    }
})

test_that("cladelab auto angle does not depend on the cached angle column", {
    set.seed(1); tr <- ape::rcoal(15)
    p <- ggtree(tr, layout = "circular") +
         geom_cladelab(node = 20, label = "C", angle = "auto")
    b <- ggplot2::ggplot_build(p)
    li <- which(vapply(b$data, function(d) "label" %in% names(d),
                       logical(1)))[1]
    out1 <- ggtree:::cladelabel_set_angle(b$data[[li]],
                                          b$layout$panel_params[[1]],
                                          p$coordinates, flip = TRUE)

    p2 <- p
    p2$data$angle <- 0
    b2 <- ggplot2::ggplot_build(p2)
    li2 <- which(vapply(b2$data, function(d) "label" %in% names(d),
                        logical(1)))[1]
    out2 <- ggtree:::cladelabel_set_angle(b2$data[[li2]],
                                          b2$layout$panel_params[[1]],
                                          p2$coordinates, flip = TRUE)
    expect_equal(out1$angle, out2$angle)
})

test_that("geom_strip(angle = 'auto') follows the radius at draw time", {
    set.seed(1); tr <- ape::rcoal(10)
    p <- ggtree(tr, layout = "circular") +
         geom_strip(1, 2, label = "S", angle = "auto")
    b <- ggplot2::ggplot_build(p)
    li <- which(vapply(b$data, function(d) "label" %in% names(d),
                       logical(1)))[1]
    d <- b$data[[li]]
    expect_true(".ggtree_auto_angle" %in% names(d))
    pp <- b$layout$panel_params[[1]]
    phi <- ggtree:::anchor_direction_x(p$coordinates, pp, d$x, d$y)
    out <- ggtree:::cladelabel_set_angle(d, pp, p$coordinates, flip = TRUE)
    f <- phi >= 90 & phi <= 270
    expect_equal(out$angle, ifelse(f, phi + 180, phi), tolerance = 1e-6)
})
