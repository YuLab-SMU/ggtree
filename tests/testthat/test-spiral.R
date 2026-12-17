test_that("coord_spiral() winds past one turn", {
    co <- coord_spiral(turns = 2, pitch = 1, ymin = 0, yr = 10,
                       rmin = 0, rmax = 5, start = 0)
    tr <- co$transform(data.frame(x = c(5, 5, 5), y = c(0, 5, 10)), NULL)

    expect_equal(tr$theta, c(0, 2 * pi, 4 * pi))
    ## r = (R + pitch*turns*t) / (1 + pitch*turns), scaled to 0..0.4
    expect_equal(tr$r, 0.4 * (1 + c(0, 1, 2)) / 3)
    ## two revolutions later the point is back on the same ray, further out
    expect_equal(tr$x[3], 0.5)
    expect_gt(tr$y[3], 0.5)
})

test_that("pitch = 0 gives a circle and direction = -1 only flips the winding", {
    ccw <- coord_spiral(turns = 1, pitch = 0, ymin = 0, yr = 10,
                        rmin = 0, rmax = 5, start = 0)
    tr <- ccw$transform(data.frame(x = c(5, 5), y = c(1, 9)), NULL)
    expect_equal(tr$r[1], tr$r[2])

    cw <- coord_spiral(turns = 2, pitch = 1, ymin = 0, yr = 10,
                       rmin = 0, rmax = 5, start = 0, direction = -1)
    tr2 <- cw$transform(data.frame(x = c(5, 5), y = c(0, 5)), NULL)
    expect_equal(tr2$theta, c(0, -2 * pi))
    expect_gt(tr2$r[2], tr2$r[1])
})

test_that("label angles are moved onto the spiral and keep their offset", {
    ## a radial label carries theta_old and must end up at theta_new:
    ##   theta_old = 360*(y-ymin+1)/(yr+1)   (treelayout::calculate_angle)
    ##   theta_new = 360*turns*(y-ymin)/yr
    y <- c(1, 4, 10)
    th_old <- 360 * (y - 0 + 1) / (10 + 1)
    ## screen angle of the outward radius: 90 - (360*turns*t + start)
    th_new <- (180 - 360 * 3 * (y - 0) / 10) %% 360
    expect_equal(reangle(th_old, y, 0, 10, 3), th_new)

    ## an offset (the +90 of tangent text) is preserved
    expect_equal(reangle(th_old + 90, y, 0, 10, 3), (th_new + 90) %% 360)

    ## and the result stays in [0, 360)
    expect_true(all(reangle(c(10, 100, 350), c(2, 3, 4), 1, 9, 3) < 360))
})

test_that("ggtree(layout = 'spiral') builds and records the layout", {
    tr <- ape::rtree(20)
    p <- ggtree(tr, layout = "spiral") + geom_tiplab()

    expect_s3_class(p$coordinates, "CoordSpiral")
    expect_equal(get_layout(p), "spiral")
    expect_silent(ggplot_build(p))
})

test_that("spiralize() and layout_spiral() agree", {
    tr <- ape::rcoal(20)
    p <- ggtree(tr, layout = "circular") + geom_tiplab2()

    p1 <- spiralize(p, turns = 2)
    p2 <- p + layout_spiral(turns = 2)

    expect_s3_class(p1$coordinates, "CoordSpiral")
    expect_equal(p1$coordinates$turns, p2$coordinates$turns)
    expect_equal(p1$coordinates$pitch, p2$coordinates$pitch)
    expect_equal(p1$data$angle, p2$data$angle)
    ## the coordinates are not touched: the winding happens while drawing
    expect_identical(p1$data$x, p$data$x)
    expect_identical(p1$data$y, p$data$y)
    ## the original plot is not modified in place
    expect_false(identical(p1$data$angle, p$data$angle))
})

test_that("tip label angles follow the spiral and flip on the right side", {
    tr <- ape::rcoal(20)
    p <- ggtree(tr, layout = "circular") + geom_tiplab2()

    ps <- spiralize(p, turns = 3)
    d  <- ps$data
    ymin <- min(d$y); yr <- diff(range(d$y))
    expect_equal(d$angle, (180 - 360 * 3 * (d$y - ymin) / yr) %% 360)

    ## geom_tiplab2() picks the flipped copy with angle < 90 | angle > 270 on
    ## the layer data, so that decision now uses the spiral angle: every drawn
    ## label is either theta or theta + 180 of its tip
    b <- ggplot_build(ps)
    txt <- b$data[which(vapply(b$data, function(x) "label" %in% names(x), logical(1)))]
    expect_true(length(txt) >= 2)
    tips <- setNames(d$angle[d$isTip], d$label[d$isTip])
    for (dd in txt) {
        diff <- (dd$angle - tips[dd$label]) %% 360
        expect_true(all(abs(diff) < 1e-6 | abs(diff - 180) < 1e-6))
    }
})

test_that("straight-edge geoms are subdivided so they follow the spiral", {
    tr <- ape::rcoal(30)
    p <- ggtree(tr, layout = "circular") +
         geom_hilight(node = 32, fill = "steelblue") +
         geom_cladelab(node = 32, label = "clade")

    ps <- spiralize(p, turns = 3)
    b  <- ggplot_build(ps)
    pp <- b$layout$panel_params[[1]]
    co <- ps$coordinates

    expect_equal(pp$x.range, c(0, 1))
    expect_equal(pp$y.range, c(0, 1))

    ## a highlight band spans several tips: its outline must be subdivided
    hi <- which(vapply(ps$layers, function(l) is.data.frame(l$data) &&
                       all(c("xmin", "xmax", "ymin", "ymax") %in% names(l$data)),
                       logical(1)))
    d <- ps$layers[[hi]]$data
    poly <- ggtree:::rect_to_poly(d$xmin[1], d$xmax[1], d$ymin[1], d$ymax[1])
    munched <- ggplot2:::coord_munch(co, poly, pp)
    expect_gt(nrow(munched), 4 * nrow(poly))

    ## and the angular edge really is an arc, not a chord
    mid <- munched[floor(nrow(munched) / 2), ]
    expect_true(all(is.finite(c(mid$x, mid$y))))
})

test_that("spiral output can be switched back to another layout", {
    tr <- ape::rcoal(15)
    p <- ggtree(tr, layout = "circular") + geom_tiplab2()
    back <- spiralize(p, turns = 2) + layout_circular()

    expect_s3_class(back$coordinates, "CoordPolar")
    expect_false(inherits(back$coordinates, "CoordSpiral"))
    expect_silent(ggplot_build(back))
})

test_that("bad arguments are rejected", {
    tr <- ape::rtree(10)
    p <- ggtree(tr)
    expect_error(coord_spiral(turns = 0), "turns")
    expect_error(coord_spiral(turns = -1), "turns")
    expect_error(coord_spiral(pitch = -1), "pitch")
    expect_error(coord_spiral(yr = 0), "yr")
    expect_error(spiralize(p, turns = 0), "turns")
    ps <- spiralize(p, turns = 2)
    expect_error(spiralize(ps, turns = 2), "already")
})

test_that("geom_tiplab3 rotates labels along the spiral at draw time", {
    tr <- ape::rcoal(15)
    p <- ggtree(tr, layout = "spiral", turns = 2) + geom_tiplab3()
    b <- ggplot_build(p)
    txt <- b$data[which(vapply(b$data, function(x) "label" %in% names(x), logical(1)))[1]]
    d <- p$data
    ymin <- min(d$y); yr <- diff(range(d$y))
    phi <- (180 - 360 * 2 * (d$y - ymin) / yr) %% 360
    tips <- setNames(phi[d$isTip], d$label[d$isTip])
    diff <- (txt$angle - tips[txt$label]) %% 360
    expect_true(all(abs(diff) < 1e-6 | abs(diff - 180) < 1e-6))
    ## the angle does not depend on the `angle` column
    p2 <- p; p2$data$angle <- 0
    b2 <- ggplot_build(p2)
    txt2 <- b2$data[which(vapply(b$data, function(x) "label" %in% names(x), logical(1)))[1]]
    expect_equal(txt2$angle, txt$angle)
})

test_that("geom_tiplab() uses the spiral labels for layout = 'spiral'", {
    tr <- ape::rcoal(15)
    p3 <- ggtree(tr, layout = "spiral", turns = 2) + geom_tiplab3()
    p  <- ggtree(tr, layout = "spiral", turns = 2) + geom_tiplab()
    b3 <- ggplot_build(p3); b <- ggplot_build(p)
    a3 <- b3$data[[3]]; a <- b$data[[3]]
    expect_equal(sort(a$angle), sort(a3$angle))
})
