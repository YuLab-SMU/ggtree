## layout_rotate()/layout_flip() turn the tree and every annotation angle (#528)

test_that("layout_rotate turns coordinates, angles and clade labels", {
    set.seed(42)
    tr <- ape::rtree(20)
    p <- ggtree(tr, layout = "daylight") +
        geom_tiplab(aes(label = label, angle = angle)) +
        geom_cladelab(node = 30, label = "C", angle = "auto")

    q <- p + layout_rotate(90)

    expect_s3_class(q$coordinates, "CoordCartesian")
    expect_identical(get_layout(q), get_layout(p))
    expect_equal(q$data$angle, (p$data$angle + 90) %% 360)

    lbl <- function(x) {
        d <- x$layers[[which(vapply(x$layers, function(l)
            is.data.frame(l$data) && "theta_label" %in% names(l$data), logical(1)))[1]]]$data
        d
    }
    expect_equal(lbl(q)$theta_label, (lbl(p)$theta_label + 90/180) %% 2)
    expect_equal(lbl(q)$angle, lbl(p)$angle + 90)
    expect_silent(ggplot2::ggplot_build(q))
})

test_that("layout_flip transposes coordinates and mirrors angles", {
    set.seed(42)
    tr <- ape::rtree(20)
    p <- ggtree(tr, layout = "daylight") +
        geom_tiplab(aes(label = label, angle = angle)) +
        geom_cladelab(node = 30, label = "C", angle = "auto")

    f <- p + layout_flip()

    expect_s3_class(f$coordinates, "CoordCartesian")
    expect_equal(f$data$x, p$data$y)
    expect_equal(f$data$y, p$data$x)
    expect_equal(f$data$angle, 90 - p$data$angle)
    d0 <- p$layers[[1]]$data
    d1 <- f$layers[[1]]$data
    expect_equal(d1$x, d0$y)
    expect_equal(d1$y, d0$x)
    expect_silent(ggplot2::ggplot_build(f))
})

test_that("rectangular layout keeps its coordinate system", {
    set.seed(1)
    tr <- ape::rtree(10)
    p <- ggtree(tr) + geom_tiplab()
    expect_s3_class((p + layout_rotate(45))$coordinates, "CoordCartesian")
    expect_s3_class((p + layout_flip())$coordinates, "CoordCartesian")
})
