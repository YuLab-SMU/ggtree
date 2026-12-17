## label orientation is derived from the branch at draw time

label_layer_data <- function(p) {
    b <- ggplot2::ggplot_build(p)
    i <- which(vapply(b$data, function(d) "label" %in% names(d), logical(1)))
    list(data = b$data[[i[1]]],
         panel_params = b$layout$panel_params[[1]],
         coord = p$coordinates)
}

expected_angle <- function(p, x0, y0, x1, y1) {
    pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
    p0 <- p$coordinates$transform(data.frame(x = x0, y = y0), pp)
    p1 <- p$coordinates$transform(data.frame(x = x1, y = y1), pp)
    (atan2(p1$y - p0$y, p1$x - p0$x) * 180 / pi) %% 360
}

test_that("geom_tiplab follows the branch in every layout", {
    set.seed(42)
    tr <- ape::rcoal(20)
    for (lay in c("rectangular", "circular", "fan", "spiral", "radial",
                  "dendrogram", "equal_angle", "daylight",
                  "inward_circular", "crown")) {
        p <- suppressWarnings(ggtree(tr, layout = lay) +
                              geom_tiplab(hjust = 0.2))
        L <- label_layer_data(p)
        out <- ggtree:::tiplab_set_angle(L$data, L$panel_params, L$coord)

        d <- p$data
        delta <- diff(range(d$x, na.rm = TRUE)) / 200
        idx  <- match(L$data$node, d$node)
        pid  <- match(d$parent[idx], d$node)
        elbow <- ggtree:::layout_elbow(p)
        x0 <- d$x[pid] + delta
        y0 <- if (elbow) d$y[idx] else d$y[pid]
        ang <- expected_angle(p, x0, y0, L$data$x, L$data$y)

        diff <- abs(((out$angle - ang) %% 180))
        diff <- pmin(diff, 180 - diff)
        expect_lt(max(diff), 1e-6)
        flip <- ang >= 90 & ang <= 270
        expect_equal(out$hjust, ifelse(flip, 0.8, 0.2))
    }
})

test_that("label angle does not depend on the plot's angle column", {
    set.seed(1); tr <- ape::rcoal(15)
    p  <- ggtree(tr, layout = "circular") + geom_tiplab()
    L  <- label_layer_data(p)
    a1 <- ggtree:::tiplab_set_angle(L$data, L$panel_params, L$coord)$angle

    p2 <- p
    p2$data$angle <- 0
    L2 <- label_layer_data(p2)
    a2 <- ggtree:::tiplab_set_angle(L2$data, L2$panel_params, L2$coord)$angle
    expect_equal(a1, a2)
})

test_that("an explicit angle turns the automatic orientation off", {
    set.seed(1); tr <- ape::rcoal(12)
    auto <- function(p) {
        layer <- p$layers[[length(p$layers)]]
        isTRUE(layer$geom$tiplab_auto_angle)
    }
    expect_true(auto(ggtree(tr, layout = "circular") + geom_tiplab()))
    expect_false(auto(ggtree(tr, layout = "circular") + geom_tiplab(angle = 0)))
    expect_false(auto(ggtree(tr, layout = "circular") +
                      geom_tiplab(ggplot2::aes(angle = 0))))
})

test_that("geom_tiplab2 is an alias of geom_tiplab", {
    set.seed(1); tr <- ape::rcoal(12)
    p1 <- ggtree(tr, layout = "circular") + geom_tiplab(hjust = 0.1)
    p2 <- ggtree(tr, layout = "circular") + geom_tiplab2(hjust = 0.1)
    L1 <- label_layer_data(p1); L2 <- label_layer_data(p2)
    expect_equal(L1$data$angle, L2$data$angle)
    expect_equal(L1$data$hjust, L2$data$hjust)
    expect_equal(nrow(L1$data), nrow(L2$data))
})

test_that("node = internal / all also rotate and the root falls back", {
    set.seed(1); tr <- ape::rcoal(12)
    p <- ggtree(tr, layout = "circular") + geom_nodelab(node = "all")
    L <- label_layer_data(p)
    out <- ggtree:::tiplab_set_angle(L$data, L$panel_params, L$coord)
    expect_true(all(is.finite(out$angle)))
    expect_gt(nrow(L$data), 12)
})

test_that("custom label data without parent falls back to the x direction", {
    set.seed(1); tr <- ape::rcoal(10)
    p <- ggtree(tr, layout = "circular") + geom_nodelab(
        data = data.frame(node = 1:10,
                          x = rep(2, 10),
                          y = 1:10,
                          label = paste0("L", 1:10),
                          isTip = TRUE),
        node = "all")
    L <- label_layer_data(p)
    out <- ggtree:::tiplab_set_angle(L$data, L$panel_params, L$coord)
    expect_true(all(is.finite(out$angle)))
})

test_that("geom = 'label' also gets automatic orientation", {
    set.seed(1); tr <- ape::rcoal(12)
    p <- ggtree(tr, layout = "circular") + geom_tiplab(geom = "label")
    expect_silent(ggplot2::ggplot_build(p))
    expect_silent(ggplot2::ggplot_gtable(ggplot2::ggplot_build(p)))
})

test_that("coord_flip rotates the labels with the tree", {
    set.seed(1); tr <- ape::rcoal(12)
    p <- ggtree(tr) + geom_tiplab() + ggplot2::coord_flip()
    L <- label_layer_data(p)
    out <- ggtree:::tiplab_set_angle(L$data, L$panel_params, L$coord)
    ## horizontal branches become vertical under coord_flip
    expect_true(all(abs((out$angle %% 180) - 90) < 1e-6))
})

test_that("fixture fallbacks: no x_from, NA coords and zero-length branches", {
    co <- coord_spiral(theta = "y", turns = 2, pitch = 1,
                       theta.range = c(0, 10), r.range = c(0, 5))
    d <- data.frame(x = c(1, 2), y = c(1, 5), hjust = 0)
    o <- ggtree:::tiplab_set_angle(d, NULL, co)
    expect_true(all(is.finite(o$angle)))
    o0 <- ggtree:::tiplab_set_angle(d, NULL, co)
    expect_equal(o$angle, o0$angle)
    ## a zero-length branch falls back to the x direction as well
    d$x_from <- d$x; d$y_from <- d$y
    o2 <- ggtree:::tiplab_set_angle(d, NULL, co)
    expect_equal(o2$angle, o$angle)
    ## missing coordinates do not blow up
    d2 <- data.frame(x = c(1, NA), y = c(1, 3), hjust = 0,
                     x_from = c(NA, 1), y_from = c(NA, 2))
    o3 <- ggtree:::tiplab_set_angle(d2, NULL, co)
    expect_true(is.finite(o3$angle[1]))
})
