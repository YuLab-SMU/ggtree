## ggtree should not depend on the legacy `angle` column produced by
## treelayout. Label angles are derived from the geometry at draw time; when the
## column is present it is still kept up to date for backward compatibility.

no_angle <- function(p) {
    p$data$angle <- NULL
    p
}

quietly <- function(expr) {
    suppressMessages(suppressWarnings(expr))
}

expect_builds <- function(p) {
    expect_no_error(quietly(ggplot2::ggplot_build(p)))
}

test_that("built-in label geoms work without the angle column", {
    set.seed(1)
    tr <- ape::rcoal(12)

    for (lay in c("rectangular", "circular", "fan", "spiral", "radial",
                  "daylight", "equal_angle", "inward_circular", "dendrogram")) {
        p <- quietly(ggtree(tr, layout = lay))
        p <- no_angle(p)
        q <- quietly(p + geom_tiplab() +
                     geom_cladelab(node = 13, label = "C", angle = "auto") +
                     geom_strip(1, 2, label = "S", angle = "auto"))

        expect_false("angle" %in% names(q$data), info = lay)
        expect_builds(q)
    }
})

test_that("ggtree() builds when treelayout returns no angle column", {
    set.seed(1)
    tr <- ape::rcoal(12)

    testthat::local_mocked_bindings(
        tree_layout = function(...) {
            d <- treelayout::tree_layout(...)
            d$angle <- NULL
            d
        },
        .package = "ggtree"
    )

    for (lay in c("rectangular", "circular", "fan", "spiral", "daylight")) {
        p <- quietly(ggtree(tr, layout = lay))
        expect_false("angle" %in% names(p$data), info = lay)
        expect_builds(p + geom_tiplab())
    }
})

test_that("layout and tree transformations work without the angle column", {
    set.seed(1)
    tr <- ape::rcoal(15)

    p <- quietly(ggtree(tr, layout = "circular"))
    p <- no_angle(p)
    p <- quietly(p + geom_tiplab() +
                 geom_cladelab(node = 17, label = "C", angle = "auto"))

    for (q in list(rotate_tree(p, 90), open_tree(p, 90),
                   spiralize(p, turns = 2))) {
        expect_false("angle" %in% names(q$data))
        expect_builds(q)
    }

    pd <- quietly(ggtree(tr, layout = "daylight"))
    pd <- no_angle(pd)
    pd <- quietly(pd + geom_tiplab())
    for (q in list(pd + layout_rotate(90), pd + layout_flip())) {
        expect_false("angle" %in% names(q$data))
        expect_builds(q)
    }
})

test_that("clade edits work without the angle column", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- no_angle(ggtree(tr) + geom_tiplab())

    qs <- list(
        ggtree::rotate(p, 5),
        ggtree::collapse(p, 5),
        ggtree::expand(ggtree::collapse(p, 5), 5),
        ggtree::scaleClade(p, 5, 0.5),
        ggtree::flip(p, 5, 6)
    )

    for (q in qs) {
        expect_false("angle" %in% names(q$data))
        expect_builds(q)
    }
})

test_that("tanglegram works without the angle column", {
    set.seed(5)
    tr1 <- ape::rtree(5)
    tr2 <- ape::rtree(5)
    tr2$tip.label <- sample(tr1$tip.label)
    assoc <- data.frame(left = tr1$tip.label, right = tr1$tip.label,
                        stringsAsFactors = FALSE)

    p1 <- no_angle(ggtree(tr1))
    p2 <- no_angle(ggtree(tr2))

    df <- fortify(as_tanglegram(p1, y = p2, assoc = assoc))
    expect_false("angle" %in% names(df))
    expect_builds(ggdoubletree(p1, p2, assoc))
})
