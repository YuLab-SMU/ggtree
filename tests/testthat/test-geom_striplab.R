strip_tree <- function() {
    set.seed(1)
    ape::rtree(8)
}

test_that("geom_striplab() builds with the default text geom", {
    tr <- strip_tree()

    p <- ggtree(tr) +
        geom_striplab(tr$tip.label[1:3], tr$tip.label[4:6], label = "Test")
    expect_no_error(ggplot2::ggplotGrob(p))
})

test_that("geom_striplab(geom = 'shadowtext') passes the layout to build_text_layer()", {
    # same defect as the one covered in test-geom_cladelab.R: the shadowtext
    # branch of `ggplot_add.striplab()` called `build_text_layer()` without
    # `layout`, which that function now requires.
    skip_if_not_installed("shadowtext")
    tr <- strip_tree()

    p <- ggtree(tr) +
        geom_striplab(tr$tip.label[1:3], tr$tip.label[4:6],
                      label = "Test", geom = "shadowtext")

    expect_no_error(ggplot2::ggplotGrob(p))
})
