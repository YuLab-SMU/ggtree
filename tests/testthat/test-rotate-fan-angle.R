## rotate() must preserve the fan layout's open-angle scaling (#499)

test_that("rotate() keeps fan angles scaled to open.angle", {
    tr <- system.file("extdata/sample.nwk", package = "treeio") |> ape::read.tree()
    p <- ggtree(tr, layout = "fan", open.angle = 180)
    before <- range(p$data$angle, na.rm = TRUE)

    r <- rotate(p, 16)

    expect_identical(get_layout(r), "fan")
    expect_equal(range(r$data$angle, na.rm = TRUE), before, tolerance = 1e-6)
    expect_true(max(r$data$angle, na.rm = TRUE) < 360)
})

## Calling open_tree() directly takes a different path from
## ggtree(open.angle = ): the angle reaches rotate() only through plot_env.
test_that("rotate() keeps the opening angle set directly by open_tree()", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    p <- suppressMessages(open_tree(ggtree(tr), 180))
    before <- range(p$data$angle, na.rm = TRUE)

    r <- rotate(p, 9)

    expect_identical(get_layout(r), "fan")
    expect_equal(range(r$data$angle, na.rm = TRUE), before, tolerance = 1e-9)
})

test_that("rotate() leaves circular angles on the full turn", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr, layout = "circular")
    r <- rotate(p, 5)
    expect_true(max(r$data$angle, na.rm = TRUE) > 180)
})
