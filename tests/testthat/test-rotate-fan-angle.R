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

## open.angle = 0 is the default for layout = "fan" and now enters the same
## recomputation branch as a positive opening angle.
test_that("rotate() keeps fan angles aligned at open.angle = 0", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    p <- ggtree(tr, layout = "fan")
    lim <- p$scales$get_scales("y")$limits

    r <- rotate(p, 9)

    expect_identical(get_layout(r), "fan")
    tips <- r$data[r$data$isTip, ]
    expect_equal(tips$angle,
                 360 * (tips$y - lim[1]) / diff(lim),
                 tolerance = 1e-9)
})
