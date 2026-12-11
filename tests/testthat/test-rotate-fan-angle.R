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

test_that("rotate() leaves circular angles on the full turn", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr, layout = "circular")
    r <- rotate(p, 5)
    expect_true(max(r$data$angle, na.rm = TRUE) > 180)
})
