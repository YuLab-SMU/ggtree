test_that("a fan's tip span shrinks as the opening angle grows and its seam never gets narrower than a tip gap", {
    angles <- c(0, 1, 5, 10, 30, 60, 90, 180, 270, 359)
    for (n_tips in c(2, 7, 100)) {
        set.seed(n_tips)
        base <- ggtree(ape::rcoal(n_tips))
        ## Tips sit one unit apart, so they cover n_tips - 1 units of the period.
        span <- vapply(angles, function(a) {
            lim <- suppressMessages(open_tree(base, a))$scales$get_scales("y")$limits
            360 * (n_tips - 1) / diff(lim)
        }, numeric(1))
        inner <- span / (n_tips - 1)
        seam <- 360 - span

        expect_true(all(diff(span) < 0))
        expect_true(all(seam >= inner - 1e-9))
        expect_equal(seam[1], inner[1], tolerance = 1e-9)
    }
})

test_that("open fans span the requested angle and the angle column matches the drawn axis", {
    set.seed(1)
    tr <- ape::rcoal(7)
    base <- ggtree(tr)
    ## At 0 the seam takes one of 7 equal slots: 360 * 6 / 7.
    expected <- c(`0` = 360 * 6 / 7, `90` = 270, `180` = 180, `270` = 90)
    ## Open fans only approach the requested span, missing by under a degree
    ## at 90.
    tolerance <- c(`0` = 1e-9, `90` = 1, `180` = 0.01, `270` = 0.01)

    for (open_ang in names(expected)) {
        p <- suppressMessages(open_tree(base, as.numeric(open_ang)))
        b <- suppressMessages(ggplot2::ggplot_build(p))
        y_range <- b$layout$panel_params[[1]]$theta.range
        tips <- p$data[p$data$isTip, ]
        actual_span <- 360 * diff(range(tips$y)) / diff(y_range)

        expect_equal(actual_span, expected[[open_ang]],
                     tolerance = tolerance[[open_ang]], scale = 1)
        expect_equal(diff(range(tips$angle)), actual_span, tolerance = 1e-9)
    }
})

test_that("open_tree() rejects opening angles outside [0, 360)", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    base <- ggtree(tr)

    msg <- "Fan opening angle must be a single number in \\[0, 360\\)"
    expect_error(open_tree(base, -1), msg)
    expect_error(open_tree(base, 360), msg)
    expect_error(ggtree(tr, layout = "fan", open.angle = 360), msg)
})

## Angular gaps (degrees) between adjacent displayed terminals, the seam from
## the last back to the first, and the period of the built polar axis.
fan_gaps <- function(plot, terminal_y) {
    b <- suppressMessages(ggplot2::ggplot_build(plot))
    period <- diff(b$layout$panel_params[[1]]$theta.range)
    y <- sort(terminal_y)
    list(inner = 360 * diff(y) / period,
         seam = 360 - 360 * diff(range(y)) / period,
         period = period)
}

test_that("fan highlights of the clade holding the lowest tip are not dropped", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    p <- suppressMessages(ggtree(tr, layout = "fan", open.angle = 180))
    d <- p$data
    lowest <- d[d$isTip & d$y == min(d$y[d$isTip]), ]
    p <- p + geom_hilight(node = lowest$parent)

    hl <- ggplot2::layer_data(p, length(p$layers))
    expect_equal(min(hl$ymin), lowest$y - 0.5)
})

test_that("a collapsed full fan keeps the seam equal to the gap between displayed terminals", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    node <- ape::getMRCA(tr, c("A", "B", "C", "D"))
    p <- suppressMessages(open_tree(collapse(ggtree(tr), node), 0))

    d <- p$data
    shown <- !is.na(d$y) & (d$isTip | d$node == node)
    gaps <- fan_gaps(p, d$y[shown])

    expect_equal(gaps$inner, rep(90, 3), tolerance = 1e-9)
    expect_equal(gaps$seam, 90, tolerance = 1e-9)
})

test_that("a full fan of a tree scaled to a tiny y span keeps finite limits", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    root <- ape::Ntip(tr) + 1
    p <- suppressMessages(open_tree(scaleClade(ggtree(tr), root, 1e-14), 0))

    gaps <- fan_gaps(p, p$data$y[p$data$isTip])
    expect_true(is.finite(gaps$period))
    expect_equal(gaps$seam, max(gaps$inner), tolerance = 1e-6)
})

test_that("a full fan after scaleClade() keeps the seam as wide as the widest tip gap", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1);")
    node <- ape::getMRCA(tr, c("A", "B"))
    p <- suppressMessages(open_tree(scaleClade(ggtree(tr), node, 3), 0))

    ## Terminals sit at y = 0, 1, 2, 3, 6, 7, 8. A 3-unit seam gives period 11.
    gaps <- fan_gaps(p, p$data$y[p$data$isTip])
    expect_equal(gaps$inner, 360 * c(1, 1, 1, 3, 1, 1) / 11, tolerance = 1e-9)
    expect_equal(gaps$seam, 360 * 3 / 11, tolerance = 1e-9)
})

test_that("a full fan of a multiPhylo gives the largest tree a seam equal to its tip gap and smaller trees a wider one", {
    trs <- ape::read.tree(text = c("((A:1,B:1):1,((C:1,D:1):1,(E:1,F:1):1):1);",
                                   "((A:1,B:1):1,C:1);"))
    p <- suppressMessages(ggtree(trs, layout = "fan", open.angle = 0) +
                              ggplot2::facet_wrap(~.id))
    tips <- p$data[p$data$isTip, ]

    ## The 6-tip tree sets the period: 6 slots of 60 degrees.
    large <- fan_gaps(p, tips$y[tips$.id == "Tree #1"])
    expect_equal(large$inner, rep(60, 5), tolerance = 1e-9)
    expect_equal(large$seam, 60, tolerance = 1e-9)

    small <- fan_gaps(p, tips$y[tips$.id == "Tree #2"])
    expect_equal(small$inner, rep(60, 2), tolerance = 1e-9)
    expect_equal(small$seam, 240, tolerance = 1e-9)
})
