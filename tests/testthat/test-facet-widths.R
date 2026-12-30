library(ggplot2)
library(ggtree)

measure_pdf_panel_widths <- function(p) {
    tf <- tempfile(fileext = ".pdf")
    grDevices::pdf(tf, width = 9, height = 5)
    on.exit({
        grDevices::dev.off()
        unlink(tf)
    }, add = TRUE)
    grid::grid.newpage()
    grid::grid.draw(ggplot2::ggplotGrob(p))
    grid::grid.force()
    vp <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)
    idx <- which(grepl("^panel-[0-9]+-[0-9]+\\.", vp$name))
    res <- lapply(idx, function(k) {
        grid::downViewport(grid::vpPath(sub("^ROOT::", "", vp$vpPath[k]), vp$name[k]))
        w <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
        grid::upViewport(0)
        data.frame(name = vp$name[k], w = w, stringsAsFactors = FALSE)
    })
    out <- do.call(rbind, res)
    out <- out[!duplicated(out$name), , drop = FALSE]
    col_id <- as.integer(sub("^panel-([0-9]+)-.*$", "\\1", out$name))
    out$w[order(col_id)]
}

test_that("facet_widths sets exact physical column ratios under ggplot2 4.0 (#685)", {

    set.seed(123)
    tr <- ape::rtree(15)
    p <- ggtree(tr, branch.length = "none")
    d_bar <- data.frame(
        id = rep(tr$tip.label, 2),
        grp = rep(c("A", "B"), each = 15),
        val = stats::runif(30)
    )
    d_dot <- data.frame(id = tr$tip.label, fc = stats::rnorm(15))

    p3 <- p +
        geom_facet(panel = "bar", data = d_bar, geom = geom_col,
                   mapping = aes(x = val, fill = grp), orientation = "y", width = 0.8) +
        geom_facet(panel = "dot", data = d_dot, geom = geom_point,
                   mapping = aes(x = fc))

    ## Unnamed vector
    expect_silent(fw_unnamed <- facet_widths(p3, widths = c(1, 2.5, 0.8)))
    w_u <- measure_pdf_panel_widths(fw_unnamed)
    expect_equal(w_u / w_u[1L], c(1, 2.5, 0.8), tolerance = 1e-3)

    ## Named vector (partial & reordered)
    expect_silent(fw_named <- facet_widths(p3, widths = c(dot = 0.6, bar = 2.2)))
    w_n <- measure_pdf_panel_widths(fw_named)
    expect_equal(w_n / w_n[1L], c(1.0, 2.2, 0.6), tolerance = 1e-3)

    ## Plain ggplot with facet_wrap and multi-row facet_grid
    df_plain <- data.frame(
        x = 1:12, y = 1:12,
        col_g = rep(c("C1", "C2", "C3"), 4),
        row_g = rep(c("R1", "R2"), each = 6)
    )
    p_grid <- ggplot(df_plain, aes(x, y)) + geom_point() + facet_grid(row_g ~ col_g)
    fw_grid <- facet_widths(p_grid, c(C1 = 1, C2 = 3, C3 = 1.5))
    w_g <- measure_pdf_panel_widths(fw_grid)
    ## 2 rows x 3 cols -> unique widths per col follow 1 : 3 : 1.5
    expect_equal(w_g[c(1, 3, 5)] / w_g[1L], c(1, 3, 1.5), tolerance = 1e-3)

    ## Validation errors on invalid widths
    expect_error(facet_widths(p3, c(1, 2)), "must match the number of facet columns")
    expect_error(facet_widths(p3, c(1, -1, 1)), "positive finite")
})

test_that("layer-only expressions and multi-row wraps resolve by column", {
    ## Layer-only ggplot() (`p$data` is waiver()) + computed expression facet + named facet_widths
    df_layer_only <- data.frame(x = 1:9, y = 1:9, g = rep(1:3, each = 3))
    p_expr_fac <- ggplot() +
        geom_point(data = df_layer_only, aes(x, y)) +
        facet_grid(~ paste0("Grp_", g))
    fw_expr <- facet_widths(p_expr_fac, c(Grp_2 = 2.5, Grp_3 = 0.75))
    w_e <- measure_pdf_panel_widths(fw_expr)
    expect_equal(w_e / w_e[1L], c(1.0, 2.5, 0.75), tolerance = 1e-3)

    ## Unknown panel name in `widths` emits clear warning
    expect_warning(facet_widths(p_expr_fac, c(NonExistent = 2.0)), "Unknown facet panel")

    ## 2x2 facet_wrap rejects ambiguous per-panel named widths while allowing unnamed column widths
    p_wrap2x2 <- ggplot(
        data.frame(p = c("T1", "T2", "T3", "T4"), x = 1:4, y = 1:4),
        aes(x, y)
    ) + geom_point() + facet_wrap(~p, ncol = 2L)
    expect_error(facet_widths(p_wrap2x2, c(T1 = 2, T3 = 0.5)), "multi-row")
    expect_silent(facet_widths(p_wrap2x2, c(2, 1)))
})

test_that("named widths follow displayed columns after reordering", {
    p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
    grids <- list(
        p + facet_grid(~factor(cyl, levels = c(8, 4, 6))),
        p + facet_wrap(~cyl, nrow = 1, dir = "tr")
    )
    for (g in grids) {
        w <- measure_pdf_panel_widths(facet_widths(g, c("8" = 3)))
        expect_equal(w / min(w), c(3, 1, 1), tolerance = 1e-3)
    }
    expect_error(facet_widths(p + facet_grid(~cyl + gear), c("4" = 2)),
                 "one facet column")
})

test_that("expression facets assign widths to C, A, B in display order", {
    df <- data.frame(g = rep(c("A", "B", "C"), each = 3), x = 1:9, y = 1:9,
                     rank = rep(c(2, 3, 1), each = 3))
    p <- ggplot(df, aes(x, y)) + geom_point()
    for (facet in list(facet_grid(~factor(g, levels = c("C", "A", "B"))),
                       facet_grid(~reorder(g, rank)))) {
        q <- facet_widths(p + facet, c(C = 3, A = 1, B = 2))
        w <- measure_pdf_panel_widths(q)
        expect_equal(w / min(w), c(3, 1, 2), tolerance = 1e-3)
    }
})

test_that("native widths keep tree facets editable", {
    tr <- ape::rtree(8)
    d <- data.frame(id = tr$tip.label, score = 1:8)
    point_panel <- function(name) {
        geom_facet(panel = name, data = d, geom = geom_point, mapping = aes(x = score))
    }
    p <- ggtree(tr) + point_panel("A")
    q <- facet_widths(p, c(A = 2))
    expect_identical(q$facet, p$facet)
    expect_equal(q$theme$panel.widths, grid::unit(c(1, 2), "null"))
    r <- q + point_panel("B")
    expect_equal(ggplot_build(r)$layout$layout$COL, 1:3)
    expect_equal(sum(grepl("^strip-t-", ggplotGrob(r)$layout$name)), 3L)
})
