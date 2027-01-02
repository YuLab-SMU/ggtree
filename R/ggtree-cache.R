## Cache for the ggplot2 build (and, when printing, the gtable) of a ggtree
## plot.  The cache lives in the plot's environment (p@plot_env), so plots
## derived from the same object share it and it disappears with them.  An entry
## is reused only when a content signature of everything ggplot_build() reads
## matches, so sibling plots cannot see each other's result.

.ggtree_cache_name <- ".ggtree_build_cache"

.ggtree_ns_fun <- function(name, pkg = "ggplot2") {
    tryCatch(utils::getFromNamespace(name, pkg), error = function(e) NULL)
}

.ggtree_sig <- function(x) rlang::hash(serialize(x, NULL))

.ggtree_cache_get <- function(p) {
    env <- tryCatch(p@plot_env, error = function(e) NULL)
    if (is.null(env) || !exists(.ggtree_cache_name, envir = env, inherits = FALSE))
        return(NULL)
    get(.ggtree_cache_name, envir = env, inherits = FALSE)
}

.ggtree_cache_set <- function(p, value) {
    env <- tryCatch(p@plot_env, error = function(e) NULL)
    if (!is.null(env))
        assign(.ggtree_cache_name, value, envir = env)
    invisible(value)
}

## Parameters carried by the geom/stat/position objects themselves, e.g.
## position_jitter(width = ).  Function-valued methods come from the class and
## are covered by the class name.
.ggtree_obj_params <- function(obj) {
    if (is.null(obj)) return(NA_character_)
    nms <- tryCatch(names(obj), error = function(e) character())
    nms <- setdiff(nms, "super")
    if (!length(nms)) return(NA_character_)
    vals <- lapply(nms, function(n) tryCatch(obj[[n]], error = function(e) NULL))
    names(vals) <- nms
    keep <- !vapply(vals, is.function, logical(1))
    .ggtree_sig(vals[keep])
}

## Mapping expressions can reference variables in the calling environment (not
## only columns of the data), so their values are part of the signature too.
## Returns NULL when such a variable cannot be resolved (e.g. computed
## variables such as after_stat()), which disables caching for that plot.
.ggtree_mapping_sig <- function(mapping, data_names) {
    if (is.null(mapping) || length(mapping) == 0L) return(rlang::hash(NULL))
    quos <- lapply(seq_along(mapping), function(i) mapping[[i]])
    syms <- unique(unlist(lapply(quos, function(q) {
        all.vars(rlang::quo_get_expr(q))
    })))
    extra <- setdiff(syms, data_names)
    env_values <- list()
    for (s in extra) {
        found <- NULL
        for (q in quos) {
            env <- rlang::quo_get_env(q)
            if (!exists(s, envir = env, inherits = TRUE)) next
            v <- tryCatch(get(s, envir = env, inherits = TRUE),
                          error = function(e) NULL)
            if (is.null(v)) next
            if (is.null(found)) found <- v
            else if (!identical(found, v)) return(NULL)
        }
        if (is.null(found)) return(NULL)
        env_values[[s]] <- found
    }
    ## shortcut: values are hashed by rlang::hash; an environment-valued
    ## variable mutated in place is not detected, upgrade if that ever matters
    rlang::hash(list(expr = rlang::hash(mapping), env = env_values))
}

.ggtree_layer_sig <- function(l, pdata, pdata_hash, mapping_sig) {
    d <- l$data
    dh <- if (inherits(d, "waiver")) "waiver"
          else if (identical(d, pdata)) pdata_hash
          else rlang::hash(d)
    list(
        geom = class(l$geom), stat = class(l$stat), position = class(l$position),
        data = dh,
        mapping = mapping_sig,
        aes_params = rlang::hash(l$aes_params),
        geom_params = rlang::hash(l$geom_params),
        stat_params = rlang::hash(l$stat_params),
        geom_obj = .ggtree_obj_params(l$geom),
        stat_obj = .ggtree_obj_params(l$stat),
        pos_obj = .ggtree_obj_params(l$position),
        inherit = l$inherit.aes, legend = l$show.legend, name = l$name
    )
}

.ggtree_scales_sig <- function(p) {
    scales <- tryCatch(p@scales$scales, error = function(e) NULL)
    if (is.null(scales)) return(NA_character_)
    sig <- lapply(scales, function(s) {
        nms <- tryCatch(names(s), error = function(e) character())
        nms <- setdiff(nms, "super")
        vals <- lapply(nms, function(n) tryCatch(s[[n]], error = function(e) NULL))
        names(vals) <- nms
        .ggtree_sig(vals)
    })
    rlang::hash(sig)
}

.ggtree_plot_state <- function(p) {
    tryCatch({
        dhash <- rlang::hash(p@data)
        dnames <- names(p@data)
        mapping_sig <- .ggtree_mapping_sig(p@mapping, dnames)
        if (is.null(mapping_sig)) return(NULL)
        layer_sig <- lapply(seq_along(p@layers), function(i) {
            l <- p@layers[[i]]
            ## jitter without a seed draws new positions on every build
            if ("seed" %in% names(l$position)) {
                seed <- tryCatch(l$position$seed, error = function(e) NULL)
                if (is.null(seed) || (length(seed) == 1L && is.na(seed)))
                    return(NULL)
            }
            lmap <- .ggtree_mapping_sig(l$mapping, dnames)
            if (is.null(lmap)) return(NULL)
            .ggtree_layer_sig(l, pdata = p@data, pdata_hash = dhash,
                              mapping_sig = lmap)
        })
        if (any(vapply(layer_sig, is.null, logical(1)))) return(NULL)
        plot_theme <- .ggtree_ns_fun("plot_theme")
        theme <- if (!is.null(plot_theme)) plot_theme(p) else p@theme
        list(
            data = dhash,
            layer_hash = vapply(layer_sig, rlang::hash, character(1)),
            mapping = mapping_sig,
            scales = .ggtree_scales_sig(p),
            theme = .ggtree_sig(theme),
            coords = .ggtree_sig(p@coordinates),
            facet = .ggtree_sig(p@facet),
            labels = .ggtree_sig(p@labels),
            guides = .ggtree_sig(p@guides),
            ggplot2 = as.character(utils::packageVersion("ggplot2"))
        )
    }, error = function(e) NULL)
}

.ggtree_state_extends <- function(old, new) {
    nms <- setdiff(names(old), "layer_hash")
    identical(old[nms], new[nms])
}

## Build one appended layer against the already trained scales and layout of a
## cached build.  Returns NULL (caller falls back to a full build) whenever the
## new layer could change what the existing layers are mapped to.
.ggtree_inc_layer_data <- function(l, plot_old, layout) {
    ignore_data <- .ggtree_ns_fun(".ignore_data")
    expose_data <- .ggtree_ns_fun(".expose_data")
    if (is.null(ignore_data) || is.null(expose_data)) return(NULL)
    d <- l$layer_data(plot_old@data)
    d <- l$setup_layer(d, plot_old)
    d <- layout$setup(list(d), plot_old@data, plot_old@plot_env)[[1]]
    d <- l$compute_aesthetics(d, plot_old)
    d <- ignore_data(list(d))[[1]]
    mapped <- names(l$mapping)
    if (isTRUE(l$inherit.aes)) {
        pm <- tryCatch(plot_old@mapping, error = function(e) NULL)
        if (!is.null(pm)) mapped <- union(mapped, names(pm))
    }
    nonpos <- c("colour", "color", "fill", "shape", "size", "alpha",
                "linetype", "linewidth", "stroke", "weight")
    if (length(intersect(mapped, nonpos))) return(NULL)
    if (isTRUE(any(l$show.legend %in% TRUE))) return(NULL)
    sx <- tryCatch(plot_old@scales$get_scales("x"), error = function(e) NULL)
    sy <- tryCatch(plot_old@scales$get_scales("y"), error = function(e) NULL)
    if ((!is.null(sx) && isTRUE(sx$is_discrete())) ||
        (!is.null(sy) && isTRUE(sy$is_discrete()))) return(NULL)
    d <- plot_old@scales$transform_df(d)
    pp <- layout$panel_params[[1]]
    ## Use the trained scale range (not the panel range with expansion). A new
    ## layer whose positions fall outside the limits of the cached scales would
    ## be censored / clipped there, so such a layer must trigger a full rebuild.
    scale_range <- function(sc, fallback) {
        r <- tryCatch(sc$get_limits(), error = function(e) NULL)
        if (!is.null(r) && length(r) == 2L && is.numeric(r)) return(r)
        fallback
    }
    x_range <- scale_range(sx, pp$x.range)
    y_range <- scale_range(sy, pp$y.range)
    rng_ok <- function(v, r) {
        if (is.null(v) || !length(v)) return(TRUE)
        if (!is.numeric(v)) return(FALSE)
        all(is.na(v) | (v >= min(r) & v <= max(r)))
    }
    if (!isTRUE(rng_ok(d$x, x_range)) ||
        !isTRUE(rng_ok(d$y, y_range))) return(NULL)
    d <- expose_data(list(d))[[1]]
    d <- l$compute_statistic(d, layout)
    d <- l$map_statistic(d, plot_old)
    d <- l$compute_geom_1(d)
    d <- l$compute_position(d, layout)
    d <- ignore_data(list(d))[[1]]
    d <- layout$map_position(list(d))[[1]]
    ## Reject values produced by the stat/position step that still fall
    ## outside the trained scale range.
    rng_ok2 <- function(v, r) {
        if (is.null(v) || !length(v)) return(TRUE)
        if (!is.numeric(v)) return(FALSE)
        all(is.na(v) | (v >= min(r) & v <= max(r)))
    }
    if (!isTRUE(rng_ok2(d$x, x_range)) || !isTRUE(rng_ok2(d$xend, x_range)) ||
        !isTRUE(rng_ok2(d$y, y_range)) || !isTRUE(rng_ok2(d$yend, y_range))) return(NULL)
    nps <- plot_old@scales$non_position_scales()
    if (nps$n() > 0) d <- nps$map_df(d)
    d <- expose_data(list(d))[[1]]
    d <- l$compute_geom_2(d, theme = plot_old@theme)
    l$finish_statistics(d)
}

.ggtree_inc_build <- function(p, build_old, n_old) {
    if (length(p@layers) != n_old + 1L) return(NULL)
    d <- tryCatch(.ggtree_inc_layer_data(p@layers[[n_old + 1L]],
                                         build_old@plot, build_old@layout),
                  error = function(e) NULL)
    if (is.null(d)) return(NULL)
    ctor <- .ggtree_ns_fun("class_ggplot_built")
    if (is.null(ctor)) return(NULL)
    plot_new <- build_old@plot
    plot_new@layers <- p@layers
    ctor(data = c(build_old@data, list(d)), layout = build_old@layout,
         plot = plot_new)
}

.ggtree_build_plain <- function(plot, ...) {
    class(plot) <- setdiff(class(plot), "ggtree")
    ggplot_build(plot, ...)
}

#' @exportS3Method ggplot2::ggplot_build
ggplot_build.ggtree <- function(plot, ...) {
    slot <- .ggtree_cache_get(plot)
    state <- if (is.null(slot)) NULL else .ggtree_plot_state(plot)
    if (!is.null(state) && !is.null(slot) && identical(slot$state, state))
        return(slot$build)
    if (!is.null(state) && !is.null(slot) &&
        .ggtree_state_extends(slot$state, state) &&
        length(state$layer_hash) == length(slot$state$layer_hash) + 1L &&
        identical(state$layer_hash[seq_along(slot$state$layer_hash)],
                  slot$state$layer_hash)) {
        new_build <- .ggtree_inc_build(plot, slot$build,
                                       length(slot$state$layer_hash))
        if (!is.null(new_build)) {
            .ggtree_cache_set(plot, list(state = state, build = new_build))
            return(new_build)
        }
    }
    build <- .ggtree_build_plain(plot, ...)
    state2 <- .ggtree_plot_state(plot)
    if (!is.null(state2))
        .ggtree_cache_set(plot, list(state = state2, build = build))
    build
}

.ggtree_device_key <- function() {
    tryCatch({
        dev <- grDevices::dev.cur()
        px <- grDevices::dev.size("px")
        inches <- grDevices::dev.size("in")
        if (length(px) != 2L || length(inches) != 2L ||
            any(!is.finite(px)) || any(!is.finite(inches)) || any(inches <= 0))
            return(NULL)
        list(device = unname(names(dev)), px = as.numeric(px),
             inches = as.numeric(inches), dpi = as.numeric(px / inches))
    }, error = function(e) NULL)
}

.ggtree_gtable_cached <- function(p, build) {
    slot <- .ggtree_cache_get(p)
    if (is.null(slot) || !identical(slot$build, build))
        return(ggplot_gtable(build))
    key <- .ggtree_device_key()
    if (!is.null(key) && !is.null(slot$gtable) &&
        identical(slot$gtable_key, key))
        return(slot$gtable)
    gtable <- ggplot_gtable(build)
    if (!is.null(key)) {
        slot$gtable <- gtable
        slot$gtable_key <- key
        .ggtree_cache_set(p, slot)
    }
    gtable
}

.ggtree_print <- function(x, newpage = TRUE, vp = NULL) {
    ggplot2::set_last_plot(x)
    if (newpage) grid::grid.newpage()
    grDevices::recordGraphics(requireNamespace("ggplot2", quietly = TRUE),
                              list(), getNamespace("ggplot2"))
    build <- ggplot_build(x)
    gtable <- .ggtree_gtable_cached(x, build)
    if (is.null(vp)) {
        grid::grid.draw(gtable)
    } else {
        if (is.character(vp)) grid::seekViewport(vp) else grid::pushViewport(vp)
        grid::grid.draw(gtable)
        grid::upViewport()
    }
    if (isTRUE(getOption("BrailleR.VI")) && rlang::is_installed("BrailleR"))
        print(asNamespace("BrailleR")$VI(x))
    invisible(x)
}
