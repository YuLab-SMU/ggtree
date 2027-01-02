
##' @importFrom ggplot2 last_plot
get_tree_view <- function(tree_view) {
    if (is.null(tree_view))
        tree_view <- last_plot()

    return(tree_view)
}

get_layout <- function(tree_view = NULL) {
    ## a bare data frame carries its layout as an attribute; there is no plot
    ## environment to consult, so do not go looking for the last plot
    if (is.data.frame(tree_view)) {
        layout <- attr(tree_view, "layout")
        return(if (is.character(layout)) layout else NULL)
    }
    plot <- tryCatch(get_tree_view(tree_view), error = function(e) NULL)
    if (is.null(plot)) return(NULL)
    ## the data attribute is written by fortify() and reflects how the
    ## coordinates were actually computed. plot_env is only updated when a
    ## layout_* layer is added, so it lags behind: after an external layout
    ## function it still says "rectangular".
    ## A layout_* layer does NOT rewrite the coordinates: it only swaps the
    ## coord system / scales and records the render-mode name in plot_env
    ## (`assign("layout", ..., envir = plot_env)` in layout.R). The x/y in
    ## plot$data therefore stay the fortify()/tree_layout() product, and the
    ## data attribute keeps the name of the algorithm that produced them.
    ## plot_env wins when a layer set it, because internal consumers (clade
    ## functions, label directions, transitions) need the render mode, not
    ## the coordinate provenance.
    layout <- get("layout", envir = plot$plot_env)
    if (!is(layout, "character")) {
        layout <- attr(plot$data, "layout")
    }
    if (!is(layout, "character")) {
        return(NULL)
    }
    return(layout)
}

## Panel-aligned layers (`gheatmap()`, `msaplot()`, ...) draw one element per
## tip *at that tip's y coordinate*, so they need a y that is unique per tip and
## evenly spaced.
##
## Some layouts do not guarantee this: `layout = "tidy"` minimises vertical
## displacement and may place two tips on the same y.  That is fine for the tree
## itself (no branch ever passes through a node) but it merges those rows in an
## aligned panel.
##
## We inspect the data rather than the layout name: under
## `branch.length = "none"` the tidy layout keeps the regular integer spacing,
## so a name-based check would reject perfectly valid plots.
##
## @return one of "ok", "duplicated" or "uneven"
tip_y_alignment <- function(tree_view = NULL) {
    plot <- tryCatch(get_tree_view(tree_view), error = function(e) NULL)
    if (is.null(plot)) return("ok")
    df <- plot$data
    if (is.null(df) || !all(c("y", "isTip") %in% names(df))) return("ok")
    y <- df$y[df$isTip]
    y <- y[!is.na(y)]
    if (length(y) < 2L) return("ok")
    d <- diff(sort(y))
    if (any(d <= 0)) return("duplicated")
    if (max(d) - min(d) > 1e-6) return("uneven")
    return("ok")
}

## Emit a warning when an aligned panel is drawn on a plot whose tips are not
## on a unique, evenly spaced y.  Returns TRUE invisibly when the plot is fine.
warn_unaligned_tip_y <- function(tree_view = NULL, fn = "this function") {
    alignment <- tip_y_alignment(tree_view)
    if (alignment == "ok") return(invisible(TRUE))

    layout <- tryCatch(get_layout(tree_view), error = function(e) NA_character_)
    detail <- if (alignment == "duplicated") {
        "some tips share the same vertical position, so rows will overlap"
    } else {
        "tips are not evenly spaced, so rows will have unequal heights"
    }
    cli::cli_warn(c(
        "{.fn {fn}} aligns data to the vertical position of each tip, but {detail}.",
        "i" = paste0("This is expected with {.code layout = \"", layout, "\"}; ",
                     "use {.code layout = \"rectangular\"} for aligned panels.")
    ))
    return(invisible(FALSE))
}

build_new_plot_env <- function(env){
    newenv <- list2env(
                x = as.list(
                  env, 
                  all.names = TRUE
                ), 
                parent = parent.env(env)
              )
    attributes(newenv) <- attributes(env)
    return(newenv)
}

reverse.treeview <- function(tv) {
    tv$data <- reverse.treeview.data(tv$data)
    return(tv)
}

reverse.treeview.data <- function(df) {
    root <- df$node[df$node == df$parent]
    df$x <- getXcoord2(df$x, root, df$parent, df$node,
                       df$length, start=max(df$x), rev=TRUE)
    return(df)
}


color_scale <- function(c1="grey", c2="red", n=100) {
    pal <- grDevices::colorRampPalette(c(c1, c2))
    colors <- pal(n)
    return(colors)
}

getIdx <- function(v, MIN, MAX, interval=NULL) {
    res <- sapply(v, getIdx_internal, MIN=MIN, MAX=MAX, interval=interval)
    attr(res, "interval") <- interval
    return(res)
}

getIdx_internal <- function(v, MIN, MAX, interval=NULL) {
    if (is.na(v)) {
        return(NA)
    }
    if ( MIN == MAX ) {
        return(100)
    }
    res <- max(which(interval <= v))
    return(res)
}


get_color_attribute <- function(p) {
    p$data[, "color"]
}

is.tree_attribute <- function(df, var) {
    if(length(var) == 1 &&
       !is.null(var)    &&
       var %in% colnames(df)) {
        return(TRUE)
    }
    return(FALSE)
}

is.tree_attribute_ <- function(p, var) {
    is.tree_attribute(p$data, var)
}



roundDigit <- function(d) {
    i <- 0
    while(d < 1) {
        d <- d * 10
        i <- i + 1
    }
    round(d)/10^i
}


globalVariables(".")

## ## . function was from plyr package
## ##' capture name of variable
## ##'
## ##' @rdname dotFun
## ##' @export
## ##' @title .
## ##' @param ... expression
## ##' @param .env environment
## ##' @return expression
## ##' @examples
## ##' x <- 1
## ##' eval(.(x)[[1]])
## . <- function (..., .env = parent.frame()) {
##     structure(as.list(match.call()[-1]), env = .env, class = "quoted")
## }


## from ChIPseeker
## @importFrom grDevices colorRampPalette
getCols <- function (n) {
    col <- c("#8dd3c7", "#ffffb3", "#bebada", "#fb8072", "#80b1d3",
             "#fdb462", "#b3de69", "#fccde5", "#d9d9d9", "#bc80bd",
             "#ccebc5", "#ffed6f")
    col2 <- c("#1f78b4", "#ffff33", "#c2a5cf", "#ff7f00", "#810f7c",
              "#a6cee3", "#006d2c", "#4d4d4d", "#8c510a", "#d73027",
              "#78c679", "#7f0000", "#41b6c4", "#e7298a", "#54278f")
    col3 <- c("#a6cee3", "#1f78b4", "#b2df8a", "#33a02c", "#fb9a99",
              "#e31a1c", "#fdbf6f", "#ff7f00", "#cab2d6", "#6a3d9a",
              "#ffff99", "#b15928")
    grDevices::colorRampPalette(col3)(n)
}

message_wrap <- function(...){
    msg <- .return_wrap(...)
    message(msg)
}

.return_wrap <- function(...){
    msg <- paste(..., collapse = "", sep = "")
    wrapped <- strwrap(msg, width = getOption("width") - 2) %>%
        glue::glue_collapse(., "\n", last = "\n")
    wrapped
}

##
##
## use ape::multi2di
##
##
## ##' convert polytomy to binary tree
## ##'
## ##' as.binary method for \code{phylo} object
## ##' @rdname as.binary
## ##' @return binary tree
## ##' @method as.binary phylo
## ##' @importFrom ape is.binary.tree
## ##' @export
## ##' @author Guangchuang Yu \url{http://ygc.name}
## ##' @examples
## ##' require(ape)
## ##' tr <- read.tree(text="((A, B, C), D);")
## ##' is.binary.tree(tr)
## ##' tr2 <- as.binary(tr)
## ##' is.binary.tree(tr2)
## as.binary.phylo <- function(tree, ...) {
##     if(is.binary.tree(tree)) {
##         message("The input tree is already binary...")
##         invisible(tree)
##     }
##     polyNode <- tree$edge[,1] %>% table %>% '>'(2) %>%
##         which %>% names %>% as.numeric
##     N <- getNodeNum(tree)
##     ii <- 0
##     for (pn in polyNode) {
##         idx <- which(tree$edge[,1] == pn)
##         while(length(idx) >2) {
##             ii <- ii + 1
##             newNode <- N+ii
##             tree$edge[idx[-1],1] <- newNode
##             newEdge <- matrix(c(tree$edge[idx[1],1], newNode), ncol=2)
##             tree$edge <- rbind(tree$edge, newEdge)
##             idx <- idx[-1]
##         }
##     }
##     tree$Nnode <- tree$Nnode+ii
##     tree$edge.length <- c(tree$edge.length, rep(0, ii))
##     return(tree)
## }




