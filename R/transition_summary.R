.transition_tree_data <- function(x) {
    if (inherits(x, "treedata")) {
        return(as.data.frame(treeio::as_tibble(x)))
    }
    if (is.data.frame(x)) {
        if (!all(c("node", "parent") %in% colnames(x))) {
            stop("tree data should contain node and parent columns",
                 call. = FALSE)
        }
        return(x)
    }
    if (inherits(x, "ggtree") || inherits(x, "ggplot")) {
        d <- x$data
        if (is.data.frame(d)) return(d)
    }
    stop("`x` should be a treedata object, a ggtree plot or a tree data frame",
         call. = FALSE)
}

#' Summarise discrete state transitions
#'
#' Counts directed transitions between states of a discrete trait across tree
#' branches (parent to child). The result can be used to build transition
#' matrices or flow diagrams.
#'
#' @param x a treedata object, a ggtree plot or a tree data frame with
#'   `node` and `parent` columns.
#' @param trait name of the discrete trait column.
#' @param as_matrix logical; when `TRUE` return a matrix of transition counts
#'   with source states in rows and destination states in columns.
#' @return a data frame with columns `from`, `to`, `count` and `proportion`,
#'   sorted by decreasing count, or a count matrix when `as_matrix = TRUE`.
#' @export
#' @examples
#' set.seed(1)
#' tree <- ape::rtree(6)
#' p <- ggtree(tree)
#' p$data$state <- rep(c("A", "B"), length.out = nrow(p$data))
#' transition_summary(p, "state")
#' transition_summary(p, "state", as_matrix = TRUE)
transition_summary <- function(x, trait, as_matrix = FALSE) {
    d <- .transition_tree_data(x)
    if (!trait %in% colnames(d)) {
        stop("column `", trait, "` was not found in the tree data",
             call. = FALSE)
    }
    state <- d[[trait]]
    if (".id" %in% names(d) && length(unique(d$.id)) > 1L) {
        parent_index <- seq_len(nrow(d))
        for (id in unique(d$.id)) {
            idx <- which(d$.id == id)
            parent_index[idx] <- idx[match(d$parent[idx], d$node[idx])]
        }
    } else {
        parent_index <- match(d$parent, d$node)
    }
    root <- is.na(parent_index) | d$parent == d$node
    changed <- !root &
               !is.na(state) & !is.na(state[parent_index]) &
               as.character(state) != as.character(state[parent_index])
    from <- as.character(state[parent_index[changed]])
    to <- as.character(state[changed])
    if (!length(from)) {
        if (as_matrix) {
            return(matrix(integer(0), nrow = 0, ncol = 0))
        }
        return(data.frame(from = character(0), to = character(0),
                          count = integer(0), proportion = numeric(0),
                          stringsAsFactors = FALSE))
    }
    tab <- as.data.frame(table(from = from, to = to),
                         stringsAsFactors = FALSE)
    names(tab)[3] <- "count"
    tab <- tab[tab$count > 0, , drop = FALSE]
    tab <- tab[order(-tab$count, tab$from, tab$to), , drop = FALSE]
    tab$proportion <- tab$count / sum(tab$count)
    rownames(tab) <- NULL
    if (as_matrix) {
        return(as.matrix(stats::xtabs(count ~ from + to, data = tab)))
    }
    tab
}
