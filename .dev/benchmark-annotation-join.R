# Run from the repository root after installing this branch and bench.
source("R/operator.R")
set.seed(728)
n <- 10000L
p <- list(data = data.frame(label = sprintf("tip%05d", seq_len(n)), y = sample.int(n)))
ann <- data.frame(id = rep(sample(p$data$label), each = 4), score = runif(4*n))
reference <- function() {
    z <- merge(p$data, ann, by.x = "label", by.y = "id")
    z$.panel <- factor("Tree")
    z[order(z$y), ]
}
canonical <- function(x) {
    x <- x[order(x$y, x$score), ]
    rownames(x) <- NULL
    x
}
stopifnot(identical(canonical(reference()), canonical(p %+>% ann)))
print(bench::mark(merge = reference(), indexed = p %+>% ann,
                  iterations = 10, check = FALSE)[,1:5])
sessionInfo()
