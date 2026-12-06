# Thin wrappers around the RNG so tests can mock randomness.

# TRUE with probability `p`.
chance <- function(p) {
  stats::runif(1L) <= p
}

# Pick one element of `x`. Unlike sample(), safe when `x` is a single number.
pick <- function(x, prob = NULL) {
  x[sample.int(length(x), 1L, prob = prob)]
}
