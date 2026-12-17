withSemBootstrapSeed <- function(seed, code) {
  withr::with_preserve_seed({
    set.seed(seed, sample.kind = "Rejection")
    # The approved references use the sampler that older jaspBase selected.
    suppressWarnings(RNGkind(sample.kind = "Rounding"))
    force(code)
  })
}
