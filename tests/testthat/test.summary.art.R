# Tests for summary.art
# 
# Author: mjskay
###############################################################################

library(testthat)
library(ARTool)

context("summary.art")

test_that("summary(art) gives a warning on models with approx nonzero F on aligned responses not of interest", {
    df = data.frame(y=1:20, a=factor(rep(c(1,2),10)))
    df$c = df$a
    df$c[[2]] = "1"
    df$c[[3]] = "2"
    m = art(y ~ a*c, data=df)
    
    expect_warning(summary(m), "F values of ANOVAs on aligned responses not of interest are not all ~0. ART may not be appropriate.")
})

test_that("summary(art) does not error on large samples with large responses (#52)", {
    set.seed(52)
    n = 1e5
    df = data.frame(a=gl(2, n/2), b=gl(2, n/4, n), y=rnorm(n, 1e5, 1e4))
    m = art(y ~ a*b, data=df)

    expect_error(summary(m), NA)

    # large mean relative to the spread of the responses
    df$y = rnorm(n, 1e9, 1)
    m = art(y ~ a*b, data=df)
    expect_error(summary(m), NA)
})

test_that("summary(art) still errors when aligned responses do not sum to ~0", {
    m = art(y ~ a*b, data=data.frame(y=rnorm(40), a=gl(2, 20), b=gl(2, 10, 40)))
    m$aligned[[1]] = m$aligned[[1]] + 1

    expect_error(summary(m), "Aligned responses do not sum to ~0")
})
