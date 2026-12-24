library(testthat)

test_that("continuous sample size matches base stats::power.t.test", {
  for (d in c(0.3, 0.5, 0.8, 1.0)) {
    base_n <- ceiling(stats::power.t.test(delta = d, sd = 1, power = 0.8,
                                          sig.level = 0.05)$n)
    ours <- sampleSizeContinuous(delta = d, sd = 1)$n1
    expect_lte(abs(base_n - ours), 1L)                 # within rounding
  }
  # classic d = 0.5 -> ~64 per arm
  expect_equal(sampleSizeContinuous(delta = 5, sd = 10)$n1, 64L)
})

test_that("binary sample size matches base stats::power.prop.test", {
  base_n <- ceiling(stats::power.prop.test(p1 = 0.3, p2 = 0.5, power = 0.8,
                                           sig.level = 0.05)$n)
  expect_lte(abs(sampleSizeBinary(0.3, 0.5)$n1 - base_n), 2L)
})

test_that("powerContinuous inverts sampleSizeContinuous", {
  n <- sampleSizeContinuous(delta = 5, sd = 10, power = 0.8)$n1
  expect_gte(powerContinuous(n, delta = 5, sd = 10), 0.80)
  expect_lt(powerContinuous(n - 5, delta = 5, sd = 10), 0.80)
})

test_that("ANCOVA and change-score shrink n via the baseline correlation", {
  cont <- sampleSizeContinuous(5, 10)$n1
  anc  <- sampleSizeANCOVA(5, 10, baseline_cor = 0.6)$n1
  expect_lt(anc, cont)
  expect_equal(anc / cont, 1 - 0.6^2, tolerance = 0.05)   # (1 - rho^2)
  # change-score beats unadjusted only when rho > 0.5
  expect_lt(sampleSizeChangeScore(5, 10, 0.7)$n1, cont)
  expect_gt(sampleSizeChangeScore(5, 10, 0.3)$n1, cont)
  # ANCOVA is never worse than change-score
  expect_lte(sampleSizeANCOVA(5, 10, 0.7)$n1, sampleSizeChangeScore(5, 10, 0.7)$n1)
})

test_that("repeated-measures uses the compound-symmetry variance factor", {
  cont <- sampleSizeContinuous(5, 10)$n1
  rm3  <- sampleSizeRepeatedMeasures(5, 10, n_measurements = 3, correlation = 0.5)$n1
  expect_lt(rm3, cont)                                   # averaging reduces variance
  # more visits help more at lower correlation
  lo <- sampleSizeRepeatedMeasures(5, 10, 3, 0.2)$n1
  hi <- sampleSizeRepeatedMeasures(5, 10, 3, 0.8)$n1
  expect_lt(lo, hi)
})

test_that("cluster design effect and dropout inflation are applied correctly", {
  base <- sampleSizeContinuous(5, 10)
  cl <- sampleSizeContinuous(5, 10, cluster_size = 10, icc = 0.05)
  expect_equal(cl$design_effect, 1 + 9 * 0.05)          # 1.45
  expect_equal(cl$n1, ceiling(base$n1 * 1.45))
  expect_false(is.null(cl$clusters))
  dr <- sampleSizeContinuous(5, 10, dropout = 0.2)
  expect_equal(dr$n_enrolled, ceiling(dr$n_total / 0.8))
})

test_that("allocation ratio and one-sided reduce control-arm n appropriately", {
  expect_lt(sampleSizeContinuous(5, 10, sides = 1)$n1,
            sampleSizeContinuous(5, 10, sides = 2)$n1)
  # 2:1 allocation: control arm smaller than balanced total is larger
  r21 <- sampleSizeContinuous(5, 10, ratio = 2)
  expect_true(r21$n2 > r21$n1)
})

test_that("powerCurve is monotonic in n and returns the right shape", {
  pc <- powerCurve(delta = 5, sd = 10, n1 = seq(20, 120, 20))
  expect_s3_class(pc, "data.frame")
  expect_equal(nrow(pc), 6L)
  expect_true(all(diff(pc$power) > 0))                  # increasing with n
})

test_that("estimateBaselineCorrelation works from vectors and data frames", {
  set.seed(1); b <- rnorm(50); f <- 0.6 * b + rnorm(50, sd = sqrt(1 - 0.36))
  rho <- estimateBaselineCorrelation(b, f)
  expect_equal(rho, 0.6, tolerance = 0.2)
  df <- data.frame(base = b, post = f)
  expect_equal(estimateBaselineCorrelation(df, cols = c("base", "post")), rho)
})

test_that("input validation errors", {
  expect_error(sampleSizeContinuous(5, -1), "sd")
  expect_error(sampleSizeContinuous(0, 10), "non-zero")
  expect_error(sampleSizeBinary(0.5, 0.5), "p1 != p2")
  expect_error(sampleSizeANCOVA(5, 10, 1.2), "baseline_cor")
})

test_that("binary power uses the null critical value and both rejection tails", {
  for (p in c(0.1, 0.11, 0.4)) {
    ref <- stats::power.prop.test(n = 30, p1 = 0.1, p2 = p, strict = TRUE)
    expect_equal(powerBinary(30, 0.1, p), ref$power, tolerance = 1e-12)
  }
  ref <- stats::power.prop.test(n = 30, p1 = 0.1, p2 = 0.4,
                                alternative = "one.sided")
  expect_equal(powerBinary(30, 0.1, 0.4, sides = 1), ref$power, tolerance = 1e-12)
  expect_equal(powerBinary(30, 0.1, 0.4, ratio = 2),
               powerBinary(60, 0.4, 0.1, ratio = 0.5), tolerance = 1e-12)
  expect_equal(powerBinary(30, 0.2, 0.2, sig_level = 0.01, ratio = 3), 0.01)
  expect_error(powerBinary(30, 0.2, 0.2, sides = 3))
  expect_error(powerBinary(30, 0.2, 0.2, ratio = 0))
})

test_that("pooled binary variance remains positive for near-certain outcomes", {
  p <- 1 - 2^-53
  for (ratio in c(.2, .5, 1, 4)) {
    expect_equal(powerBinary(100, p, p, ratio = ratio), .05, tolerance = 1e-12)
    expect_equal(powerBinary(100, p, p, ratio = ratio, sides = 1), .05,
                 tolerance = 1e-12)
    expect_equal(powerBinary(1e16, p, 1 - 2^-51, ratio = ratio),
                 powerBinary(1e16, 2^-53, 2^-51, ratio = ratio), tolerance = 1e-12)
  }
  expect_true(is.finite(sampleSizeBinary(1e-200, 2e-200)$n1))
})

test_that("upper-tail critical values retain very small significance levels", {
  alpha <- 1e-18
  design <- sampleSizeBinary(.25, .45, sig_level = alpha)
  expect_equal(design$n1, 1062)
  expect_gte(powerBinary(1062, .25, .45, sig_level = alpha), .8)
  expect_lt(powerBinary(1061, .25, .45, sig_level = alpha), .8)
  expect_error(sampleSizeBinary(.25, .45, sig_level = 0), "sig_level")
  # SciPy t.isf(alpha/2, 198) and nct survival + lower-tail probabilities.
  expect_equal(powerContinuous(100, 1, 1, sig_level = alpha), .007388202496927759,
               tolerance = 1e-8)
  expect_equal(sampleSizeContinuous(1, 1, sig_level = alpha)$n1, 207)
})

test_that("recruitment and cluster capacity cover both arms after attrition", {
  d <- sampleSizeContinuous(5, 10, dropout = 0.1)
  expect_equal(d$enrolled_by_arm, c(arm1 = 72, arm2 = 72))
  expect_equal(d$n_enrolled, 144)
  cl <- sampleSizeContinuous(5, 10, dropout = 0.2, cluster_size = 10, icc = 0.05)
  expect_equal(cl$n_total, 186)
  expect_equal(cl$enrolled_by_arm, c(arm1 = 117, arm2 = 117))
  expect_equal(cl$n_enrolled, 234)
  expect_equal(cl$clusters, c(arm1 = 12, arm2 = 12))
  designs <- list(
    sampleSizeBinary(.25, .45, ratio = 1.4, dropout = .17),
    sampleSizeANCOVA(3, 8, .65, ratio = .8, dropout = .17),
    sampleSizeChangeScore(3, 8, .65, ratio = .8, dropout = .17),
    sampleSizeRepeatedMeasures(3, 8, 2, .65, ratio = .8, dropout = .17)
  )
  for (x in designs) {
    n <- c(x$n1, x$n2)
    expect_true(all(x$enrolled_by_arm * .83 + 1e-12 >= n))
    expect_true(all((x$enrolled_by_arm - 1) * .83 < n - 1e-12))
    expect_equal(x$n_enrolled, sum(x$enrolled_by_arm))
  }
})

test_that("sample-size inversion respects the lower and upper search bounds", {
  d <- sampleSizeContinuous(8, 1, ratio = .2)
  expect_equal(c(d$n1, d$n2), c(10, 2))
  expect_equal(sampleSizeBinary(.30, .31, power = .01)$n1, 2)
  expect_error(sampleSizeContinuous(1e-6, 1), "exceeds")
  for (ratio in c(.75, 1, 2)) {
    n <- sampleSizeContinuous(.25, 1, ratio = ratio)$n1
    expect_gte(powerContinuous(n, .25, 1, ratio = ratio), .8)
    expect_lt(powerContinuous(n - 1, .25, 1, ratio = ratio), .8)
  }
  expect_equal(powerContinuous(c(32, 64), 5, 10),
               vapply(c(32, 64), function(n) powerContinuous(n, 5, 10), 0.0))
})

test_that("invalid or incomplete design options never fall back to a simpler design", {
  expect_error(sampleSizeContinuous(5, 10, cluster_size = 10), "together")
  expect_error(sampleSizeBinary(.2, .4, icc = .05), "together")
  expect_error(sampleSizeContinuous(5, 10, cluster_size = 10, icc = -.5), "icc")
  expect_error(sampleSizeBinary(.2, .4, cluster_size = 0, icc = 0), "cluster_size")
  expect_error(sampleSizeBinary(.2, .4, dropout = -.1), "dropout")
  expect_error(sampleSizeBinary(.2, .4, dropout = 1), "dropout")
  expect_error(sampleSizeRepeatedMeasures(5, 10, 2.5, .2), "n_measurements")
  expect_error(powerContinuous(30, 0, 1, sides = 3), "sides")
  expect_error(powerContinuous(30, 0, 1, ratio = 0), "ratio")
  expect_error(powerContinuous(30, 0, 1, sig_level = 0), "sig_level")
  expect_error(powerContinuous(1:3 + 10, c(1, 2), 1))
  expect_error(powerBinary(3, .1, .2, ratio = .1))
})
