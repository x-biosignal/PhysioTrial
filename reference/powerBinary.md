# Power of a two-arm binary endpoint at a given sample size

The normal approximation uses a pooled proportion under the null and
arm-specific variances under the alternative. Two-sided power counts
both tails, as in `stats::power.prop.test(strict = TRUE)` for equal arm
sizes. The closed-form sample size in
[`sampleSizeBinary()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeBinary.md)
uses the usual approximation that omits the opposite tail.

## Usage

``` r
powerBinary(n1, p1, p2, sig_level = 0.05, ratio = 1, sides = 2L)
```

## Arguments

- n1:

  Control-arm sample size. Both `n1` and `n1 * ratio` must be at least
  2.

- p1, p2, sig_level, ratio, sides:

  As in
  [`sampleSizeBinary()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeBinary.md).

## Value

The achieved power.

## See also

[`sampleSizeBinary()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeBinary.md)
