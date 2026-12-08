# Rautmann basic drift curve

Spray-drift deposit at a distance \`d\` (m) from the field edge, from
the basic drift values of Rautmann et al. (2001) as regressed in FOCUS
(2001, Appendix B): \\A d^B\\ in % of the applied dose. The function
returns a \*\*fraction\*\* of the applied dose, \\A d^B / 100\\.

## Usage

``` r
rautmann(d, A = 2.7593, B = -0.9778, d_min = 1)
```

## Arguments

- d:

  Numeric. Distance to the field edge (m).

- A, B:

  Numeric. Parameters of the curve.

- d_min:

  Numeric. Distances below \`d_min\` are set to \`d_min\`.

## Value

A numeric vector: deposit as a fraction of the applied dose.

## Details

The default parameters are the FOCUS values for arable crops, one
application, 90th percentile: 2.76 % of the dose at 1 m, 0.29 % at 10 m,
0.06 % at 50 m. As in FOCUS, \`d\` is set to \`d_min\` (1 m) below
\`d_min\`. The curves are fitted on 1 to 50 m.

## References

Rautmann D, Streloke M, Winkler R (2001). New basic drift values in the
authorisation procedure for plant protection products. Mitteilungen aus
der Biologischen Bundesanstalt fur Land- und Forstwirtschaft 383,
133-141.

FOCUS (2001). FOCUS Surface Water Scenarios in the EU Evaluation Process
under 91/414/EEC. SANCO/4802/2001-rev.2, Appendix B.

## Examples

``` r
rautmann(c(1, 10, 50)) * 100   # % of the dose
#> [1] 2.75930000 0.29040154 0.06019301
```
