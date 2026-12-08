# Deposit of a kernel at a distance from the edge of a field

Deposit, as a fraction of the applied dose, at a distance \`d\` from the
edge of a large field (a half-plane) uniformly sprayed, when each point
of the field spreads its dose with an isotropic kernel. This is the
quantity described by drift curves such as \[rautmann()\].

## Usage

``` r
kernel_edge(d, family, options)
```

## Arguments

- d:

  Numeric. Distances to the field edge (m).

- family, options:

  Kernel family and its parameters, as in \[compute_kernel()\].

## Value

A numeric vector: deposit as a fraction of the applied dose.

## Details

For an isotropic kernel \\k(r)\\ integrating to 1 over the plane,
\$\$D(d) = \int_d^\infty k(r)\\ 2 r \arccos(d / r)\\ dr,\$\$ the mass of
the kernel beyond a line at distance \\d\\; \\D(0) = 1/2\\.

## Examples

``` r
kernel_edge(c(1, 10, 50), "k2Dt", list(a = 0.08, b = 1.49))
#> [1] 0.0268940815 0.0028219552 0.0005828653
rautmann(c(1, 10, 50))
#> [1] 0.0275930000 0.0029040154 0.0006019301
```
