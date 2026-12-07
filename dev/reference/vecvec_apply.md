# Apply a function to each vector of the vecvec

The `vecvec_apply()` function applies a function `.f` to each vector in
the `vecvec` vectors.

## Usage

``` r
vecvec_apply(x, .f, ...)
```

## Arguments

- x:

  A vecvec object

- .f:

  A function to apply to each vector

- ...:

  Additional arguments passed to `.f`

## Value

A vecvec data type with the same structure as `x` but with each vector
transformed by `.f`. If `.f` returns a `vecvec`, its vectors are spliced
into the result rather than nested within it.
