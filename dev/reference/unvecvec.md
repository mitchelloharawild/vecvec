# Coerce a vector of vectors to a single typed vector

**\[stable\]**

Flattens a `vecvec` into a plain R vector by casting all elements to a
common type. This is the inverse of
[`vecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec.md).

Type resolution follows vctrs coercion rules: when `ptype` is `NULL` the
common type is determined automatically from the slots of `x` via
[`vctrs::vec_ptype_common()`](https://vctrs.r-lib.org/reference/vec_ptype.html).
If no common type can be found (e.g. all slots are empty), the result
falls back to [`logical()`](https://rdrr.io/r/base/logical.html).

## Usage

``` r
unvecvec(x, ptype = NULL)
```

## Arguments

- x:

  A `vecvec` object.

- ptype:

  A prototype specifying the desired output type, e.g.
  [`character()`](https://rdrr.io/r/base/character.html) or
  [`numeric()`](https://rdrr.io/r/base/numeric.html). If `NULL` (the
  default), the common type is inferred from the elements of `x` using
  [`vctrs::vec_ptype_common()`](https://vctrs.r-lib.org/reference/vec_ptype.html),
  falling back to [`logical()`](https://rdrr.io/r/base/logical.html)
  when no common type can be determined. Passing an explicit `ptype` is
  useful when you need a guaranteed output type regardless of what `x`
  contains, or when automatic inference would pick an undesirable type.

## Value

A vector of length `length(x)` and type `ptype` (or the inferred common
type when `ptype = NULL`). Positions corresponding to `NA` indices in
the underlying `vecvec` structure are filled with `NA`.

## See also

[`vecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec.md)
to create a `vecvec`;
[`vctrs::vec_ptype_common()`](https://vctrs.r-lib.org/reference/vec_ptype.html)
for the type inference rules;
[`vctrs::vec_cast()`](https://vctrs.r-lib.org/reference/vec_cast.html)
for the casting rules.

## Examples

``` r
vv <- vecvec(1:3, c(4.5, 5.5))

# Automatic type inference: integer + double -> double
unvecvec(vv)
#> [1] 1.0 2.0 3.0 4.5 5.5

# Force a specific output type
unvecvec(vv, ptype = character())
#> [1] "1"   "2"   "3"   "4.5" "5.5"
```
