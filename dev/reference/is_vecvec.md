# Test if an object is a vecvec

Test if an object is a vecvec

## Usage

``` r
is_vecvec(x)
```

## Arguments

- x:

  Object to test.

## Value

`TRUE` if `x` inherits from `class_vecvec`, `FALSE` otherwise.

## See also

[`vecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec.md)
to create a vecvec object.

## Examples

``` r
vv <- vecvec(1:3, letters)
is_vecvec(vv)
#> [1] TRUE
is_vecvec(1:3)
#> [1] FALSE
```
