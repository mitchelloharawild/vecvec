# Create a vecvec without validation

A low-level constructor for code that creates many `vecvec`s from
vectors that are already known to be valid, such as packages extending
[class_vecvec](https://pkg.mitchelloharawild.com/vecvec/dev/reference/class_vecvec.md).
It gives the same result as `class(x, i)`, but skips S7's construction
checks and the validation of `x`, which dominate the time taken to
create a short `vecvec`.

## Usage

``` r
new_vecvec(x = list(), i = seq_len(sum(list_sizes(x))), class = class_vecvec)
```

## Arguments

- x:

  A list of vectors. It is not checked, so each element must be a vector
  (see
  [`vctrs::obj_is_vector()`](https://vctrs.r-lib.org/reference/vector-checks.html)).

- i:

  An integer vector giving the location of each element in `x` as if
  they were combined in order. Defaults to all of their elements, in
  order.

- class:

  The S7 class to create:
  [class_vecvec](https://pkg.mitchelloharawild.com/vecvec/dev/reference/class_vecvec.md)
  or a class extending it. Calling
  [`class()`](https://rdrr.io/r/base/class.html) with no arguments must
  create an (empty) object, and any further properties of the class take
  the values they have in it.

## Value

An object of S7 class `class`.

## See also

[`vecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec.md)
and
[class_vecvec](https://pkg.mitchelloharawild.com/vecvec/dev/reference/class_vecvec.md)
for the validating constructors.

## Examples

``` r
new_vecvec(list(1:3, letters[1:2]))
#> <vecvec[5]>
#> [1] 1 2 3 a b
```
