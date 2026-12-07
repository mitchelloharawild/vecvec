# Register methods for a vecvec subclass

Call `vecvec_register()` inside your package's `.onLoad()` function to
register the S3 methods that allow a custom
[vecvec](https://pkg.mitchelloharawild.com/vecvec/dev/reference/class_vecvec.md)
subclass to participate in the [vctrs](https://vctrs.r-lib.org/) vector
system.

## Usage

``` r
vecvec_register(
  x,
  f_ptype2 = vec_ptype2_vecvec,
  f_cast_to = vec_cast_to_vecvec,
  f_cast_from = vec_cast_from_vecvec
)
```

## Arguments

- x:

  An S7 class object that extends
  [class_vecvec](https://pkg.mitchelloharawild.com/vecvec/dev/reference/class_vecvec.md).
  Typically the class object created by
  [`S7::new_class()`](https://rconsortium.github.io/S7/reference/new_class.html)
  in your package, e.g. `class_myvec`.

- f_ptype2:

  The function to register as the `vec_ptype2` method for this class.
  Defaults to `vec_ptype2_vecvec`, guarantees that the common type of
  two vectors is a vecvec vector.

- f_cast_to:

  The function to register as the `vec_cast.<class>.*` methods for this
  class. Defaults to `vec_cast_to_vecvec`, which attempts to cast other
  types to vecvec by calling
  [`vecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec.md).

- f_cast_from:

  The function to register as the `vec_cast.*.<class>` methods for this
  class. Defaults to `vec_cast_from_vecvec`, which attempts to cast
  vecvec to other types by calling
  [`unvecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/unvecvec.md).

## Value

`NULL`, invisibly. Called for its side effects.

## Details

Specifically, `vecvec_register()` registers:

- `vec_cast.<class>.*` methods, so that other types can be cast *to*
  your vecvec subclass.

- `vec_cast.*.<class>` methods, so that your vecvec subclass can be cast
  *from* other types.

As for
[`vecvec()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec.md),
vctrs treats a single-type vector of your subclass as a vector of its
type, and a mixed-type vector as a vector of any types. The common type
of two vectors is single-type only when both have that type, and casts
to a single-type vector cast the values to its type. So:

- An empty prototype meaning "any vector of the subclass" (e.g. from
  `f_ptype2`) must hold no types, as from `class_myvec()`. An empty
  vector holding a type is a vector of that type.

- Any `vec_cast()` method you register yourself between two vectors of
  your subclass must return the result of
  [`vecvec_cast()`](https://pkg.mitchelloharawild.com/vecvec/dev/reference/vecvec_cast.md).
  (The methods registered here do this already.)

## Examples

``` r
if (FALSE) { # \dontrun{
# In your package, define a vecvec subclass:
class_myvec <- S7::new_class(
  "myvec",
  parent = vecvec::class_vecvec
)

# Then register it in .onLoad():
.onLoad <- function(libname, pkgname) {
  S7::methods_register()
  vecvec::vecvec_register(class_myvec)
}
} # }
```
