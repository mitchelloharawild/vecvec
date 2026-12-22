# vctrs compatibility methods

# proxy/restore
#
# vctrs treats a single-type vecvec as a vector of its type, and a mixed-type
# vecvec as a vector of any types (see vec_ptype2_vecvec()), and the two have
# different proxies:
#
# * single-type: its data. vctrs slices and combines this as it would the
#   plain vector, and restoring puts back the attributes of `to`, which has
#   the same type.
# * mixed-type: a data frame. Each row holds the (shared) list of stored
#   vectors of the vecvec it came from, and its (named) index into them.
#   Slicing and combining keeps the rows with their stored vectors, so
#   restoring needs only the class of `to`. (A mixed-type `to` from vctrs is
#   usually an empty prototype, so the rows can't refer to it instead.)
#
# vctrs only combines the proxies of vectors of one type (it casts them to
# their common type first), so casts between vecvecs give the vctrs type of
# `to` (see vecvec_cast()). A single-type vecvec cast to a mixed-type vecvec
# keeps its values (so models still read them), marked with the
# `vecvec_mixed` attribute to have the mixed-type proxy. Anything rebuilt from
# it (slices, combinations, arithmetic, ...) is single-type again.
#
# This holds for subclasses too: a vec_cast() method a subclass registers
# itself between its vectors must return the result of vecvec_cast().

method(vec_proxy, class_vecvec) <- function(x, ...) {
  if (vv_is_single(x)) {
    attributes(x) <- list(names = names(x))
    return(x)
  }
  i <- vv_index(x)
  # The index keeps the names, which vctrs slices and combines with it
  if (!is.null(attributes(i))) attributes(i) <- list(names = names(i))
  new_data_frame(list(x = vv_rep_list(vv_slots(x), length(i)), i = i))
}
method(vec_restore, class_vecvec) <- function(x, to, ...) {
  if (is_vecvec(x)) return(x)
  # The values of a single-type vecvec
  if (!is.data.frame(x)) {
    return(vv_with_data(to, x))
  }
  # A mixed-type prototype (as from vec_ptype()) doesn't depend on the types a
  # vecvec holds.
  if (vec_size(x) == 0L) {
    return(new_vecvec(class = S7_class(to)))
  }

  # Group rows by the stored vectors they index into (the same object, so
  # cheap to compare), keeping groups in order of first appearance.
  grp <- .Call("vecvec_group_identity", x$x, PACKAGE = "vecvec")
  first <- attr(grp, "first", exact = TRUE)
  # Rows initialised by vctrs (e.g. with vec_init()) hold NULL
  val <- lapply(x$x[first], function(s) if (is.null(s)) list() else s)

  idx <- x$i
  if (length(val) > 1L) {
    # Offset each group's indices past the stored vectors of earlier groups
    len <- vapply(val, function(s) sum(list_sizes(s)), integer(1L))
    attributes(grp) <- NULL
    idx <- idx + c(0L, cumsum(len))[grp]
  }

  # Rows that are all missing (e.g. from vec_init()) keep the types of `to`
  slots <- unlist(val, recursive = FALSE)
  if (length(slots) == 0L) slots <- vv_slots(to)

  vv_rebuild(to, slots, idx)
}

# Comparison proxies
#
# vctrs compares the equality proxies of two mixed-type vecvecs (as in
# vec_match(), vec_in() or joins) column by column, so every mixed-type vecvec
# has the same proxy layout, whatever types it holds. Each element is
# described by:
#
# * type: the id of its type (see vv_type_id()).
# * num: its value, if the equality proxy of its type is logical, integer or
#   double.
# * chr: its value, if the equality proxy of its type is character.
# * obj: its value otherwise (e.g. complex values, or rows of a data frame
#   proxy, such as of a record).
#
# Columns an element doesn't use hold a fixed, non-missing filler, so equal
# elements are equal even with `na_equal = FALSE`. Missing elements (missing
# values, and missing indices) are missing in every column, as vctrs requires
# to detect them, so missing values of different types are equal.
method(vec_proxy_equal, class_vecvec) <- function(x, ...) {
  # A single-type vecvec is compared with vecvecs of its type (vctrs casts to
  # the common type first), so it compares as its type.
  if (vv_is_single(x)) return(vec_proxy_equal(vv_typed_slot(x), ...))

  n <- vec_size(x)
  type <- rep_len(NA_integer_, n)
  num <- rep_len(0, n)
  chr <- rep_len("", n)
  obj <- vv_rep_list(FALSE, n)

  slots <- vv_slots(x)
  at <- vecvec_locate(slots, vv_index(x))
  rows <- split(seq_len(n), factor(at$slot, seq_along(slots)))
  # Missing indices
  miss <- which(is.na(at$slot))
  if (length(miss)) {
    num[miss] <- NA_real_
    chr[miss] <- NA_character_
    obj[miss] <- list(NULL)
  }

  for (s in seq_along(slots)) {
    r <- rows[[s]]
    if (length(r) == 0L) next
    p <- vec_slice(vec_proxy_equal(slots[[s]], ...), at$within[r])

    if (is.data.frame(p) || !typeof(p) %in% c("logical", "integer", "double", "character")) {
      obj[r] <- vec_chop(p)
    } else {
      v <- unclass(p)
      attributes(v) <- NULL
      if (is.character(v)) chr[r] <- v else num[r] <- as.double(v)
    }
    type[r] <- vv_type_id(vv_slot_key(slots[[s]]))

    miss <- which(vec_detect_missing(p))
    if (length(miss)) {
      miss <- r[miss]
      type[miss] <- NA_integer_
      num[miss] <- NA_real_
      chr[miss] <- NA_character_
      obj[miss] <- list(NULL)
    }
  }

  new_data_frame(list(type = type, num = num, chr = chr, obj = obj), n = n)
}

# A list of length `n` whose elements are all `x`.
vv_rep_list <- function(x, n) .Call("vecvec_rep_list", x, n, PACKAGE = "vecvec")

# Types are numbered in the order they're first seen in the session. Types are
# the same when their prototypes are identical (as when grouping slots, see
# vv_normalise()), which hashes can't tell reliably (the functions of an S7
# class serialize differently once byte-compiled).
vv_types <- new.env(parent = emptyenv())
vv_types$ptypes <- list()
vv_types$labels <- character()

vv_type_id <- function(ptype) {
  label <- paste(c(typeof(ptype), class(ptype)), collapse = "/")
  for (i in which(vv_types$labels == label)) {
    if (vv_same_type(vv_types$ptypes[[i]], ptype)) return(i)
  }
  id <- length(vv_types$ptypes) + 1L
  vv_types$ptypes[[id]] <- ptype
  vv_types$labels[[id]] <- label
  id
}

method(vec_proxy_compare, class_vecvec) <- function(x, ...) {
  # A single-type vecvec compares as its type, so its proxy can be compared
  # with that of another vecvec of the type.
  if (vv_is_single(x)) return(vec_proxy_compare(vv_typed_slot(x), ...))
  vv_proxy_compare_mixed(x, ...)
}

# prototypes
# (as slicing the proxy to size zero, but faster)
method(vec_ptype, class_vecvec) <- function(x, ...) {
  if (!vv_is_single(x)) return(new_vecvec(class = S7_class(x)))
  if (!is.null(attributes(vv_data(x)))) return(vec_slice(x, 0L))
  vv_with_data(x, vector(typeof(x), 0L))
}
vec_ptype2_vecvec <- function(x, y, ...) {
  out <- if (is_vecvec(x)) x else y
  # The type of a single-type vecvec or other vector, NULL if mixed-type
  key <- function(v) {
    if (!is_vecvec(v)) return(vv_slot_key(vec_ptype(v)))
    if (vv_is_single(v)) vv_typed_ptype(v)
  }
  kx <- key(x)
  if (!is.null(kx) && vv_same_type(kx, key(y))) return(vv_ptype(out))
  vv_rebuild(out, list(), integer())
}

# The common type of vecvecs is single-type only when all of them have that
# type: a mixed-type prototype holds no types, so it would otherwise be lost
# when combined. `out` is the common type found by a vec_ptype2() method
# (from vecvec or a subclass) for `x` and `y`, which needn't be vecvecs.
vv_ptype2_form <- function(out, x, y) {
  if (!is_vecvec(out) || !vv_is_single(out)) return(out)
  p <- vv_typed_ptype(out)
  for (v in list(x, y)) {
    if (is_vecvec(v) && !(vv_is_single(v) && vv_same_type(vv_typed_ptype(v), p))) {
      return(vv_rebuild(out, list(), integer()))
    }
  }
  out
}

# A zero-length vecvec like `x`, without copying its values.
vv_ptype <- function(x) {
  slots <- vv_slots(x)
  if (vv_is_single(x)) slots <- list(vec_slice(slots[[1L]], 0L))
  vv_rebuild(x, slots, integer())
}
#' @export
`vec_ptype2.vecvec::vecvec.vecvec::vecvec` <- vec_ptype2_vecvec

# casting

#' Cast methods for vecvec types
#'
#' These functions are the underlying handlers for [vctrs::vec_cast()] when
#' casting to or from a `vecvec` type. They are not called directly; instead,
#' they are registered dynamically in [.onLoad()] as S3 methods covering every
#' `vec_cast.*` generic exported by **vctrs**.
#'
#' @param x The object to cast.
#' @param to The target ptype.
#' @param ... Passed on to inner [vctrs::vec_cast()] calls.
#'
#' @return
#' * `vec_cast_to_vecvec()` returns a `vecvec` object. Each element of `x` is
#'   cast to the ptype of the corresponding group in `to@x`.
#' * `vec_cast_from_vecvec()` returns an object of the type described by `to`,
#'   produced by [unvecvec()].
#'
#' @seealso [unvecvec()], [vctrs::vec_cast()]
#' @noRd
vec_cast_to_vecvec <- function(x, to, ...) {
  vecvec_cast(vec_cast_to_vecvec_impl(x, to, ...), to, ...)
}
vec_cast_to_vecvec_impl <- function(x, to, ...) {
  # If input and ptype have incompatible structure, produce flat vecvec type
  if (length(x) != length(to)) return(S7_class(to)(list(x)))

  # Nothing to cast into
  if (length(to@x) == 0L) return(to)

  idx <- vv_index(to)
  pos <- vecvec_locate(to@x, idx)$slot

  if (!anyDuplicated(idx)) {
    # Match index positions and vec_cast the individual vectors
    loc <- vec_split(x, pos)
    to@x <- .mapply(
      function(i, val) vec_cast(val, to@x[[i]], ...),
      list(loc$key, loc$val), NULL
    )

    return(to)
  }

  # `to`'s stored positions are duplicated, so several logical elements can
  # share a single stored value. `x` may supply different values for those
  # common elements, so we can't simply overwrite in place.
  loc <- vec_split(seq_along(x), pos)
  new_x <- vector("list", nrow(loc))
  new_idx <- integer(length(x))
  offset <- 0L
  for (g in seq_len(nrow(loc))) {
    positions <- loc$val[[g]]
    new_x[[g]] <- vec_cast(vec_slice(x, positions), to@x[[loc$key[[g]]]], ...)
    new_idx[positions] <- offset + seq_along(positions)
    offset <- offset + length(positions)
  }

  S7_class(to)(x = new_x, i = new_idx)
}
# Cast between two vecvecs of the same class
vec_cast_same_vecvec <- function(x, to, ...) vecvec_cast(x, to, ...)
vec_cast_from_vecvec <- function(x, to, ...) {
  unvecvec(x, ptype = to)
}

#' Cast a vecvec to the form of another
#'
#' vctrs treats a single-type vecvec (whose elements all have one type) as a
#' vector of that type, and a mixed-type vecvec as a vector of any types.
#' `vecvec_cast()` casts `x` to the vctrs type of `to`, a vecvec of the same
#' class: the values of `x` are cast to the type of a single-type `to` (with
#' [vctrs::vec_cast()], so this errors for values that can't be cast), and are
#' kept as they are for a mixed-type `to`.
#'
#' This applies to [vecvec()] and to every subclass. A `vec_cast()` method
#' that a subclass registers itself between two of its vectors must return the
#' result of `vecvec_cast()`, as vctrs needs the result to have the form of
#' `to` when combining vectors. (Methods registered by [vecvec_register()] do
#' this already.)
#'
#' @param x,to Vecvecs of the same class.
#' @param ... Passed on to [vctrs::vec_cast()].
#'
#' @return A vecvec of the class of `x`, of the vctrs type of `to`.
#'
#' @examples
#' # To a single type
#' vecvec_cast(vecvec(1:3), vecvec(0.5))
#'
#' # Any types
#' vecvec_cast(vecvec(1:3), vecvec(1, "a"))
#' @export
vecvec_cast <- function(x, to, ...) {
  if (!vv_is_single(to)) return(vv_as_mixed(x))

  ptype <- vec_slice(vv_typed_slot(to), 0L)
  if (vv_is_typed(x) && vv_same_type(vv_typed_ptype(x), vv_typed_ptype(to))) {
    return(vv_with_data(x, vv_data(x)))
  }
  slots <- lapply(vv_slots(x), function(s) vec_cast(s, ptype, ...))
  # Missing values only
  if (length(slots) == 0L) slots <- list(ptype)
  vv_rebuild(x, slots, vv_index(x))
}

# A vecvec of the mixed vctrs type. A single-type vecvec keeps its values,
# marked to have the mixed-type proxy (see vec_proxy()).
vv_as_mixed <- function(x) {
  if (vv_is_single(x)) attr(x, vv_mixed_attr) <- TRUE
  x
}
#' @method vec_cast vecvec::vecvec
#' @export
`vec_cast.vecvec::vecvec` <- function(x, to, ...) {
  UseMethod("vec_cast.vecvec::vecvec", to)
}
# labels
method(vec_ptype_full, class_vecvec) <- function(x, ...) {
  if (length(x@x) != 1L) "vecvec" else paste0(vec_ptype_full(x@x[[1L]]), "*")
}
method(vec_ptype_abbr, class_vecvec) <- function(x, ...) {
  if (length(x@x) != 1L) "vecvec" else paste0(vec_ptype_abbr(x@x[[1L]]), "*")
}
