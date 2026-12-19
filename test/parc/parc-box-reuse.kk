// A value-type key unboxed from a matched box and passed back into polymorphic code reuses that box:
// `pick(p, d)` passes the `@box` of `p` from the `Cons` instead of allocating a new box for `p`.
noinline fun pick(x : a, y : a) : a
  x

fun first-or(xs : list<(int,int)>, d : (int,int)) : (int,int)
  match xs
    Cons(p, _) -> pick(p, d)
    Nil        -> d

// A key that is matched further keeps its own box: its fields are owned separately.
fun first-sum(xs : list<(int,int)>, d : (int,int)) : (int,int)
  match xs
    Cons(p as (a, b), _) -> pick(p, (a + b, a))
    Nil                  -> d
