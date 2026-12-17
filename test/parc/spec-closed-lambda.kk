// The comparison of a pair is a closed lambda built from the element comparisons.
// Specialization substitutes it into `count-between` instead of binding it,
// so both calls compare the pair fields directly, without a closure.
fun count-between(xs : list<a>, lo : a, hi : a, ?cmp : (a,a) -> order) : int
  match xs
    Cons(x, xx) -> (if cmp(lo, x) != Gt && cmp(x, hi) != Gt then 1 else 0) + count-between(xx, lo, hi)
    Nil -> 0

fun pairs-between(xs : list<(int,int)>) : int
  count-between(xs, (1, 2), (5, 0))
