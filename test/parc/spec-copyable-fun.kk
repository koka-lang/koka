// The comparison of an int is the total `int/cmp`, which `?cmp : (a,a) -> <div|e> order` takes cast by `@open`.
// Specialization substitutes the cast function into `within` instead of binding it, as it is free to copy,
// so both calls to `count-from` specialize in turn and compare ints directly instead of calling a closure.
fun count-from(xs : list<a>, lo : a, ?cmp : (a,a) -> <div|e> order) : <div|e> int
  match xs
    Cons(x, xx) -> (if cmp(lo, x) != Gt then 1 else 0) + count-from(xx, lo)
    Nil -> 0

fun within(xs : list<a>, lo : a, hi : a, ?cmp : (a,a) -> <div|e> order) : <div|e> int
  match xs
    Cons(x, _) -> if cmp(x, hi) == Gt then 0 elif cmp(lo, x) == Gt then count-from(xs, x) else count-from(xs, lo)
    Nil -> 0

fun ints-within(xs : list<int>) : div int
  within(xs, 1, 5)
