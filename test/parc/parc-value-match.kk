// A matched value type is dropped field by field: each used field is moved out,
// and only the unused fields are dropped (here `right`), with no drop of the value itself.
value type parts<a>
  Parts(left : list<a>, n : int, mid : maybe<a>, right : list<a>, m : int)

fun use-parts(p : parts<a>) : int
  match p
    Parts(l, n, mid, _, m) -> l.length + n + m + (if mid.is-just then 1 else 0)

// The tuple is unboxed from the list: its fields are moved out, with no drop of the tuple.
fun sum-fst(xs : list<(int,int)>) : int
  xs.foldl(0, fn(s, p) match p { (a, _) -> s + a })
