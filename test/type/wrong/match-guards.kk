// The type of every guarded branch must match, also when a branch has more than one guard.
fun get(xs : list<int>) : int
  match xs
    Cons(x, _)
      | x == 1 -> 1
      | x == 2 -> 2
    _ -> "oops"
