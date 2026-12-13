// When more than one datatype fits every branch, a shared constructor name stays ambiguous.

abstract type pmap<v>
  Nil
  Tree(root : list<v>)

fun amb(t)
  match t
    Nil -> 0
    _   -> 1
