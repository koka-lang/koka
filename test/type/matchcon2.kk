// A constructor name shared with another type (`Nil` of `list` and of `pmap`) resolves in a match on an unannotated scrutinee.
// The scrutinee type is the one datatype that every branch's head constructor can belong to.

abstract type pmap<v>
  Nil
  Tree(root : list<v>)

fun size(t)
  match t
    Nil      -> 0
    Tree(xs) -> xs.length

fun lsize(xs)
  match xs
    Nil           -> 0
    Cons(_, rest) -> 1 + lsize(rest)

fun main()
  println(size(Tree([1, 2])) + lsize([1]))
