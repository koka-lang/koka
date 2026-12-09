// A lambda that captures a matched value must not have its drop specialized to the value's pattern children:
// it does not capture them, so dropping the closure uncalled would drop `x`'s first child once too often.
type ex
  Pair(a: ex, b: ex)
  Leaf(n: int)

fun show-e(x: ex): div string
  match x
    Pair(a, b) -> "(" ++ show-e(a) ++ "," ++ show-e(b) ++ ")"
    Leaf(n) -> n.show

noinline fun call(f: int -> ex, k: int): ex
  if k < 0 then Leaf(k) else f(k)

fun pick(e: ex, k: int): ex
  match e
    Pair(Pair(c, _), _) -> call(fn(i) match c { Leaf(m) | m == i -> e; _ -> Leaf(i) }, k)
    _ -> e

fun main()
  val x = Pair(Pair(Leaf(1), Leaf(2)), Leaf(3))
  println(show-e(pick(x, -1)))
  println(show-e(x))
