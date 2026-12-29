// A mutually recursive group that passes its function parameter through every call is fused with that parameter as a direct parameter of the driver, so the driver is specialized on it like a self-recursive function: each `@lift-xxx` driver below takes only the `@mutrec` value.
type tree<k>
  Leaf(v : k)
  Node(ks : list<tree<k>>)

fun fold-node(ks : list<tree<k>>, acc : a, f : (a, k) -> a) : div a
  match ks
    Nil -> acc
    Cons(t, kk) -> fold-node(kk, bfold(t, acc, f), f)

fun bfold(t : tree<k>, acc : a, f : (a, k) -> a) : div a
  match t
    Leaf(v) -> f(acc, v)
    Node(ks) -> fold-node(ks, acc, f)

fun build(d : int) : div tree<int>
  if d == 0 then Leaf(d + 1) else Node(list(1, 3).map(fn(_) build(d - 1)))

pub fun main()
  val t = build(4)
  println(t.bfold(0, fn(a, x) a + x * 2))
  println(t.bfold("", fn(s, x) s ++ x.show).count)
