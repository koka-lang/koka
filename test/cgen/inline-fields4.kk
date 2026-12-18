// Inline array patterns (`[p1,...,pn]`, `[p1,...,pn,..]`) and the view syntax `t.g[i]` (raises on a bad index), `t.g.at(i)`, `t.g.at-unsafe(i)` and `t.g.len`.
type tree
  Leaf(v : int)
  Node(tag : string, kids : tree[3], w : int)

// `xs` is at the same position in both constructors, so its view needs no match.
type bag
  Small(xs : int[4])
  Big(xs : int[4], more : int)

fun leafv(t : tree) : int
  match t
    Leaf(v) -> v
    _ -> -1

fun describe(t : tree) : string
  match t
    Leaf(v)                              -> "leaf " ++ v.show
    Node(_, [], w)                       -> "empty " ++ w.show
    Node(_, [Leaf(1), b], w)             -> "leaf1 then " ++ leafv(b).show ++ " w" ++ w.show
    Node(tag, [a, ..], w) | tag == "x"   -> "x-first " ++ leafv(a).show ++ " w" ++ w.show
    Node(kids = [a, b, ..])              -> "two+ " ++ leafv(a).show ++ "," ++ leafv(b).show
    Node(kids = [a])                     -> "one " ++ leafv(a).show
    _                                    -> "other"

fun any-node(t : tree) : bool
  match t
    Node(kids = [..]) -> True
    _ -> False

fun sum-kids(t : tree) : int
  var s := 0
  for(0, t.kids.len - 1) fn(i)
    s := s + leafv(t.kids.at-unsafe(i))
  s

fun sum-xs(b : bag) : int
  var s := 0
  for(0, b.xs.len - 1) fn(i)
    s := s + b.xs.at-unsafe(i)
  s

fun firsts(xs : list<int>) : string
  match xs
    [a, b, ..] -> "two+ " ++ a.show ++ b.show
    [a]        -> "one " ++ a.show
    _          -> "none"

fun checked(t : tree, i : int) : string
  val r = try { leafv(t.kids[i]) }
  match r
    Ok(v) -> v.show
    Error(e) -> e.message

pub fun main()
  val n0 = Node("n", w = 5)
  println(describe(Leaf(3)))
  println(describe(n0))
  println(describe(n0.kids-push(Leaf(1))))
  println(describe(n0.kids-push(Leaf(1)).kids-push(Leaf(7))))
  println(describe(n0.kids-push(Leaf(2))))
  println(describe(Node("x", w = 9).kids-push(Leaf(4)).kids-push(Leaf(5)).kids-push(Leaf(6))))
  println(describe(n0.kids-push(Leaf(8)).kids-push(Leaf(9)).kids-push(Leaf(10))))
  println(any-node(n0).show ++ " " ++ any-node(Leaf(1)).show)
  val n = n0.kids-push(Leaf(1)).kids-push(Leaf(2)).kids-push(Leaf(4))
  println(n.kids.len.show ++ " " ++ leafv(n.kids[1]).show ++ " " ++ sum-kids(n).show)
  println(sum-xs(Small().xs-push(1).xs-push(2)).show ++ " " ++ sum-xs(Big(more = 0).xs-push(5)).show)
  println(firsts([1,2,3]) ++ " | " ++ firsts([4]) ++ " | " ++ firsts([]))
  println(checked(n, 2) ++ " | " ++ checked(n, 3) ++ " | " ++ checked(n, -1) ++ " | " ++ checked(Leaf(1), 0))
  println(n.kids.at(0).map(leafv).show ++ " " ++ n.kids.at(3).map(leafv).show ++ " " ++ Leaf(1).kids.at(0).map(leafv).show)
