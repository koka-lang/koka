// Inline array patterns (`[p1,...,pn]`, `[x1,...,xn,..]`, a variable for the view) and the view's reads: `[i]` (raises on a bad index), `at(i)`, `at-unsafe(i)` and `len`.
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

// `kids` is only in `Node`, so its view comes from a pattern
fun sum-kids(t : tree) : int
  match t
    Node(kids = ks) ->
      var s := 0
      for(0, ks.len - 1) fn(i)
        s := s + leafv(ks.at-unsafe(i))
      s
    _ -> 0

fun push-kid(t : tree, k : tree) : tree
  match t
    Node(kids = ks) -> ks.push(k)
    _ -> t

fun nkids(t : tree) : int
  match t
    Node(_, ks) -> ks.len
    _ -> 0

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
  match t
    Node(kids = ks) ->
      val r = try { leafv(ks[i]) }
      match r
        Ok(v) -> v.show
        Error(e) -> e.message
    _ -> "no kids"

fun kid-at(t : tree, i : int) : maybe<tree>
  match t
    Node(kids = ks) -> ks.at(i)
    _ -> Nothing

pub fun main()
  val n0 = Node("n", w = 5)
  println(describe(Leaf(3)))
  println(describe(n0))
  println(describe(n0.push-kid(Leaf(1))))
  println(describe(n0.push-kid(Leaf(1)).push-kid(Leaf(7))))
  println(describe(n0.push-kid(Leaf(2))))
  println(describe(Node("x", w = 9).push-kid(Leaf(4)).push-kid(Leaf(5)).push-kid(Leaf(6))))
  println(describe(n0.push-kid(Leaf(8)).push-kid(Leaf(9)).push-kid(Leaf(10))))
  println(any-node(n0).show ++ " " ++ any-node(Leaf(1)).show)
  val n = n0.push-kid(Leaf(1)).push-kid(Leaf(2)).push-kid(Leaf(4))
  println(n.nkids.show ++ " " ++ n.kid-at(1).map(leafv).default(-1).show ++ " " ++ sum-kids(n).show)
  println(sum-xs(Small().xs.push(1).xs.push(2)).show ++ " " ++ sum-xs(Big(more = 0).xs.push(5)).show)
  println(firsts([1,2,3]) ++ " | " ++ firsts([4]) ++ " | " ++ firsts([]))
  println(checked(n, 2) ++ " | " ++ checked(n, 3) ++ " | " ++ checked(n, -1) ++ " | " ++ checked(Leaf(1), 0))
  println(n.kid-at(0).map(leafv).show ++ " " ++ n.kid-at(3).map(leafv).show ++ " " ++ Leaf(1).kid-at(0).map(leafv).show)
