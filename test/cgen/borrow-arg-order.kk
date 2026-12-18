// In a call to a function with a borrowed parameter, arguments that are not variables are evaluated before the call.
// A variable passed in the call itself must stay alive while such an argument consumes it, so that argument must get its own reference:
// if it updated the value in place, the call would see the update.

type tree
  Leaf
  Node(l : tree, x : int, r : tree)

fun same(^a : tree, ^b : tree) : bool
  match a
    Leaf -> b.is-leaf
    Node(l1, x1, r1) -> match b
      Node(l2, x2, r2) -> x1 == x2 && same(l1, l2) && same(r1, r2)
      _ -> False

// small enough to be inlined at the call, as `!=` is for many types
fun differ(^a : tree, ^b : tree) : bool
  !same(a, b)

// not inlined, so the call with an owned first parameter reaches Parc
noinline fun same-owned(a : tree, ^b : tree) : bool
  same(a, b)

// not inlined, so the call with an owned second parameter reaches Parc
noinline fun same-owned2(^a : tree, b : tree) : bool
  same(a, b)

fun bump(t : tree) : tree
  match t
    Leaf -> Leaf
    Node(l, x, r) -> Node(l, x + 1, r)

// recursive, so it is not inlined into the caller
fun bump-all(t : tree) : tree
  match t
    Leaf -> Leaf
    Node(l, x, r) -> Node(l.bump-all, x + 1, r.bump-all)

// not total, so an argument calling it is evaluated before the call even for an owned parameter
fun bump-noisy(t : tree) : console tree
  print("")
  t.bump-all

fun main()
  val t1 = Node(Leaf, 1, Leaf)
  println(same(t1, t1.bump))
  val t2 = Node(Node(Leaf, 1, Leaf), 2, Leaf)
  println(same(t2, t2.bump-all))
  val t3 = Node(Leaf, 3, Leaf)
  println(same(t3.bump-all, t3))
  val t4 = Node(Leaf, 4, Leaf)
  println(differ(t4, t4.bump-all))
  val t5 = Node(Leaf, 5, Leaf)
  println(same-owned(t5, t5.bump-all))
  val t6 = Node(Leaf, 6, Leaf)
  println(same-owned2(t6, t6.bump-noisy))
