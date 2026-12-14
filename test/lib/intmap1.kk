// Patricia tree maps and sets, std/data/imap and std/data/iset.
import std/data/imap
import std/data/iset

fun sort-ints(xs : list<int>) : div list<int>
  match xs
    Nil -> Nil
    Cons(x, rest) -> rest.filter(fn(y) y < x).sort-ints ++ [x] ++ rest.filter(fn(y) y >= x).sort-ints

fun keys(m : imap<string>) : div string
  m.list.map(fst).sort-ints.map(show).join(",")

fun elems(s : iset) : div string
  s.list.sort-ints.map(show).join(",")

fun test-map()
  val m = imap/empty.insert(3, "three").insert(1, "one").insert(2, "two")
  println(m.lookup(2).default("?"))
  println(m.member(4))
  println(m.insert(2, "TWO").lookup(2).default("?"))
  println(m.insert-new(2, "TWO").lookup(2).default("?"))
  println(m.insert-with(2, "!", fn(new, old) old ++ new).lookup(2).default("?"))
  println(m.remove(2).keys)
  println(m.update(1, fn(_) Nothing).keys)
  println(m.update(5, fn(_) Just("five")).keys)
  println(imap/empty.insert(7, "seven").remove(7).is-empty)
  val u = imap/from-list([(10, "a"), (20, "b")]).union(imap/from-list([(20, "B"), (30, "c")]))
  println(u.keys ++ " " ++ u.lookup(20).default("?"))
  println(imap/from-list([(20, "b")]).union-with(imap/from-list([(20, "B")]), fn(v1, v2) v1 ++ v2).lookup(20).default("?"))
  println(u.difference(imap/from-list([(20, ()), (40, ())])).keys)
  println(u.map(fn(v) v ++ v).lookup(30).default("?"))
  println(m == imap/from-list([(2, "two"), (3, "three"), (1, "one")]))
  println(m == m.insert(2, "TWO"))
  val without-one = m.remove(1)
  println(m != without-one)
  println(imap/empty.insert(1, "one").remove(1) == imap/empty)

fun test-set()
  val s = iset/from-list([5, 1, 3])
  println(s.member(3))
  println(s.remove(3).elems)
  println(s.union(iset/from-list([7, 3])).elems)
  println(s.intersection(iset/from-list([3, 5, 9])).elems)
  println(s.difference(iset/from-list([1])).elems)
  println(iset/from-list([1]).is-subset-of(s))
  println(s.disjoint(iset/from-list([2, 4])))
  println(s == iset/from-list([3, 1, 5]))

fun main()
  test-map()
  test-set()
