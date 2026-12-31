// Patricia tree sets and maps on keys that mix negative, small and big integers, checked against sorted lists.
// Small and big integers take different paths through the bit operations, and a tree may hold both.
import std/data/imap
import std/data/iset

// Sorted, without duplicates.
fun sort-ints(xs : list<int>) : div list<int>
  match xs
    Nil -> Nil
    Cons(x, rest) -> rest.filter(fn(y) y < x).sort-ints ++ [x] ++ rest.filter(fn(y) y > x).sort-ints

fun elems(s : iset) : div list<int>
  s.list.sort-ints

fun same(xs : list<int>, ys : list<int>) : bool
  xs.length == ys.length && zipwith(xs, ys, fn(x, y) x == y).all(fn(b) b)

fun check(name : string, ok : bool) : console ()
  println(name ++ ": " ++ (if ok then "ok" else "FAIL"))

// Keys around zero, around the small-integer limits, and far beyond 64 bits, in both signs.
fun keys(seed : int, n : int) : list<int>
  val big = 0x1_0000_0000_0000_0000_0000
  list(1, n).map fn(i)
    val j = (i * 7919 + seed) % 97
    match i % 4
      0 -> j - 48
      1 -> big + j * 0x1_0000_0001
      2 -> 0 - big - j * 3
      _ -> 0x3FFF_FFFF_FFFF_FFF0 + j

fun main()
  val xs = keys(1, 120)
  val ys = keys(5, 90)
  val sx = iset/from-list(xs)
  val sy = iset/from-list(ys)
  val rx = xs.sort-ints
  val ry = ys.sort-ints
  check("build", same(sx.elems, rx))
  check("member", xs.all(fn(x) sx.member(x)) && !sx.member(12345))
  check("union", same(sx.union(sy).elems, (rx ++ ry.filter(fn(y) !rx.any(fn(x) x == y))).sort-ints))
  check("intersection", same(sx.intersection(sy).elems, rx.filter(fn(x) ry.any(fn(y) y == x))))
  check("difference", same(sx.difference(sy).elems, rx.filter(fn(x) !ry.any(fn(y) y == x))))
  check("subset", sx.intersection(sy).is-subset-of(sx) && !sx.is-subset-of(sx.intersection(sy)))
  check("remove", same(xs.take(60).foldl(sx, fn(s, x) s.remove(x)).elems, rx.filter(fn(x) !xs.take(60).any(fn(y) y == x))))
  val m = imap/from-list(xs.map(fn(x) (x, x + 1)))
  check("map", xs.all(fn(x) m.lookup(x).default(0) == x + 1) && m.lookup(12345).is-nothing)
