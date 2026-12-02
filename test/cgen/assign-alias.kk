// An update never changes a value that is still shared: `old` keeps the value `x` had before
// `x := e` or `x ::= e`, on every backend, whether or not the backend can update in place.
struct pt
  x : int
  y : int

fun show-pt( p : pt ) : string
  "(" ++ p.x.show ++ "," ++ p.y.show ++ ")"

fun bump( p : pt ) : pt
  p(x = p.x + 10)

fun rec-moved() : string
  var p := Pt(1, 2)
  val old = p
  p := bump(p)
  show-pt(old) ++ " " ++ show-pt(p)

fun rec-kept() : string
  var p := Pt(1, 2)
  val old = p
  p ::= bump(p)
  show-pt(old) ++ " " ++ show-pt(p)

fun list-moved() : string
  var xs := [1, 2, 3]
  val old = xs
  xs := xs.map(fn(i) i * 100)
  old.show ++ " " ++ xs.show

fun list-kept() : string
  var xs := [1, 2, 3]
  val old = xs
  xs ::= Cons(0, xs)
  old.show ++ " " ++ xs.show

fun main()
  println(rec-moved())
  println(rec-kept())
  println(list-moved())
  println(list-kept())
