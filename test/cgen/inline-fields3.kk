// An inline array is one field in a pattern, by position or by name, so the fields after it bind to themselves,
// and the generated accessors and testers see the fields as written (a field only `Poly` has gets no accessor).
type shape
  Dot(label : string)
  Poly(label : string, xs : int[4], closed : bool, weight : int)

fun describe(s : shape) : string
  match s
    Dot(l)                            -> "dot " ++ l
    Poly(l, _, True, w)               -> "closed " ++ l ++ " " ++ w.show ++ " " ++ s.xs-len.show
    Poly(xs = _, label = l, weight = w) -> "open " ++ l ++ " " ++ w.show

pub fun main()
  val p = Poly("p", closed = True, weight = 9).xs-push(1).xs-push(2)
  val q = Poly("q", closed = False, weight = 3)
  println(describe(Dot("d")))
  println(describe(p))
  println(describe(q))
  println(p.label ++ " " ++ p.is-poly.show ++ " " ++ Dot("e").is-poly.show ++ " " ++ q.xs-push(5).xs-at(0).show)
