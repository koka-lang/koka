// An inline array is one field in a pattern, by position or by name, so the fields after it bind to themselves,
// and the generated accessors and testers see the fields as written (a field only `Poly` has gets no accessor).
type shape
  Dot(label : string)
  Poly(label : string, xs : int[4], closed : bool, weight : int)

fun describe(s : shape) : string
  match s
    Dot(l)                              -> "dot " ++ l
    Poly(l, xs, True, w)                -> "closed " ++ l ++ " " ++ w.show ++ " " ++ xs.len.show
    Poly(xs = _, label = l, weight = w) -> "open " ++ l ++ " " ++ w.show

fun push-x(s : shape, x : int) : shape
  match s
    Poly(xs = xs) -> xs.push(x)
    _ -> s

fun first-x(s : shape) : int
  match s
    Poly(_, [x, ..]) -> x
    _ -> -1

pub fun main()
  val p = Poly("p", closed = True, weight = 9).push-x(1).push-x(2)
  val q = Poly("q", closed = False, weight = 3)
  println(describe(Dot("d")))
  println(describe(p))
  println(describe(q))
  println(p.label ++ " " ++ p.is-poly.show ++ " " ++ Dot("e").is-poly.show ++ " " ++ q.push-x(5).first-x.show)
