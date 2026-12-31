// `x := e` updates `x` in place, with an `e` that may use the effects in `ioc` but not the other
// local variables; `x ::= e` assigns any `e` (here: one that reads another local, or may throw)
fun spin( n : int ) : div int
  if n <= 0 then 0 else spin(n - 1)

fun counter( n : int ) : div int
  var i := 0
  var s := 0
  while { i < n }
    s ::= s + i
    i := i + 1
  s

// `?xs` is resolved inside the update, where `xs` is the current value
fun add-len( y : int, ?xs : list<int> ) : list<int>
  Cons(y + xs.length, xs)

fun main()
  var xs := [1, 2, 3]
  xs := xs.map(fn(x) x * 2)
  println(xs)
  var ys := [4]
  xs ::= xs ++ ys
  println(xs)
  xs ::= xs.map(fn(x) if x > 10 then throw("too big") else x)
  println(xs)
  xs := xs ++ xs.map(fn(y) y + 1)
  println(xs)
  xs := (match xs { Cons(_, rest) -> rest ++ rest; Nil -> [] })
  println(xs)
  xs := xs.map(fn(x) { val y = x * 10; y })
  println(xs)
  xs := xs.take(2) ++ (fn() { fun incr(l : list<int>) : list<int> { match l { Cons(z, zs) -> Cons(z + 1, incr(zs)); Nil -> Nil } }; incr([1, 2]) })()
  println(xs)
  xs := xs ++ (fn() { fun seven() [7]; seven() })()
  println(xs)
  xs := add-len(xs.length)
  println(xs)
  xs := Cons(spin(3) + unique() * 0, xs)
  println(xs)
  xs := (if True then { println("update"); Cons(1, xs) } else xs)
  println(xs)
  // `ref/update` passes the current value to a function and stores its result
  val r = ref(10)
  r.update(fn(v) v + 1)
  println(!r)
  println(counter(10))
