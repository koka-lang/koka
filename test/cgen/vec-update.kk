// Updates of vectors compute the same values on every backend, whether or not the backend updates in place:
// a vector that is still shared never changes, and each resumption of a handler sees its own vector.
effect choice
  ctl choice() : int

fun ints( v : vector<int> ) : string
  v.list.show

fun lists( v : vector<list<int>> ) : string
  v.list.map(fn(xs) xs.show).join(",")

fun error-of( action : () -> <exn|e> a ) : e string
  match try(action)
    Ok(_)    -> "no error"
    Error(e) -> e.message

fun both( action : () -> <choice|e> a ) : e list<a>
  with handler
    return(x) [x]
    ctl choice() resume(0) ++ resume(1)
  action()

fun main()
  println("map, set and update leave a shared vector unchanged")
  val v = vector-init-total(3, fn(i) i)
  val shared-v = v
  println(v.map(fn(x) x * 10).ints ++ " " ++ shared-v.ints)
  println(v.set(0, 9).ints ++ " " ++ shared-v.ints)
  println(v.update(1, fn(x) x + 100).ints ++ " " ++ shared-v.ints)

  println("set and update raise on an index out of bounds")
  println(error-of { vector(2, 0).set(2, 1).ints })
  println(error-of { vector(2, 0).update(-1, fn(x) x).ints })

  println("map and update resumed twice")
  var a := vector(3, 0)
  a[1] := 1
  val xs = both { a.map(fn(x) abs(x - choice())) }
  println(xs.map(ints).join(","))
  val ys = both { vector-init-total(2, fn(i) i * 10).update(0, fn(x) x + choice()) }
  println(ys.map(ints).join(","))

  println("v[i] := e updates the entry, and leaves a copy of the vector unchanged")
  var b := vector-init-total(3, fn(i) [i])
  val b0 = b
  b[1] := b[1].map(fn(x) x + 10)
  b[2] := [7]
  println(b.lists ++ " " ++ b0.lists)

  println("v[i] := e with an index in a local variable, or an index expression")
  var j := 2
  b[j] := Cons(5, b[j])
  b[j - 2] := [8]
  println(b.lists)

  println("v[i] ::= e may read the vector and raise")
  b[0] ::= b[1] ++ b[2]
  println(error-of { b[1] ::= throw("not assigned") })
  println(b.lists)

  println("v[i] := e raises on an index out of bounds before it moves the vector")
  println(error-of { b[3] := [0] })
  println(error-of { b[-1] := [0] })
  println(b.lists)
