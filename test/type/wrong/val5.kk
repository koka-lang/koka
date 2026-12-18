// a `forall` result type does not generalize a body with an effect variable
fun lists(f : forall<a> a -> e a) : e (forall<a> list<a> -> e list<a>)
  f(fn(xs) xs)

pub fun main()
  println(lists(fn(x) x)([1,2]).length)
