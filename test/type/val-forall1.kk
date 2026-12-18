// a value that is already polymorphic can be passed on from an effectful call:
// its type variables were generalized (over a total body) in `mk`
fun mk() : e (forall<a> a -> e a)
  fn(x) x

fun both(f : forall<a> a -> e a) : e int
  f(1) + f("ab").count

fun as-argument() : e int
  both(mk())

fun as-result() : e (forall<a> a -> e a)
  mk()
