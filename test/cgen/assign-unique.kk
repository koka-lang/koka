// `x := e` moves the value into `e`, so it is unique there;
// `x ::= e` reads it, so the variable keeps a reference.
// C only: uniqueness is a reference count, which the js backend does not have (see config.json);
// what every backend must do with a shared value is in assign-alias.kk.
extern is-unique( ^xs : list<int> ) : bool
  c inline "(kk_datatype_is_ptr(#1) && kk_datatype_ptr_is_unique(#1,kk_context()))"

fun mark( xs : list<int> ) : list<int>
  if is-unique(xs) then Cons(1, xs) else Cons(0, xs)

fun moved() : list<int>
  var xs := [7]
  xs := mark(xs)
  xs

fun kept() : list<int>
  var xs := [7]
  var n := 0
  xs ::= mark(xs) ++ (if n > 0 then [n] else [])
  xs

// A moved value is unique only if nothing else holds it.
fun moved-shared() : list<int>
  var xs := [7]
  val old = xs
  xs := mark(xs)
  xs ++ old

fun main()
  println(moved())
  println(kept())
  println(moved-shared())
