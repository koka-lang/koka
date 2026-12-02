// C only: uniqueness is a reference count, which the js backend does not have (see config.json).
// The values every backend must compute are in vec-update.kk.
// `mark` reports whether the list it receives is unique, which shows whether an update could reuse it in place.
extern is-unique( ^xs : list<int> ) : bool
  c inline "(kk_datatype_is_ptr(#1) && kk_datatype_ptr_is_unique(#1,kk_context()))"

fun mark( xs : list<int> ) : console list<int>
  println(if is-unique(xs) then "unique" else "shared")
  xs.map(_ + 1)

fun lists( n : int ) : vector<list<int>>
  vector-init-total(n, fn(i) [i])

fun show-lists( v : vector<list<int>> ) : string
  v.list.map(fn(xs) xs.show).join(",")

fun main()
  println("map of a unique vector moves each entry into the function")
  lists(2).map(mark).show-lists.println

  println("map of a shared vector copies it, so its entries are shared")
  val v = lists(2)
  val shared-v = v
  v.map(mark).show-lists.println
  shared-v.show-lists.println

  println("update of a unique vector moves the entry into the function")
  lists(2).update(1, mark).show-lists.println

  println("v[i] := e moves the entry into e")
  var a := lists(2)
  a[1] := mark(a[1])
  a.show-lists.println

  println("v[i] := e on a shared vector copies it, so the entry is shared")
  var b := lists(2)
  val b0 = b
  b[1] := mark(b[1])
  b.show-lists.println
  b0.show-lists.println

  println("v[i] ::= e reads the entry, so it is shared")
  var c := lists(2)
  c[1] ::= mark(c[1])
  c.show-lists.println
