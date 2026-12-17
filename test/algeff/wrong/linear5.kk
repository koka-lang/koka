// A clause of a linear handler must not call a function of the handler's effect `e`:
// with `e := amb`, `g` would yield inside `get`, which promises never to yield.
effect amb
  ctl flip() : bool

linear effect lin
  fun get() : int

fun all-results(action : () -> amb a) : list<a>
  with ctl flip() list/(++)(resume(True), resume(False))
  [action()]

fun with-lin(g : () -> e int, action : () -> <lin|e> a) : e a
  with fun get() g()
  action()

pub fun main()
  val xs = all-results
    with-lin(fn() if flip() then 1 else 2)
      get() + 10 * get()
  println(xs.show)
