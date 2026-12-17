// Clauses of linear handlers may use local state and other linear effects,
// also when the handler itself runs under a non-linear effect.
effect amb
  ctl flip() : bool

linear effect tick
  fun tick() : int

linear effect lin
  fun get() : int

fun all-results(action : () -> amb a) : list<a>
  with ctl flip() list/(++)(resume(True), resume(False))
  [action()]

fun counter(action : () -> <tick|e> a) : e a
  var n := 0
  with fun tick() { n := n + 1; n }
  action()

// a generic linear handler whose clause calls another linear effect
fun with-lin(action : () -> <lin,tick|e> a) : <tick|e> a
  with fun get() 10 * tick()
  action()

pub fun main()
  val xs = all-results
    counter
      with-lin
        val x = if flip() then 1 else 2
        x + get() + get()
  println(xs.show)
