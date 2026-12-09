// A TRMC constructor whose head argument may yield: the hole must stay an argument of the constructor.
effect amb
  ctl flip() : bool

fun mmap(f, xs)
  match xs
    Nil -> Nil
    Cons(x, xx) -> Cons(f(x), mmap(f, xx))

fun all-flips(action : () -> <amb|e> a) : e list<a>
  with ctl flip() list/(++)(resume(False), resume(True))
  [action()]

fun main()
  val rs = all-flips { mmap(fn(i) { val p = flip(); if p then not(p) else p }, [1, 2]) }
  rs.map(fn(xs) xs.show).join("\n").println
