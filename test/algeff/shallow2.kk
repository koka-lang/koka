// `resume-shallow` resumes without the handler, as in Frank: its result is the
// result of the action, before the return clause of the handler is applied.
// This lets us match on a computation one operation at a time.
module shallow2

effect send<a>
  ctl send(x : a) : ()

type ssend<a,e,b>
  SDone(result : b)
  Send(x : a, k : () -> <send<a>|e> b)

fun ssend(f : () -> <send<a>|e> b) : e ssend<a,e,b>
  with handler
    return(x) SDone(x)
    raw ctl send(x) Send(x, fn() rcontext.resume-shallow(()))
  f()

fun collect(f : () -> <send<a>,div|e> b) : <div|e> (list<a>, b)
  match ssend(f)
    SDone(y)   -> ([], y)
    Send(x, k) ->
      val (xs, y) = collect(k)
      (Cons(x, xs), y)

fun main()
  val (xs, r) = collect
    println("start")
    send(1)
    println("between")
    send(2)
    send(3)
    "done"
  println(xs.show ++ " " ++ r)
