// Finalization of a resumption: a `ctl` clause that returns without resuming
// (or yields final) runs the `finally` clauses of its continuation.
effect abort
  ctl abort() : a

effect choose
  ctl flip() : bool

effect logger
  fun log( s : string ) : ()

effect rawstop
  ctl rstop() : int

effect tick
  ctl tick() : ()

effect mixed
  fun mlog( s : string ) : ()
  ctl mtick() : ()
  ctl mabort() : a

// 1. a ctl clause that does not resume: finally clauses run, handler result is the clause's
fun test1() : <console> int
  with ctl abort() 42
  with finally { println("finally 1a") }
  with finally { println("finally 1b") }
  abort()
  1

// 2. the clause throws before resuming: finally clauses run, exception propagates
fun body2() : <console,exn> string
  with ctl abort() throw("in clause")
  with finally { println("finally 2") }
  abort()

fun test2() : <console> string
  match try(body2)
    Ok(x) -> "ok " ++ x
    Error(e) -> "error: " ++ e.message

// 3. raw ctl finalizes explicitly
fun test3() : <console> int
  with raw ctl rstop() rcontext.finalize(7)
  with finally { println("finally 3") }
  rstop() + 1

// 4. a finally clause performs a tail operation of the same handler
fun test4() : <console> int
  with handler
    fun mlog(s) println("log4: " ++ s)
    ctl mtick() resume(())
    ctl mabort() 99
  with finally { mlog("from finally") }
  mabort()
  0

// 5. a finally clause performs an outer operation that resumes (non-final yield in teardown)
fun test5() : <console> list<int>
  with handler
    return(x) [x]
    ctl flip() resume(True) ++ resume(False)
  with ctl abort() 5
  with finally { if flip() then println("finally 5 true") else println("finally 5 false") }
  abort()
  0

// 6. a finally clause throws
fun body6() : <console,exn> int
  with ctl abort() 1
  with finally { println("finally 6"); throw("from finally") }
  abort()
  2

fun test6() : <console> string
  match try(body6)
    Ok(x) -> "ok " ++ x.show
    Error(e) -> "error: " ++ e.message

// 7. multi-shot clause resumes once, second copy does not
fun test7() : <console> list<bool>
  with handler
    return(x) [x]
    ctl flip() { val xs = resume(True); xs }
  with finally { println("finally 7") }
  flip()

// 8. a finally clause performs a ctl operation of the same handler that does not resume:
//    the finalizer stops there, and the handler's result stays that of `mabort` (8)
fun test8() : <console> int
  with handler
    fun mlog(s) ()
    ctl mtick() 1000
    ctl mabort() 8
  with finally { println("finally 8 before"); mtick(); println("finally 8 after") }
  mabort()
  0

// 9. clause yields to an outer handler before not resuming (protect over several segments)
fun test9() : <console> list<int>
  with handler
    return(x) [x]
    ctl flip() resume(True) ++ resume(False)
  with ctl abort() (if flip() then 1 else 2)
  with finally { println("finally 9") }
  abort()
  0

// 10. deep resume still works, with finally
fun test10() : <console> int
  with fun log(s) println("log10: " ++ s)
  with ctl tick() { resume(()); 10 }
  with finally { log("finally 10") }
  tick()
  tick()
  3

pub fun main()
  println(test1())
  println(test2())
  println(test3())
  println(test4())
  println(test5())
  println(test6())
  println(test7())
  println(test8())
  println(test9())
  println(test10())
