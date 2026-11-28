// `firstof` (and `timeout`) should return (or raise) the result of the first strand
// that finishes and cancel the others; an exception should not be lost.
import std/async
import std/time/duration
import std/time/timer

fun test( name : string, action : () -> <async,ndet,exn> string ) : <async,ndet,console> ()
  val (t,res) = elapsed{ try(action) }
  val msg = match res
    Ok(s)      -> s
    Error(exn) -> "exception " ++ exn.message
  println(name ++ ": " ++ msg ++ (if t < 500.milli-seconds then "" else " (too slow)"))

fun main()
  test("timeout completes") { timeout(1.seconds){ wait(10.milli-seconds); 42 }.show }
  test("timeout expires")   { timeout(10.milli-seconds){ wait(1.seconds); 42 }.show }
  test("timeout raises")    { timeout(1.seconds){ wait(10.milli-seconds); throw("boom"); 42 }.show }
  test("firstof raises")    { firstof({ wait(1.seconds); "left" }, { wait(10.milli-seconds); throw("right") }) }
  test("firstof completes") { firstof({ wait(10.milli-seconds); "left" }, { wait(1.seconds); throw("right") }) }
  test("firstof all raise") { firstof({ wait(10.milli-seconds); throw("left") }, { wait(20.milli-seconds); throw("right") }) }
  // the exception is raised first, even though the receive of the other strand already succeeded
  val ch = channel()
  test("firstof raises before completion") { firstof({ ch.receive(); "left" }, { ch.emit(1); throw("right") }) }
  // both strands complete before the cancelation lands: the one that finished first decides,
  // not the one listed first (the left receive is resumed after the right strand returns)
  val ch2 = channel()
  test("firstof both complete")  { firstof({ ch2.receive(); "left" }, { ch2.emit(1); "right" }) }
  test("timeout raises at once") { timeout(1.seconds){ throw("early"); 42 }.show }
  // when an outer timeout cancels every strand, `firstof` is canceled too
  test("firstof all canceled")   { timeout(10.milli-seconds){ firstof({ wait(1.seconds); "a" }, { wait(1.seconds); "b" }) }.default("canceled") }
  // `interleaved` still needs every strand: an exception cancels the others
  test("interleaved raises")     { val (a,b) = interleaved({ wait(1.seconds); "a" }, { wait(10.milli-seconds); throw("b"); "b" }); a ++ b }
