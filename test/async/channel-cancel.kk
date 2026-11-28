// A canceled `receive` should not consume a later value on the channel
import std/async
import std/time/duration

// The interleaving that ran a canceled receive is still running when the
// value arrives: the ended strand must not run again.
// (`interleaved` then discontinues, as one of its strands was canceled.)
fun no-second-resume()
  val ch : channel<int> = channel()
  interleaved {
    with finally { println("strand 1: ended") }
    val v = ch.receive
    println("strand 1: got " ++ v.show)
  } {
    cancel-outstanding()   // cancels strand 1's receive
    ch.emit(7)
    wait(20.milli-seconds)
    println("strand 2: done, the channel holds " ++ ch.try-receive.show)
  }
  ()

fun main()
  val ch : channel<int> = channel()
  val r = timeout(10.milli-seconds){ ch.receive }
  println("timed out: " ++ r.show)
  ch.emit(42)
  println("after timeout: " ++ ch.try-receive.show)

  // waiting receivers get values in order, skipping a canceled one
  // (the timeout only guards against hanging)
  val xs = timeout(500.milli-seconds)
    interleaved([
      { ch.receive },
      { firstof({ ch.receive }, { -1 }) },  // canceled right away
      { ch.receive },
      { ch.receive },
      { ch.emit(1); ch.emit(2); ch.emit(3); 0 }
    ])
  println("receivers: " ++ xs.show)
  println("remaining: " ++ ch.try-receive.show)
  no-second-resume()   // last: discontinuing the interleaving ends `main`
