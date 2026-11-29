// libuv frees memory from its process destructor, after Koka has shut down;
// the program must still exit cleanly (on a compressed heap it crashed at exit,
// losing its buffered output).
import std/async
import std/time/duration
import std/time/timer

fun main()
  val r = timeout(10.milli-seconds){ wait(1.seconds); 1 }
  println("timeout: " ++ r.show)
