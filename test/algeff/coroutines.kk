// https://github.com/koka-lang/koka/discussions/780#discussioncomment-14024959

pub effect yield<y>
  ctl yield( yield-val : y ) : ()

pub type coro-state<h,e,y>
  New ( action : () -> <st<h>,exn,div,yield<y>|e> y )
  Running
  Suspended ( rcontext : resume-context<(), <st<h>,exn,div|e>, <st<h>,exn,div,yield<y>|e>, y> )
  Dead

pub alias coroutine<h,e,y> = ref<h,coro-state<h,e,y>>

pub fun coroutine( action : () -> <st<h>,exn,div,yield<y>|e> y ) : <st<h>> coroutine<h,e,y>
  ref(New(action))

pub fun resume( coro : coroutine<h,e,y> ) : <st<h>,exn,div|e> y
  match !coro
    New(action) ->
      with handler
        raw ctl yield( yield-val )
          coro := Suspended(rcontext)
          yield-val
      with finally
        coro := Dead
      coro := Running
      action()
    Running -> throw("attemt to resume running coroutine")
    Suspended(rcontext) ->
      coro := Running
      rcontext.resume(())
    Dead -> throw("attempt to resume dead coroutine")

pub fun close( coro : coroutine<h,e,y> ) : <st<h>,exn,div|e> ()
  match !coro
    New(_) -> coro := Dead
    Running -> throw("attempt to close running coroutine")
    Suspended(rcontext) ->
      coro := Dead
      rcontext.finalize()  // having to provide a value here makes no sense
      ()
    Dead -> ()

pub fun main()
  val c = coroutine
    with finally
      println("...and good bye!")
    yield(1)
    println("Hello")
    yield(2)
    3
  with finally
    c.close()
  println(c.resume().show())
  println(c.resume().show())
  //println(c.resume().show())
  //println(c.resume().show())