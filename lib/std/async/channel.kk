/*---------------------------------------------------------------------------
  Copyright 2026, Tim Whiting, Microsoft Research, Daan Leijen.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

// Asynchronous channels.
module async/channel

import async/internal
import async/async


// A _channel_ of values of type `:a`. Values can be asynchronously `emit`ed into
// a channel, and asynchronously `receive`d.
abstract value struct channel<a>(
  chid : int,
  state : ref<global,channel-state<a>>
)

// todo: use queue data type for the values and listeners for better complexity
type channel-state<a>
  Empty
  Values( value : a, values : list<a> = [] )
  Waiting( listener : listener<a>, listeners : list<listener<a>> = [] )

// A waiting `receive`. `live` is cleared when the receive is canceled; a
// canceled listener must never be called, as its strand has moved on.
value struct listener<a>( live : ref<global,bool>, resume : a -> ioc () )

fun from-values(values : list<a> ) : channel-state<a>
  match values
    Nil -> Empty
    Cons(v,vs)  -> Values(v,vs)

fun from-waiting(listeners : list<listener<a>>) : channel-state<a>
  match listeners
    Nil -> Empty
    Cons(l,ls)  -> Waiting(l,ls)

// Create a new asynchronous channel.
pub fun channel() : async channel<a>
  async-ioc
    Channel(unique(), ref(Empty))

// Receive (and remove) a value from the channel: returns immediately if a value is available and otherwise
// waits asynchronously until a value becomes available.
pub fun receive( ch : channel<a>) : <async,ndet> a
  fun setup( _evloop, cb : _ -> ioc () ) : ioc dispose-fn
    val r = ch.state
    val me = Listener(ref(True), cb)
    match !r
      Empty -> r := Waiting(me,[])
      Waiting(l,ls) -> r := Waiting(l,ls ++ [me])
      Values(v,vs)->   // this case should not happen due to `try-receive`
        r := from-values(vs)
        cb(v)
    // on cancelation: drop our listener, so a later value goes to a receive that is still waiting
    fn()
      set(me.live, False)
      match !r
        Waiting(l,ls) -> r := from-waiting(Cons(l,ls).filter(fn(x) !(x.live)))
        _ -> ()

  match ch.try-receive
    Just(v) -> v
    Nothing -> await-noexn("receive " ++ ch.chid.show, setup)

// Return immediately if a value is available on the channel and otherwise returns `Nothing`.
pub fun try-receive( ch : channel<a> ) : <async,ndet> maybe<a>
  async-ioc
    val r = ch.state
    match (!r)
      Values(v, vs) ->
        r := from-values(vs)
        Just(v)
      _ -> Nothing

pub fun emit-io( ch : channel<a>, value : a ) : ioc ()
  val r = ch.state
  match !r
    Empty -> r := Values(value, [])
    Values(v,vs)  -> r := Values(v,vs ++ [value])
    Waiting(l,ls) ->
      r := from-waiting(ls)
      if !(l.live) then (l.resume)(value)   // todo: use async-schedule-ioc ?
      else emit-io(ch,value)                // a canceled listener is never called

// Emit a value asynchronously into a channel.
pub fun emit( ch : channel<a>, value : a ) : async ()
  async-ioc
    emit-io(ch,value)

// Emit a value asynchronously into a channel such that the
// current strand continues immediately
pub fun schedule-emit( ch : channel<a>, value : a ) : async ()
  async-schedule-ioc
    emit-io(ch,value)    

fun trace-channel( msg : string, ch : channel<a> ) : <async,ndet> ()
  async-ioc
    trace-channel-io( msg, ch )

fun trace-channel-io( msg : string, ch : channel<a> ) : ioc ()
  val msgx = msg ++ ": id=" ++ ch.chid.show
  val r = ch.state
  match !r
    Empty         -> trace(msgx ++ ", empty")
    Values(v,vs)  -> trace-any(msgx ++ ", full: " ++ (1 + vs.length).show ++ ": ", v )
    Waiting(_,ls) -> trace(msgx ++ ", listeners: " ++ (1 + ls.length).show)

fun trace-anyx( s : string, x : a ) : async ()
  trace-any(s,x)

// Internal: Treat `do-await` as `no-wait` calls, and emit the resumption eventually in the given channel.
pub fun emit-on-await(ch : channel<() -> <async|e> ()>, action : () -> <async|e> () ) : <async|e> ()
  override handle<async-await>(action)
    raw ctl do-await(setup,scope,lab)
      // turn awaits into no-awaits, allowing other strands to execute
      no-await(setup, scope, "emit-on-await " ++ ch.chid.show ++ ": " ++ lab) fn(res)
        ch.emit-io( fn() rcontext.resume(res) )
      ()
    fun no-await(setup,scope,l,f) no-await(setup,scope,l,f)
