/*---------------------------------------------------------------------------
  Copyright 2012-2024, Microsoft Research, Daan Leijen.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

// Standard vector functions.
module std/core/vector

import std/core/types
import std/core/undiv
import std/core/hnd
import std/core/exn
import std/core/int

extern import
  c  file "inline/vector"
  js file "inline/vector.js"

// ----------------------------------------------------------------------------
//  Vectors
// ----------------------------------------------------------------------------

// Return the element at position `index`  in vector `v`  without bounds check!
inline extern unsafe-idx( ^v : vector<a>, index : ssize_t ) : total a
  c  "kk_vector_at_borrow"
  cs inline "(#1)[#2]"
  js inline "(#1)[#2]"

// Store `x` at `i` without dropping the entry it overwrites: that entry must be uninitialized
// (`unsafe-vector`) or moved out by `unsafe-extract`.
inline fip extern unsafe-assign( ^v : vector<a>, i : ssize_t, x : a ) : ()
  c "kk_vector_unsafe_assign_borrow"
  cs inline "(#1)[#2] = #3"
  js inline "(#1)[#2] = #3"

// Move the entry at `i` out of a vector, leaving a stale entry until `unsafe-assign` stores the next one.
// The vector must be unique (`ensure-unique`), so nothing else can read the stale entry.
inline fip extern unsafe-extract( ^v : vector<a>, i : ssize_t ) : a
  c "kk_vector_unsafe_extract_borrow"
  cs inline "(#1)[#2]"
  js inline "(#1)[#2]"

// Is this the only reference to the vector?
// Only the backends that count references can tell; the others answer `False`, so every in-place update copies there.
inline fip extern unsafe-is-unique( ^v : vector<a> ) : bool
  c  inline "kk_datatype_is_unique(#1,kk_context())"
  cs inline "false"
  js inline "false"

// Does `unsafe-is-unique` ever answer `True` on this backend?
inline fip extern has-refcounts() : bool
  c  inline "true"
  cs inline "false"
  js inline "false"

// Copy a vector: the copy is unique, and shares its entries with the original.
inline extern unique-copy( v : vector<a> ) : vector<a>
  c  "kk_vector_copy"
  cs inline "(#1).Clone()"
  js inline "[...(#1)]"

// Return `v` if it is unique, and a copy of it otherwise.
// Not `fip` (it may copy), but it is what lets an update of a unique vector be in place.
inline fun ensure-unique( v : vector<a> ) : vector<a>
  if v.unsafe-is-unique then v else v.unique-copy

inline extern unsafe-vector : forall<a> ( n : ssize_t ) -> total vector<a>
  c  inline "kk_vector_alloc(#1,kk_box_null(),kk_context())"
  cs inline "(new ##1[#1])"
  js inline "Array(#1)"

pub extern @unsafe-vector : forall<a> ( n : ssize_t ) -> total vector<a>
  c  inline "kk_vector_alloc(#1,kk_box_null(),kk_context())"
  cs inline "(new ##1[#1])"
  js inline "Array(#1)"

// Assign to an entry in a local `:vector` variable.
inline extern unsafe-assign/@index( ^self : local-var<s,vector<a>>, ^index : ssize_t, assigned : a ) : <local<s>,exn|e> ()
  c  "kk_ref_vector_assign_borrow"
  js "$std_core_vector.kk_ref_vector_assign_borrow" 

// Assign to an entry in a local `:vector` variable: `v[i] ::= e`.
pub inline fun assign/@index( ^self : local-var<s,vector<a>>, ^index : int, assigned : a ) : <local<s>,exn|e> ()
  with pretend-no-div
  val idx = index.ssize_t()
  if idx < self.lengthz then self[idx] ::= assigned else throw("index out of bounds",ExnRange)

// The bounds check of `v[i] := e`: return `index` if it is an index of the vector in `self`, and raise otherwise.
// It runs before `@local-update` moves the vector out of `self`, since an exception during the move would lose it.
pub fun @local-index-check( ^self : local-var<s,vector<a>>, index : int ) : <local<s>,exn|e> int
  with pretend-no-div
  val idx = index.ssize_t()
  if idx.is-neg || idx >= self.lengthz then throw("index out of bounds",ExnRange) else index

// The update of `v[i] := e`: replace the entry at `index` with `f` applied to it, in place if `v` is unique.
// `index` is checked by `@local-index-check`, and `f` (the function `fn(x) e`) has an effect in `ioc`: it cannot raise or capture a resumption, so it returns exactly once and nothing reads the entry while it is moved out.
pub fun @unsafe-index-update( v : vector<a>, ^index : int, f : a -> e a ) : e vector<a>
  val idx = index.ssize_t()
  val w = v.ensure-unique
  unsafe-assign(w, idx, f(unsafe-extract(w, idx)))
  w

// Length of a vector.
inline fip extern lengthz( ^v : vector<a> ) : ssize_t
  c  "kk_vector_len_borrow"
  cs inline "((#1).Length)"
  js inline "((#1).length)"

// Create a new vector of length `n`  with initial elements `init`` .
extern vector-alloc(n : ssize_t, init : a) : e vector<a>
  c "kk_vector_alloc"
  cs inline "Primitive.NewArray<##1>(#1,#2)"
  js inline "_vector_initz(#1,#2)"

// Create a new vector of length `n`  with initial elements given by a total function `f` .
extern vector-alloc-total(n : ssize_t, f : ssize_t -> a) : vector<a>
  c "kk_vector_init_total"
  cs inline "Primitive.NewArray<##1>(#1,#2)"
  js inline "_vector_initf(#1,#2)"

// Create an empty vector.
extern prim-empty() : vector<a>
  c  inline "kk_vector_empty()"
  cs inline "new ##1[0]"
  js inline "[]"

// Create an empty vector
pub fun empty() : vector<a> 
  prim-empty()

// Return the element at position `index`  in vector `v`.
// Raise an out of bounds exception if `index < 0`  or `index >= v.length`.
pub fun @index( ^v : vector<a>, ^index : int ) : exn a
  val idx = index.ssize_t()
  if idx < v.lengthz then unsafe-idx(v,idx) else throw("index out of bounds",ExnRange)

// Return `v` with `x` at position `index`, in place if `v` is unique.
// Raise an out of bounds exception if `index < 0`  or `index >= v.length`.
pub fun vector/set( v : vector<a>, ^index : int, x : a ) : exn vector<a>
  v.update(index, fn(_) x)

// Return `v` with the element at position `index` replaced by `f` applied to it, in place if `v` is unique.
// The element is moved into `f`, so it can be updated in place too if it is unique.
// Raise an out of bounds exception if `index < 0`  or `index >= v.length`.
pub fun vector/update( v : vector<a>, ^index : int, f : a -> <exn|e> a ) : <exn|e> vector<a>
  val idx = index.ssize_t()
  if idx.is-neg || idx >= v.lengthz then throw("index out of bounds",ExnRange)
  else
    val w = v.ensure-unique
    val x = f(unsafe-extract(w, idx))
    // `f` may have captured a resumption that holds `w`, so `w` is checked again before the store.
    val w' = w.ensure-unique
    unsafe-assign(w', idx, x)
    w'

// Return the element at position `index` in vector `v`, or `Nothing` if out of bounds
pub fun at( ^v : vector<a>, ^index : int ) : maybe<a>
  val idx = index.ssize_t
  if idx < v.lengthz then Just(unsafe-idx(v,idx)) else Nothing

// Return the length of a vector.
pub fun length( ^v : vector<a> ) : int
  v.lengthz.int

// Create a new vector of length `n`  with initial elements `default` .
pub fun vector( ^n : int, default : a) : vector<a>
  vector-alloc(n.ssize_t, default)

// Create a new vector of length `n`  with initial elements given by _total_ function `f`.
// (can be more efficient than `vector-init`)
pub fun vector-init-total( ^n : int, f : int -> a ) : vector<a>
  vector-alloc-total( n.ssize_t, fn(i) f(i.int) )

// Create a new vector of length `n`  with initial elements given by function `f` which can have a control effect.
pub fun vector-init( ^n : int, f : int -> e a ) : e vector<a>
  val len = n.ssize_t
  val v = unsafe-vector(len)
  forz( len ) fn(i)
    unsafe-assign(v,i,f(i.int))
  v

// Invoke a function `f` for each element in a vector `v`
pub fun foreach( v : vector<a>, f : (a) -> e () ) : e ()
  v.foreach-indexedz( fn(_,x) { f(x) })

// Invoke a function `f` for each element in a vector `v`
pub fun foreach-indexed( v : vector<a>, f : (int,a) -> e () ) : e ()
  foreach-indexedz( v, fn(i,x) { f(i.int,x) } )

fun foreach-indexedz( v : vector<a>, f : (ssize_t,a) -> e () ) : e ()
  forz( v.lengthz ) fn(i)
    f(i,v.unsafe-idx(i))

// Invoke a function `f` for each element in a vector `v`.
// If `f` returns `Just`, the iteration is stopped early and the result is returned.
pub fun foreach-while( v : vector<a>, f : a -> e maybe<b> ) : e maybe<b>
  for-whilez( v.lengthz ) fn(i)
    f(v.unsafe-idx(i))

// Apply a function `f` to each element in a vector `v`, in place if `v` is unique.
pub fun map( v : vector<a>, f : a -> e b ) : e vector<b>
  // Without reference counts every in-place step would copy the vector, so `map` would be quadratic.
  if has-refcounts() then map-unique(v.ensure-unique, f, 0.ssize_t).unsafe-vector-cast
  else map-copy(v, f)

// The entries before `i` are mapped (of type `b`) and the others are not (of type `a`).
// Each entry is moved into `f`, so a unique entry can be updated in place.
// `f` may raise, in which case `v` is unique and is dropped with its stale entry, or resume more than once, in which case `v` is shared and copied before the store.
fun map-unique( v : vector<a>, f : a -> e b, i : ssize_t ) : e vector<a>
  if i >= v.lengthz then v
  else
    val y = f(unsafe-extract(v, i))
    val w = v.ensure-unique
    unsafe-assign(w, i, unsafe-cast(y))
    map-unique(pretend-decreasing(w), f, i.incr)

// Map into a list and convert it to a vector: no vector is written after `f` returns, so a resumption of `f` cannot observe a later store.
fun map-copy( v : vector<a>, f : a -> e b ) : e vector<b>
  fun go( i : ssize_t, acc )
    if i < v.lengthz then go(pretend-decreasing(i.incr), Cons(f(v.unsafe-idx(i)), acc))
    else acc
  go(0.ssize_t, Nil).reverse-unvlist

// Convert a list to a vector in reverse order.
fun reverse-unvlist( xs : list<a> ) : vector<a>
  fun rev( ys, acc )
    match ys
      Cons(y, yy) -> rev(yy, Cons(y, acc))
      Nil         -> acc
  rev(xs, Nil).unvlist

// Only for `map-unique`, whose vector holds entries of both types until every entry is mapped.
inline fip extern unsafe-cast( x : a ) : b
  inline "#1"

// Only for `map`: `map-unique` has mapped every entry.
inline fip extern unsafe-vector-cast( v : vector<a> ) : vector<b>
  inline "#1"

// Convert a vector to a list.
pub fun list( v : vector<a> ) : list<a>
  v.vlist

// Convert a vector to a list with an optional tail.
pub extern vlist( v : vector<a>, tail : list<a> = [] ) : list<a>
  c  "kk_vector_to_list"
  cs inline "Primitive.VList<##1>(#1,#2)"
  js inline "_vlist(#1,#2)"

// Convert a list to a vector.
pub fun list/vector( xs : list<a> ) : vector<a>
  xs.unvlist

extern unvlist( xs : list<a> ) : vector<a>
  c  "kk_list_to_vector"
  cs inline "Primitive.UnVList<##1>(#1)"
  js inline "_unvlist(#1)"


// Executes `action` `n` times for each integer between [`0`,`n`)  (excluding `n` ).
// If `n <= 0`  the function returns without any call to `action` .
fun forz( n : ssize_t, action : (ssize_t) -> e () ) : e ()
  fun rep( i : ssize_t )
    if i < n then
      action(i)
      rep(pretend-decreasing(i.incr))
  rep(0.ssize_t)

// Executes `action` at most `n` times for each integer between `0`  upto `n`  (excluding `n` ).
// If `n <= 0`  the function returns without any call to `action` .
// If `action` returns `Just`, the iteration is stopped and the result returned
fun for-whilez( n : ssize_t, action : (ssize_t) -> e maybe<a> ) : e maybe<a>
  fun rep( i : ssize_t )
    if i < n then
      match action(i)
        Nothing -> rep(pretend-decreasing(i.incr))
        Just(x) -> Just(x)
    else Nothing
  rep(0.ssize_t)




// Minimal set of operations that we need in `std/core`.
inline fip extern ssize_t/(<=) : (ssize_t,ssize_t) -> bool
  inline "(#1 <= #2)"

inline fip extern ssize_t/(>=) : (ssize_t,ssize_t) -> bool
  inline "(#1 >= #2)"

inline fip extern ssize_t/(<)  : (ssize_t,ssize_t) -> bool
  inline "(#1 < #2)"

inline fip extern ssize_t/(+)  : (ssize_t,ssize_t) -> ssize_t
  js inline "((#1 + #2)|0)"
  inline "(#1 + #2)"
  
inline fip extern ssize_t/(-)  : (ssize_t,ssize_t) -> ssize_t
  js inline "((#1 - #2)|0)"
  inline "(#1 - #2)"
  
inline fip extern ssize_t/is-pos( i : ssize_t ) : bool
  inline "(#1 > 0)"

inline fip extern ssize_t/is-neg( i : ssize_t ) : bool
  inline "(#1 < 0)"

fip extern ssize_t/is-zero( i : ssize_t ) : bool
  js inline "(#1 === 0)"
  inline "(#1 == 0)"
  
fip extern ssize_t/decr(i : ssize_t ) : ssize_t
  inline "(#1 - 1)"

fip extern ssize_t/incr(i : ssize_t ) : ssize_t
  inline "(#1 + 1)"
