/*---------------------------------------------------------------------------
  Copyright 2024-2026, Tim Whiting.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

/* Finite maps ordered by their keys, as red-black trees (`std/data/rbtree`).

Keys are ordered by an implicit `?cmp`, and are borrowed by every comparison.
`fold`, `list`, `keys`, `values` and `foreach` visit the entries in key order.

When two values meet under one key, each operation acts as a left-biased union of its arguments, with an inserted entry as the left one (as in Haskell's `Data.Map` and `std/data/imap`):
`union(t1, t2)` keeps the value from `t1`, `insert` overwrites, `union-with(t1, t2, f)` calls `f(v1, v2)`, and `insert-with(t, k, v, f)` calls `f(v, old)`.
*/
module std/data/map

import std/data/rbtree

// A finite map from keys of type `:k` to values of type `:v`.
abstract value struct map<k,v>
  tree : rbtree<k,v>

// The empty map.
pub val map/empty = Map(rbtree/empty)

// Is the map empty?
pub fun map/is-empty(^t : map<k,v>) : bool
  t.tree.is-empty

// The value stored under `key`, if any.
pub fun lookup(^t : map<k,v>, ^key : k, ^?cmp : (k,k) -> e order) : e maybe<v>
  t.tree.lookup(key)

// Is `key` in the map?
pub fun member(^t : map<k,v>, ^key : k, ^?cmp : (k,k) -> e order) : e bool
  t.tree.member(key)

// The number of entries in the map, in `O(n)` time.
pub fun size(^t : map<k,v>) : int
  t.tree.size

fun keep-first(x : v, _ : v) : v
  x

fun keep-second(_ : v, y : v) : v
  y

// Store `value` under `key`, replacing any existing value.
pub fun insert(t : map<k,v>, key : k, value : v, ^?cmp : (k,k) -> e order) : e map<k,v>
  Map(t.tree.insert-with(key, value, keep-first))

// Store `value` under `key` unless `key` is already present, in which case its value is unchanged.
pub fun insert-new(t : map<k,v>, key : k, value : v, ^?cmp : (k,k) -> e order) : e map<k,v>
  Map(t.tree.insert-with(key, value, keep-second))

// Store `value` under `key`; if `key` is already present with value `old`, store `combine(value, old)` instead.
pub fun insert-with(t : map<k,v>, key : k, value : v, ^combine : (v, v) -> e v, ^?cmp : (k,k) -> e order) : e map<k,v>
  Map(t.tree.insert-with(key, value, combine))

// Call `f` with the value stored under `key`, if any.
// The key is then set to the result if it is `Just`, and removed if it is `Nothing`.
pub fun update(t : map<k,v>, key : k, ^f : maybe<v> -> e maybe<v>, ^?cmp : (k,k) -> e order) : e map<k,v>
  Map(t.tree.update(key, f))

// Remove `key` from the map; the map is unchanged if `key` is absent.
pub fun remove(t : map<k,v>, key : k, ^?cmp : (k,k) -> e order) : e map<k,v>
  Map(t.tree.remove(key))

// Apply `f` to every value. The shape is unchanged, so a uniquely owned map is mapped in place.
pub fun map(t : map<k,v>, ^f : v -> e w) : e map<k,w>
  Map(t.tree.map(f))

// Combine the entries with `f`, starting from `init`, in key order.
pub fun fold(^t : map<k,v>, init : a, ^f : (a, k, v) -> e a) : e a
  t.tree.fold(init, f)

// Call `f` on every entry, in key order.
pub fun foreach(^t : map<k,v>, ^f : (k, v) -> e ()) : e ()
  t.tree.fold((), fn(_, k, v) f(k, v))

// The entries of the map, in key order.
pub fun list(t : map<k,v>) : list<(k, v)>
  t.tree.list

// The keys of the map, in order.
pub fun keys(t : map<k,v>) : list<k>
  t.tree.keys

// The values of the map, in key order.
pub fun values(t : map<k,v>) : list<v>
  t.tree.values

// A map holding the given entries; a later entry for a key replaces an earlier one.
pub fun from-list(xs : list<(k, v)>, ^?cmp : (k,k) -> e order) : e map<k,v>
  xs.foldl(empty, fn(acc, (k, v)) acc.insert(k, v))

// The entries for which `pred` holds.
pub fun filter(^t : map<k,v>, ^pred : (k, v) -> e bool, ^?cmp : (k,k) -> e order) : e map<k,v>
  t.fold(empty, fn(acc, k, v) if pred(k, v) then acc.insert(k, v) else acc)

// Show the entries, in key order.
pub fun show(t : map<k,v>, ?k/show : k -> e string, ?v/show : v -> e string) : e string
  "{" ++ t.list.map(fn((k, v)) k.show ++ ": " ++ v.show).join(", ") ++ "}"

// ----------------------------------------------------------------------------
// Binary operations
//
// They insert or remove the entries of `t2` one at a time, in `O(m log (n + m))` time for maps of sizes `n` and `m`.
// ----------------------------------------------------------------------------

// The union of two maps; for a key in both, the value from `t1` wins.
pub fun union(t1 : map<k,v>, t2 : map<k,v>, ^?cmp : (k,k) -> e order) : e map<k,v>
  t2.fold(t1, fn(acc, k, v) acc.insert-new(k, v))

// The union of two maps; for a key in both, the value is `combine(v1, v2)`.
pub fun union-with(t1 : map<k,v>, t2 : map<k,v>, ^combine : (v, v) -> e v, ^?cmp : (k,k) -> e order) : e map<k,v>
  val combine-old-first = fn(v2, v1) combine(v1, v2)
  t2.fold(t1, fn(acc, k, v) acc.insert-with(k, v, combine-old-first))

// The entries of `t1` whose key is not in `t2`.
pub fun difference(t1 : map<k,v>, t2 : map<k,w>, ^?cmp : (k,k) -> e order) : e map<k,v>
  t2.fold(t1, fn(acc, k, _) acc.remove(k))

// ----------------------------------------------------------------------------
// Comparison
// ----------------------------------------------------------------------------

// Do the two maps have the same keys, with equal values?
pub fun (==)(^t1 : map<k,v>, ^t2 : map<k,v>, ^?cmp : (k,k) -> e order, ?(==) : (v, v) -> e bool) : e bool
  fun go(xs, ys)
    match xs
      Cons((k1, v1), xx) -> match ys
        Cons((k2, v2), yy) -> cmp(k1, k2).is-eq && v1 == v2 && go(xx, yy)
        Nil -> False
      Nil -> ys.is-nil
  go(t1.list, t2.list)

// Do the two maps differ in a key or a value?
pub fun (!=)(^t1 : map<k,v>, ^t2 : map<k,v>, ^?cmp : (k,k) -> e order, ?(==) : (v, v) -> e bool) : e bool
  !(t1 == t2)

// Compare the entries lexicographically, in key order.
pub fun cmp(^t1 : map<k,v>, ^t2 : map<k,v>, ^?k/cmp : (k,k) -> e order, ^?v/cmp : (v,v) -> e order) : e order
  fun go(xs, ys)
    match xs
      Cons((k1, v1), xx) -> match ys
        Cons((k2, v2), yy) -> match k/cmp(k1, k2)
          Eq -> match v/cmp(v1, v2)
            Eq -> go(xx, yy)
            o  -> o
          o  -> o
        Nil -> Gt
      Nil -> if ys.is-nil then Eq else Lt
  go(t1.list, t2.list)

// Do the invariants of `std/data/rbtree` hold?
// Every map built by this module satisfies them; this is for testing the module itself.
pub fun is-valid(^t : map<k,v>, ^?cmp : (k,k) -> e order) : e bool
  t.tree.is-valid
