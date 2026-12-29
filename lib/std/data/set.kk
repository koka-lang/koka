/*---------------------------------------------------------------------------
  Copyright 2024-2026, Tim Whiting.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

/* Finite sets ordered by their elements, as red-black trees (`std/data/rbtree`).

Elements are ordered by an implicit `?cmp`, and are borrowed by every comparison.
`fold` and `list` visit the elements in order.
*/
module std/data/set

import std/data/rbtree

// A finite set of elements of type `:k`.
abstract value struct set<k>
  tree : rbtree<k,()>

// The empty set.
pub val set/empty = Set(rbtree/empty)

// Is the set empty?
pub fun set/is-empty(^t : set<k>) : bool
  t.tree.is-empty

// Is `x` in the set?
pub fun member(^t : set<k>, ^x : k, ^?cmp : (k,k) -> e order) : e bool
  t.tree.member(x)

// The number of elements in the set, in `O(n)` time.
pub fun size(^t : set<k>) : int
  t.tree.size

fun keep-first(x : (), _ : ()) : ()
  x

// Add `x` to the set.
pub fun insert(t : set<k>, x : k, ^?cmp : (k,k) -> e order) : e set<k>
  Set(t.tree.insert-with(x, (), keep-first))

// Remove `x` from the set; the set is unchanged if `x` is absent.
pub fun remove(t : set<k>, x : k, ^?cmp : (k,k) -> e order) : e set<k>
  Set(t.tree.remove(x))

// Combine the elements with `f`, starting from `init`, in order.
pub fun fold(^t : set<k>, init : a, ^f : (a, k) -> e a) : e a
  t.tree.fold(init, fn(acc, x, _) f(acc, x))

// The elements of the set, in order.
pub fun list(t : set<k>) : list<k>
  t.tree.keys

// The set of the given elements.
pub fun from-list(xs : list<k>, ^?cmp : (k,k) -> e order) : e set<k>
  xs.foldl(empty, fn(acc, x) acc.insert(x))

// The elements for which `pred` holds.
pub fun filter(^t : set<k>, ^pred : k -> e bool, ^?cmp : (k,k) -> e order) : e set<k>
  t.fold(empty, fn(acc, x) if pred(x) then acc.insert(x) else acc)

// Show the elements, in order.
pub fun show(t : set<k>, ?k/show : k -> e string) : e string
  "{" ++ t.list.map(fn(x) x.show).join(", ") ++ "}"

// ----------------------------------------------------------------------------
// Binary operations
//
// `union` and `difference` insert or remove the elements of `t2` one at a time, in `O(m log (n + m))` time for sets of sizes `n` and `m`;
// `intersection` and the predicates look up the elements of `t1` in `t2`.
// ----------------------------------------------------------------------------

// The elements in either set.
pub fun union(t1 : set<k>, t2 : set<k>, ^?cmp : (k,k) -> e order) : e set<k>
  t2.fold(t1, fn(acc, x) acc.insert(x))

// The elements in both sets.
pub fun intersection(^t1 : set<k>, ^t2 : set<k>, ^?cmp : (k,k) -> e order) : e set<k>
  t1.filter(fn(x) t2.member(x))

// The elements of `t1` that are not in `t2`.
pub fun difference(t1 : set<k>, t2 : set<k>, ^?cmp : (k,k) -> e order) : e set<k>
  t2.fold(t1, fn(acc, x) acc.remove(x))

// Do the two sets have the same elements?
pub fun (==)(^t1 : set<k>, ^t2 : set<k>, ^?cmp : (k,k) -> e order) : e bool
  t1.cmp(t2).is-eq

// Do the two sets differ?
pub fun (!=)(^t1 : set<k>, ^t2 : set<k>, ^?cmp : (k,k) -> e order) : e bool
  !(t1 == t2)

// Is every element of `t1` also in `t2`?
pub fun is-subset-of(^t1 : set<k>, ^t2 : set<k>, ^?cmp : (k,k) -> e order) : e bool
  t1.list.all(fn(x) t2.member(x))

// Do the two sets have no element in common?
pub fun disjoint(^t1 : set<k>, ^t2 : set<k>, ^?cmp : (k,k) -> e order) : e bool
  !t1.list.any(fn(x) t2.member(x))

// Compare the elements lexicographically, in order.
pub fun cmp(^t1 : set<k>, ^t2 : set<k>, ^?cmp : (k,k) -> e order) : e order
  fun go(xs, ys)
    match xs
      Cons(x, xx) -> match ys
        Cons(y, yy) -> match cmp(x, y)
          Eq -> go(xx, yy)
          o  -> o
        Nil -> Gt
      Nil -> if ys.is-nil then Eq else Lt
  go(t1.list, t2.list)

// Do the invariants of `std/data/rbtree` hold?
// Every set built by this module satisfies them; this is for testing the module itself.
pub fun is-valid(^t : set<k>, ^?cmp : (k,k) -> e order) : e bool
  t.tree.is-valid
