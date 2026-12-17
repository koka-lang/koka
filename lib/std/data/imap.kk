/*---------------------------------------------------------------------------
  Copyright 2026, Microsoft Research Daan Leijen, Tim Whiting, Anton Lorenzen.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

/* Finite maps from `:int` keys to values, as Patricia trees.

The implementation follows Okasaki and Gill, "Fast Mergeable Integer Maps" (1998), with these differences:

- Keys are unbounded integers, treated as two's complement bit strings (a negative number has infinitely many leading ones).
- The trees are _little-endian_: the root branches on the lowest bit at which any two keys differ.
- The bit operations are Euclidean `%` and `/` by powers of two, which the C backend computes with masks on small integers (`inline/patricia.h`).
  `branch-bit` finds the lowest set bit of a small difference as `d & -d`, and of a big one 32 bits at a time with `ctz`.
- The order in which `fold` and `list` visit the entries is not specified.

A big integer has no highest bit to start from, but any two distinct integers differ at a lowest bit, and rare large keys then end up near the leaves instead of lengthening every path.

A map is a `maybe` of a non-empty `tree`, so emptiness is decided once at the root and the tree operations never meet an empty subtree.
For every `Bin(p, m, l, r)`: `m` is a power of two (the branching bit); `0 <= p < m`; every key below it agrees with `p` on the bits below `m`; and keys in `l` have bit `m` clear and keys in `r` have it set.
So branching bits increase along every path, which bounds the depth of the tree by the number of bits in the largest key.
The recursive operations therefore use little stack.

When two values meet under one key, each operation acts as a left-biased union of its arguments, with an inserted entry as the left one (as in Haskell's `Data.Map`):
`union(t1, t2)` keeps the value from `t1`, `insert` overwrites, `union-with(t1, t2, f)` calls `f(v1, v2)`, and `insert-with(t, k, v, f)` calls `f(v, old)`.
*/
module std/data/imap

import std/core/undiv
import std/num/int64

extern import
  c header-file "inline/patricia.h"

// A non-empty Patricia tree.
type tree<v>
  Tip(key : int, value : v)
  Bin(pre : int, msk : int, left : tree<v>, right : tree<v>)

// A finite map from `:int` keys to values of type `:v`; `Empty` is the empty map.
abstract type imap<v>
  Empty
  Tree(root : tree<v>)

// The empty map.
pub val imap/empty = Empty

// Is the map empty?
pub fun imap/is-empty(t : imap<v>) : bool
  match t
    Empty -> True
    Tree(_) -> False

// ----------------------------------------------------------------------------
// Bits
// ----------------------------------------------------------------------------

// `x` with the branching bit `m` and every bit above it cleared: the bits of `x` below `m`.
fip fun mask-prefix(x : int, m : int) : int
  x % m

// Does `x` fall outside the subtree with prefix `p` and branching bit `m`? That is, `x % m != p`.
inline fip extern nomatch(^x : int, ^p : int, ^m : int) : bool
  c inline "kk_patricia_nomatch(#1,#2,#3,kk_context())"
  js inline "$std_core_types._int_ne($std_core_types._int_mod(#1,#3),#2)"

// Does `x` belong in the left subtree of a node with branching bit `m`? That is, is `x / m` even.
inline fip extern zero-bit(^x : int, ^m : int) : bool
  c inline "kk_patricia_zero_bit(#1,#2,kk_context())"
  js inline "!$std_core_types._int_isodd($std_core_types._int_div(#1,#2))"

// The branching bit for two distinct prefixes: the lowest bit at which they differ.
fip fun branch-bit(p1 : int, p2 : int) : int
  val b = small-branch-bit(p1, p2)
  if b != 0 then b else lowest-bit(p1 - p2, 1)

// `branch-bit` of two small integers, or 0 where the backend has no fast path for them.
inline fip extern small-branch-bit(^p1 : int, ^p2 : int) : int
  c inline "kk_patricia_small_branch_bit(#1,#2,kk_context())"
  js inline "0"

// `scale` times the lowest set bit of `d != 0`, examining 32 bits per step so that `lo` fits an `:int64` for `ctz`.
fip fun lowest-bit(d : int, scale : int) : int
  val lo = d % 0x1_0000_0000
  if lo == 0 then lowest-bit((d / 0x1_0000_0000).pretend-decreasing, scale * 0x1_0000_0000)
  else scale * exp2(ctz(lo.int64))

// Does a node with branching bit `m1` have a shorter prefix (sit nearer the root) than one with `m2`?
fip fun shorter(m1 : int, m2 : int) : bool
  m1 < m2

// A key of a `Tip`, or the prefix of a `Bin`: either one locates the tree for `join`.
fip fun anchor(^t : tree<v>) : int
  match t
    Tip(k, _)       -> k
    Bin(p, _, _, _) -> p

// Join two trees whose ranges are disjoint: `p1` and `p2` are keys or prefixes
// from `t1` and `t2` that differ on a bit below both trees' branching bits.
fip(1) fun join(p1 : int, t1 : tree<v>, p2 : int, t2 : tree<v>) : tree<v>
  val m = branch-bit(p1, p2)
  val p = mask-prefix(p1, m)
  if zero-bit(p1, m) then Bin(p, m, t1, t2) else Bin(p, m, t2, t1)

// Build a node from possibly empty children, replacing it by the other child when one is empty.
inline fun bin(p : int, m : int, l : imap<v>, r : imap<v>) : imap<v>
  match l
    Empty -> r
    Tree(lt) -> match r
      Empty -> l
      Tree(rt) -> Tree(Bin(p, m, lt, rt))

// ----------------------------------------------------------------------------
// Queries
// ----------------------------------------------------------------------------

// The value stored under `key`, if any.
pub fun lookup(^t : imap<v>, key : int) : maybe<v>
  match t
    Empty -> Nothing
    Tree(s) -> s.lookup(key)

fun tree/lookup(^t : tree<v>, key : int) : maybe<v>
  match t
    Tip(k, v) -> if key == k then Just(v) else Nothing
    Bin(p, m, l, r) ->
      if nomatch(key, p, m) then Nothing
      elif zero-bit(key, m) then lookup(l, key)
      else lookup(r, key)

// Is `key` in the map?
pub fip fun member(^t : imap<v>, key : int) : bool
  match t
    Empty -> False
    Tree(s) -> s.member(key)

fip fun tree/member(^t : tree<v>, key : int) : bool
  match t
    Tip(k, _) -> key == k
    Bin(p, m, l, r) ->
      if nomatch(key, p, m) then False
      elif zero-bit(key, m) then member(l, key)
      else member(r, key)

// The number of entries in the map, in `O(n)` time.
pub fbip fun size(^t : imap<v>) : int
  match t
    Empty -> 0
    Tree(s) -> s.size

fbip fun tree/size(^t : tree<v>) : int
  match t
    Tip(_, _)       -> 1
    Bin(_, _, l, r) -> size(l) + size(r)

// ----------------------------------------------------------------------------
// Updates
//
// Every recursive call is in a constructor context, as in `Bin(p, m, insert-with(l, key, value, combine), r)`, so it compiles to a loop that writes each child pointer once.
// When the map is uniquely owned, every node on the path is reused in place.
// An update or removal may delete a `Tip`, and its parent must then be replaced by the sibling, which `Bin(p, m, remove(l, key), r)` cannot express.
// So `update` and `remove` look one level ahead: a `Bin` checks whether the child on the path is the `Tip` to delete and then returns the sibling itself, which keeps every recursive call in a constructor context.
// ----------------------------------------------------------------------------

// Store `value` under `key`, replacing any existing value.
pub fbip(2) fun insert(t : imap<v>, key : int, value : v) : imap<v>
  t.insert-with(key, value, keep-first)

// Store `value` under `key` unless `key` is already present, in which case the map is unchanged.
pub fbip(2) fun insert-new(t : imap<v>, key : int, value : v) : imap<v>
  t.insert-with(key, value, keep-second)

// Top-level combining functions: unlike a lambda, a reference to one allocates nothing, so `insert` and `insert-new` stay `fbip(2)`.
fbip fun keep-first(x : v, _ : v) : v
  x

fbip fun keep-second(_ : v, y : v) : v
  y

// Store `value` under `key`; if `key` is already present with value `old`, store `combine(value, old)` instead.
pub fbip(2) fun insert-with(t : imap<v>, key : int, value : v, ^combine : (v, v) -> e v) : e imap<v>
  match t
    Empty -> Tree(Tip(key, value))
    Tree(s) -> Tree(s.insert-with(key, value, combine))

fbip(2) fun tree/insert-with(t : tree<v>, key : int, value : v, ^combine : (v, v) -> e v) : e tree<v>
  match t
    Tip(k, v) ->
      if key == k then Tip(k, combine(value, v))
      else join(key, Tip(key, value), k, Tip(k, v))
    Bin(p, m, l, r) ->
      if nomatch(key, p, m) then join(key, Tip(key, value), p, Bin(p, m, l, r))
      elif zero-bit(key, m) then Bin(p, m, insert-with(l, key, value, combine), r)
      else Bin(p, m, l, insert-with(r, key, value, combine))

// Apply `f` to the value under `key` (`Nothing` if absent).
// The key is then set to the result if it is `Just`, and removed if it is `Nothing`.
pub fun update(t : imap<v>, key : int, ^f : maybe<v> -> e maybe<v>) : e imap<v>
  // Below the root, a `Tip` is reached only when it does not hold `key`.
  fun go(s)
    match s
      Bin(p, m, l, r) | !nomatch(key, p, m) ->
        if zero-bit(key, m) then
          match l
            Tip(k, v) | k == key -> match f(Just(v))
              Nothing   -> r
              Just(new) -> Bin(p, m, Tip(k, new), r)
            _ -> Bin(p, m, go(l), r)
        else
          match r
            Tip(k, v) | k == key -> match f(Just(v))
              Nothing   -> l
              Just(new) -> Bin(p, m, l, Tip(k, new))
            _ -> Bin(p, m, l, go(r))
      _ -> match f(Nothing)
        Nothing   -> s
        Just(new) -> join(key, Tip(key, new), s.anchor, s)
  match t
    Empty -> match f(Nothing)
      Nothing   -> t
      Just(new) -> Tree(Tip(key, new))
    Tree(Tip(k, v)) | k == key -> match f(Just(v))
      Nothing   -> Empty
      Just(new) -> Tree(Tip(k, new))
    Tree(s) -> Tree(go(s))

// Remove `key` from the map; the map is unchanged if `key` is absent.
pub fun remove(t : imap<v>, key : int) : imap<v>
  match t
    Empty -> t
    Tree(s) -> s.remove(key)

fun tree/remove(t : tree<v>, key : int) : imap<v>
  // Below the root, a `Tip` is reached only when it does not hold `key`.
  fun go(s : tree<v>) : tree<v>
    match s
      Bin(p, m, l, r) | !nomatch(key, p, m) ->
        if zero-bit(key, m) then
          match l
            Tip(k, _) | k == key -> r
            _ -> Bin(p, m, go(l), r)
        else
          match r
            Tip(k, _) | k == key -> l
            _ -> Bin(p, m, l, go(r))
      _ -> s
  match t
    Tip(k, _) | k == key -> Empty
    _ -> Tree(go(t))

// ----------------------------------------------------------------------------
// Traversals
// ----------------------------------------------------------------------------

// Apply `f` to every value. The shape is unchanged, so a uniquely owned map is mapped in place.
pub fun map(t : imap<v>, ^f : v -> e w) : e imap<w>
  match t
    Empty -> Empty
    Tree(s) -> Tree(s.map(f))

fun tree/map(t : tree<v>, ^f : v -> e w) : e tree<w>
  match t
    Tip(k, v)       -> Tip(k, f(v))
    Bin(p, m, l, r) -> Bin(p, m, map(l, f), map(r, f))

// Combine the entries with `f`, starting from `init`, in an unspecified order.
pub fun fold(^t : imap<v>, init : a, ^f : (a, int, v) -> e a) : e a
  match t
    Empty -> init
    Tree(s) -> s.fold(init, f)

fun tree/fold(^t : tree<v>, init : a, ^f : (a, int, v) -> e a) : e a
  match t
    Tip(k, v)       -> f(init, k, v)
    Bin(_, _, l, r) -> fold(r, fold(l, init, f), f)

// The entries of the map, in an unspecified order.
pub fun list(t : imap<v>) : list<(int, v)>
  t.fold([], fn(acc, k, v) Cons((k, v), acc))

// A map holding the given entries; a later entry for a key replaces an earlier one.
pub fun from-list(xs : list<(int, v)>) : imap<v>
  xs.foldl(empty, fn(acc, (k, v)) acc.insert(k, v))

// Show the entries, in an unspecified order.
pub fun show(t : imap<v>, ?v/show : v -> e string) : e string
  "{" ++ t.list.map(fn((k, v)) k.show ++ ": " ++ v.show).join(", ") ++ "}"

// ----------------------------------------------------------------------------
// Binary operations
//
// When the branching bit `m1` of `t1` is examined before the branching bit `m2` of `t2`, all keys of `t2` agree with `p2` below `m1`.
// So `p2` alone decides whether `t2` lies outside `t1` (`nomatch`) or under one of its children (`zero-bit`), and symmetrically.
// When both have the same branching bit and prefix, their children pair up; otherwise their ranges are disjoint.
// ----------------------------------------------------------------------------

// The union of two maps; for a key in both, the value from `t1` wins.
pub fun union(t1 : imap<v>, t2 : imap<v>) : imap<v>
  union-with(t1, t2, keep-first)

// The union of two maps; for a key in both, the value is `combine(v1, v2)`.
pub fun union-with(t1 : imap<v>, t2 : imap<v>, ^combine : (v, v) -> e v) : e imap<v>
  match t1
    Empty -> t2
    Tree(s1) -> match t2
      Empty -> t1
      Tree(s2) -> Tree(union-with(s1, s2, combine))

fun tree/union-with(t1 : tree<v>, t2 : tree<v>, ^combine : (v, v) -> e v) : e tree<v>
  match t1
    Tip(k, v) -> insert-with(t2, k, v, combine)
    Bin(p1, m1, l1, r1) -> match t2
      Tip(k, v) -> insert-with(t1, k, v, fn(v2, v1) combine(v1, v2))
      Bin(p2, m2, l2, r2) ->
        if shorter(m1, m2) then
          if nomatch(p2, p1, m1) then join(p1, t1, p2, t2)
          elif zero-bit(p2, m1) then Bin(p1, m1, union-with(l1, t2.pretend-decreasing, combine), r1)
          else Bin(p1, m1, l1, union-with(r1, t2.pretend-decreasing, combine))
        elif shorter(m2, m1) then
          if nomatch(p1, p2, m2) then join(p1, t1, p2, t2)
          elif zero-bit(p1, m2) then Bin(p2, m2, union-with(t1.pretend-decreasing, l2, combine), r2)
          else Bin(p2, m2, l2, union-with(t1.pretend-decreasing, r2, combine))
        elif p1 == p2 then
          Bin(p1, m1, union-with(l1, l2, combine), union-with(r1, r2, combine))
        else
          join(p1, t1, p2, t2)

// The entries of `t1` whose key is not in `t2`.
pub fun difference(t1 : imap<v>, t2 : imap<w>) : imap<v>
  match t1
    Empty -> t1
    Tree(s1) -> match t2
      Empty -> t1
      Tree(s2) -> difference(s1, s2)

fun tree/difference(t1 : tree<v>, t2 : tree<w>) : imap<v>
  match t1
    Tip(k, _) -> if t2.member(k) then Empty else Tree(t1)
    Bin(p1, m1, l1, r1) -> match t2
      Tip(k, _) -> t1.remove(k)
      Bin(p2, m2, l2, r2) ->
        if shorter(m1, m2) then
          if nomatch(p2, p1, m1) then Tree(t1)
          elif zero-bit(p2, m1) then bin(p1, m1, difference(l1, t2.pretend-decreasing), Tree(r1))
          else bin(p1, m1, Tree(l1), difference(r1, t2.pretend-decreasing))
        elif shorter(m2, m1) then
          if nomatch(p1, p2, m2) then Tree(t1)
          elif zero-bit(p1, m2) then difference(t1.pretend-decreasing, l2)
          else difference(t1.pretend-decreasing, r2)
        elif p1 == p2 then
          bin(p1, m1, difference(l1, l2), difference(r1, r2))
        else
          Tree(t1)

// ----------------------------------------------------------------------------
// Predicates
// ----------------------------------------------------------------------------

// Do the two maps have the same keys, with equal values?
// A map's shape depends only on its keys, never on the order in which they were inserted, so this compares shapes.
pub fun (==)(^t1 : imap<v>, ^t2 : imap<v>, ?(==) : (v, v) -> e bool) : e bool
  match t1
    Empty -> match t2
      Empty   -> True
      Tree(_) -> False
    Tree(s1) -> match t2
      Empty    -> False
      Tree(s2) -> s1 == s2

fun tree/(==)(^t1 : tree<v>, ^t2 : tree<v>, ?(==) : (v, v) -> e bool) : e bool
  match t1
    Tip(k1, v1) -> match t2
      Tip(k2, v2) -> k1 == k2 && v1 == v2
      _           -> False
    Bin(p1, m1, l1, r1) -> match t2
      Bin(p2, m2, l2, r2) -> p1 == p2 && m1 == m2 && l1 == l2 && r1 == r2
      _ -> False

// Do the two maps differ in a key or a value?
pub fun (!=)(^t1 : imap<v>, ^t2 : imap<v>, ?(==) : (v, v) -> e bool) : e bool
  !(t1 == t2)

// ----------------------------------------------------------------------------
// Validity
// ----------------------------------------------------------------------------

// Do the invariants in the module documentation hold?
// Every map built by this module satisfies them; this is for testing the module itself.
// It restates them with integer arithmetic, independently of the bit operations above.
pub fun is-valid(^t : imap<v>) : bool
  match t
    Empty -> True
    Tree(s) -> s.valid-under([])

// `path` holds `(p, m, in-left)` for every enclosing node, innermost first.
fun valid-under(^t : tree<v>, path : list<(int, int, bool)>) : bool
  match t
    Tip(k, _) -> path.all(fn((p, m, in-left)) fits(k, p, m, in-left))
    Bin(p, m, l, r) ->
      is-power-of-two(m)                                               // invariant 1
      && 0 <= p && p < m                                               // invariant 2
      && path.all(fn((_, pm, _)) pm < m)                               // branching bits increase from the root
      && l.valid-under(Cons((p, m, True), path))
      && r.valid-under(Cons((p, m, False), path))

// Does `x` agree with `p` below the bit `m` (invariant 3), and lie on the side of `m` given by `in-left` (invariant 4)?
fun fits(x : int, p : int, m : int, in-left : bool) : bool
  (x - p) % m == 0 && ((x - p) / m).is-even == in-left

fun is-power-of-two(n : int) : bool
  if n == 1 then True
  elif n <= 0 || n.is-odd then False
  else is-power-of-two((n / 2).pretend-decreasing)
