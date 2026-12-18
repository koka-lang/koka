/*---------------------------------------------------------------------------
  Copyright 2026, Microsoft Research Daan Leijen, Tim Whiting, Anton Lorenzen.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

/* Finite sets of `:int` values, as Patricia trees.

The implementation follows Okasaki and Gill, "Fast Mergeable Integer Maps" (1998), with these differences:

- Elements are unbounded integers, treated as two's complement bit strings (a negative number has infinitely many leading ones).
- The trees are _little-endian_: the root branches on the lowest bit at which any two elements differ.
- The bit operations are Euclidean `%` and `/` by powers of two, which the C backend computes with masks on small integers (`inline/patricia.h`).
  `branch-bit` finds the lowest set bit of a small difference as `d & -d`, and of a big one 32 bits at a time with `ctz`.
- The order in which `fold` and `list` visit the elements is not specified.

A big integer has no highest bit to start from, but any two distinct integers differ at a lowest bit, and rare large elements then end up near the leaves instead of lengthening every path.

A set is a `maybe` of a non-empty `tree`, so emptiness is decided once at the root and the tree operations never meet an empty subtree.
For every `Bin(p, m, l, r)`: `m` is a power of two (the branching bit); `0 <= p < m`; every element below it agrees with `p` on the bits below `m`; and elements of `l` have bit `m` clear and elements of `r` have it set.
So branching bits increase along every path, which bounds the depth of the tree by the number of bits in the largest element.
The recursive operations therefore use little stack.

A set's shape depends only on its elements, never on the order in which they were inserted, so `==` compares shapes.
*/
module std/data/iset

import std/core/undiv
import std/num/int64

extern import
  c header-file "inline/patricia.h"

// A non-empty Patricia tree.
type tree
  Tip(key : int)
  Bin(pre : int, msk : int, left : tree, right : tree)

// A finite set of `:int` values; `Empty` is the empty set.
abstract type iset
  Empty
  Tree(root : tree)

// The empty set.
pub val iset/empty = Empty

// Is the set empty?
pub fun iset/is-empty(t : iset) : bool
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

// Join two trees whose ranges are disjoint: `p1` and `p2` are elements or prefixes
// from `t1` and `t2` that differ on a bit below both trees' branching bits.
fip(1) fun join(p1 : int, t1 : tree, p2 : int, t2 : tree) : tree
  val m = branch-bit(p1, p2)
  val p = mask-prefix(p1, m)
  if zero-bit(p1, m) then Bin(p, m, t1, t2) else Bin(p, m, t2, t1)

// Build a node from possibly empty children, replacing it by the other child when one is empty.
inline fun bin(p : int, m : int, l : iset, r : iset) : iset
  match l
    Empty -> r
    Tree(lt) -> match r
      Empty  -> l
      Tree(rt) -> Tree(Bin(p, m, lt, rt))

// ----------------------------------------------------------------------------
// Queries
// ----------------------------------------------------------------------------

// Is `x` in the set?
pub fip fun member(^t : iset, x : int) : bool
  match t
    Empty -> False
    Tree(s) -> s.member(x)

fip fun tree/member(^t : tree, x : int) : bool
  match t
    Tip(y) -> x == y
    Bin(p, m, l, r) ->
      if nomatch(x, p, m) then False
      elif zero-bit(x, m) then member(l, x)
      else member(r, x)

// The number of elements in the set, in `O(n)` time.
pub fbip fun size(^t : iset) : int
  match t
    Empty -> 0
    Tree(s) -> s.size

fbip fun tree/size(^t : tree) : int
  match t
    Tip(_)          -> 1
    Bin(_, _, l, r) -> size(l) + size(r)

// ----------------------------------------------------------------------------
// Updates
//
// The recursive call of `insert` is in a constructor context, so it compiles to a loop that writes each child pointer once.
// A removal may delete a `Tip`, and its parent must then be replaced by the sibling, which `Bin(p, m, remove(l, x), r)` cannot express.
// So `remove` looks one level ahead: a `Bin` checks whether the child on the path is the `Tip` to delete and then returns the sibling itself, which keeps every recursive call in a constructor context.
// When the set is uniquely owned, every node on the path is reused in place.
// ----------------------------------------------------------------------------

// Add `x` to the set.
pub fip(2) fun insert(t : iset, x : int) : iset
  match t
    Empty -> Tree(Tip(x))
    Tree(s) -> Tree(s.insert(x))

fip(2) fun tree/insert(t : tree, x : int) : tree
  match t
    Tip(y) ->
      if x == y then Tip(y)
      else join(x, Tip(x), y, Tip(y))
    Bin(p, m, l, r) ->
      if nomatch(x, p, m) then join(x, Tip(x), p, Bin(p, m, l, r))
      elif zero-bit(x, m) then Bin(p, m, insert(l, x), r)
      else Bin(p, m, l, insert(r, x))

// Remove `x` from the set; the set is unchanged if `x` is absent.
pub fun remove(t : iset, x : int) : iset
  match t
    Empty -> t
    Tree(s) -> s.remove(x)

fun tree/remove(t : tree, x : int) : iset
  // Below the root, a `Tip` is reached only when it does not hold `x`.
  fun go(s : tree) : tree
    match s
      Bin(p, m, l, r) | !nomatch(x, p, m) ->
        if zero-bit(x, m) then
          match l
            Tip(y) | x == y -> r
            _ -> Bin(p, m, go(l), r)
        else
          match r
            Tip(y) | x == y -> l
            _ -> Bin(p, m, l, go(r))
      _ -> s
  match t
    Tip(y) | x == y -> Empty
    _ -> Tree(go(t))

// ----------------------------------------------------------------------------
// Traversals
// ----------------------------------------------------------------------------

// Combine the elements with `f`, starting from `init`, in an unspecified order.
pub fun fold(^t : iset, init : a, ^f : (a, int) -> e a) : e a
  match t
    Empty -> init
    Tree(s) -> s.fold(init, f)

fun tree/fold(^t : tree, init : a, ^f : (a, int) -> e a) : e a
  match t
    Tip(x)          -> f(init, x)
    Bin(_, _, l, r) -> fold(r, fold(l, init, f), f)

// The elements of the set, in an unspecified order.
pub fun list(t : iset) : list<int>
  t.fold([], fn(acc, x) Cons(x, acc))

// The set of the given elements.
pub fun from-list(xs : list<int>) : iset
  xs.foldl(empty, insert)

// Show the elements, in an unspecified order.
pub fun show(t : iset) : string
  "{" ++ t.list.map(show).join(", ") ++ "}"

// ----------------------------------------------------------------------------
// Binary operations
//
// When the branching bit `m1` of `t1` is examined before the branching bit `m2` of `t2`, all elements of `t2` agree with `p2` below `m1`.
// So `p2` alone decides whether `t2` lies outside `t1` (`nomatch`) or under one of its children (`zero-bit`), and symmetrically.
// When both have the same branching bit and prefix, their children pair up; otherwise their ranges are disjoint.
// ----------------------------------------------------------------------------

// The elements in either set.
pub fun union(t1 : iset, t2 : iset) : iset
  match t1
    Empty  -> t2
    Tree(s1) -> match t2
      Empty  -> t1
      Tree(s2) -> Tree(union(s1, s2))

fun tree/union(t1 : tree, t2 : tree) : tree
  match t1
    Tip(x) -> t2.insert(x)
    Bin(p1, m1, l1, r1) -> match t2
      Tip(x) -> t1.insert(x)
      Bin(p2, m2, l2, r2) ->
        if shorter(m1, m2) then
          if nomatch(p2, p1, m1) then join(p1, t1, p2, t2)
          elif zero-bit(p2, m1) then Bin(p1, m1, union(l1, t2.pretend-decreasing), r1)
          else Bin(p1, m1, l1, union(r1, t2.pretend-decreasing))
        elif shorter(m2, m1) then
          if nomatch(p1, p2, m2) then join(p1, t1, p2, t2)
          elif zero-bit(p1, m2) then Bin(p2, m2, union(t1.pretend-decreasing, l2), r2)
          else Bin(p2, m2, l2, union(t1.pretend-decreasing, r2))
        elif p1 == p2 then
          Bin(p1, m1, union(l1, l2), union(r1, r2))
        else
          join(p1, t1, p2, t2)

// The elements in both sets.
pub fun intersection(t1 : iset, t2 : iset) : iset
  match t1
    Empty  -> t1
    Tree(s1) -> match t2
      Empty  -> t2
      Tree(s2) -> intersection(s1, s2)

fun tree/intersection(t1 : tree, t2 : tree) : iset
  match t1
    Tip(x) -> if t2.member(x) then Tree(t1) else Empty
    Bin(p1, m1, l1, r1) -> match t2
      Tip(x) -> if t1.member(x) then Tree(t2) else Empty
      Bin(p2, m2, l2, r2) ->
        if shorter(m1, m2) then
          if nomatch(p2, p1, m1) then Empty
          elif zero-bit(p2, m1) then intersection(l1, t2.pretend-decreasing)
          else intersection(r1, t2.pretend-decreasing)
        elif shorter(m2, m1) then
          if nomatch(p1, p2, m2) then Empty
          elif zero-bit(p1, m2) then intersection(t1.pretend-decreasing, l2)
          else intersection(t1.pretend-decreasing, r2)
        elif p1 == p2 then
          bin(p1, m1, intersection(l1, l2), intersection(r1, r2))
        else
          Empty

// The elements of `t1` that are not in `t2`.
pub fun difference(t1 : iset, t2 : iset) : iset
  match t1
    Empty  -> t1
    Tree(s1) -> match t2
      Empty  -> t1
      Tree(s2) -> difference(s1, s2)

fun tree/difference(t1 : tree, t2 : tree) : iset
  match t1
    Tip(x) -> if t2.member(x) then Empty else Tree(t1)
    Bin(p1, m1, l1, r1) -> match t2
      Tip(x) -> t1.remove(x)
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

// Do the two sets have the same elements?
pub fun (==)(^t1 : iset, ^t2 : iset) : bool
  match t1
    Empty  -> match t2
      Empty  -> True
      Tree(_) -> False
    Tree(s1) -> match t2
      Empty  -> False
      Tree(s2) -> s1 == s2

fun tree/(==)(^t1 : tree, ^t2 : tree) : bool
  match t1
    Tip(x) -> match t2
      Tip(y) -> x == y
      _      -> False
    Bin(p1, m1, l1, r1) -> match t2
      Bin(p2, m2, l2, r2) -> p1 == p2 && m1 == m2 && l1 == l2 && r1 == r2
      _ -> False

// Do the two sets differ?
pub fun (!=)(^t1 : iset, ^t2 : iset) : bool
  !(t1 == t2)

// Is every element of `t1` also in `t2`?
pub fun is-subset-of(^t1 : iset, ^t2 : iset) : bool
  match t1
    Empty  -> True
    Tree(s1) -> match t2
      Empty  -> False
      Tree(s2) -> s1.is-subset-of(s2)

fun tree/is-subset-of(^t1 : tree, ^t2 : tree) : bool
  match t1
    Tip(x) -> t2.member(x)
    Bin(p1, m1, l1, r1) -> match t2
      Bin(p2, m2, l2, r2) ->
        if shorter(m1, m2) then False  // `t1` has elements on both sides of `m1`, while all of `t2` agree on it
        elif shorter(m2, m1) then      // `t1` must lie under one child of `t2`
          if nomatch(p1, p2, m2) then False
          elif zero-bit(p1, m2) then is-subset-of(t1, l2)
          else is-subset-of(t1, r2)
        else p1 == p2 && is-subset-of(l1, l2) && is-subset-of(r1, r2)
      _ -> False                       // a `Bin` has at least two elements

// Do the two sets have no element in common?
pub fun disjoint(^t1 : iset, ^t2 : iset) : bool
  match t1
    Empty  -> True
    Tree(s1) -> match t2
      Empty  -> True
      Tree(s2) -> s1.disjoint(s2)

fun tree/disjoint(^t1 : tree, ^t2 : tree) : bool
  match t1
    Tip(x) -> !t2.member(x)
    Bin(p1, m1, l1, r1) -> match t2
      Tip(x) -> !t1.member(x)
      Bin(p2, m2, l2, r2) ->
        if shorter(m1, m2) then
          if nomatch(p2, p1, m1) then True
          elif zero-bit(p2, m1) then disjoint(l1, t2)
          else disjoint(r1, t2)
        elif shorter(m2, m1) then
          if nomatch(p1, p2, m2) then True
          elif zero-bit(p1, m2) then disjoint(t1, l2)
          else disjoint(t1, r2)
        elif p1 == p2 then
          disjoint(l1, l2) && disjoint(r1, r2)
        else
          True

// ----------------------------------------------------------------------------
// Validity
// ----------------------------------------------------------------------------

// Do the invariants in the module documentation hold?
// Every set built by this module satisfies them; this is for testing the module itself.
// It restates them with integer arithmetic, independently of the bit operations above.
pub fun is-valid(^t : iset) : bool
  match t
    Empty -> True
    Tree(s) -> s.valid-under([])

// `path` holds `(p, m, in-left)` for every enclosing node, innermost first.
fun valid-under(^t : tree, path : list<(int, int, bool)>) : bool
  match t
    Tip(k) -> path.all(fn((p, m, in-left)) fits(k, p, m, in-left))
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
