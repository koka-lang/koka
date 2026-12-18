// Candidate set operations on the red-black trees of std/data/rbtree, for set-bench.kk.
// Each approach has its own qualifier:
//   i/  insert or look up the elements of one set in the other, one at a time, as std/data/set does;
//   m/  merge the in-order lists and rebuild a balanced tree in O(n);
//   j/  split and join for every operation;
//   s/  split and join for union, inserting a lone node directly instead of splitting around it;
//   n/  narrowing walks for intersection, difference and subset that only read the second set;
//   o/, p/  subset by one comparison per step.
// The heat map's "join" is j/; its "new" is s/union, n/intersection, n/difference and p/is-subset-of.
module set-variants
import std/core/undiv

pub type color
  Red
  Black

pub type rbtree<k,v>
  Leaf
  Node(color : color, left : rbtree<k,v>, key : k, value : v, right : rbtree<k,v>)

pub type root<k,v>
  Root(color : color, left : rbtree<k,v>, key : k, value : v, right : rbtree<k,v>)

pub type zipper<k,v>
  ZNodeR(color : color, lchild : rbtree<k,v>, key : k, value : v, zip : zipper<k,v>)
  ZNodeL(color : color, zip : zipper<k,v>, key : k, value : v, rchild : rbtree<k,v>)
  Done

inline fip fun set-black(t : rbtree<k,v>) : rbtree<k,v>
  match t
    Node(_, l, x, v, r) -> Node(Black, l, x, v, r)
    Leaf -> Leaf

inline fip fun tree/is-red(^t : rbtree<k,v>) : bool
  match t
    Node(Red) -> True
    _ -> False

inline fip fun to-node(root : root<k,v>) : rbtree<k,v>
  match root
    Root(c, l, k, v, r) -> Node(c, l, k, v, r)

fip fun rebuild(z : zipper<k,v>, t : rbtree<k,v>) : rbtree<k,v>
  match z
    ZNodeR(c, l, k, v, z1) -> rebuild(z1, Node(c, l, k, v, t))
    ZNodeL(c, z1, k, v, r) -> rebuild(z1, Node(c, t, k, v, r))
    Done -> t.set-black

fip fun balance(z : zipper<k,v>, t : root<k,v>) : rbtree<k,v>
  match z
    ZNodeR(Red, l1, k1, v1, z1) -> match z1
      ZNodeR(_, l2, k2, v2, z2) ->
        if is-red(l2) then balance(z2, Root(Red, l2.set-black, k2, v2, Node(Black, l1, k1, v1, t.to-node)))
        else rebuild(z2, Node(Black, Node(Red, l2, k2, v2, l1), k1, v1, t.to-node))
      ZNodeL(_, z2, k2, v2, r2) ->
        if is-red(r2) then balance(z2, Root(Red, Node(Black, l1, k1, v1, t.to-node), k2, v2, r2.set-black))
        else match t
          Root(_, l, k, v, r) -> rebuild(z2, Node(Black, Node(Red, l1, k1, v1, l), k, v, Node(Red, r, k2, v2, r2)))
      Done -> Node(Black, l1, k1, v1, t.to-node)
    ZNodeL(Red, z1, k1, v1, r1) -> match z1
      ZNodeL(_, z2, k2, v2, r2) ->
        if is-red(r2) then balance(z2, Root(Red, Node(Black, t.to-node, k1, v1, r1), k2, v2, r2.set-black))
        else rebuild(z2, Node(Black, t.to-node, k1, v1, Node(Red, r1, k2, v2, r2)))
      ZNodeR(_, l2, k2, v2, z2) ->
        if is-red(l2) then balance(z2, Root(Red, l2.set-black, k2, v2, Node(Black, t.to-node, k1, v1, r1)))
        else match t
          Root(_, l, k, v, r) -> rebuild(z2, Node(Black, Node(Red, l2, k2, v2, l), k, v, Node(Red, r, k1, v1, r1)))
      Done -> Node(Black, t.to-node, k1, v1, r1)
    z -> rebuild(z, t.to-node)

pub fbip(1) fun o2/insert(t : rbtree<k,v>, key : k, value : v, z : zipper<k,v>, ^?order2 : (k,k) -> e order2<k>) : e rbtree<k,v>
  match t
    Node(c, l, kx, vx, r) ->
      match order2(key, kx)
        Lt2(ki, kj) -> o2/insert(l, ki, value, ZNodeL(c, z, kj, vx, r))
        Gt2(kj, ki) -> o2/insert(r, ki, value, ZNodeR(c, l, kj, vx, z))
        Eq2(ki)     -> rebuild(z, Node(c, l, ki, value, r))
    Leaf -> balance(z, Root(Red, Leaf, key, value, Leaf))

pub fun cmp/insert(t : rbtree<k,v>, key : k, value : v, z : zipper<k,v>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  match t
    Node(c, l, kx, vx, r) ->
      match cmp(key, kx)
        Lt -> cmp/insert(l, key, value, ZNodeL(c, z, kx, vx, r))
        Gt -> cmp/insert(r, key, value, ZNodeR(c, l, kx, vx, z))
        Eq -> rebuild(z, Node(c, l, key, value, r))
    Leaf -> balance(z, Root(Red, Leaf, key, value, Leaf))

pub fun lookup(^t : rbtree<k,v>, ^key : k, ^?cmp : (k,k) -> e order) : e maybe<v>
  match t
    Leaf -> Nothing
    Node(_, l, kx, v, r) -> match cmp(key, kx)
      Lt -> lookup(l, key)
      Gt -> lookup(r, key)
      Eq -> Just(v)

// Okasaki-style recursive insertion, as in the artifact's rb-rec.
fip fun balance-left(root : root<k,v>) : rbtree<k,v>
  match root
    Root(_, l, k, v, r) -> match l
      Node(_, Node(Red, lx, kx, vx, rx), ky, vy, ry) -> Node(Red, Node(Black, lx, kx, vx, rx), ky, vy, Node(Black, ry, k, v, r))
      Node(_, ly, ky, vy, Node(Red, lx, kx, vx, rx)) -> Node(Red, Node(Black, ly, ky, vy, lx), kx, vx, Node(Black, rx, k, v, r))
      Node(_, lx, kx, vx, rx) -> Node(Black, Node(Red, lx, kx, vx, rx), k, v, r)
      Leaf -> Node(Black, Leaf, k, v, r)

fip fun balance-right(root : root<k,v>) : rbtree<k,v>
  match root
    Root(_, l, k, v, r) -> match r
      Node(_, Node(Red, lx, kx, vx, rx), ky, vy, ry) -> Node(Red, Node(Black, l, k, v, lx), kx, vx, Node(Black, rx, ky, vy, ry))
      Node(_, lx, kx, vx, Node(Red, ly, ky, vy, ry)) -> Node(Red, Node(Black, l, k, v, lx), kx, vx, Node(Black, ly, ky, vy, ry))
      Node(_, lx, kx, vx, rx) -> Node(Black, l, k, v, Node(Red, lx, kx, vx, rx))
      Leaf -> Node(Black, l, k, v, Leaf)

fun ins(t : rbtree<k,v>, key : k, value : v, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  match t
    Node(Red, l, kx, vx, r) -> match cmp(key, kx)
      Lt -> Node(Red, ins(l, key, value), kx, vx, r)
      Gt -> Node(Red, l, kx, vx, ins(r, key, value))
      Eq -> Node(Red, l, key, value, r)
    Node(Black, l, kx, vx, r) -> match cmp(key, kx)
      Lt -> if is-red(l) then balance-left(Root(Black, ins(l, key, value), kx, vx, r)) else Node(Black, ins(l, key, value), kx, vx, r)
      Gt -> if is-red(r) then balance-right(Root(Black, l, kx, vx, ins(r, key, value))) else Node(Black, l, kx, vx, ins(r, key, value))
      Eq -> Node(Black, l, key, value, r)
    Leaf -> Node(Red, Leaf, key, value, Leaf)

pub fun rec/insert(t : rbtree<k,v>, key : k, value : v, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  ins(t, key, value).set-black

// ----------------------------------------------------------------------------
// Shared helpers
// ----------------------------------------------------------------------------

pub fun keys(t : rbtree<k,v>) : list<k>
  fun go(u : rbtree<k,v>, acc : list<k>) : list<k>
    match u
      Leaf -> acc
      Node(_, l, k, _, r) -> go(l, Cons(k, go(r, acc)))
  go(t, [])

pub fun entries(t : rbtree<k,v>) : list<(k,v)>
  fun go(u : rbtree<k,v>, acc : list<(k,v)>) : list<(k,v)>
    match u
      Leaf -> acc
      Node(_, l, k, v, r) -> go(l, Cons((k, v), go(r, acc)))
  go(t, [])

pub fun member(^t : rbtree<k,v>, ^key : k, ^?cmp : (k,k) -> e order) : e bool
  match t
    Leaf -> False
    Node(_, l, kx, _, r) -> match cmp(key, kx)
      Lt -> member(l, key)
      Gt -> member(r, key)
      Eq -> True

fun black-height-check(^t : rbtree<k,v>) : maybe<int>
  match t
    Leaf -> Just(0)
    Node(c, l, _, _, r) ->
      if c.is-red && (l.is-red || r.is-red) then Nothing
      else match (l.black-height-check, r.black-height-check)
        (Just(hl), Just(hr)) | hl == hr -> Just(if c.is-red then hl else hl + 1)
        _ -> Nothing

fun is-ascending(ks : list<k>, ^?cmp : (k,k) -> e order) : e bool
  match ks
    Cons(a, rest as Cons(b, _)) -> cmp(a, b).is-lt && rest.is-ascending
    _ -> True

pub fun is-valid(^t : rbtree<k,v>, ^?cmp : (k,k) -> e order) : e bool
  !t.is-red && t.black-height-check.is-just && t.keys.is-ascending

// ----------------------------------------------------------------------------
// m/: merge the in-order lists, then build a balanced tree in O(n)
// ----------------------------------------------------------------------------

// Builds a tree from `n` entries in strictly increasing key order.
// Halving makes every leaf lie at depth `full` or `full + 1`, where `full = floor(log2(n + 1))`;
// the nodes below depth `full` are red and the rest black, so every path has `full` black nodes and no red node has a red child.
pub fun from-ascending(xs : list<(k,v)>, n : int) : rbtree<k,v>
  fun levels(m : int, acc : int) : int
    if m <= 1 then acc else levels((m / 2).pretend-decreasing, acc + 1)
  val full = levels(n + 1, 0)
  fun build(m : int, depth : int, ys : list<(k,v)>) : (rbtree<k,v>, list<(k,v)>)
    if m <= 0 then (Leaf, ys) else
      val ml = (m - 1) / 2
      val (l, ys1) = build(ml.pretend-decreasing, depth + 1, ys)
      match ys1
        Cons((k, v), ys2) ->
          val (r, ys3) = build((m - 1 - ml).pretend-decreasing, depth + 1, ys2)
          (Node(if depth >= full then Red else Black, l, k, v, r), ys3)
        Nil -> (l, ys1)
  build(n, 0, xs).fst

fun merge-union(xs : list<(k,v)>, ys : list<(k,v)>, ^?cmp : (k,k) -> e order) : e list<(k,v)>
  match xs
    Nil -> ys
    Cons(x, xx) -> match ys
      Nil -> xs
      Cons(y, yy) -> match cmp(x.fst, y.fst)
        Lt -> Cons(x, merge-union(xx, ys))
        Gt -> Cons(y, merge-union(xs, yy))
        Eq -> Cons(x, merge-union(xx, yy))

fun merge-inter(xs : list<(k,v)>, ys : list<(k,w)>, ^?cmp : (k,k) -> e order) : e list<(k,v)>
  match xs
    Nil -> Nil
    Cons(x, xx) -> match ys
      Nil -> Nil
      Cons(y, yy) -> match cmp(x.fst, y.fst)
        Lt -> merge-inter(xx, ys)
        Gt -> merge-inter(xs, yy)
        Eq -> Cons(x, merge-inter(xx, yy))

fun merge-diff(xs : list<(k,v)>, ys : list<(k,w)>, ^?cmp : (k,k) -> e order) : e list<(k,v)>
  match xs
    Nil -> Nil
    Cons(x, xx) -> match ys
      Nil -> xs
      Cons(y, yy) -> match cmp(x.fst, y.fst)
        Lt -> Cons(x, merge-diff(xx, ys))
        Gt -> merge-diff(xs, yy)
        Eq -> merge-diff(xx, yy)

fun merge-subset(xs : list<k>, ys : list<k>, ^?cmp : (k,k) -> e order) : e bool
  match xs
    Nil -> True
    Cons(x, xx) -> match ys
      Nil -> False
      Cons(y, yy) -> match cmp(x, y)
        Lt -> False
        Gt -> merge-subset(xs, yy)
        Eq -> merge-subset(xx, yy)

pub fun m/union(t1 : rbtree<k,v>, t2 : rbtree<k,v>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  val xs = merge-union(t1.entries, t2.entries)
  from-ascending(xs, xs.length)

pub fun m/intersection(t1 : rbtree<k,v>, t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  val xs = merge-inter(t1.entries, t2.entries)
  from-ascending(xs, xs.length)

pub fun m/difference(t1 : rbtree<k,v>, t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  val xs = merge-diff(t1.entries, t2.entries)
  from-ascending(xs, xs.length)

pub fun m/is-subset-of(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  merge-subset(t1.keys, t2.keys)

// ----------------------------------------------------------------------------
// j/: split and join (Blelloch, Ferizovic, and Sun, "Just Join for Parallel Ordered Sets", SPAA 2016)
//
// Black heights count the black nodes on a path, not the leaf; they are passed along instead of recomputed, since a node's children have height `h - 1` below a black node and `h` below a red one.
// Inside these functions a root may be red; the public operations make it black.
// ----------------------------------------------------------------------------

pub fun bh(^t : rbtree<k,v>) : int
  match t
    Leaf -> 0
    Node(c, l, _, _, _) -> if c.is-black then l.bh + 1 else l.bh

inline fip fun child-height(c : color, h : int) : int
  if c.is-black then h - 1 else h

// Joins `l < k < r` where `hl > hr`, down the right spine of `l`; the result has height `hl`, and may have a red root with a red right child.
fbip(1) fun join-right(l : rbtree<k,v>, hl : int, k : k, v : v, r : rbtree<k,v>, hr : int) : rbtree<k,v>
  match l
    Node(c, a, kx, vx, b) | hl != hr || c.is-red ->
      val t = join-right(b, child-height(c, hl), k, v, r, hr)
      if c.is-red then Node(Red, a, kx, vx, t)
      else match t
        Node(Red, b1, k1, v1, Node(Red, c1, k2, v2, d1)) -> Node(Red, Node(Black, a, kx, vx, b1), k1, v1, Node(Black, c1, k2, v2, d1))
        t' -> Node(Black, a, kx, vx, t')
    l' -> Node(Red, l', k, v, r)

fbip(1) fun join-left(l : rbtree<k,v>, hl : int, k : k, v : v, r : rbtree<k,v>, hr : int) : rbtree<k,v>
  match r
    Node(c, a, kx, vx, b) | hl != hr || c.is-red ->
      val t = join-left(l, hl, k, v, a, child-height(c, hr))
      if c.is-red then Node(Red, t, kx, vx, b)
      else match t
        Node(Red, Node(Red, a1, k1, v1, b1), k2, v2, c1) -> Node(Red, Node(Black, a1, k1, v1, b1), k2, v2, Node(Black, c1, kx, vx, b))
        t' -> Node(Black, t', kx, vx, b)
    r' -> Node(Red, l, k, v, r')

// Joins `l < k < r` into one tree, with its height.
fbip(1) fun join(l : rbtree<k,v>, hl : int, k : k, v : v, r : rbtree<k,v>, hr : int) : (rbtree<k,v>, int)
  if hl > hr then match join-right(l, hl, k, v, r, hr)
    Node(Red, a, kx, vx, b as Node(Red)) -> (Node(Black, a, kx, vx, b), hl + 1)
    t -> (t, hl)
  elif hr > hl then match join-left(l, hl, k, v, r, hr)
    Node(Red, a as Node(Red), kx, vx, b) -> (Node(Black, a, kx, vx, b), hr + 1)
    t -> (t, hr)
  elif !l.is-red && !r.is-red then (Node(Red, l, k, v, r), hl)
  else (Node(Black, l, k, v, r), hl + 1)

// Removes the last entry of the node `c, a, kx, vx, b` of height `h`, returning the rest with its height.
fbip(2) fun split-last(c : color, a : rbtree<k,v>, kx : k, vx : v, b : rbtree<k,v>, h : int) : (rbtree<k,v>, int, k, v)
  match b
    Node(cb, ba, bk, bv, bb) ->
      val (b', hb', km, vm) = split-last(cb, ba, bk, bv, bb, child-height(c, h))
      val (t, ht) = join(a, child-height(c, h), kx, vx, b', hb')
      (t, ht, km, vm)
    Leaf -> (a, child-height(c, h), kx, vx)

// Joins `l < r`.
fbip(2) fun join2(l : rbtree<k,v>, hl : int, r : rbtree<k,v>, hr : int) : (rbtree<k,v>, int)
  match l
    Node(c, a, kx, vx, b) ->
      val (l', hl', km, vm) = split-last(c, a, kx, vx, b, hl)
      join(l', hl', km, vm, r, hr)
    Leaf -> (r, hr)

value struct parts<k,v>
  lt : rbtree<k,v>
  hlt : int
  found : maybe<v>
  gt : rbtree<k,v>
  hgt : int

// Splits `t` of height `h` into the entries below `key`, the value at `key`, and the entries above it.
fun split(t : rbtree<k,v>, h : int, ^key : k, ^?cmp : (k,k) -> e order) : e parts<k,v>
  match t
    Node(c, a, kx, vx, b) ->
      val hc = child-height(c, h)
      match cmp(key, kx)
        Eq -> Parts(a, hc, Just(vx), b, hc)
        Lt -> match split(a, hc, key)
          Parts(ll, hll, m, lr, hlr) ->
            val (r, hr) = join(lr, hlr, kx, vx, b, hc)
            Parts(ll, hll, m, r, hr)
        Gt -> match split(b, hc, key)
          Parts(rl, hrl, m, rr, hrr) ->
            val (l, hl) = join(a, hc, kx, vx, rl, hrl)
            Parts(l, hl, m, rr, hrr)
    Leaf -> Parts(Leaf, 0, Nothing, Leaf, 0)

fun union-h(t1 : rbtree<k,v>, h1 : int, t2 : rbtree<k,v>, h2 : int, ^?cmp : (k,k) -> e order) : e (rbtree<k,v>, int)
  match t1
    Leaf -> (t2, h2)
    Node(c, l1, k, v, r1) -> match t2
      Leaf -> (Node(c, l1, k, v, r1), h1)
      _ -> match split(t2, h2, k)
        Parts(l2, hl2, _, r2, hr2) ->
          val (l, hl) = union-h(l1, child-height(c, h1), l2, hl2)
          val (r, hr) = union-h(r1, child-height(c, h1), r2, hr2)
          join(l, hl, k, v, r, hr)

fun inter-h(t1 : rbtree<k,v>, h1 : int, t2 : rbtree<k,w>, h2 : int, ^?cmp : (k,k) -> e order) : e (rbtree<k,v>, int)
  match t1
    Leaf -> (Leaf, 0)
    Node(c, l1, k, v, r1) -> match t2
      Leaf -> (Leaf, 0)
      _ -> match split(t2, h2, k)
        Parts(l2, hl2, m, r2, hr2) ->
          val (l, hl) = inter-h(l1, child-height(c, h1), l2, hl2)
          val (r, hr) = inter-h(r1, child-height(c, h1), r2, hr2)
          if m.is-just then join(l, hl, k, v, r, hr) else join2(l, hl, r, hr)

fun diff-h(t1 : rbtree<k,v>, h1 : int, t2 : rbtree<k,w>, h2 : int, ^?cmp : (k,k) -> e order) : e (rbtree<k,v>, int)
  match t1
    Leaf -> (Leaf, 0)
    Node(c, l1, k, v, r1) -> match t2
      Leaf -> (Node(c, l1, k, v, r1), h1)
      _ -> match split(t2, h2, k)
        Parts(l2, hl2, m, r2, hr2) ->
          val (l, hl) = diff-h(l1, child-height(c, h1), l2, hl2)
          val (r, hr) = diff-h(r1, child-height(c, h1), r2, hr2)
          if m.is-just then join2(l, hl, r, hr) else join(l, hl, k, v, r, hr)

fun subset-h(t1 : rbtree<k,v>, t2 : rbtree<k,w>, h2 : int, ^?cmp : (k,k) -> e order) : e bool
  match t1
    Leaf -> True
    Node(_, l1, k, _, r1) -> match t2
      Leaf -> False
      _ -> match split(t2, h2, k)
        Parts(l2, hl2, m, r2, hr2) -> m.is-just && subset-h(l1, l2, hl2) && subset-h(r1, r2, hr2)

pub fun j/union(t1 : rbtree<k,v>, t2 : rbtree<k,v>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  union-h(t1, t1.bh, t2, t2.bh).fst.set-black

pub fun j/intersection(t1 : rbtree<k,v>, t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  inter-h(t1, t1.bh, t2, t2.bh).fst.set-black

pub fun j/difference(t1 : rbtree<k,v>, t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  diff-h(t1, t1.bh, t2, t2.bh).fst.set-black

pub fun j/is-subset-of(t1 : rbtree<k,v>, t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  subset-h(t1, t2, t2.bh)

// ----------------------------------------------------------------------------
// i/: one element at a time, as std/data/set
// ----------------------------------------------------------------------------

pub fun i/union(t1 : rbtree<k,v>, t2 : rbtree<k,v>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  t2.entries.foldl(t1, fn(acc, (k, v)) if acc.member(k) then acc else cmp/insert(acc, k, v, Done))

pub fun i/intersection(t1 : rbtree<k,v>, t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  t1.entries.foldl(Leaf, fn(acc, (k, v)) if t2.member(k) then cmp/insert(acc, k, v, Done) else acc)

pub fun i/is-subset-of(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  t1.keys.all(fn(k) t2.member(k))

pub fun j/insert(t : rbtree<k,v>, key : k, value : v, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  match split(t, t.bh, key)
    Parts(l, hl, _, r, hr) -> join(l, hl, key, value, r, hr).fst.set-black

pub fun j/remove(t : rbtree<k,v>, key : k, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  match split(t, t.bh, key)
    Parts(l, hl, _, r, hr) -> join2(l, hl, r, hr).fst.set-black

// ----------------------------------------------------------------------------
// n/: walk `t1`, reading `t2` without splitting it
//
// The recursion carries the open key range `(lo, hi)` of the current subtree of `t1`, and the smallest subtree of `t2` that holds every key of `t2` in that range.
// So `t2` is only read, never copied, and an empty range in `t2` settles a whole subtree of `t1` at once.
// ----------------------------------------------------------------------------

// The smallest subtree of `t` holding every key of `t` that is above `lo` and below `hi`.
fun narrow(^t : rbtree<k,w>, ^lo : maybe<k>, ^hi : maybe<k>, ^?cmp : (k,k) -> e order) : e rbtree<k,w>
  match t
    Node(_, a, x, _, b) ->
      val below-hi = match hi { Just(h) -> cmp(x, h).is-lt; Nothing -> True }
      if !below-hi then narrow(a, lo, hi)
      else
        val above-lo = match lo { Just(l) -> cmp(x, l).is-gt; Nothing -> True }
        if !above-lo then narrow(b, lo, hi) else t
    Leaf -> t

fun inter-n(t1 : rbtree<k,v>, h1 : int, ^t2 : rbtree<k,w>, lo : maybe<k>, hi : maybe<k>, ^?cmp : (k,k) -> e order) : e (rbtree<k,v>, int)
  match t2
    Leaf -> (Leaf, 0)
    _ -> match t1
      Leaf -> (Leaf, 0)
      Node(c, l1, k, v, r1) ->
        val found = t2.member(k)
        val (l, hl) = inter-n(l1, child-height(c, h1), narrow(t2, lo, Just(k)), lo, Just(k))
        val (r, hr) = inter-n(r1, child-height(c, h1), narrow(t2, Just(k), hi), Just(k), hi)
        if found then join(l, hl, k, v, r, hr) else join2(l, hl, r, hr)

fun diff-n(t1 : rbtree<k,v>, h1 : int, ^t2 : rbtree<k,w>, lo : maybe<k>, hi : maybe<k>, ^?cmp : (k,k) -> e order) : e (rbtree<k,v>, int)
  match t2
    Leaf -> (t1, h1)
    _ -> match t1
      Leaf -> (Leaf, 0)
      Node(c, l1, k, v, r1) ->
        val found = t2.member(k)
        val (l, hl) = diff-n(l1, child-height(c, h1), narrow(t2, lo, Just(k)), lo, Just(k))
        val (r, hr) = diff-n(r1, child-height(c, h1), narrow(t2, Just(k), hi), Just(k), hi)
        if found then join2(l, hl, r, hr) else join(l, hl, k, v, r, hr)

fun subset-n(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, lo : maybe<k>, hi : maybe<k>, ^?cmp : (k,k) -> e order) : e bool
  match t1
    Leaf -> True
    Node(_, l1, k, _, r1) -> match t2
      Leaf -> False
      _ -> t2.member(k) && subset-n(l1, narrow(t2, lo, Just(k)), lo, Just(k)) && subset-n(r1, narrow(t2, Just(k), hi), Just(k), hi)

pub fun n/intersection(t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  inter-n(t1, t1.bh, t2, Nothing, Nothing).fst.set-black

pub fun n/difference(t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  diff-n(t1, t1.bh, t2, Nothing, Nothing).fst.set-black

pub fun n/is-subset-of(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  subset-n(t1, t2, Nothing, Nothing)

// A tree of black height `h` has between `2^h - 1` and `4^h - 1` entries,
// so `h2 + 3 <= h1 / 2`... is approximated by requiring `2 * h2 + 3 <= h1`: then `t1` has at least `2^(h1 - 2*h2)` >= 8 times the entries of `t2`.
pub fun n/union(t1 : rbtree<k,v>, t2 : rbtree<k,v>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  val h1 = t1.bh
  val h2 = t2.bh
  if h2 <= 2 || h1 >= h2 + 4 then t2.entries.foldl(t1, fn(acc, (k, v)) if acc.member(k) then acc else cmp/insert(acc, k, v, Done))
  elif h1 <= 2 || h2 >= h1 + 4 then t1.entries.foldl(t2, fn(acc, (k, v)) cmp/insert(acc, k, v, Done))
  else union-h(t1, h1, t2, h2).fst.set-black

// Split/join union that inserts a single-node `t2` directly instead of splitting `t1` around it.
fun union-s(t1 : rbtree<k,v>, h1 : int, t2 : rbtree<k,v>, h2 : int, ^?cmp : (k,k) -> e order) : e (rbtree<k,v>, int)
  match t2
    Leaf -> (t1, h1)
    Node(_, Leaf, k2, v2, Leaf) ->
      if t1.member(k2) then (t1, h1)
      else
        val t = cmp/insert(t1, k2, v2, Done)
        (t, t.bh)
    _ -> match t1
      Leaf -> (t2, h2)
      Node(c, l1, k, v, r1) -> match split(t2, h2, k)
        Parts(l2, hl2, _, r2, hr2) ->
          val (l, hl) = union-s(l1, child-height(c, h1), l2, hl2)
          val (r, hr) = union-s(r1, child-height(c, h1), r2, hr2)
          join(l, hl, k, v, r, hr)

pub fun s/union(t1 : rbtree<k,v>, t2 : rbtree<k,v>, ^?cmp : (k,k) -> e order) : e rbtree<k,v>
  union-s(t1, t1.bh, t2, t2.bh).fst.set-black

// ----------------------------------------------------------------------------
// Subset by one comparison per step, as OCaml's `Set.subset`, without its temporary nodes:
// a node of `t1` with one side already checked is passed to a local helper as its key and the other side.
// The termination check treats a mutually recursive group as divergent, so the helpers are local,
// and their calls back with a subtree of `t1` use `pretend-decreasing`.
// ----------------------------------------------------------------------------

fun subset-o(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  // `l1` and `k1` are in `t`, where every key of `l1` is below `k1`.
  fun below(^l1, ^k1, ^t)
    match t
      Leaf -> False
      Node(_, l2, k2, _, r2) -> match cmp(k1, k2)
        Eq -> subset-o(l1.pretend-decreasing, l2)
        Lt -> below(l1, k1, l2)
        Gt -> r2.member(k1) && subset-o(l1.pretend-decreasing, t)
  // `k1` and `r1` are in `t`, where every key of `r1` is above `k1`.
  fun above(^k1, ^r1, ^t)
    match t
      Leaf -> False
      Node(_, l2, k2, _, r2) -> match cmp(k1, k2)
        Eq -> subset-o(r1.pretend-decreasing, r2)
        Gt -> above(k1, r1, r2)
        Lt -> l2.member(k1) && subset-o(r1.pretend-decreasing, t)
  match t1
    Leaf -> True
    Node(_, l1, k1, _, r1) -> match t2
      Leaf -> False
      Node(_, l2, k2, _, r2) -> match cmp(k1, k2)
        Eq -> subset-o(l1, l2) && subset-o(r1, r2)
        Lt -> below(l1, k1, l2) && subset-o(r1, t2)
        Gt -> above(k1, r1, r2) && subset-o(l1, t2)

pub fun o/is-subset-of(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  subset-o(t1, t2)

// In-order fold that borrows the tree, so a shared tree is only read.
pub fun bfold(^t : rbtree<k,v>, acc : a, ^f : (a, k) -> e a) : e a
  match t
    Leaf -> acc
    Node(_, l, k, _, r) -> r.bfold(f(l.bfold(acc, f), k), f)

// What of `t1` is still to be found in `t2`: all of it, or it and a key above or below every key of it, or just one key of it.
// Membership is a mode rather than a call to `member`, as a specialization on `?cmp` does not reach functions called from the specialized body.
value type part<k>
  Whole
  Below(key : k)
  Above(key : k)
  Has(key : k)

// `subset-o` as one self-recursive function, so a specialization on `?cmp` covers the whole recursion.
// Every call shrinks `t2` except those continuing with a subtree of `t1` against the same `t2`, hence `pretend-decreasing` there.
fun subset-p(^t2 : rbtree<k,w>, ^t1 : rbtree<k,v>, ^p : part<k>, ^?cmp : (k,k) -> e order) : e bool
  match t2
    Leaf -> match p
      Whole -> t1.is-leaf
      _ -> False
    Node(_, l2, k2, _, r2) -> match p
      Whole -> match t1
        Leaf -> True
        Node(_, l1, k1, _, r1) -> match cmp(k1, k2)
          Eq -> subset-p(l2, l1, Whole) && subset-p(r2, r1, Whole)
          Lt -> subset-p(l2, l1, Below(k1)) && subset-p(t2.pretend-decreasing, r1, Whole)
          Gt -> subset-p(r2, r1, Above(k1)) && subset-p(t2.pretend-decreasing, l1, Whole)
      Below(k1) -> match cmp(k1, k2)
        Eq -> subset-p(l2, t1, Whole)
        Lt -> subset-p(l2, t1, p)
        Gt -> subset-p(r2, t1, Has(k1)) && subset-p(t2.pretend-decreasing, t1, Whole)
      Above(k1) -> match cmp(k1, k2)
        Eq -> subset-p(r2, t1, Whole)
        Gt -> subset-p(r2, t1, p)
        Lt -> subset-p(l2, t1, Has(k1)) && subset-p(t2.pretend-decreasing, t1, Whole)
      Has(k1) -> match cmp(k1, k2)
        Eq -> True
        Lt -> subset-p(l2, t1, p)
        Gt -> subset-p(r2, t1, p)

pub fun p/is-subset-of(^t1 : rbtree<k,v>, ^t2 : rbtree<k,w>, ^?cmp : (k,k) -> e order) : e bool
  subset-p(t2, t1, Whole)
