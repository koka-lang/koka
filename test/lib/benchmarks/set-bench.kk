// Times the set-variants.kk approaches on int, string and (int,int) keys over the sizes in cases.txt.
// `mono <int|str|pair>` reuses the same two inputs on every repetition (shared mode);
// `mono <int|str|pair> consume` gives each repetition fresh inputs that the operation consumes (consumed mode);
// `gen <int|str|pair>` passes `?cmp` through a generic function instead of calling each operation at a concrete key type.
// Each line is `<impl> <key> <op> <n1> <n2> <ns per op> (<checksum>)`.
import set-variants
import std/os/env
import std/os/file
import std/os/path
import std/time/timer
import std/time/duration

fun hash(i : int) : int
  (i * 7919) % 10000019

fun mk-int(i : int) : int
  hash(i)
fun num-int(k : int) : int
  k
fun mk-str(i : int) : string
  "key" ++ hash(i).show
fun num-str(k : string) : int
  k.count
fun mk-pair(i : int) : (int, int)
  val h = hash(i)
  (h % 1000, h / 1000)
fun num-pair(k : (int, int)) : int
  k.fst

fun tfold(t : rbtree<k,v>, acc : a, f : (a, k) -> a) : a
  match t
    Leaf -> acc
    Node(_, l, k, _, r) -> r.tfold(f(l.tfold(acc, f), k), f)

fun cases() : <fsys,exn> list<(string, int, int, int)>
  read-text-file("cases.txt".path).lines.filter(fn(l) !l.is-empty).flatmap fn(line)
    match line.split(" ").map(fn(w) w.trim)
      [op, a, b, c] -> [(op, a.parse-int.default(0), b.parse-int.default(0), c.parse-int.default(1))]
      _ -> []

fun report(impl : string, kt : string, op : string, n1 : int, n2 : int, reps : int, f : () -> <ndet,div> int) : <console,ndet,div> ()
  var acc := 0
  val (d, _) = elapsed
    for(1, reps) fn(_)
      acc := acc + f()
  println(impl ++ " " ++ kt ++ " " ++ op ++ " " ++ n1.show ++ " " ++ n2.show ++ " " ++ (d.nano-seconds / reps).show ++ " (" ++ acc.show ++ ")")

// Each input pair is matched out of a unique list cell and passed on owned, so the operation receives unique trees.
fun consume-all(ins : list<(rbtree<k,()>, rbtree<k,()>)>, acc : int, f : (rbtree<k,()>, rbtree<k,()>) -> <ndet,div> int) : <ndet,div> int
  match ins
    Cons((a, b), rest) -> consume-all(rest, acc + f(a, b), f)
    Nil -> acc

fun report-consume(impl : string, kt : string, op : string, n1 : int, n2 : int, reps : int, ins : list<(rbtree<k,()>, rbtree<k,()>)>, f : (rbtree<k,()>, rbtree<k,()>) -> <ndet,div> int) : <console,ndet,div> ()
  val t0 = ticks()
  val acc = consume-all(ins, 0, f)
  val d = ticks() - t0
  println(impl ++ " " ++ kt ++ " c-" ++ op ++ " " ++ n1.show ++ " " ++ n2.show ++ " " ++ (d.nano-seconds / reps).show ++ " (" ++ acc.show ++ ")")

val single = ["build", "lookup", "remove", "fold"]

fun bench-gen(kt : string, mk : int -> k, num : k -> int, ?cmp : (k,k) -> order) : <console,ndet,div,fsys,exn> ()
  fun tbuild(lo : int, n : int)
    list(lo, lo + n - 1).foldl(Leaf, fn(t, i) cmp/insert(t, mk(i), (), Done))
  cases().foreach fn((op, n1, n2, s2))
    val reps = max(3, 2000000 / (n1 + n2))
    val t1 = tbuild(1, n1)
    val t2 = tbuild(s2, n2)
    if single.any(fn(o) o == op) then
      report("gen-rbtree", kt, op, n1, n2, reps) fn()
        match op
          "build" -> tbuild(1, n1).bh
          "lookup" -> list(1, n1).foldl(0, fn(c, i) if t1.member(mk(i * 3)) then c + 1 else c)
          "remove" -> list(1, n1).foldl(t1, fn(t, i) j/remove(t, mk(i * 3 % n1 + 1))).bh
          _ -> t1.bfold(0, fn(s, x) s + num(x)) % 2
    else ["join", "new"].foreach fn(v)
      report("gen-" ++ v, kt, op, n1, n2, reps) fn()
        match op
          "union" -> match v
            "merge" -> m/union(t1, t2).bh
            "join" -> j/union(t1, t2).bh
            _ -> s/union(t1, t2).bh
          "inter" -> match v
            "merge" -> m/intersection(t1, t2).bh
            "join" -> j/intersection(t1, t2).bh
            _ -> n/intersection(t1, t2).bh
          "diff" -> match v
            "merge" -> m/difference(t1, t2).bh
            "join" -> j/difference(t1, t2).bh
            _ -> n/difference(t1, t2).bh
          _ ->
            val sub = match v
              "merge" -> m/is-subset-of(t1, t2)
              "join" -> j/is-subset-of(t1, t2)
              _ -> p/is-subset-of(t1, t2)
            if sub then 1 else 0

fun bench-mono-int(kt : string, consume : bool) : <console,ndet,div,fsys,exn> ()
  fun tbuild(lo : int, n : int)
    list(lo, lo + n - 1).foldl(Leaf, fn(t, i) cmp/insert(t, mk-int(i), (), Done))
  cases().foreach fn((op, n1, n2, s2))
    val reps = max(3, 2000000 / (n1 + n2))
    if consume then
      if ["union", "inter", "diff"].any(fn(o) o == op) then ["join", "new"].foreach fn(v)
        val ins = list(1, reps).map(fn(_) (tbuild(1, n1), tbuild(s2, n2)))
        report-consume("mono-" ++ v, kt, op, n1, n2, reps, ins) fn(a, b)
          match op
            "union" -> (if v == "join" then j/union(a, b) else s/union(a, b)).bh
            "inter" -> (if v == "join" then j/intersection(a, b) else n/intersection(a, b)).bh
            _ -> (if v == "join" then j/difference(a, b) else n/difference(a, b)).bh
    else
      val t1 = tbuild(1, n1)
      val t2 = tbuild(s2, n2)
      if single.any(fn(o) o == op) then
        report("mono-rbtree", kt, op, n1, n2, reps) fn()
          match op
            "build" -> tbuild(1, n1).bh
            "lookup" -> list(1, n1).foldl(0, fn(c, i) if t1.member(mk-int(i * 3)) then c + 1 else c)
            "remove" -> list(1, n1).foldl(t1, fn(t, i) j/remove(t, mk-int(i * 3 % n1 + 1))).bh
            _ -> t1.bfold(0, fn(s, x) s + num-int(x)) % 2
      else ["join", "new"].foreach fn(v)
        report("mono-" ++ v, kt, op, n1, n2, reps) fn()
          match op
            "union" -> match v
              "merge" -> m/union(t1, t2).bh
              "join" -> j/union(t1, t2).bh
              _ -> s/union(t1, t2).bh
            "inter" -> match v
              "merge" -> m/intersection(t1, t2).bh
              "join" -> j/intersection(t1, t2).bh
              _ -> n/intersection(t1, t2).bh
            "diff" -> match v
              "merge" -> m/difference(t1, t2).bh
              "join" -> j/difference(t1, t2).bh
              _ -> n/difference(t1, t2).bh
            _ ->
              val sub = match v
                "merge" -> m/is-subset-of(t1, t2)
                "join" -> j/is-subset-of(t1, t2)
                _ -> p/is-subset-of(t1, t2)
              if sub then 1 else 0

fun bench-mono-str(kt : string, consume : bool) : <console,ndet,div,fsys,exn> ()
  fun tbuild(lo : int, n : int)
    list(lo, lo + n - 1).foldl(Leaf, fn(t, i) cmp/insert(t, mk-str(i), (), Done))
  cases().foreach fn((op, n1, n2, s2))
    val reps = max(3, 2000000 / (n1 + n2))
    if consume then
      if ["union", "inter", "diff"].any(fn(o) o == op) then ["join", "new"].foreach fn(v)
        val ins = list(1, reps).map(fn(_) (tbuild(1, n1), tbuild(s2, n2)))
        report-consume("mono-" ++ v, kt, op, n1, n2, reps, ins) fn(a, b)
          match op
            "union" -> (if v == "join" then j/union(a, b) else s/union(a, b)).bh
            "inter" -> (if v == "join" then j/intersection(a, b) else n/intersection(a, b)).bh
            _ -> (if v == "join" then j/difference(a, b) else n/difference(a, b)).bh
    else
      val t1 = tbuild(1, n1)
      val t2 = tbuild(s2, n2)
      if single.any(fn(o) o == op) then
        report("mono-rbtree", kt, op, n1, n2, reps) fn()
          match op
            "build" -> tbuild(1, n1).bh
            "lookup" -> list(1, n1).foldl(0, fn(c, i) if t1.member(mk-str(i * 3)) then c + 1 else c)
            "remove" -> list(1, n1).foldl(t1, fn(t, i) j/remove(t, mk-str(i * 3 % n1 + 1))).bh
            _ -> t1.bfold(0, fn(s, x) s + num-str(x)) % 2
      else ["join", "new"].foreach fn(v)
        report("mono-" ++ v, kt, op, n1, n2, reps) fn()
          match op
            "union" -> match v
              "merge" -> m/union(t1, t2).bh
              "join" -> j/union(t1, t2).bh
              _ -> s/union(t1, t2).bh
            "inter" -> match v
              "merge" -> m/intersection(t1, t2).bh
              "join" -> j/intersection(t1, t2).bh
              _ -> n/intersection(t1, t2).bh
            "diff" -> match v
              "merge" -> m/difference(t1, t2).bh
              "join" -> j/difference(t1, t2).bh
              _ -> n/difference(t1, t2).bh
            _ ->
              val sub = match v
                "merge" -> m/is-subset-of(t1, t2)
                "join" -> j/is-subset-of(t1, t2)
                _ -> p/is-subset-of(t1, t2)
              if sub then 1 else 0

fun bench-mono-pair(kt : string, consume : bool) : <console,ndet,div,fsys,exn> ()
  fun tbuild(lo : int, n : int)
    list(lo, lo + n - 1).foldl(Leaf, fn(t, i) cmp/insert(t, mk-pair(i), (), Done))
  cases().foreach fn((op, n1, n2, s2))
    val reps = max(3, 2000000 / (n1 + n2))
    if consume then
      if ["union", "inter", "diff"].any(fn(o) o == op) then ["join", "new"].foreach fn(v)
        val ins = list(1, reps).map(fn(_) (tbuild(1, n1), tbuild(s2, n2)))
        report-consume("mono-" ++ v, kt, op, n1, n2, reps, ins) fn(a, b)
          match op
            "union" -> (if v == "join" then j/union(a, b) else s/union(a, b)).bh
            "inter" -> (if v == "join" then j/intersection(a, b) else n/intersection(a, b)).bh
            _ -> (if v == "join" then j/difference(a, b) else n/difference(a, b)).bh
    else
      val t1 = tbuild(1, n1)
      val t2 = tbuild(s2, n2)
      if single.any(fn(o) o == op) then
        report("mono-rbtree", kt, op, n1, n2, reps) fn()
          match op
            "build" -> tbuild(1, n1).bh
            "lookup" -> list(1, n1).foldl(0, fn(c, i) if t1.member(mk-pair(i * 3)) then c + 1 else c)
            "remove" -> list(1, n1).foldl(t1, fn(t, i) j/remove(t, mk-pair(i * 3 % n1 + 1))).bh
            _ -> t1.bfold(0, fn(s, x) s + num-pair(x)) % 2
      else ["join", "new"].foreach fn(v)
        report("mono-" ++ v, kt, op, n1, n2, reps) fn()
          match op
            "union" -> match v
              "merge" -> m/union(t1, t2).bh
              "join" -> j/union(t1, t2).bh
              _ -> s/union(t1, t2).bh
            "inter" -> match v
              "merge" -> m/intersection(t1, t2).bh
              "join" -> j/intersection(t1, t2).bh
              _ -> n/intersection(t1, t2).bh
            "diff" -> match v
              "merge" -> m/difference(t1, t2).bh
              "join" -> j/difference(t1, t2).bh
              _ -> n/difference(t1, t2).bh
            _ ->
              val sub = match v
                "merge" -> m/is-subset-of(t1, t2)
                "join" -> j/is-subset-of(t1, t2)
                _ -> p/is-subset-of(t1, t2)
              if sub then 1 else 0

fun main()
  match get-args()
    ["gen", "int"] -> bench-gen("int", mk-int, num-int)
    ["gen", "str"] -> bench-gen("str", mk-str, num-str)
    ["gen", "pair"] -> bench-gen("pair", mk-pair, num-pair)
    ["mono", "int"] -> bench-mono-int("int", False)
    ["mono", "int", "consume"] -> bench-mono-int("int", True)
    ["mono", "str"] -> bench-mono-str("str", False)
    ["mono", "str", "consume"] -> bench-mono-str("str", True)
    ["mono", "pair", "consume"] -> bench-mono-pair("pair", True)
    _ -> bench-mono-pair("pair", False)
