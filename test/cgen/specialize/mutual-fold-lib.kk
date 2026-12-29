// A public fused group: its driver and lifted parameter are read back from the interface by `mutual-fold-import.kk`.
pub type tree<k>
  Leaf(v : k)
  Node(ks : list<tree<k>>)

fun fold-node(ks : list<tree<k>>, acc : a, f : (a, k) -> a) : div a
  match ks
    Nil -> acc
    Cons(t, kk) -> fold-node(kk, bfold(t, acc, f), f)

pub fun bfold(t : tree<k>, acc : a, f : (a, k) -> a) : div a
  match t
    Leaf(v) -> f(acc, v)
    Node(ks) -> fold-node(ks, acc, f)

pub fun build(d : int) : div tree<int>
  if d == 0 then Leaf(d + 1) else Node(list(1, 3).map(fn(_) build(d - 1)))
