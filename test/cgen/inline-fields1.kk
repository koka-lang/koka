// Inline array fields: a constructor field `g : t[n]` stores up to `n` values in the constructor's own block.
type node<a>
  Leaf(tag : string, items : a[4])
  Branch(tag : string, items : a[4], kids : node<a>[5])

fun show-items(t : node<int>) : string
  list(0, t.items-len - 1).map(fn(i) t.items-at(i).show).join(",")

fun fill(t : node<int>, xs : list<int>) : node<int>
  xs.foldl(t, fn(acc, x) acc.items-push(x))

fun main()
  val a = Leaf("a").fill([1, 2, 3])
  println(a.tag ++ ": " ++ a.show-items ++ " len " ++ a.items-len.show)
  // updates of a shared value leave the original unchanged
  val b = a.items-set(1, 20).items-insert(0, 0)
  println(a.show-items ++ " / " ++ b.show-items)
  println(b.items-remove(2).show-items ++ " / " ++ b.items-slice(1, 3).show-items ++ " / " ++ b.show-items)
  // a unique value is updated in place, and dropping it drops only the live slots
  println(Leaf("u").fill([5, 6, 7, 8]).items-remove(0).items-push(9).show-items)
  val c = Branch("c").fill([10]).kids-push(a).kids-push(b)
  println(c.kids-len.show ++ " kids: " ++ c.kids-at(0).show-items ++ " | " ++ c.kids-at(1).show-items)
  println(a.kids-len.show)
  match c
    Branch(tag) -> println("branch " ++ tag)
    Leaf(tag) -> println("leaf " ++ tag)
