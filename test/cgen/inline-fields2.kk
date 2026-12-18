// Inline array fields of a type from another module: its constructor, view and patterns go through the interface.
import inline-fields2-lib

fun main()
  val s = Stack("s").push-all(["a", "b"])
  val t = s.items.push("c").items.set(0, "z")
  println(s.items.len.show ++ " " ++ t.items.len.show ++ " " ++ t.items.at-unsafe(0) ++ t.items.at-unsafe(1) ++ t.items.at-unsafe(2) ++ " " ++ s.items.at-unsafe(0))
  match t
    Stack(name, [_, y, ..]) -> println(name ++ " " ++ t.items.slice(1, 3).items.at-unsafe(0) ++ " " ++ y)
