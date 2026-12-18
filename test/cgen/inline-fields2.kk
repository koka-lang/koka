// Inline array fields of a type from another module: its constructor, operations and patterns go through the interface.
import inline-fields2-lib

fun main()
  val s = Stack("s").push-all(["a", "b"])
  val t = s.items-push("c").items-set(0, "z")
  println(s.items-len.show ++ " " ++ t.items-len.show ++ " " ++ t.items-at(0) ++ t.items-at(1) ++ t.items-at(2) ++ " " ++ s.items-at(0))
  match t
    Stack(name) -> println(name ++ " " ++ t.items-slice(1, 3).items-at(0))
