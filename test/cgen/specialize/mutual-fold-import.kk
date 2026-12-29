// A fused group from another module is specialized on a function from this one.
import mutual-fold-lib

pub fun main()
  val t = build(4)
  println(t.bfold(0, fn(a, x) a + x * 3))
