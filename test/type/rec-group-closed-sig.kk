// A member with a closed monomorphic signature is in scope once while its polymorphic siblings are checked.
fun pick-a( n : int ) : div int
  if n <= 0 then 0
  elif n % 2 == 0 then poly-b(n, fn(i : int){ i * 2 }, n - 1)
  else poly-b(True, fn(t : bool){ if t then 42 else 7 }, n - 1)

fun poly-b( v : x, f : (x) -> int, n : int ) : div int
  if n <= 0 then f(v) else pick-a(n - 1)

pub fun main()
  pick-a(5).println
