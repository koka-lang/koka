// Mutual-recursion fusion (Core/Fusion): a sibling call that becomes a tail call only after later inlining.
// At fusion time `hold(..)` hides the call, so it enters the driver at its own result type with a reflexive witness, under the branch's coerce:
//
//   @coerce( hold( @run<int>( @Call-hide-b(n - 1, refl) ) ), @ev )
//
// Once `hold` is inlined, Core.Simplify's `@coerce` rule retags the call to `@run<r>( @Call-hide-b(n - 1, @ev) )`, a tail call.
// That needs the optimizer (hence the .flags file); a syntactic tail call is fused at any level (see mutrec.kk).
fun hold( x : int ) : int
  x

fun hide-a( n : int ) : div int
  if n <= 0 then 0 else hold(hide-b(n - 1))

fun hide-b( n : int ) : div int
  if n <= 0 then 1 else hold(hide-a(n - 1))

fun main()
  println(hide-a(3).show)       // 1
  println(hide-a(100000).show)  // 0 (deep: constant stack only once retagged)
