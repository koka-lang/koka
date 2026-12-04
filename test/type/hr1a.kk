fun xauto(f:forall<a> a -> a) {
  f(f)
}

fun auto(f:forall<a> a -> e a) : (forall<a> a -> e a)
{
  fn(x) f(f)(x)
}

val ids   = single(id:forall<a> a -> a)  //rigid annotation
val test3  = ids.map(auto)
