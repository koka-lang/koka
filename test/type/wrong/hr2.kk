fun auto(f:forall<a> a -> e a) : (forall<a> a -> e a) {
  fn(x) f(f)(x)
}

fun wrong(f) {
  auto(f)
}