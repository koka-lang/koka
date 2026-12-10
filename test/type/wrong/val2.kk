// a `forall` result type does not generalize an effectful body
fun mk() : st<h> (forall<a> ref<h,list<a>>)
  ref([])

fun consume(r : forall<a> ref<h,list<a>>) : st<h> int
  r := [1]
  match !r
    Cons(x,_) -> (x : list<list<int>>).length
    Nil -> 0

pub fun main()
  println(run{ consume(mk()) })
