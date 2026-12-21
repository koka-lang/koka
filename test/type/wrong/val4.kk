// a polymorphic annotation does not generalize an effectful expression
fun consume(r : forall<a> ref<global,list<a>>) : <st<global>,div> int
  r := [1]
  match !r
    Cons(x,_) -> (x : list<list<int>>).length
    Nil -> 0

pub fun main()
  println(consume((ref([]) : forall<a> ref<global,list<a>>)))
