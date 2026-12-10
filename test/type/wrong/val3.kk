// a polymorphic parameter type does not generalize an effectful argument
fun consume(r : forall<a> ref<h,list<a>>) : st<h> int
  r := [1]
  match !r
    Cons(x,_) -> (x : list<list<int>>).length
    Nil -> 0

pub fun main()
  println(run{ consume(ref([])) })
