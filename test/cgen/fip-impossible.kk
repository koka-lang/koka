// A `fip` function may complete a match with `impossible()`: FIP checking ignores the paths
// that end in it. An incomplete match is checked as if it fails with a FIP violation.

// completed by `impossible()`: no warnings
fip fun swap-head( xs : list<int> ) : list<int>
  match xs
    Cons(x, Cons(y, ys)) -> Cons(y, Cons(x, ys))
    _ -> impossible()

// completed by `impossible` with a message: no warnings
fip fun swap-head2( xs : list<int> ) : list<int>
  match xs
    Cons(x, Cons(y, ys)) -> Cons(y, Cons(x, ys))
    _ -> impossible("needs two elements")

// incomplete: warns
fip fun swap-head-partial( xs : list<int> ) : exn list<int>
  match xs
    Cons(x, Cons(y, ys)) -> Cons(y, Cons(x, ys))

pub fun main()
  println(swap-head([1,2,3]).show)
  println(swap-head2([6,7]).show)
  println(swap-head-partial([4,5]).show)
