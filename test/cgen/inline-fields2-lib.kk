// A type with inline array fields, used from another module in inline-fields2.
pub type stack<a>
  Stack(name : string, items : a[3])

pub fun stack/push-all(s : stack<a>, xs : list<a>) : stack<a>
  xs.foldl(s, fn(acc, x) acc.items-push(x))

pub fun main()
  println(Stack("s").push-all([1, 2]).items-len)
