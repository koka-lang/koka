// A result of big-integer arithmetic that lies in the small-integer range must be a small integer, or `==` gives different answers depending on the order of its arguments.
// Values in the small range can take more than one digit: from 10^18 with 64-bit digits (the small range reaches about 2.3 * 10^18 on 64-bit platforms), from 10^9 with 32-bit digits (as with clang-cl).
// Dividing a small integer by a big one takes the early returns of the division, whose remainder is the dividend itself.
import std/os/env

// a big integer at run time, so that nothing is folded at compile time
fun big(s : string) : int
  s.parse-int.default(0)

fun check(name : string, x : int, expected : int) : console ()
  println(name ++ ": " ++ (x == expected && expected == x && x.show == expected.show).show)

pub fun main()
  val e19 = big("10000000000000000000")
  check("1e9 * 3",        e19 - 9999999997000000000, 3000000000)
  check("2^31 - 1",       e19 - 9999999997852516353, 2147483647)
  check("-2^31",          (e19 - 10000000002147483648), -2147483648)
  check("3e18",           e19 - 7000000000000000000, 3000000000000000000)
  check("-(1e9 * 5 + 7)", (e19 - 10000000005000000007), -5000000007)
  check("2e9 * 1e9",      big("2000000000") * big("1000000000"), 2000000000000000000)
  check("7 / 1e19",       7 / e19, 0)
  check("7 % 1e19",       7 % e19, 7)
  check("-7 / 1e19",      (-7) / e19, -1)
  check("-7 % 1e19",      (-7) % e19, big("9999999999999999993"))
  check("1e19 / 1e19",    e19 / big("10000000000000000000"), 1)
  check("1e19 % 1e19",    e19 % big("10000000000000000000"), 0)
