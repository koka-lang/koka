# Ordered-set benchmarks

These programs compare candidate set operations for `std/data/set` with the ordered sets of other languages.
They have no `.out` files, so the test suite does not run them.
The results are summarised in the heat map linked from koka-lang/koka#1002.

| File | Contents |
| --- | --- |
| `set-variants.kk` | The red-black tree of `std/data/rbtree` (bottom-up insertion through a zipper) and each candidate set operation |
| `set-bench.kk` | The Koka driver: times the variants on every case |
| `bench.rs` | Rust `BTreeSet` |
| `bench.cpp` | C++ `std::set` |
| `Bench.java` | Java `TreeSet` |
| `bench.ml` | OCaml `Set` (AVL trees, split/join) |
| `bench.hs` | Haskell `Data.Set` (weight-balanced trees, split/link) |
| `cases.txt` | One case per line: `<op> <n1> <n2> <start of the second set>` |
| `run.sh` | Builds everything and runs all cases in both modes |

## Approaches

Every approach shares the tree and its insertion: one walk down records the path in a zipper, and one rebuild up restores the invariants, so a uniquely owned tree is updated in place.
They differ only in the binary operations, each under its own qualifier in `set-variants.kk`:

- `i/`: insert or look up the elements of one set in the other, one at a time, as `std/data/set` does in #1002.
- `m/`: flatten both trees to sorted lists, merge them, and rebuild a balanced tree in `O(n + m)`.
- `j/` (*join* in the heat map): split and join for every operation, after Blelloch, Ferizovic and Sun, "Just Join for Parallel Ordered Sets" (SPAA 2016).
- *new* in the heat map: `s/union` (split/join, but a lone node of the second set is inserted directly), and `n/intersection`, `n/difference` and `p/is-subset-of`, which walk the first set carrying its key range and the smallest subtree of the second set covering that range, so the second set is only read.

## Modes

- *Shared* (`set-bench mono <key>`): every repetition reuses the same two inputs, which stay alive, so nothing is consumed.
- *Consumed* (`set-bench mono <key> consume`, ops `c-union`, `c-inter`, `c-diff`): every repetition gets two freshly built inputs and the operation is their last use. Koka receives uniquely owned trees; Rust uses `append`/`retain`, C++ `merge`/`erase_if`, and Java `addAll`/`retainAll`/`removeAll` on the first set; OCaml and Haskell run their persistent operations and leave the inputs to the collector.

Koka, Rust and C++ free memory inside the timed region; the collected languages may defer it past the timer.

## Building

`run.sh` uses these flags:

| Language | Command |
| --- | --- |
| Koka, C backend | `koka -O2 -o set-bench set-bench.kk` |
| Koka, typed backend | `koka -O2 --typedc -o set-bench set-bench.kk` |
| Rust | `rustc -C opt-level=3 bench.rs` |
| C++ | `clang++ -O2 -std=c++20 bench.cpp` |
| OCaml | `ocamlfind ocamlopt -O3 -package unix -linkpkg bench.ml` |
| Haskell | `ghc -O2 -fno-full-laziness -fno-cse bench.hs` |
| Java | `javac Bench.java`, run with `java Bench` |

Without `-fno-full-laziness -fno-cse`, GHC floats the timed set operation out of its repetition loop and reports nanosecond unions.
Each program reads `cases.txt` from the current directory and takes `<int|str|pair> [consume]`.
Each prints `<impl> <key> <op> <n1> <n2> <ns per op> (<checksum>)`; a case has the same checksum in both modes of one program.
