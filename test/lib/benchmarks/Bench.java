// TreeSet (red-black tree); binary operations by copying t1 and applying addAll/retainAll/removeAll, subset by containsAll.
import java.util.*; import java.nio.file.*; import java.util.function.*;
public class Bench {
  record Pair(long a, long b) implements Comparable<Pair> {
    public int compareTo(Pair o) { int c = Long.compare(a, o.a); return c != 0 ? c : Long.compare(b, o.b); }
  }
  static long hash(long i) { return (i * 7919) % 10000019; }
  static <K extends Comparable<K>> void bench(String kt, boolean consume, LongFunction<K> mk, ToLongFunction<K> num) throws Exception {
    List<String> cases = Files.readAllLines(Paths.get("cases.txt"));
    for (int round = 0; round < 2; round++) for (String line : cases) {
      String[] w = line.trim().split("\\s+"); if (w.length < 4) continue; String op = w[0];
      long n1 = Long.parseLong(w[1]), n2 = Long.parseLong(w[2]), s2 = Long.parseLong(w[3]);
      long reps = Math.max(3, 2000000 / (n1 + n2)), acc = 0, removed = 0;
      if (consume) {
        // Fresh inputs for every repetition; each operation modifies its first set in place, and both become garbage inside the timed loop.
        if (!op.equals("union") && !op.equals("inter") && !op.equals("diff")) continue;
        List<TreeSet<K>> as = new ArrayList<>(), bs = new ArrayList<>();
        for (long r = 0; r < reps; r++) {
          TreeSet<K> a = new TreeSet<>(), b = new TreeSet<>();
          for (long i = 1; i < 1 + n1; i++) a.add(mk.apply(i));
          for (long i = s2; i < s2 + n2; i++) b.add(mk.apply(i));
          as.add(a); bs.add(b);
        }
        long c0 = System.nanoTime();
        for (int r = 0; r < reps; r++) {
          TreeSet<K> a = as.set(r, null), b = bs.set(r, null);
          switch (op) {
            case "union": a.addAll(b); break;
            case "inter": a.retainAll(b); break;
            default: a.removeAll(b);
          }
          acc += a.size();
        }
        double cns = (System.nanoTime() - c0) / (double) reps;
        if (round == 1) System.out.printf("java %s c-%s %d %d %.0f (%d)%n", kt, op, n1, n2, cns, acc);
        continue;
      }
      TreeSet<K> t1 = new TreeSet<>(), t2 = new TreeSet<>();
      for (long i = 1; i < 1 + n1; i++) t1.add(mk.apply(i));
      for (long i = s2; i < s2 + n2; i++) t2.add(mk.apply(i));
      long t0 = System.nanoTime();
      for (long r = 0; r < reps; r++) {
        switch (op) {
          case "remove": { TreeSet<K> o = new TreeSet<>(t1); long b = System.nanoTime(); for (long i = 1; i <= n1; i++) o.remove(mk.apply(i * 3 % n1 + 1)); removed += System.nanoTime() - b; acc += o.size(); break; }
          case "fold": { long s = 0; for (K x : t1) s += num.applyAsLong(x); acc += s & 1; break; }
          case "build": { TreeSet<K> o = new TreeSet<>(); for (long i = 1; i <= n1; i++) o.add(mk.apply(i)); acc += o.size(); break; }
          case "lookup": for (long i = 1; i <= n1; i++) if (t1.contains(mk.apply(i * 3))) acc++; break;
          case "union": { TreeSet<K> o = new TreeSet<>(t1); o.addAll(t2); acc += o.size(); break; }
          case "inter": { TreeSet<K> o = new TreeSet<>(t1); o.retainAll(t2); acc += o.size(); break; }
          case "diff": { TreeSet<K> o = new TreeSet<>(t1); o.removeAll(t2); acc += o.size(); break; }
          default: acc += t2.containsAll(t1) ? 1 : 0;
        }
      }
      double ns = (op.equals("remove") ? removed : System.nanoTime() - t0) / (double) reps;
      if (round == 1) System.out.printf("java %s %s %d %d %.0f (%d)%n", kt, op, n1, n2, ns, acc);
    }
  }
  public static void main(String[] a) throws Exception {
    boolean consume = a.length > 1 && a[1].equals("consume");
    switch (a[0]) {
      case "int": bench("int", consume, i -> hash(i), k -> k); break;
      case "str": bench("str", consume, i -> "key" + hash(i), k -> k.codePointCount(0, k.length())); break;
      default: bench("pair", consume, i -> { long h = hash(i); return new Pair(h % 1000, h / 1000); }, k -> k.a());
    }
  }
}
