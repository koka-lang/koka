// BTreeSet; binary operations through its sorted-merge iterators, collected into a fresh set (bulk-built from sorted input).
use std::collections::BTreeSet;
use std::time::Instant;
fn hash(i: i64) -> i64 { (i * 7919) % 10000019 }
fn bench<K: Ord + Clone>(kt: &str, consume: bool, mk: fn(i64) -> K, num: fn(&K) -> i64) {
  let build = |lo: i64, n: i64| -> BTreeSet<K> { (lo..lo + n).map(mk).collect() };
  let cases = std::fs::read_to_string("cases.txt").unwrap();
  for line in cases.lines() {
    let w: Vec<&str> = line.split_whitespace().collect();
    if w.len() < 4 { continue; }
    let (op, n1, n2, s2) = (w[0], w[1].parse::<i64>().unwrap(), w[2].parse::<i64>().unwrap(), w[3].parse::<i64>().unwrap());
    let reps = std::cmp::max(3, 2000000 / (n1 + n2)); let mut acc = 0i64; let mut removed = 0u128;
    if consume {
      // Fresh inputs for every repetition; each operation modifies its first set in place and both sets are dropped inside the timed loop.
      if op != "union" && op != "inter" && op != "diff" { continue; }
      let ins: Vec<(BTreeSet<K>, BTreeSet<K>)> = (0..reps).map(|_| (build(1, n1), build(s2, n2))).collect();
      let t0 = Instant::now();
      for (mut a, mut b) in ins {
        match op {
          "union" => a.append(&mut b),
          "inter" => a.retain(|x| b.contains(x)),
          _ => a.retain(|x| !b.contains(x)),
        }
        acc += a.len() as i64;
      }
      let ns = t0.elapsed().as_nanos() as f64 / reps as f64;
      println!("rust {} c-{} {} {} {:.0} ({})", kt, op, n1, n2, ns, acc);
      continue;
    }
    let t1 = build(1, n1); let t2 = build(s2, n2);
    let t0 = Instant::now();
    for _ in 0..reps {
      acc += match op {
        "remove" => { let mut o = t1.clone(); let a = Instant::now(); for i in 1..=n1 { o.remove(&mk(i * 3 % n1 + 1)); } removed += a.elapsed().as_nanos(); o.len() as i64 }
        "fold" => t1.iter().fold(0i64, |s, x| s + num(x)) & 1,
        "build" => { let s: BTreeSet<K> = (1..=n1).map(mk).fold(BTreeSet::new(), |mut s, k| { s.insert(k); s }); s.len() as i64 }
        "lookup" => (1..=n1).filter(|i| t1.contains(&mk(i * 3))).count() as i64,
        "union" => t1.union(&t2).cloned().collect::<BTreeSet<K>>().len() as i64,
        "inter" => t1.intersection(&t2).cloned().collect::<BTreeSet<K>>().len() as i64,
        "diff" => t1.difference(&t2).cloned().collect::<BTreeSet<K>>().len() as i64,
        _ => t1.is_subset(&t2) as i64,
      };
    }
    let ns = (if op == "remove" { removed } else { t0.elapsed().as_nanos() }) as f64 / reps as f64;
    println!("rust {} {} {} {} {:.0} ({})", kt, op, n1, n2, ns, acc);
  }
}
fn main() {
  let consume = std::env::args().nth(2).as_deref() == Some("consume");
  match std::env::args().nth(1).unwrap().as_str() {
    "int" => bench("int", consume, hash, |k| *k),
    "str" => bench("str", consume, |i| format!("key{}", hash(i)), |k| k.chars().count() as i64),
    _ => bench("pair", consume, |i| { let h = hash(i); (h % 1000, h / 1000) }, |k| k.0),
  }
}
