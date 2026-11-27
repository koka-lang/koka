// std::set (red-black tree); binary operations through the <algorithm> sorted-range merges into a fresh set.
#include <set>
#include <algorithm>
#include <iterator>
#include <chrono>
#include <cstdio>
#include <fstream>
#include <string>
#include <utility>
#include <vector>
typedef long long i64;
static i64 hash_(i64 i) { return (i * 7919) % 10000019; }
template <class K> struct Key;
template <> struct Key<i64> { static i64 mk(i64 i) { return hash_(i); } static i64 num(const i64& k) { return k; } };
template <> struct Key<std::string> { static std::string mk(i64 i) { return "key" + std::to_string(hash_(i)); } static i64 num(const std::string& k) { i64 n = 0; for (unsigned char c : k) n += ((c & 0xC0) != 0x80); return n; } };
template <> struct Key<std::pair<i64,i64>> { static std::pair<i64,i64> mk(i64 i) { i64 h = hash_(i); return {h % 1000, h / 1000}; } static i64 num(const std::pair<i64,i64>& k) { return k.first; } };
template <class K> static std::set<K> build(i64 lo, i64 n) { std::set<K> s; for (i64 i = lo; i < lo + n; i++) s.insert(Key<K>::mk(i)); return s; }
template <class K> static void bench(const char* kt, bool consume) {
  std::ifstream in("cases.txt"); std::string op; i64 n1, n2, s2;
  while (in >> op >> n1 >> n2 >> s2) {
    i64 reps = std::max<i64>(3, 2000000 / (n1 + n2)); i64 acc = 0; double removed = 0;
    if (consume) {
      // Fresh inputs for every repetition; each operation modifies its first set in place and both sets are destroyed inside the timed loop.
      if (op != "union" && op != "inter" && op != "diff") continue;
      std::vector<std::pair<std::set<K>, std::set<K>>> ins; ins.reserve(reps);
      for (i64 r = 0; r < reps; r++) ins.emplace_back(build<K>(1, n1), build<K>(s2, n2));
      auto c0 = std::chrono::steady_clock::now();
      for (auto& p : ins) {
        std::set<K> a = std::move(p.first), b = std::move(p.second);
        if (op == "union") a.merge(b);
        else if (op == "inter") std::erase_if(a, [&](const K& x) { return !b.count(x); });
        else std::erase_if(a, [&](const K& x) { return b.count(x) > 0; });
        acc += a.size();
      }
      double cns = std::chrono::duration<double, std::nano>(std::chrono::steady_clock::now() - c0).count() / reps;
      printf("c++ %s c-%s %lld %lld %.0f (%lld)\n", kt, op.c_str(), n1, n2, cns, acc);
      continue;
    }
    std::set<K> t1 = build<K>(1, n1), t2 = build<K>(s2, n2);
    auto t0 = std::chrono::steady_clock::now();
    for (i64 r = 0; r < reps; r++) {
      if (op == "remove") { std::set<K> o = t1; auto a = std::chrono::steady_clock::now(); for (i64 i = 1; i <= n1; i++) o.erase(Key<K>::mk(i * 3 % n1 + 1)); removed += std::chrono::duration<double, std::nano>(std::chrono::steady_clock::now() - a).count(); acc += o.size(); }
      else if (op == "fold") { i64 s = 0; for (const K& x : t1) s += Key<K>::num(x); acc += s & 1; }
      else if (op == "build") acc += build<K>(1, n1).size();
      else if (op == "lookup") { for (i64 i = 1; i <= n1; i++) acc += t1.count(Key<K>::mk(i * 3)); }
      else if (op == "union") { std::set<K> o; std::set_union(t1.begin(), t1.end(), t2.begin(), t2.end(), std::inserter(o, o.end())); acc += o.size(); }
      else if (op == "inter") { std::set<K> o; std::set_intersection(t1.begin(), t1.end(), t2.begin(), t2.end(), std::inserter(o, o.end())); acc += o.size(); }
      else if (op == "diff") { std::set<K> o; std::set_difference(t1.begin(), t1.end(), t2.begin(), t2.end(), std::inserter(o, o.end())); acc += o.size(); }
      else acc += std::includes(t2.begin(), t2.end(), t1.begin(), t1.end());
    }
    double ns = (op == "remove" ? removed : std::chrono::duration<double, std::nano>(std::chrono::steady_clock::now() - t0).count()) / reps;
    printf("c++ %s %s %lld %lld %.0f (%lld)\n", kt, op.c_str(), n1, n2, ns, acc);
  }
}
int main(int argc, char** argv) {
  std::string kt = argv[1]; bool consume = argc > 2 && std::string(argv[2]) == "consume";
  if (kt == "int") bench<i64>("int", consume); else if (kt == "str") bench<std::string>("str", consume); else bench<std::pair<i64,i64>>("pair", consume);
}
