/*---------------------------------------------------------------------------
  Copyright 2026, Microsoft Research Daan Leijen, Tim Whiting, Anton Lorenzen.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/
// Bit tests of the Patricia trees in std/data/iset and std/data/imap.
// Both modules paste this header into their generated headers, so it is guarded against a second inclusion.
#ifndef KK_STD_DATA_PATRICIA_H
#define KK_STD_DATA_PATRICIA_H

// A branching bit `m` is a positive power of two, and Euclidean division by it is a two's complement shift:
// on small integers `x % m` is `x & (m-1)` and the parity of `x / m` is `x & m`.
// Big integers take the division.
static inline bool kk_patricia_nomatch(kk_integer_t x, kk_integer_t p, kk_integer_t m, kk_context_t* ctx) {
  if kk_likely(kk_are_smallints(x, m) && kk_is_smallint(p)) {
    return ((kk_smallint_from_integer(x) & (kk_smallint_from_integer(m) - 1)) != kk_smallint_from_integer(p));
  }
  kk_integer_t r = kk_integer_mod(kk_integer_dup(x, ctx), kk_integer_dup(m, ctx), ctx);
  bool b = !kk_integer_eq_borrow(r, p, ctx);
  kk_integer_drop(r, ctx);
  return b;
}

static inline bool kk_patricia_zero_bit(kk_integer_t x, kk_integer_t m, kk_context_t* ctx) {
  if kk_likely(kk_are_smallints(x, m)) {
    return ((kk_smallint_from_integer(x) & kk_smallint_from_integer(m)) == 0);
  }
  return !kk_integer_is_odd(kk_integer_div(kk_integer_dup(x, ctx), kk_integer_dup(m, ctx), ctx), ctx);
}

// The lowest bit at which two distinct small integers differ, or 0 when either is big.
// The difference of two small integers fits a `kk_intf_t`, and `d & -d` isolates its lowest set bit.
static inline kk_integer_t kk_patricia_small_branch_bit(kk_integer_t p1, kk_integer_t p2, kk_context_t* ctx) {
  if kk_likely(kk_are_smallints(p1, p2)) {
    kk_intf_t d = kk_smallint_from_integer(p1) - kk_smallint_from_integer(p2);
    return kk_integer_from_int64((int64_t)(d & -d), ctx);
  }
  return kk_integer_zero;
}

#endif
