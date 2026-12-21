






/*---------------------------------------------------------------------------
  Copyright 2020-2024, Microsoft Research, Daan Leijen.

  This is free software; you can redistribute it and/or modify it under the
  terms of the Apache License, Version 2.0. A copy of the License can be
  found in the LICENSE file at the root of this distribution.
---------------------------------------------------------------------------*/

kk_datatype_t  kk_vector_to_list(kk_vector_t v, kk_datatype_t tail, kk_context_t* ctx);
kk_vector_t    kk_list_to_vector(kk_datatype_t xs, kk_context_t* ctx);

// Store `x` at `i` without dropping the entry it overwrites: that entry is uninitialized, or was
// moved out by `kk_vector_unsafe_extract_borrow`.
static inline kk_unit_t kk_vector_unsafe_assign_borrow( kk_vector_t v, kk_ssize_t i, kk_box_t x, kk_context_t* ctx  ) {
  kk_ssize_t len;
  kk_box_t* p = kk_vector_buf_borrow(v,&len,ctx);
  kk_assert(i >= 0 && i < len);
  p[i] = x;
  return kk_Unit;
}

// Move the entry at `i` out of a unique vector. The entry is a null box until the next
// `kk_vector_unsafe_assign_borrow` at `i`, so dropping or copying the vector in between is safe.
static inline kk_box_t kk_vector_unsafe_extract_borrow( kk_vector_t v, kk_ssize_t i, kk_context_t* ctx ) {
  kk_ssize_t len;
  kk_box_t* p = kk_vector_buf_borrow(v,&len,ctx);
  kk_assert(i >= 0 && i < len);
  kk_box_t x = p[i];
  p[i] = kk_box_null();
  return x;
}

static inline kk_box_t kk_vector_at_int_borrow( kk_vector_t v, kk_integer_t n, kk_context_t* ctx) {
  // TODO: check bounds
  kk_box_t b = kk_vector_at_borrow(v,kk_integer_clamp_ssize_t_borrow(n,ctx),ctx);
  return b;
}
