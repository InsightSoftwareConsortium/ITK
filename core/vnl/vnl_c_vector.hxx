// This is core/vnl/vnl_c_vector.hxx
#ifndef vnl_c_vector_hxx_
#define vnl_c_vector_hxx_
//:
// \file
// \author Andrew W. Fitzgibbon, Oxford RRG
// \date   12 Feb 1998
//
//-----------------------------------------------------------------------------

#include <algorithm>
#include <cmath>
#include <functional>
#include <new>
#include <numeric>
#include "vnl_c_vector.h"
#include <cassert>
#include "vnl_math.h"
#include "vnl_complex.h"
#include "vnl_complex_traits.h"
#include "vnl_numeric_traits.h"

#include "vnl_sse.h"

template <class T>
T
vnl_c_vector<T>::sum(const T * v, unsigned n)
{
  return vnl_sse<T>::sum(v, n);
}

template <class T>
void
vnl_c_vector<T>::normalize(T * v, unsigned n)
{
  using real_abs_t = typename vnl_numeric_traits<abs_t>::real_t;
  abs_t tmp =
    std::accumulate(v, v + n, abs_t(0), [](abs_t s, const T & x) { return s + vnl_math::detail::squared_magnitude(x); });
  if (tmp != 0)
  {
    tmp = abs_t(real_abs_t(1) / std::sqrt(real_abs_t(tmp)));
    for (unsigned i = 0; i < n; ++i)
      v[i] = T(tmp * v[i]);
  }
}

template <class T>
void
vnl_c_vector<T>::apply(const T * v, unsigned n, T (*f)(const T &), T * v_out)
{
  for (unsigned i = 0; i < n; ++i)
    v_out[i] = f(v[i]);
}

template <class T>
void
vnl_c_vector<T>::apply(const T * v, unsigned n, T (*f)(T), T * v_out)
{
  for (unsigned i = 0; i < n; ++i)
    v_out[i] = f(v[i]);
}

template <class T>
void
vnl_c_vector<T>::copy(const T * src, T * dst, unsigned n)
{
  std::copy_n(src, n, dst);
}

template <class T>
void
vnl_c_vector<T>::scale(const T * x, T * y, unsigned n, const T & a_)
{
  T a = a_;
  if (x == y)
    for (unsigned i = 0; i < n; ++i)
      y[i] *= a;
  else
    for (unsigned i = 0; i < n; ++i)
      y[i] = a * x[i];
}

//----------------------------------------------------------------------------
#ifndef DOXYGEN_SHOULD_SKIP_THIS
#  define impl_elmt_wise_commutative(op) \
    if (z == x)                          \
      for (unsigned i = 0; i < n; ++i)   \
        z[i] op## = y[i];                \
    else if (z == y)                     \
      for (unsigned i = 0; i < n; ++i)   \
        z[i] op## = x[i];                \
    else                                 \
      for (unsigned i = 0; i < n; ++i)   \
        z[i] = x[i] op y[i];

#  define impl_elmt_wise_non_commutative(op) \
    if (z == x)                              \
      for (unsigned i = 0; i < n; ++i)       \
        z[i] op## = y[i];                    \
    else                                     \
      for (unsigned i = 0; i < n; ++i)       \
        z[i] = x[i] op y[i];

#  define impl_elmt_wise_commutative_a(op) \
    if (z == x)                            \
      for (unsigned i = 0; i < n; ++i)     \
        z[i] op## = y;                     \
    else                                   \
      for (unsigned i = 0; i < n; ++i)     \
        z[i] = x[i] op y;

#  define impl_elmt_wise_non_commutative_a(op) \
    if (z == x)                                \
      for (unsigned i = 0; i < n; ++i)         \
        z[i] op## = y;                         \
    else                                       \
      for (unsigned i = 0; i < n; ++i)         \
        z[i] = x[i] op y;
#endif // DOXYGEN_SHOULD_SKIP_THIS

template <class T>
void
vnl_c_vector<T>::add(T const * x, T const * y, T * z, unsigned n)
{
  impl_elmt_wise_commutative(+);
}

template <class T>
void
vnl_c_vector<T>::add(const T * x, const T & y, T * z, unsigned n)
{
  impl_elmt_wise_commutative_a(+);
}

template <class T>
void
vnl_c_vector<T>::subtract(const T * x, const T * y, T * z, unsigned n)
{
  impl_elmt_wise_non_commutative(-);
}

template <class T>
void
vnl_c_vector<T>::subtract(const T * x, const T & y, T * z, unsigned n)
{
  impl_elmt_wise_commutative_a(-);
}

template <class T>
void
vnl_c_vector<T>::multiply(const T * x, const T * y, T * z, unsigned n)
{
  impl_elmt_wise_commutative(*);
}

template <class T>
void
vnl_c_vector<T>::multiply(const T * x, const T & y, T * z, unsigned n)
{
  impl_elmt_wise_commutative_a(*);
}

template <class T>
void
vnl_c_vector<T>::divide(const T * x, const T * y, T * z, unsigned n)
{
  impl_elmt_wise_non_commutative(/);
}

template <class T>
void
vnl_c_vector<T>::divide(const T * x, const T & y, T * z, unsigned n)
{
  impl_elmt_wise_commutative_a(/);
}

#undef impl_elmt_wise_commutative
#undef impl_elmt_wise_noncommutative
//--------------------------------------------------------------------------

template <class T>
void
vnl_c_vector<T>::negate(const T * x, T * y, unsigned n)
{
  if (x == y)
    for (unsigned i = 0; i < n; ++i)
      y[i] = -y[i];
  else
    for (unsigned i = 0; i < n; ++i)
      y[i] = -x[i];
}

template <class T>
void
vnl_c_vector<T>::invert(const T * x, T * y, unsigned n)
{
  if (x == y)
    for (unsigned i = 0; i < n; ++i)
      y[i] = T(1) / y[i];
  else
    for (unsigned i = 0; i < n; ++i)
      y[i] = T(1) / x[i];
}

template <class T>
void
vnl_c_vector<T>::saxpy(const T & a_, const T * x, T * y, unsigned n)
{
  T a = a_;
  for (unsigned i = 0; i < n; ++i)
    y[i] += a * x[i];
}

template <class T>
void
vnl_c_vector<T>::fill(T * x, unsigned n, const T & v_)
{
  std::fill_n(x, n, v_);
}

template <class T>
void
vnl_c_vector<T>::reverse(T * x, unsigned n)
{
  for (unsigned i = 0; 2 * i + 1 < n; ++i)
  {
    T tmp = x[i];
    x[i] = x[n - 1 - i];
    x[n - 1 - i] = tmp;
  }
}

// non-conjugating "dot" product.
template <class T>
T
vnl_c_vector<T>::dot_product(const T * a, const T * b, unsigned n)
{
  return vnl_sse<T>::dot_product(a, b, n);
}

// conjugating "dot" product.
template <class T>
T
vnl_c_vector<T>::inner_product(const T * a, const T * b, unsigned n)
{
  return std::inner_product(a, a + n, b, T(0), std::plus<T>{}, [](const T & x, const T & y) {
    return x * vnl_complex_traits<T>::conjugate(y);
  });
}

// conjugates one block of data into another block.
template <class T>
void
vnl_c_vector<T>::conjugate(const T * src, T * dst, unsigned n)
{
  for (unsigned i = 0; i < n; ++i)
    dst[i] = vnl_complex_traits<T>::conjugate(src[i]);
}

//------------------------------------------------------------------------------

//: Returns max value of the vector.
template <class T>
T
vnl_c_vector<T>::max_value(const T * src, unsigned n)
{
  assert(n != 0); // max_value of an empty vector is undefined
  return vnl_sse<T>::max(src, n);
}

//: Returns min value of the vector.
template <class T>
T
vnl_c_vector<T>::min_value(const T * src, unsigned n)
{
  assert(n != 0); // min_value of an empty vector is undefined
  return vnl_sse<T>::min(src, n);
}

//: Returns location of max value of the vector.
template <class T>
unsigned
vnl_c_vector<T>::arg_max(const T * src, unsigned n)
{
  assert(n != 0); // max value of an empty vector is undefined
  return vnl_sse<T>::arg_max(src, n);
}

//: Returns location of min value of the vector.
template <class T>
unsigned
vnl_c_vector<T>::arg_min(const T * src, unsigned n)
{
  assert(n != 0); // min value of an empty vector is undefined
  return vnl_sse<T>::arg_min(src, n);
}

//: Sum of Differences squared.
template <class T>
T
vnl_c_vector<T>::euclid_dist_sq(const T * a, const T * b, unsigned n)
{
  return vnl_sse<T>::euclid_dist_sq(a, b, n);
}

template <class T>
T
vnl_c_vector<T>::sum_sq_diff_means(const T * v, unsigned n)
{
  T sum(0);
  T sum_sq(0);
  for (unsigned i = 0; i < n; ++i, ++v)
  {
    sum += *v;
    sum_sq += *v * *v;
  }
  return sum_sq - sum * sum / abs_t(n);
}

//------------------------------------------------------------

template <class T, class S>
void
vnl_c_vector_two_norm_squared(const T * p, unsigned n, S * out)
{
  // IMS: MSVC's optimiser does much better with *p++ than with p[i];
  // consistently about 30% better over vectors from 4 to 20000 dimensions.
  S val = S(0);
  const T * end = p + n;
  while (p != end)
    val += S(vnl_math::detail::squared_magnitude(*p++));
  *out = val;
}

template <class T, class S>
void
vnl_c_vector_rms_norm(const T * p, unsigned n, S * out)
{
  vnl_c_vector_two_norm_squared(p, n, out);
  *out /= n;
  using real_t = typename vnl_numeric_traits<S>::real_t;
  *out = S(std::sqrt(real_t(*out)));
}

template <class T, class S>
void
vnl_c_vector_one_norm(const T * p, unsigned n, S * out)
{
  *out = 0;
  const T * end = p + n;
  while (p != end)
    *out += vnl_math::detail::abs(*p++);
}

template <class T, class S>
void
vnl_c_vector_two_norm(const T * p, unsigned n, S * out)
{
  vnl_c_vector_two_norm_squared(p, n, out);
  using real_t = typename vnl_numeric_traits<S>::real_t;
  *out = S(std::sqrt(real_t(*out)));
}

template <class T, class S>
void
vnl_c_vector_inf_norm(const T * p, unsigned n, S * out)
{
  *out = 0;
  const T * end = p + n;
  while (p != end)
  {
    S v = vnl_math::detail::abs(*p++);
    if (v > *out)
      *out = v;
  }
}


//---------------------------------------------------------------------------


inline void *
vnl_c_vector_alloc(std::size_t n, unsigned size)
{
  return vnl_sse_alloc(n, size);
}


inline void
vnl_c_vector_dealloc(void * v, std::size_t n, unsigned size)
{
  vnl_sse_dealloc(v, n, size);
}

template <class T>
T **
vnl_c_vector<T>::allocate_Tptr(const std::size_t n)
{
  return (T **)vnl_c_vector_alloc(n, sizeof(T *));
}

template <class T>
void
vnl_c_vector<T>::deallocate(T ** v, const std::size_t n)
{
  vnl_c_vector_dealloc(v, n, sizeof(T *));
}

// "T *" is POD, but "T" might not be.
#ifdef _MSC_VER
#  include <vcl_msvc_warnings.h>
#endif
template <class T>
inline void
vnl_c_vector_construct(T * p, std::size_t n)
{
  for (std::size_t i = 0; i < n; ++i)
    new (p + i) T();
}

inline void
vnl_c_vector_construct(float *, std::size_t)
{}
inline void
vnl_c_vector_construct(double *, std::size_t)
{}
inline void
vnl_c_vector_construct(long double *, std::size_t)
{}
inline void
vnl_c_vector_construct(std::complex<float> *, std::size_t)
{}
inline void
vnl_c_vector_construct(std::complex<double> *, std::size_t)
{}
inline void
vnl_c_vector_construct(std::complex<long double> *, std::size_t)
{}

template <class T>
inline void
vnl_c_vector_destruct(T * p, std::size_t n)
{
  for (std::size_t i = 0; i < n; ++i)
    (p + i)->~T();
}

inline void
vnl_c_vector_destruct(float *, std::size_t)
{}
inline void
vnl_c_vector_destruct(double *, std::size_t)
{}
inline void
vnl_c_vector_destruct(long double *, std::size_t)
{}
inline void
vnl_c_vector_destruct(std::complex<float> *, std::size_t)
{}
inline void
vnl_c_vector_destruct(std::complex<double> *, std::size_t)
{}
inline void
vnl_c_vector_destruct(std::complex<long double> *, std::size_t)
{}

template <class T>
T *
vnl_c_vector<T>::allocate_T(const std::size_t n)
{
  T * p = (T *)vnl_c_vector_alloc(n, sizeof(T));
  vnl_c_vector_construct(p, n);
  return p;
}

template <class T>
void
vnl_c_vector<T>::deallocate(T * p, const std::size_t n)
{
  vnl_c_vector_destruct(p, n);
  vnl_c_vector_dealloc(p, n, sizeof(T));
}

template <class T>
std::ostream &
print_vector(std::ostream & s, const T * v, unsigned size)
{
  if (size != 0)
    s << v[0];
  for (unsigned i = 1; i < size; ++i) // For each index in vector
    s << ' ' << v[i];                 // Output data element
  return s;
}

//---------------------------------------------------------------------------

#define VNL_C_VECTOR_INSTANTIATE_norm(T, S)                                         \
  template VNL_EXPORT void vnl_c_vector_two_norm_squared(T const *, unsigned, S *); \
  template VNL_EXPORT void vnl_c_vector_rms_norm(T const *, unsigned, S *);         \
  template VNL_EXPORT void vnl_c_vector_one_norm(T const *, unsigned, S *);         \
  template VNL_EXPORT void vnl_c_vector_two_norm(T const *, unsigned, S *);         \
  template VNL_EXPORT void vnl_c_vector_inf_norm(T const *, unsigned, S *)

#undef VNL_C_VECTOR_INSTANTIATE_ordered
#define VNL_C_VECTOR_INSTANTIATE_ordered(T)                 \
  VNL_C_VECTOR_INSTANTIATE_norm(T, vnl_c_vector<T>::abs_t); \
  template class vnl_c_vector<T>;                           \
  template VNL_EXPORT std::ostream & print_vector(std::ostream &, T const *, unsigned)

#undef VNL_C_VECTOR_INSTANTIATE_unordered
#define VNL_C_VECTOR_INSTANTIATE_unordered(T)            \
  template <>                                            \
  T vnl_c_vector<T>::max_value(T const *, unsigned)      \
  {                                                      \
    return T(0);                                         \
  }                                                      \
  template <>                                            \
  T vnl_c_vector<T>::min_value(T const *, unsigned)      \
  {                                                      \
    return T(0);                                         \
  }                                                      \
  template <>                                            \
  unsigned vnl_c_vector<T>::arg_max(T const *, unsigned) \
  {                                                      \
    return 0U;                                           \
  }                                                      \
  template <>                                            \
  unsigned vnl_c_vector<T>::arg_min(T const *, unsigned) \
  {                                                      \
    return 0U;                                           \
  }                                                      \
  template class vnl_c_vector<T>;                        \
  VNL_C_VECTOR_INSTANTIATE_norm(T, vnl_c_vector<T>::abs_t);

#ifndef DOXYGEN_SHOULD_SKIP_THIS
#  undef VNL_C_VECTOR_INSTANTIATE
#  define VNL_C_VECTOR_INSTANTIATE(T) extern "no such macro; use e.g. VNL_C_VECTOR_INSTANTIATE_ordered instead"
#endif // DOXYGEN_SHOULD_SKIP_THIS

#endif // vnl_c_vector_hxx_
