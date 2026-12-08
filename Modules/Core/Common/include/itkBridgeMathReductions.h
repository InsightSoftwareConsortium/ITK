/*=========================================================================
 *
 *  Copyright NumFOCUS
 *
 *  Licensed under the Apache License, Version 2.0 (the "License");
 *  you may not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *
 *         https://www.apache.org/licenses/LICENSE-2.0.txt
 *
 *  Unless required by applicable law or agreed to in writing, software
 *  distributed under the License is distributed on an "AS IS" BASIS,
 *  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 *  See the License for the specific language governing permissions and
 *  limitations under the License.
 *
 *=========================================================================*/
#ifndef itkBridgeMathReductions_h
#define itkBridgeMathReductions_h

#include "itkMacro.h"
#include "itkMath.h"
#include <array>
#include <cmath>
#include <complex>
#include <cstddef>
#include <functional>
#include <iterator>
#include <numeric>
#include <type_traits>
#include <utility>

namespace itk::bridge
{
namespace Math
{

// Reductions in vnl's summation order over size_t-length ranges; internal, not ITK public API.
namespace detail
{
template <typename TRange>
using ElementType = std::decay_t<decltype(*std::begin(std::declval<const TRange &>()))>;

// vnl_numeric_traits<T>::abs_t for a floating-point or complex element: T, or R for std::complex<R>.
template <typename T>
using AbsType = decltype(std::abs(std::declval<T>()));

// vnl_numeric_traits<T>::real_t: float widens to double.
template <typename T>
using RealType = decltype(std::declval<T>() * 1.0);

template <typename T>
constexpr bool IsFloatingPointOrComplex =
  std::is_floating_point_v<T> || std::is_same_v<T, std::complex<float>> || std::is_same_v<T, std::complex<double>> ||
  std::is_same_v<T, std::complex<long double>>;

template <typename TRange, typename = void>
struct HasDimension : std::false_type
{};
template <typename TRange>
struct HasDimension<TRange, std::void_t<decltype(TRange::Dimension)>> : std::true_type
{};

// Length known at compile time (ITK FixedArray family), else 0.
template <typename TRange>
constexpr std::size_t
StaticSize()
{
  if constexpr (HasDimension<TRange>::value)
  {
    return TRange::Dimension;
  }
  else
  {
    return 0;
  }
}

template <typename TRange>
void
AssertThreeElements([[maybe_unused]] const TRange & v)
{
  if constexpr (StaticSize<TRange>() != 0)
  {
    static_assert(StaticSize<TRange>() == 3, "CrossProduct3D requires 3-element vectors");
  }
  else
  {
    itkAssertInDebugAndIgnoreInReleaseMacro(std::distance(std::begin(v), std::end(v)) == 3);
  }
}
} // namespace detail

/** Sum of products over [first, last) and [other, ...), left to right, in the element type.
 * Equals vnl's dot_product, which lets the compiler fuse each multiply-add into one FMA; on FMA
 * targets that is faster than InnerProduct, and the two differ in the last bits. */
template <typename TIterator, typename TOtherIterator>
auto
DotProduct(TIterator first, TIterator last, TOtherIterator other)
{
  using T = std::decay_t<decltype(*first)>;
  static_assert(std::is_floating_point_v<T>, "DotProduct requires floating-point elements");
  return std::inner_product(first, last, other, T{});
}

/** DotProduct over two equal-length ranges; equals vnl's dot_product(a, b). */
template <typename TRangeA, typename TRangeB>
auto
DotProduct(const TRangeA & a, const TRangeB & b)
{
  itkAssertInDebugAndIgnoreInReleaseMacro(std::distance(std::begin(a), std::end(a)) ==
                                          std::distance(std::begin(b), std::end(b)));
  return DotProduct(std::begin(a), std::end(a), std::begin(b));
}

/** Sum of products of two equal-length floating-point ranges, left to right, in the element type.
 * Equals vnl's inner_product, which keeps each product out of the sum's multiply-add (no FMA). */
template <typename TRangeA, typename TRangeB>
auto
InnerProduct(const TRangeA & a, const TRangeB & b)
{
  using T = detail::ElementType<TRangeA>;
  static_assert(std::is_floating_point_v<T>, "InnerProduct requires floating-point elements");
  itkAssertInDebugAndIgnoreInReleaseMacro(std::distance(std::begin(a), std::end(a)) ==
                                          std::distance(std::begin(b), std::end(b)));
  return std::inner_product(std::begin(a), std::end(a), std::begin(b), T{}, std::plus<T>{}, std::multiplies<T>{});
}

/** Sum of squared magnitudes; matches vnl_vector::squared_magnitude(). */
template <typename TRange>
auto
SquaredNorm(const TRange & v)
{
  using T = detail::ElementType<TRange>;
  static_assert(detail::IsFloatingPointOrComplex<T>, "SquaredNorm requires floating-point or complex elements");
  if constexpr (std::is_floating_point_v<T>)
  {
    return InnerProduct(v, v);
  }
  else
  {
    using AbsType = detail::AbsType<T>;
    return std::accumulate(
      std::begin(v), std::end(v), AbsType{}, [](AbsType sum, const T & x) { return sum + std::norm(x); });
  }
}

/** Euclidean norm; matches vnl_vector::two_norm() and magnitude(). */
template <typename TRange>
auto
Norm(const TRange & v)
{
  using AbsType = detail::AbsType<detail::ElementType<TRange>>;
  return static_cast<AbsType>(std::sqrt(static_cast<detail::RealType<AbsType>>(SquaredNorm(v))));
}

/** Sum of absolute values; matches vnl_vector::one_norm(). */
template <typename TRange>
auto
OneNorm(const TRange & v)
{
  using T = detail::ElementType<TRange>;
  static_assert(detail::IsFloatingPointOrComplex<T>, "OneNorm requires floating-point or complex elements");
  using AbsType = detail::AbsType<T>;
  return std::accumulate(
    std::begin(v), std::end(v), AbsType{}, [](AbsType sum, const T & x) { return sum + std::abs(x); });
}

/** Largest absolute value, skipping NaN; matches vnl_vector::inf_norm(). */
template <typename TRange>
auto
InfNorm(const TRange & v)
{
  using T = detail::ElementType<TRange>;
  static_assert(detail::IsFloatingPointOrComplex<T>, "InfNorm requires floating-point or complex elements");
  using AbsType = detail::AbsType<T>;
  return std::accumulate(std::begin(v), std::end(v), AbsType{}, [](AbsType largest, const T & x) {
    const AbsType magnitude = std::abs(x);
    return magnitude > largest ? magnitude : largest;
  });
}

/** Arithmetic mean of [first, last); matches vnl_vector::mean(). */
template <typename TIterator>
auto
Mean(TIterator first, TIterator last)
{
  using T = std::decay_t<decltype(*first)>;
  static_assert(detail::IsFloatingPointOrComplex<T>, "Mean requires floating-point or complex elements");
  const auto count = static_cast<detail::AbsType<T>>(std::distance(first, last));
  return static_cast<T>(std::accumulate(first, last, T{}) / count);
}

/** Arithmetic mean of a range; matches vnl_vector::mean(). */
template <typename TRange>
auto
Mean(const TRange & v)
{
  return Mean(std::begin(v), std::end(v));
}

/** Cross product of two 3-element vectors; matches vnl_cross_3d(a, b). */
template <typename TRangeA, typename TRangeB>
auto
CrossProduct3D(const TRangeA & a, const TRangeB & b)
{
  detail::AssertThreeElements(a);
  detail::AssertThreeElements(b);
  using T = detail::ElementType<TRangeA>;
  return std::array<T, 3>{ static_cast<T>(a[1] * b[2] - a[2] * b[1]),
                           static_cast<T>(a[2] * b[0] - a[0] * b[2]),
                           static_cast<T>(a[0] * b[1] - a[1] * b[0]) };
}

/** Angle in radians between two real vectors, in [0, pi]; matches vnl's angle(a, b). */
template <typename TRangeA, typename TRangeB>
double
Angle(const TRangeA & a, const TRangeB & b)
{
  using T = detail::ElementType<TRangeA>;
  static_assert(std::is_floating_point_v<T>, "Angle requires floating-point elements");
  using RealType = detail::RealType<T>;
  const auto     dotProduct = static_cast<RealType>(InnerProduct(a, b));
  const T        squaredNorms = SquaredNorm(a) * SquaredNorm(b);
  const RealType normProduct = std::sqrt(static_cast<RealType>(squaredNorms));
  const auto     cosine = static_cast<RealType>(static_cast<T>(dotProduct / normProduct));
  if (cosine >= 1.0)
  {
    return 0.0;
  }
  if (cosine <= -1.0)
  {
    return itk::Math::pi;
  }
  return std::acos(cosine);
}

} // namespace Math
} // namespace itk::bridge

#endif
