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

#include "itkBridgeMathReductions.h"
#include "itkArray.h"
#include "itkPoint.h"
#include "itkVector.h"
#include "vnl/vnl_c_vector.h"
#include "vnl/vnl_vector.h"
#include "vnl/vnl_vector_fixed.h"
#include <gtest/gtest.h>
#include <cmath>
#include <complex>
#include <limits>
#include <random>
#include <vector>

namespace
{
namespace bm = itk::bridge::Math;

template <typename T>
vnl_vector<T>
RandomVector(unsigned int n, std::mt19937 & generator)
{
  std::uniform_real_distribution<double> uniform(-10.0, 10.0);
  vnl_vector<T>                          v(n);
  for (auto & x : v)
  {
    x = static_cast<T>(uniform(generator));
  }
  return v;
}

// GCC's default -ffp-contract=fast may fuse vnl's products differently, so only sums of products get a tolerance.
#if defined(__GNUC__) && !defined(__clang__)
constexpr bool productsAreExact = false;
#else
constexpr bool productsAreExact = true;
#endif

template <typename T>
void
ExpectSameOrNear(T actual, T expected, T tolerance)
{
  if constexpr (productsAreExact)
  {
    EXPECT_EQ(actual, expected);
  }
  else
  {
    EXPECT_NEAR(actual, expected, tolerance);
  }
}

template <typename T>
void
ExpectMatchesVnl(const vnl_vector<T> & a, const vnl_vector<T> & b)
{
  constexpr T relativeTolerance = 4 * std::numeric_limits<T>::epsilon();
  EXPECT_EQ(bm::OneNorm(a), a.one_norm());
  EXPECT_EQ(bm::InfNorm(a), a.inf_norm());
  EXPECT_EQ(bm::Mean(a), a.mean());
  ExpectSameOrNear(bm::SquaredNorm(a), a.squared_magnitude(), relativeTolerance * a.squared_magnitude());
  ExpectSameOrNear(bm::Norm(a), a.two_norm(), relativeTolerance * a.two_norm());
  ExpectSameOrNear<double>(bm::Angle(a, b), angle(a, b), 1e-6);
  const T tolerance = relativeTolerance * a.two_norm() * b.two_norm();
  const T inner = vnl_c_vector<T>::inner_product(a.data_block(), b.data_block(), a.size());
  ExpectSameOrNear(bm::InnerProduct(a, b), inner, tolerance);
  const T dot = vnl_c_vector<T>::dot_product(a.data_block(), b.data_block(), a.size());
  ExpectSameOrNear(bm::DotProduct(a, b), dot, tolerance);
  ExpectSameOrNear(bm::DotProduct(a.begin(), a.end(), b.begin()), dot, tolerance);
}
} // namespace

TEST(BridgeMathReductions, MatchesVnlDouble)
{
  std::mt19937 generator(7);
  for (unsigned int n = 1; n <= 300; ++n)
  {
    ExpectMatchesVnl(RandomVector<double>(n, generator), RandomVector<double>(n, generator));
  }
}

TEST(BridgeMathReductions, MatchesVnlFloat)
{
  std::mt19937 generator(11);
  for (unsigned int n = 1; n <= 300; ++n)
  {
    ExpectMatchesVnl(RandomVector<float>(n, generator), RandomVector<float>(n, generator));
  }
}

TEST(BridgeMathReductions, KnownValues)
{
  const itk::Vector<double, 3> v = itk::MakeVector(3.0, -4.0, 12.0);
  EXPECT_EQ(bm::SquaredNorm(v), 169.0);
  EXPECT_EQ(bm::Norm(v), 13.0);
  EXPECT_EQ(bm::OneNorm(v), 19.0);
  EXPECT_EQ(bm::InfNorm(v), 12.0);
  EXPECT_EQ(bm::Mean(v), 11.0 / 3.0);

  const auto p = itk::MakePoint(6.0f, 8.0f);
  EXPECT_EQ(bm::Norm(p), 10.0f);

  itk::Array<double> array(4);
  array.Fill(-2.5);
  EXPECT_EQ(bm::OneNorm(array), 10.0);
  EXPECT_EQ(bm::Mean(array), -2.5);

  const std::vector<double> values{ 1.0, -2.0, 3.0, 6.0 };
  EXPECT_EQ(bm::InnerProduct(values, values), 50.0);
  EXPECT_EQ(bm::Mean(values.begin(), values.begin() + 3), 2.0 / 3.0);
}

// CrossProduct3D stays exact for integer vectors, like itk::CrossProduct.
TEST(BridgeMathReductions, IntegerCrossProduct)
{
  itk::Vector<short, 3> s;
  s[0] = 3;
  s[1] = -4;
  s[2] = 12;
  itk::Vector<short, 3> e;
  e.Fill(0);
  e[0] = 1;
  const auto cross = bm::CrossProduct3D(e, s);
  EXPECT_EQ(cross[0], 0);
  EXPECT_EQ(cross[1], -12);
  EXPECT_EQ(cross[2], -4);
}

TEST(BridgeMathReductions, Angle)
{
  const itk::Vector<double, 3> x = itk::MakeVector(1.0, 0.0, 0.0);
  const itk::Vector<double, 3> y = itk::MakeVector(0.0, 2.0, 0.0);
  EXPECT_DOUBLE_EQ(bm::Angle(x, y), std::acos(0.0));
  EXPECT_EQ(bm::Angle(x, x), 0.0);
  EXPECT_DOUBLE_EQ(bm::Angle(x, -x), std::acos(-1.0));
}

TEST(BridgeMathReductions, InfNormSkipsNaN)
{
  vnl_vector<double> v(3);
  v[0] = 1.0;
  v[1] = std::numeric_limits<double>::quiet_NaN();
  v[2] = -3.0;
  EXPECT_EQ(bm::InfNorm(v), v.inf_norm());
  EXPECT_EQ(bm::InfNorm(v), 3.0);
}

TEST(BridgeMathReductions, FixedVectors)
{
  const vnl_vector_fixed<double, 3> v(2.0, -3.0, 6.0);
  EXPECT_EQ(bm::Norm(v), 7.0);
  EXPECT_EQ(bm::Norm(v), v.two_norm());
}

TEST(BridgeMathReductions, CrossProduct3D)
{
  const itk::Vector<double, 3> x = itk::MakeVector(1.0, 0.0, 0.0);
  const itk::Vector<double, 3> y = itk::MakeVector(0.0, 1.0, 0.0);
  const auto                   z = bm::CrossProduct3D(x, y);
  EXPECT_EQ(z[0], 0.0);
  EXPECT_EQ(z[1], 0.0);
  EXPECT_EQ(z[2], 1.0);

  vnl_vector<float> a(3);
  vnl_vector<float> b(3);
  a[0] = 2.0f;
  a[1] = 3.0f;
  a[2] = 4.0f;
  b[0] = 5.0f;
  b[1] = 6.0f;
  b[2] = 7.0f;
  const auto c = bm::CrossProduct3D(a, b);
  EXPECT_EQ(c[0], -3.0f);
  EXPECT_EQ(c[1], 6.0f);
  EXPECT_EQ(c[2], -3.0f);
  EXPECT_FLOAT_EQ(bm::Norm(c), std::sqrt(54.0f));
}

TEST(BridgeMathReductions, MatchesVnlComplex)
{
  std::mt19937                           generator(13);
  std::uniform_real_distribution<double> uniform(-10.0, 10.0);
  for (unsigned int n = 1; n <= 100; ++n)
  {
    vnl_vector<std::complex<double>> v(n);
    for (auto & x : v)
    {
      x = { uniform(generator), uniform(generator) };
    }
    constexpr double relativeTolerance = 4 * std::numeric_limits<double>::epsilon();
    EXPECT_EQ(bm::OneNorm(v), v.one_norm());
    EXPECT_EQ(bm::InfNorm(v), v.inf_norm());
    EXPECT_EQ(bm::Mean(v), v.mean());
    ExpectSameOrNear(bm::SquaredNorm(v), v.squared_magnitude(), relativeTolerance * v.squared_magnitude());
    ExpectSameOrNear(bm::Norm(v), v.two_norm(), relativeTolerance * v.two_norm());
  }
  const std::complex<float>              z(3.0f, 4.0f);
  const std::vector<std::complex<float>> w{ z, z };
  EXPECT_EQ(bm::SquaredNorm(w), 50.0f);
  EXPECT_EQ(bm::OneNorm(w), 10.0f);
  EXPECT_EQ(bm::InfNorm(w), 5.0f);
}
