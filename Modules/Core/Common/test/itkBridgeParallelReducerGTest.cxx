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

#include "itkBridgeMetricSumsReducer.h"
#include "itkBridgeParallelReducer.h"
#include "itkImage.h"
#include "itkImageRegionConstIterator.h"
#include "itkMultiThreaderBase.h"

#include <gtest/gtest.h>

#include <algorithm>
#include <atomic>
#include <cmath>
#include <numeric>
#include <stdexcept>
#include <thread>
#include <utility>
#include <vector>

namespace
{
// Terms whose floating-point sum depends on the order of addition.
std::vector<double>
OrderSensitiveTerms(const size_t count)
{
  std::vector<double> terms(count);
  for (size_t i = 0; i < count; ++i)
  {
    terms[i] = std::ldexp(1.0 + 0.1 * static_cast<double>(i), static_cast<int>((i * 37) % 60) - 30);
  }
  return terms;
}
} // namespace

TEST(BridgeParallelReducer, OrderedSumIgnoresDepositOrder)
{
  // 7 work units: not a power of two.
  const std::vector<double> terms = OrderSensitiveTerms(7);
  const double              expected = std::accumulate(terms.begin(), terms.end(), 0.0);

  std::vector<size_t> order(terms.size());
  std::iota(order.begin(), order.end(), size_t{});
  bool anotherOrderDiffers = false;
  do
  {
    itk::bridge::ParallelReducer<double> reducer;
    double                               unorderedSum = 0.0;
    for (const size_t i : order)
    {
      // A named copy, because MSVC does not bind `double{ terms[i] }` to `TPartial &&`.
      double term = terms[i];
      reducer.Deposit(i, std::move(term));
      unorderedSum += terms[i];
    }
    anotherOrderDiffers = anotherOrderDiffers || (unorderedSum != expected);
    double sum = 0.0;
    reducer.ReduceInto(sum);
    ASSERT_EQ(sum, expected);
    EXPECT_EQ(reducer.GetNumberOfPendingPartials(), 0u);
  } while (std::next_permutation(order.begin(), order.end()));
  // The terms must be able to expose a wrong order.
  EXPECT_TRUE(anotherOrderDiffers);
}

TEST(BridgeParallelReducer, OrderedSumFromConcurrentThreads)
{
  const std::vector<double> terms = OrderSensitiveTerms(61);
  const double              expected = std::accumulate(terms.begin(), terms.end(), 0.0);

  for (int repeat = 0; repeat < 20; ++repeat)
  {
    itk::bridge::ParallelReducer<double> reducer;
    std::vector<std::thread>             threads;
    for (size_t i = 0; i < terms.size(); ++i)
    {
      // A named copy, because MSVC does not bind `double{ terms[i] }` to `TPartial &&`.
      threads.emplace_back([&reducer, term = terms[i], i]() mutable { reducer.Deposit(i, std::move(term)); });
    }
    for (auto & thread : threads)
    {
      thread.join();
    }
    EXPECT_EQ(reducer.GetNumberOfPendingPartials(), terms.size());
    double sum = 0.0;
    reducer.ReduceInto(sum);
    ASSERT_EQ(sum, expected);
  }
}

TEST(BridgeParallelReducer, UnorderedMergesAtDeposit)
{
  using CountsType = std::vector<size_t>;
  std::atomic<size_t> merges{};
  const auto          merge = [&merges](CountsType & into, CountsType & from) {
    ++merges;
    for (size_t i = 0; i < from.size(); ++i)
    {
      into[i] += from[i];
    }
  };
  itk::bridge::ParallelReducer<CountsType, size_t, decltype(merge)> reducer(merge,
                                                                            itk::bridge::ReduceOrder::AsDeposited);
  EXPECT_EQ(reducer.GetOrder(), itk::bridge::ReduceOrder::AsDeposited);

  constexpr size_t         numberOfThreads = 37;
  std::vector<std::thread> threads;
  for (size_t t = 0; t < numberOfThreads; ++t)
  {
    threads.emplace_back([&reducer, t] { reducer.Deposit(CountsType{ 1, t }); });
  }
  for (auto & thread : threads)
  {
    thread.join();
  }
  EXPECT_EQ(reducer.GetNumberOfPendingPartials(), 1u);
  EXPECT_EQ(merges.load(), numberOfThreads - 1);

  CountsType total{ 0, 0 };
  reducer.ReduceInto(total);
  EXPECT_EQ(total[0], numberOfThreads);
  EXPECT_EQ(total[1], numberOfThreads * (numberOfThreads - 1) / 2);
}

TEST(BridgeParallelReducer, ReduceIntoAccumulatesAcrossCalls)
{
  const std::vector<double> terms = OrderSensitiveTerms(10);
  const double              expected = std::accumulate(terms.begin(), terms.end(), 0.0);

  itk::bridge::ParallelReducer<double> reducer;
  double                               sum = 0.0;
  // Two streamed pieces of five work units each, deposited in reverse.
  for (const size_t pieceBegin : { size_t{ 0 }, size_t{ 5 } })
  {
    for (size_t i = pieceBegin + 5; i-- > pieceBegin;)
    {
      // A named copy, because MSVC does not bind `double{ terms[i] }` to `TPartial &&`.
      double term = terms[i];
      reducer.Deposit(i, std::move(term));
    }
    reducer.ReduceInto(sum);
  }
  EXPECT_EQ(sum, expected);
}

TEST(BridgeParallelReducer, ReduceIntoWithoutDepositsKeepsAccumulator)
{
  itk::bridge::ParallelReducer<double> reducer;
  double                               sum = 3.5;
  reducer.ReduceInto(sum);
  EXPECT_EQ(sum, 3.5);
}

TEST(BridgeParallelReducer, DuplicateKeyThrows)
{
  itk::bridge::ParallelReducer<double> reducer;
  reducer.Deposit(4, 1.0);
  reducer.Deposit(4, 2.0);
  double sum = 0.0;
  EXPECT_THROW(reducer.ReduceInto(sum), itk::ExceptionObject);
}

TEST(BridgeParallelReducer, LocalPartialDepositsWhenItsScopeEnds)
{
  itk::bridge::ParallelReducer<double> reducer;
  {
    auto local = reducer.MakeLocal(2);
    *local += 1.5;
    EXPECT_EQ(reducer.GetNumberOfPendingPartials(), 0u);
  }
  {
    auto local = reducer.MakeLocal(1, 4.0);
    *local += 0.25;
  }
  EXPECT_EQ(reducer.GetNumberOfPendingPartials(), 2u);
  double sum = 0.0;
  reducer.ReduceInto(sum);
  EXPECT_EQ(sum, 5.75);
}

TEST(BridgeParallelReducer, LocalPartialIsDroppedOnException)
{
  itk::bridge::ParallelReducer<double> reducer;
  try
  {
    auto local = reducer.MakeLocal(0);
    *local += 1.0;
    throw std::runtime_error("work unit failed");
  }
  catch (const std::runtime_error &)
  {}
  EXPECT_EQ(reducer.GetNumberOfPendingPartials(), 0u);
}

TEST(BridgeParallelReducer, ProvidedMerges)
{
  using SumAndCountType = std::pair<double, size_t>;
  itk::bridge::ParallelReducer<SumAndCountType> sums;
  sums.Deposit(0, SumAndCountType{ 1.5, 2 });
  sums.Deposit(1, SumAndCountType{ 2.0, 3 });
  SumAndCountType total{};
  sums.ReduceInto(total);
  EXPECT_EQ(total.first, 3.5);
  EXPECT_EQ(total.second, 5u);

  itk::bridge::ParallelReducer<int, size_t, itk::bridge::ReduceByMaximum> maxima(itk::bridge::ReduceOrder::AsDeposited);
  for (const int value : { 3, 9, -2 })
  {
    auto local = maxima.MakeLocal();
    *local = value;
  }
  int maximum = -100;
  maxima.ReduceInto(maximum);
  EXPECT_EQ(maximum, 9);
}

#if defined(ITK_ALPHA_FEATURE_CXX20)
TEST(BridgeParallelReducer, LambdaTypeAsMerge)
{
  // C++20 lets a stateless lambda name the merge type, so a data member needs no functor struct.
  using MinimumMerge = decltype([](int & into, int & from) { into = std::min(into, from); });
  itk::bridge::ParallelReducer<int, size_t, MinimumMerge> minima(itk::bridge::ReduceOrder::AsDeposited);
  minima.Deposit(4);
  minima.Deposit(-7);
  int minimum = 100;
  minima.ReduceInto(minimum);
  EXPECT_EQ(minimum, -7);
}
#endif

TEST(BridgeParallelReducer, ClearForgetsDeposits)
{
  itk::bridge::ParallelReducer<double> reducer;
  reducer.Deposit(0, 1.0);
  reducer.Clear();
  double sum = 0.0;
  reducer.ReduceInto(sum);
  EXPECT_EQ(sum, 0.0);
}

TEST(BridgeParallelReducer, RegionKeyFollowsRasterOrder)
{
  using RegionType = itk::ImageRegion<3>;
  const RegionType::SizeType size{ { 4, 4, 4 } };
  const auto key = [&size](const itk::IndexValueType i, const itk::IndexValueType j, const itk::IndexValueType k) {
    return itk::bridge::MakeReduceKey(RegionType(RegionType::IndexType{ { i, j, k } }, size));
  };
  EXPECT_LT(key(9, 9, 0), key(0, 0, 1));
  EXPECT_LT(key(9, 0, 5), key(0, 1, 5));
  EXPECT_LT(key(0, 2, 5), key(1, 2, 5));
  EXPECT_LT(key(5, 5, -3), key(0, 0, -2));
  EXPECT_EQ(key(1, 2, 3), key(1, 2, 3));
  EXPECT_EQ(key(1, 2, 3), itk::bridge::MakeReduceKey(RegionType::IndexType{ { 1, 2, 3 } }));
}

TEST(BridgeParallelReducer, ImageSumIsReproducible)
{
  using ImageType = itk::Image<double, 3>;
  using RegionType = ImageType::RegionType;
  const auto image = ImageType::New();
  image->SetRegions(RegionType::SizeType{ { 37, 29, 23 } });
  image->Allocate();
  const size_t              numberOfPixels = image->GetBufferedRegion().GetNumberOfPixels();
  const std::vector<double> terms = OrderSensitiveTerms(numberOfPixels);
  std::copy(terms.begin(), terms.end(), image->GetBufferPointer());

  const auto multiThreader = itk::MultiThreaderBase::New();
  multiThreader->SetNumberOfWorkUnits(13);

  const auto parallelSum = [&]() {
    itk::bridge::ParallelReducer<double, itk::bridge::ImageRegionReduceKey<3>> reducer;
    multiThreader->ParallelizeImageRegion<3>(
      image->GetBufferedRegion(),
      [&](const RegionType & region) {
        double sum = 0.0;
        for (itk::ImageRegionConstIterator<ImageType> it(image, region); !it.IsAtEnd(); ++it)
        {
          sum += it.Get();
        }
        reducer.Deposit(itk::bridge::MakeReduceKey(region), std::move(sum));
      },
      nullptr);
    double total = 0.0;
    reducer.ReduceInto(total);
    return total;
  };

  const double first = parallelSum();
  const double serialSum = std::accumulate(terms.begin(), terms.end(), 0.0);
  EXPECT_NEAR(first, serialSum, std::abs(serialSum) * 1e-12);
  for (int repeat = 0; repeat < 50; ++repeat)
  {
    ASSERT_EQ(parallelSum(), first);
  }
}

TEST(BridgeParallelReducer, ThrowingMergeIsReportedByReduceInto)
{
  struct ThrowingMerge
  {
    void
    operator()(int &, int &) const
    {
      throw std::runtime_error("merge failed");
    }
  };
  itk::bridge::ParallelReducer<int, size_t, ThrowingMerge> reducer(itk::bridge::ReduceOrder::AsDeposited);
  reducer.Deposit(1);
  EXPECT_THROW(reducer.Deposit(2), std::runtime_error);

  itk::bridge::ParallelReducer<int> keyed;
  EXPECT_THROW(keyed.Deposit(1), itk::ExceptionObject);

  int result = 0;
  EXPECT_THROW(reducer.ReduceInto(result), itk::ExceptionObject);
  EXPECT_NO_THROW(reducer.ReduceInto(result));
  EXPECT_EQ(result, 0);
}

TEST(BridgeParallelReducer, MetricSumsWithoutAKeyAreStillCounted)
{
  itk::bridge::MetricSumsReducer<2>       reducer;
  itk::bridge::WorkUnitReduceKey<2>       firstKey;
  itk::bridge::WorkUnitReduceKey<2>       secondKey;
  const itk::bridge::WorkUnitReduceKey<2> noKey;
  firstKey.SetFromFirstIndex(itk::Index<2>{ { 0, 0 } });
  firstKey.SetFromFirstIndex(itk::Index<2>{ { 5, 5 } });
  secondKey.SetFromFirstIndex(itk::Index<2>{ { 0, 8 } });
  EXPECT_EQ(firstKey.Get(), itk::bridge::MakeReduceKey(itk::Index<2>{ { 0, 0 } }));
  EXPECT_FALSE(noKey.IsSet());

  reducer.Deposit(secondKey, 2.0, 20, 0.5);
  reducer.Deposit(noKey, 4.0, 40, 0.25);
  reducer.Deposit(firstKey, 1.0, 10, 1.0);

  double             sumOfMetricValues = 100.0;
  itk::SizeValueType numberOfPixelsProcessed = 1;
  double             sumOfSquaredChange = 0.0;
  double             metric = 0.0;
  double             rmsChange = 0.0;
  reducer.ReduceInto(sumOfMetricValues, numberOfPixelsProcessed, sumOfSquaredChange, metric, rmsChange);
  EXPECT_EQ(sumOfMetricValues, 107.0);
  EXPECT_EQ(numberOfPixelsProcessed, 71u);
  EXPECT_EQ(sumOfSquaredChange, 1.75);
  EXPECT_EQ(metric, 107.0 / 71.0);
  EXPECT_EQ(rmsChange, std::sqrt(1.75 / 71.0));

  reducer.Deposit(firstKey, 1.0, 1, 1.0);
  reducer.Deposit(noKey, 1.0, 1, 1.0);
  reducer.Clear();
  reducer.ReduceInto(sumOfMetricValues, numberOfPixelsProcessed, sumOfSquaredChange, metric, rmsChange);
  EXPECT_EQ(numberOfPixelsProcessed, 71u);
}
