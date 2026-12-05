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

#include "itkMultiThreaderBase.h"
#include "itkPlatformMultiThreader.h"
#include "itkPoolMultiThreader.h"
#if defined(ITK_USE_TBB)
#  include "itkTBBMultiThreader.h"
#endif
#include "itkImageRegion.h"

#include <gtest/gtest.h>

#include <cmath>
#include <stdexcept>
#include <vector>

namespace
{
using RegionType = itk::ImageRegion<2>;

std::vector<itk::MultiThreaderBase::Pointer>
MakeThreaders()
{
  std::vector<itk::MultiThreaderBase::Pointer> threaders;
  threaders.emplace_back(itk::PlatformMultiThreader::New());
  threaders.emplace_back(itk::PoolMultiThreader::New());
#if defined(ITK_USE_TBB)
  threaders.emplace_back(itk::TBBMultiThreader::New());
#endif
  return threaders;
}

// A sum whose value depends on the order of the additions.
void
AccumulateRegion(const RegionType & region, double & sum)
{
  for (itk::IndexValueType y = region.GetIndex(1); y < region.GetUpperIndex()[1] + 1; ++y)
  {
    for (itk::IndexValueType x = region.GetIndex(0); x < region.GetUpperIndex()[0] + 1; ++x)
    {
      sum += std::sqrt(static_cast<double>(1 + x + 1000 * y)) * 1e-3;
    }
  }
}

double
Reduce(itk::MultiThreaderBase * threader, const RegionType & region)
{
  return threader->ParallelReduceImageRegion<2>(
    region, 0.0, AccumulateRegion, [](double & into, double & from) { into += from; }, nullptr);
}

class ReductionPieces
{
public:
  explicit ReductionPieces(const itk::SizeValueType numberOfPieces)
  {
    itk::MultiThreaderBase::SetGlobalDefaultNumberOfReductionPieces(numberOfPieces);
  }
  ~ReductionPieces() { itk::MultiThreaderBase::SetGlobalDefaultNumberOfReductionPieces(m_Previous); }

private:
  itk::SizeValueType m_Previous{ itk::MultiThreaderBase::GetGlobalDefaultNumberOfReductionPieces() };
};
} // namespace

TEST(MultiThreaderParallelReduce, CountsEveryPixelOnce)
{
  const RegionType region{ itk::Index<2>{ { -3, 7 } }, itk::Size<2>{ { 61, 47 } } };
  for (const auto & threader : MakeThreaders())
  {
    for (const itk::ThreadIdType workUnits : { 1, 2, 5, 16 })
    {
      threader->SetNumberOfWorkUnits(workUnits);
      const itk::SizeValueType count = threader->ParallelReduceImageRegion<2>(
        region,
        itk::SizeValueType{},
        [](const RegionType & piece, itk::SizeValueType & partial) { partial += piece.GetNumberOfPixels(); },
        [](itk::SizeValueType & into, itk::SizeValueType & from) { into += from; },
        nullptr);
      EXPECT_EQ(count, region.GetNumberOfPixels()) << threader->GetNameOfClass() << ' ' << workUnits;
    }
  }
}

TEST(MultiThreaderParallelReduce, RepeatedRunsGiveTheSameBits)
{
  const RegionType region{ itk::Index<2>{}, itk::Size<2>{ { 257, 193 } } };
  for (const auto & threader : MakeThreaders())
  {
    threader->SetNumberOfWorkUnits(7);
    const double first = Reduce(threader, region);
    for (int run = 0; run < 20; ++run)
    {
      EXPECT_EQ(Reduce(threader, region), first) << threader->GetNameOfClass();
    }
  }
}

TEST(MultiThreaderParallelReduce, FixedPiecesGiveTheSameBitsForEveryThreaderAndThreadCount)
{
  const RegionType      region{ itk::Index<2>{}, itk::Size<2>{ { 257, 193 } } };
  const ReductionPieces pieces(32);

  const auto serialThreader = itk::PlatformMultiThreader::New();
  serialThreader->SetNumberOfWorkUnits(1);
  const double expected = Reduce(serialThreader, region);

  for (const auto & threader : MakeThreaders())
  {
    for (const itk::ThreadIdType workUnits : { 1, 2, 3, 8, 13 })
    {
      threader->SetNumberOfWorkUnits(workUnits);
      EXPECT_EQ(Reduce(threader, region), expected) << threader->GetNameOfClass() << ' ' << workUnits;
    }
  }
}

TEST(MultiThreaderParallelReduce, PieceCountChangesTheRoundingOnly)
{
  const RegionType region{ itk::Index<2>{}, itk::Size<2>{ { 257, 193 } } };
  const auto       threader = itk::PoolMultiThreader::New();
  threader->SetNumberOfWorkUnits(4);
  const double          byWorkUnits = Reduce(threader, region);
  const ReductionPieces pieces(64);
  EXPECT_NEAR(Reduce(threader, region), byWorkUnits, 1e-9 * byWorkUnits);
}

TEST(MultiThreaderParallelReduce, ExceptionPropagates)
{
  const RegionType region{ itk::Index<2>{}, itk::Size<2>{ { 64, 64 } } };
  for (const auto & threader : MakeThreaders())
  {
    threader->SetNumberOfWorkUnits(4);
    EXPECT_ANY_THROW(static_cast<void>(threader->ParallelReduceImageRegion<2>(
      region,
      0,
      [](const RegionType &, int &) { throw std::runtime_error("piece failed"); },
      [](int & into, int & from) { into += from; },
      nullptr)))
      << threader->GetNameOfClass();
  }
}

TEST(MultiThreaderParallelReduce, MergeExceptionPropagates)
{
  const RegionType region{ itk::Index<2>{}, itk::Size<2>{ { 64, 64 } } };
  for (const auto & threader : MakeThreaders())
  {
    threader->SetNumberOfWorkUnits(4);
    EXPECT_THROW(static_cast<void>(threader->ParallelReduceImageRegion<2>(
                   region,
                   0,
                   [](const RegionType &, int & partial) { ++partial; },
                   [](int &, int &) { throw std::runtime_error("merge failed"); },
                   nullptr)),
                 std::runtime_error)
      << threader->GetNameOfClass();
  }
}

TEST(MultiThreaderParallelReduce, MorePiecesThanRowsCountsEveryPixelOnce)
{
  const RegionType      region{ itk::Index<2>{ { -3, 5 } }, itk::Size<2>{ { 9, 4 } } };
  const ReductionPieces pieces(64);
  for (const auto & threader : MakeThreaders())
  {
    threader->SetNumberOfWorkUnits(3);
    const itk::SizeValueType count = threader->ParallelReduceImageRegion<2>(
      region,
      itk::SizeValueType{},
      [](const RegionType & piece, itk::SizeValueType & partial) { partial += piece.GetNumberOfPixels(); },
      [](itk::SizeValueType & into, itk::SizeValueType & from) { into += from; },
      nullptr);
    EXPECT_EQ(count, region.GetNumberOfPixels()) << threader->GetNameOfClass();
  }
}
