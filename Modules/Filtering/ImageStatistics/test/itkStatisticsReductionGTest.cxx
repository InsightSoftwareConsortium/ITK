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

#include "itkLabelStatisticsImageFilter.h"
#include "itkStatisticsImageFilter.h"

#include "itkImage.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkMultiThreaderBase.h"

#include <gtest/gtest.h>

#include <cmath>
#include <vector>

namespace
{
using ImageType = itk::Image<float, 2>;
using LabelImageType = itk::Image<unsigned char, 2>;
constexpr unsigned int numberOfLabels = 3;

template <typename TImage, typename TValueOfIndex>
typename TImage::Pointer
MakeImage(TValueOfIndex valueOfIndex)
{
  auto image = TImage::New();
  image->SetRegions(typename TImage::SizeType{ { 61, 47 } });
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<TImage> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(valueOfIndex(it.GetIndex()));
  }
  return image;
}

ImageType::Pointer
MakeValues()
{
  // Values whose sum depends on the order of the additions.
  return MakeImage<ImageType>([](const ImageType::IndexType & index) {
    return static_cast<float>(std::sqrt(1.0 + index[0] + 1000.0 * index[1]) * 1e-3);
  });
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

constexpr unsigned int workUnitCounts[] = { 1, 2, 5, 13 };
} // namespace

TEST(StatisticsReduction, StatisticsAreTheSameBitsForEveryWorkUnitCount)
{
  const ReductionPieces pieces(7);
  const auto            image = MakeValues();
  std::vector<double>   sums;
  std::vector<double>   sigmas;
  for (const unsigned int workUnits : workUnitCounts)
  {
    auto filter = itk::StatisticsImageFilter<ImageType>::New();
    filter->SetInput(image);
    filter->SetNumberOfWorkUnits(workUnits);
    filter->Update();
    sums.push_back(filter->GetSum());
    sigmas.push_back(filter->GetSigma());
  }
  for (size_t i = 1; i < sums.size(); ++i)
  {
    EXPECT_EQ(sums[i], sums[0]) << workUnitCounts[i] << " work units";
    EXPECT_EQ(sigmas[i], sigmas[0]) << workUnitCounts[i] << " work units";
  }
}

TEST(StatisticsReduction, LabelStatisticsAreTheSameBitsForEveryWorkUnitCount)
{
  const ReductionPieces pieces(7);
  const auto            image = MakeValues();
  const auto            labels = MakeImage<LabelImageType>([](const LabelImageType::IndexType & index) {
    return static_cast<unsigned char>((index[0] + 2 * index[1]) % numberOfLabels);
  });

  using FilterType = itk::LabelStatisticsImageFilter<ImageType, LabelImageType>;
  std::vector<std::vector<double>> results;
  for (const unsigned int workUnits : workUnitCounts)
  {
    auto filter = FilterType::New();
    filter->SetInput(image);
    filter->SetLabelInput(labels);
    filter->SetNumberOfWorkUnits(workUnits);
    filter->SetNumberOfStreamDivisions(3);
    filter->SetHistogramParameters(64, 0.0, 0.25);
    filter->UseHistogramsOn();
    filter->Update();

    std::vector<double> result;
    itk::SizeValueType  totalFrequency = 0;
    for (unsigned char label = 0; label < numberOfLabels; ++label)
    {
      result.push_back(filter->GetSum(label));
      result.push_back(filter->GetSigma(label));
      result.push_back(filter->GetMedian(label));
      totalFrequency += filter->GetHistogram(label)->GetTotalFrequency();
    }
    EXPECT_EQ(totalFrequency, image->GetBufferedRegion().GetNumberOfPixels());

    // A second run must not add to the histograms of the first.
    filter->Modified();
    filter->Update();
    EXPECT_EQ(filter->GetHistogram(0)->GetTotalFrequency() + filter->GetHistogram(1)->GetTotalFrequency() +
                filter->GetHistogram(2)->GetTotalFrequency(),
              totalFrequency);
    results.push_back(result);
  }
  for (size_t i = 1; i < results.size(); ++i)
  {
    EXPECT_EQ(results[i], results[0]) << workUnitCounts[i] << " work units";
  }
}
