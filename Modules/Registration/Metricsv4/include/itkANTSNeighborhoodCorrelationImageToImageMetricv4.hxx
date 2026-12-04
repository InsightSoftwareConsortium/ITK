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
#ifndef itkANTSNeighborhoodCorrelationImageToImageMetricv4_hxx
#define itkANTSNeighborhoodCorrelationImageToImageMetricv4_hxx

#include "itkImageRegionConstIterator.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkMultiThreaderBase.h"
#include "itkNumericTraits.h"

#include <cmath>
#include <vector>

namespace itk
{

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
template <typename TImage, typename TMask>
void
ANTSNeighborhoodCorrelationImageToImageMetricv4<TFixedImage,
                                                TMovingImage,
                                                TVirtualImage,
                                                TInternalComputationValueType,
                                                TMetricTraits>::ComputeImageStatistics(const TImage * image,
                                                                                       const TMask *  mask,
                                                                                       MultiThreaderBase *
                                                                                                multiThreader,
                                                                                       double & mean,
                                                                                       double & variance)
{
  mean = 0.0;
  variance = 0.0;
  if (image == nullptr)
  {
    return;
  }

  const typename TImage::RegionType region = image->GetBufferedRegion();
  const SizeValueType               numberOfPixels = region.GetNumberOfPixels();
  if (numberOfPixels == 0)
  {
    return;
  }

  struct RegionStats
  {
    SizeValueType count{ 0 };
    double        mean{ 0.0 };
    double        m2{ 0.0 };
  };

  const auto accumulateRegion = [image, mask](const typename TImage::RegionType & subRegion) {
    RegionStats stats;
    const auto  update = [&stats](const double value) {
      if (!std::isfinite(value))
      {
        return;
      }
      ++stats.count;
      const double delta = value - stats.mean;
      stats.mean += delta / static_cast<double>(stats.count);
      const double delta2 = value - stats.mean;
      stats.m2 += delta * delta2;
    };

    if (mask != nullptr)
    {
      for (ImageRegionConstIteratorWithIndex<TImage> it(image, subRegion); !it.IsAtEnd(); ++it)
      {
        typename TImage::PointType physicalPoint;
        image->TransformIndexToPhysicalPoint(it.GetIndex(), physicalPoint);
        if (mask->IsInsideInWorldSpace(physicalPoint))
        {
          update(static_cast<double>(it.Get()));
        }
      }
    }
    else
    {
      for (ImageRegionConstIterator<TImage> it(image, subRegion); !it.IsAtEnd(); ++it)
      {
        update(static_cast<double>(it.Get()));
      }
    }
    return stats;
  };

  constexpr unsigned int  outerDim = TImage::ImageDimension - 1;
  const SizeValueType     numSlices = region.GetSize(outerDim);
  constexpr SizeValueType parallelPixelThreshold = 4096;

  if (TImage::ImageDimension > 1 && multiThreader != nullptr && numSlices > 1 &&
      numberOfPixels >= parallelPixelThreshold)
  {
    const IndexValueType     startOuter = region.GetIndex(outerDim);
    std::vector<RegionStats> sliceStats(numSlices);

    multiThreader->ParallelizeArray(
      0,
      numSlices,
      [&region, startOuter, &sliceStats, &accumulateRegion](const SizeValueType sliceIndex) {
        constexpr unsigned int      sliceDim = TImage::ImageDimension - 1;
        typename TImage::RegionType sliceRegion = region;
        sliceRegion.SetIndex(sliceDim, startOuter + static_cast<IndexValueType>(sliceIndex));
        sliceRegion.SetSize(sliceDim, 1);
        sliceStats[sliceIndex] = accumulateRegion(sliceRegion);
      },
      nullptr);

    // Merge slices in fixed order with Chan's parallel variance formula so results are independent of thread count.
    SizeValueType totalCount = 0;
    double        totalMean = 0.0;
    double        totalM2 = 0.0;
    for (const RegionStats & s : sliceStats)
    {
      if (s.count == 0)
      {
        continue;
      }
      const SizeValueType combinedCount = totalCount + s.count;
      const double        delta = s.mean - totalMean;
      const double        weight = static_cast<double>(s.count) / static_cast<double>(combinedCount);
      totalMean += delta * weight;
      totalM2 += s.m2 + delta * delta * static_cast<double>(totalCount) * weight;
      totalCount = combinedCount;
    }

    if (totalCount > 0)
    {
      mean = totalMean;
      variance = totalM2 / static_cast<double>(totalCount);
    }
    return;
  }

  const RegionStats stats = accumulateRegion(region);
  if (stats.count > 0)
  {
    mean = stats.mean;
    variance = stats.m2 / static_cast<double>(stats.count);
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
ANTSNeighborhoodCorrelationImageToImageMetricv4<TFixedImage,
                                                TMovingImage,
                                                TVirtualImage,
                                                TInternalComputationValueType,
                                                TMetricTraits>::ANTSNeighborhoodCorrelationImageToImageMetricv4()
{
  // initialize radius. note that a radius of 1 can be unstable
  using RadiusValueType = typename RadiusType::SizeValueType;
  this->m_Radius.Fill(static_cast<RadiusValueType>(2));
  // We have our own GetValueAndDerivativeThreader's that we want
  // ImageToImageMetricv4 to use.
  this->m_DenseGetValueAndDerivativeThreader =
    ANTSNeighborhoodCorrelationImageToImageMetricv4DenseGetValueAndDerivativeThreaderType::New();
  this->m_SparseGetValueAndDerivativeThreader =
    ANTSNeighborhoodCorrelationImageToImageMetricv4SparseGetValueAndDerivativeThreaderType::New();
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ANTSNeighborhoodCorrelationImageToImageMetricv4<TFixedImage,
                                                TMovingImage,
                                                TVirtualImage,
                                                TInternalComputationValueType,
                                                TMetricTraits>::Initialize()
{
  Superclass::Initialize();

  MultiThreaderBase * multiThreader = this->GetUseSampledPointSet()
                                        ? this->m_SparseGetValueAndDerivativeThreader->GetMultiThreader()
                                        : this->m_DenseGetValueAndDerivativeThreader->GetMultiThreader();

  ComputeImageStatistics(this->m_FixedImage.GetPointer(),
                         this->m_FixedImageMask.GetPointer(),
                         multiThreader,
                         this->m_FixedIntensityOffset,
                         this->m_FixedGlobalVariance);
  ComputeImageStatistics(this->m_MovingImage.GetPointer(),
                         this->m_MovingImageMask.GetPointer(),
                         multiThreader,
                         this->m_MovingIntensityOffset,
                         this->m_MovingGlobalVariance);
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ANTSNeighborhoodCorrelationImageToImageMetricv4<TFixedImage,
                                                TMovingImage,
                                                TVirtualImage,
                                                TInternalComputationValueType,
                                                TMetricTraits>::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);
  os << indent << "Correlation window radius: " << m_Radius << std::endl;
  os << indent << "RelativeVarianceThreshold: " << m_RelativeVarianceThreshold << std::endl;
}

} // end namespace itk

#endif
