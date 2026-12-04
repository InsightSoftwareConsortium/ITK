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
#include "itkNumericTraits.h"

#include <cmath>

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
                                                                                       double &       mean,
                                                                                       double &       variance)
{
  mean = 0.0;
  variance = 0.0;
  if (image == nullptr)
  {
    return;
  }

  const typename TImage::RegionType region = image->GetBufferedRegion();
  double                            runningMean = 0.0;
  double                            runningM2 = 0.0;
  SizeValueType                     count = 0;

  if (mask != nullptr)
  {
    ImageRegionConstIteratorWithIndex<TImage> it(image, region);
    for (it.GoToBegin(); !it.IsAtEnd(); ++it)
    {
      typename TImage::PointType physicalPoint;
      image->TransformIndexToPhysicalPoint(it.GetIndex(), physicalPoint);
      if (!mask->IsInsideInWorldSpace(physicalPoint))
      {
        continue;
      }
      const auto value = static_cast<double>(it.Get());
      if (!std::isfinite(value))
      {
        continue;
      }
      ++count;
      const double delta = value - runningMean;
      runningMean += delta / static_cast<double>(count);
      const double delta2 = value - runningMean;
      runningM2 += delta * delta2;
    }
  }
  else
  {
    ImageRegionConstIterator<TImage> it(image, region);
    for (it.GoToBegin(); !it.IsAtEnd(); ++it)
    {
      const auto value = static_cast<double>(it.Get());
      if (!std::isfinite(value))
      {
        continue;
      }
      ++count;
      const double delta = value - runningMean;
      runningMean += delta / static_cast<double>(count);
      const double delta2 = value - runningMean;
      runningM2 += delta * delta2;
    }
  }

  if (count > 0)
  {
    mean = runningMean;
    variance = runningM2 / static_cast<double>(count);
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

  ComputeImageStatistics(this->m_FixedImage.GetPointer(),
                         this->m_FixedImageMask.GetPointer(),
                         this->m_FixedIntensityOffset,
                         this->m_FixedGlobalVariance);
  ComputeImageStatistics(this->m_MovingImage.GetPointer(),
                         this->m_MovingImageMask.GetPointer(),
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
