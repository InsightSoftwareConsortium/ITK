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
#ifndef itkMetricv4TestHelpers_h
#define itkMetricv4TestHelpers_h

#include "itkCompositeTransform.h"
#include "itkDisplacementFieldTransform.h"
#include "itkImageRegionIterator.h"
#include "itkMakeFilled.h"

#include <type_traits>

namespace itk::Testing
{
/** Make a cubic image whose pixel values rise by 0.5 in buffer order. */
template <typename TImage>
typename TImage::Pointer
MakeMetricv4RampImage(const SizeValueType sideLength)
{
  static_assert(std::is_floating_point_v<typename TImage::PixelType>, "The ramp needs a floating-point pixel type.");
  auto image = TImage::New();
  image->SetRegions(TImage::SizeType::Filled(sideLength));
  image->AllocateInitialized();
  typename TImage::PixelType value{};
  for (ImageRegionIterator<TImage> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(value += 0.5F);
  }
  return image;
}

/** Make a zero displacement field transform on the grid of \c image. */
template <typename TImage>
auto
MakeMetricv4ZeroFieldTransform(const TImage * image)
{
  using TransformType = DisplacementFieldTransform<double, TImage::ImageDimension>;
  auto field = TransformType::DisplacementFieldType::New();
  field->CopyInformation(image);
  field->SetRegions(image->GetBufferedRegion());
  field->AllocateInitialized();
  auto transform = TransformType::New();
  transform->SetDisplacementField(field);
  return transform;
}

/** Compose \c first and \c second, with both optimized. */
template <unsigned int VDimension>
typename CompositeTransform<double, VDimension>::Pointer
MakeMetricv4FullyOptimizedComposite(Transform<double, VDimension, VDimension> * first,
                                    Transform<double, VDimension, VDimension> * second)
{
  auto composite = CompositeTransform<double, VDimension>::New();
  composite->AddTransform(first);
  composite->AddTransform(second);
  composite->SetAllTransformsToOptimizeOn();
  return composite;
}

/** Set the virtual domain of \c metric to the grid of \c image. */
template <typename TMetric, typename TImage>
void
SetMetricv4VirtualDomain(TMetric * metric, const TImage * image)
{
  metric->SetVirtualDomain(image->GetSpacing(), image->GetOrigin(), image->GetDirection(), image->GetBufferedRegion());
}

/** Give \c metric four fixed points on the diagonal and moving points shifted by 0.5 along the first axis. */
template <typename TPointSetMetric>
void
SetMetricv4TestPointSets(TPointSetMetric * metric)
{
  using PointSetType = typename TPointSetMetric::FixedPointSetType;
  auto fixedPoints = PointSetType::New();
  auto movingPoints = PointSetType::New();
  for (IdentifierType n = 0; n < 4; ++n)
  {
    auto point = MakeFilled<typename PointSetType::PointType>(1.0F + static_cast<float>(n));
    fixedPoints->SetPoint(n, point);
    point[0] += 0.5F;
    movingPoints->SetPoint(n, point);
  }
  metric->SetFixedPointSet(fixedPoints);
  metric->SetMovingPointSet(movingPoints);
}
} // namespace itk::Testing

#endif
