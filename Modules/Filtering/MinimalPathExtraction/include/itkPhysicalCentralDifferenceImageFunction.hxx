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
#ifndef itkPhysicalCentralDifferenceImageFunction_hxx
#define itkPhysicalCentralDifferenceImageFunction_hxx

#include <algorithm>

namespace itk
{


template <typename TInputImage, typename TCoordRep>
PhysicalCentralDifferenceImageFunction<TInputImage, TCoordRep>::PhysicalCentralDifferenceImageFunction()
{
  m_Interpolator = InterpolateImageFunctionType::New();
}


template <typename TInputImage, typename TCoordRep>
void
PhysicalCentralDifferenceImageFunction<TInputImage, TCoordRep>::PrintSelf(std::ostream & os, Indent indent) const
{
  this->Superclass::PrintSelf(os, indent);
}


template <typename TInputImage, typename TCoordRep>
typename PhysicalCentralDifferenceImageFunction<TInputImage, TCoordRep>::OutputType
PhysicalCentralDifferenceImageFunction<TInputImage, TCoordRep>::Evaluate(const PointType & point) const
{
  return this->EvaluateWithInterpolator(point, *m_Interpolator);
}


template <typename TInputImage, typename TCoordRep>
typename PhysicalCentralDifferenceImageFunction<TInputImage, TCoordRep>::OutputType
PhysicalCentralDifferenceImageFunction<TInputImage, TCoordRep>::EvaluateWithInterpolator(
  const PointType &        point,
  const InterpolatorType & interpolator) const
{
  OutputType derivative;
  derivative.Fill(0.0);

  const auto * const image = this->GetInputImage();
  const auto &       spacing = image->GetSpacing();

  const auto constrainSample = [this, image, &interpolator](PointType & sample) {
    if (interpolator.IsInsideBuffer(sample))
    {
      return true;
    }

    // Extend the image with its boundary values when the stencil crosses the buffer edge.
    auto index = image->template TransformPhysicalPointToContinuousIndex<TCoordRep>(sample);
    for (unsigned int axis = 0; axis < ImageDimension; ++axis)
    {
      index[axis] = std::clamp(index[axis],
                               static_cast<TCoordRep>(this->GetStartIndex()[axis]),
                               static_cast<TCoordRep>(this->GetEndIndex()[axis]));
    }
    image->TransformContinuousIndexToPhysicalPoint(index, sample);
    return interpolator.IsInsideBuffer(sample);
  };

  for (unsigned int dim = 0; dim < ImageDimension; ++dim)
  {
    PointType pointLeft(point);
    PointType pointRight(point);
    pointLeft[dim] -= spacing[dim];
    pointRight[dim] += spacing[dim];
    if (constrainSample(pointLeft) && constrainSample(pointRight))
    {
      const TCoordRep valueLeft = interpolator.Evaluate(pointLeft);
      const TCoordRep valueRight = interpolator.Evaluate(pointRight);
      derivative[dim] = (valueRight - valueLeft) * (0.5 / spacing[dim]);
    }
  }

  return derivative;
}

} // end namespace itk

#endif
