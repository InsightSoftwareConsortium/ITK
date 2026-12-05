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
#ifndef itkScalarAnisotropicDiffusionFunction_hxx
#define itkScalarAnisotropicDiffusionFunction_hxx

#include "itkConstNeighborhoodIterator.h"
#include "itkNeighborhoodAlgorithm.h"
#include "itkMultiThreaderBase.h"
#include "itkZeroFluxNeumannBoundaryCondition.h"

#include <numeric>
#include <vector>

namespace itk
{
template <typename TImage>
void
ScalarAnisotropicDiffusionFunction<TImage>::CalculateAverageGradientMagnitudeSquared(TImage * ip)
{
  using IteratorType = ConstNeighborhoodIterator<TImage>;
  using FacesCalculatorType = NeighborhoodAlgorithm::ImageBoundaryFacesCalculator<TImage>;
  using AccumulateType = typename NumericTraits<PixelType>::AccumulateType;
  using RegionType = typename TImage::RegionType;

  constexpr unsigned int slabDirection{ ImageDimension - 1 };
  const RegionType       region = ip->GetRequestedRegion();
  const SizeValueType    numberOfSlabs = region.GetSize(slabDirection);

  // One sum per slab, added in slab order, keeps the result independent of the number of threads.
  std::vector<AccumulateType> slabSums(numberOfSlabs, AccumulateType{});

  const auto accumulateSlab = [&](SizeValueType slab) {
    RegionType slabRegion = region;
    slabRegion.SetIndex(slabDirection, region.GetIndex(slabDirection) + static_cast<IndexValueType>(slab));
    slabRegion.SetSize(slabDirection, 1);

    const auto                               radius = MakeFilled<typename IteratorType::RadiusType>(1);
    ZeroFluxNeumannBoundaryCondition<TImage> boundaryCondition;
    AccumulateType                           sum{};
    FacesCalculatorType                      facesCalculator;
    for (const auto & face : facesCalculator(ip, slabRegion, radius))
    {
      // One 1-D neighborhood per axis is cheaper than a single N-d neighborhood.
      IteratorType iterators[ImageDimension];
      for (unsigned int i = 0; i < ImageDimension; ++i)
      {
        typename IteratorType::RadiusType axisRadius{};
        axisRadius[i] = 1;
        iterators[i] = IteratorType(axisRadius, ip, face);
        iterators[i].OverrideBoundaryCondition(&boundaryCondition);
        iterators[i].GoToBegin();
      }
      while (!iterators[0].IsAtEnd())
      {
        for (unsigned int i = 0; i < ImageDimension; ++i)
        {
          // A radius-1 neighborhood along one axis holds { previous, center, next }.
          PixelRealType       val = iterators[i].GetPixel(2) - iterators[i].GetPixel(0);
          const PixelRealType tempval = val / -2.0f;
          val = tempval * this->m_ScaleCoefficients[i];
          sum += val * val;
          ++iterators[i];
        }
      }
    }
    slabSums[slab] = sum;
  };

  const auto threader = MultiThreaderBase::New();
  if (this->GetNumberOfWorkUnits() > 0)
  {
    threader->SetNumberOfWorkUnits(this->GetNumberOfWorkUnits());
  }
  threader->ParallelizeArray(0, numberOfSlabs, accumulateSlab, nullptr);

  const auto accumulator = std::accumulate(slabSums.cbegin(), slabSums.cend(), AccumulateType{});
  this->SetAverageGradientMagnitudeSquared(static_cast<double>(accumulator / region.GetNumberOfPixels()));
}
} // end namespace itk

#endif
