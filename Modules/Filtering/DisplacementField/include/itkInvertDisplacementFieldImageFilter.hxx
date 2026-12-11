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
#ifndef itkInvertDisplacementFieldImageFilter_hxx
#define itkInvertDisplacementFieldImageFilter_hxx


#include "itkComposeDisplacementFieldsImageFilter.h"
#include "itkImageDuplicator.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionIteratorWithIndex.h"
#include <mutex>
#include "itkProgressTransformer.h"

namespace itk
{

/*
 * InvertDisplacementFieldImageFilter class definitions
 */
template <typename TInputImage, typename TOutputImage>
InvertDisplacementFieldImageFilter<TInputImage, TOutputImage>::InvertDisplacementFieldImageFilter()
  : m_Interpolator(DefaultInterpolatorType::New())
  , m_MaxErrorToleranceThreshold(0.1)
  , m_MeanErrorToleranceThreshold(0.001)
  , m_ComposedField(DisplacementFieldType::New())
  , m_ScaledNormImage(RealImageType::New())
  , m_MaxErrorNorm(0.0)
  , m_MeanErrorNorm(0.0)
{
  this->Self::SetPrimaryInputName("DisplacementField");
  this->Self::AddOptionalInputName("InverseFieldInitialEstimate");

  this->DynamicMultiThreadingOn();
}

template <typename TInputImage, typename TOutputImage>
void
InvertDisplacementFieldImageFilter<TInputImage, TOutputImage>::SetInterpolator(InterpolatorType * interpolator)
{
  itkDebugMacro("setting Interpolator to " << interpolator);
  if (this->m_Interpolator != interpolator)
  {
    this->m_Interpolator = interpolator;
    this->Modified();
    if (!this->GetDisplacementField())
    {
      this->m_Interpolator->SetInputImage(this->GetInput(0));
    }
  }
}

template <typename TInputImage, typename TOutputImage>
void
InvertDisplacementFieldImageFilter<TInputImage, TOutputImage>::GenerateData()
{
  this->UpdateProgress(0.0f);
  this->AllocateOutputs();

  constexpr VectorType zeroVector{};

  const typename DisplacementFieldType::ConstPointer displacementField = this->GetInput();

  typename InverseDisplacementFieldType::Pointer inverseDisplacementField;

  if (this->GetInverseFieldInitialEstimate())
  {
    using DuplicatorType = ImageDuplicator<InverseDisplacementFieldType>;
    auto duplicator = DuplicatorType::New();
    duplicator->SetInputImage(this->GetInverseFieldInitialEstimate());
    duplicator->Update();

    inverseDisplacementField = duplicator->GetOutput();

    if (this->m_EnforceBoundaryCondition)
    {
      const RegionType fullRegion = inverseDisplacementField->GetRequestedRegion();
      const SizeType   fullSize = fullRegion.GetSize();
      const IndexType  fullStart = fullRegion.GetIndex();
      ImageRegionIteratorWithIndex<InverseDisplacementFieldType> itInit(inverseDisplacementField, fullRegion);
      for (itInit.GoToBegin(); !itInit.IsAtEnd(); ++itInit)
      {
        const IndexType index = itInit.GetIndex();
        for (unsigned int d = 0; d < ImageDimension; ++d)
        {
          if (index[d] == fullStart[d] || index[d] == fullStart[d] + static_cast<IndexValueType>(fullSize[d]) - 1)
          {
            itInit.Set(zeroVector);
            break;
          }
        }
      }
    }

    this->SetNthOutput(0, inverseDisplacementField);
  }
  else
  {
    inverseDisplacementField = this->GetOutput();
    inverseDisplacementField->FillBuffer(zeroVector);
  }

  for (unsigned int d = 0; d < ImageDimension; ++d)
  {
    this->m_DisplacementFieldSpacing[d] = displacementField->GetSpacing()[d];
  }

  this->m_ScaledNormImage->CopyInformation(displacementField);
  this->m_ScaledNormImage->SetRegions(displacementField->GetRequestedRegion());
  this->m_ScaledNormImage->Allocate();

  const SizeValueType numberOfPixelsInRegion = (displacementField->GetRequestedRegion()).GetNumberOfPixels();
  this->m_MaxErrorNorm = NumericTraits<RealType>::max();
  this->m_MeanErrorNorm = NumericTraits<RealType>::max();
  unsigned int iteration = 0;

  float oldProgress = 0.0f;

  // One composer for all iterations, so that its output buffer is allocated once and reused.
  using ComposerType = ComposeDisplacementFieldsImageFilter<DisplacementFieldType>;
  auto composer = ComposerType::New();
  composer->ReleaseDataBeforeUpdateFlagOff();
  // Grafts keep this filter's fields buffered when the composer releases its inputs.
  auto       displacementFieldGraft = DisplacementFieldType::New();
  auto       inverseDisplacementFieldGraft = InverseDisplacementFieldType::New();
  const auto graftFields = [&]() {
    displacementFieldGraft->Graft(displacementField);
    inverseDisplacementFieldGraft->Graft(inverseDisplacementField);
  };
  // Graft before SetDisplacementField(), which hands the field to the composer's interpolator.
  graftFields();
  composer->SetDisplacementField(displacementFieldGraft);
  composer->SetWarpingField(inverseDisplacementFieldGraft);
  this->m_ComposedField = composer->GetOutput();

  const RegionType requestedRegion = displacementField->GetRequestedRegion();
  this->m_VoxelEpsilonImage = RealImageType::New();
  this->m_VoxelEpsilonImage->CopyInformation(displacementField);
  this->m_VoxelEpsilonImage->SetRegions(requestedRegion);
  this->m_VoxelEpsilonImage->Allocate();
  this->m_VoxelEpsilonImage->FillBuffer(static_cast<RealType>(0.5));

  this->m_PreviousInverseField = InverseDisplacementFieldType::New();
  this->m_PreviousInverseField->CopyInformation(displacementField);
  this->m_PreviousInverseField->SetRegions(requestedRegion);
  this->m_PreviousInverseField->Allocate();

  this->m_PreviousResidualField = DisplacementFieldType::New();
  this->m_PreviousResidualField->CopyInformation(displacementField);
  this->m_PreviousResidualField->SetRegions(requestedRegion);
  this->m_PreviousResidualField->Allocate();

  this->m_PreviousScaledNormImage = RealImageType::New();
  this->m_PreviousScaledNormImage->CopyInformation(displacementField);
  this->m_PreviousScaledNormImage->SetRegions(requestedRegion);
  this->m_PreviousScaledNormImage->Allocate();

  this->m_HasPreviousIteration = false;

  while ((iteration++ < this->m_MaximumNumberOfIterations) &&
         (this->m_MaxErrorNorm > this->m_MaxErrorToleranceThreshold) &&
         (this->m_MeanErrorNorm > this->m_MeanErrorToleranceThreshold))
  {
    itkDebugMacro("Iteration " << iteration << ": mean error norm = " << this->m_MeanErrorNorm
                               << ", max error norm = " << this->m_MaxErrorNorm);

    // GlobalReleaseDataFlag releases the grafts after each Update(), and the estimate changes in place.
    graftFields();
    composer->Modified();
    composer->Update();

    // Multithread processing to compute voxel-scaled residual norms and apply per-voxel
    // oscillation damping / rollback when a voxel overshoots or grows in residual norm.
    this->m_MeanErrorNorm = RealType{};
    this->m_MaxErrorNorm = RealType{};

    float               newProgress = static_cast<float>(2 * iteration - 1) / (2 * m_MaximumNumberOfIterations);
    ProgressTransformer pt(oldProgress, newProgress, this);
    this->m_DoThreadedEstimateInverse = false;
    this->GetMultiThreader()->template ParallelizeImageRegion<TOutputImage::ImageDimension>(
      this->GetOutput()->GetRequestedRegion(),
      [this](const OutputImageRegionType & outputRegionForThread) {
        this->DynamicThreadedGenerateData(outputRegionForThread);
      },
      pt.GetProcessObject());

    this->m_MeanErrorNorm /= static_cast<RealType>(numberOfPixelsInRegion);

    if (this->m_MaxErrorNorm <= this->m_MaxErrorToleranceThreshold &&
        this->m_MeanErrorNorm <= this->m_MeanErrorToleranceThreshold)
    {
      break;
    }

    oldProgress = newProgress;
    newProgress = static_cast<float>(2 * iteration) / (2 * m_MaximumNumberOfIterations);
    ProgressTransformer pt2(oldProgress, newProgress, this);
    // Multithread processing to estimate inverse field
    this->m_DoThreadedEstimateInverse = true;
    this->GetMultiThreader()->template ParallelizeImageRegion<TOutputImage::ImageDimension>(
      this->GetOutput()->GetRequestedRegion(),
      [this](const OutputImageRegionType & outputRegionForThread) {
        this->DynamicThreadedGenerateData(outputRegionForThread);
      },
      pt2.GetProcessObject());
    this->m_HasPreviousIteration = true;
    oldProgress = newProgress;
  }

  this->m_VoxelEpsilonImage = nullptr;
  this->m_PreviousInverseField = nullptr;
  this->m_PreviousResidualField = nullptr;
  this->m_PreviousScaledNormImage = nullptr;
  this->m_HasPreviousIteration = false;

  this->UpdateProgress(1.0f);
}

template <typename TInputImage, typename TOutputImage>
void
InvertDisplacementFieldImageFilter<TInputImage, TOutputImage>::DynamicThreadedGenerateData(const RegionType & region)
{
  const typename DisplacementFieldType::RegionType fullRegion = this->m_ComposedField->GetRequestedRegion();
  const typename DisplacementFieldType::SizeType   size = fullRegion.GetSize();
  const typename DisplacementFieldType::IndexType  startIndex = fullRegion.GetIndex();
  const typename DisplacementFieldType::PixelType  zeroVector{};

  ImageRegionIterator ItE(this->m_ComposedField, region);
  ImageRegionIterator ItS(this->m_ScaledNormImage, region);
  ImageRegionIterator ItEps(this->m_VoxelEpsilonImage, region);

  if (this->m_DoThreadedEstimateInverse)
  {
    ImageRegionIteratorWithIndex ItI(this->GetOutput(), region);

    for (ItI.GoToBegin(), ItE.GoToBegin(), ItS.GoToBegin(), ItEps.GoToBegin(); !ItI.IsAtEnd();
         ++ItI, ++ItE, ++ItS, ++ItEps)
    {
      VectorType         update = ItE.Get();
      const RealType     scaledNorm = ItS.Get();
      const RealType     voxelEpsilon = ItEps.Get();
      const RealType     stepInVoxels = scaledNorm * voxelEpsilon;
      constexpr RealType maxStepInVoxels = static_cast<RealType>(0.5);
      if (stepInVoxels > maxStepInVoxels)
      {
        update *= (maxStepInVoxels / stepInVoxels);
      }
      update = ItI.Get() + update * voxelEpsilon;
      ItI.Set(update);
      typename DisplacementFieldType::IndexType index = ItI.GetIndex();
      if (this->m_EnforceBoundaryCondition)
      {
        for (unsigned int d = 0; d < ImageDimension; ++d)
        {
          if (index[d] == startIndex[d] || index[d] == static_cast<IndexValueType>(size[d]) - startIndex[d] - 1)
          {
            ItI.Set(zeroVector);
            break;
          }
        }
      } // enforce boundary condition
    }
  }
  else
  {
    ImageRegionIterator ItI(this->GetOutput(), region);
    ImageRegionIterator ItPrevI(this->m_PreviousInverseField, region);
    ImageRegionIterator ItPrevR(this->m_PreviousResidualField, region);
    ImageRegionIterator ItPrevS(this->m_PreviousScaledNormImage, region);

    const DirectionType & inverseDirection = this->GetOutput()->GetInverseDirection();
    VectorType            inverseSpacing;
    RealType              localMean{};
    RealType              localMax{};
    for (unsigned int d = 0; d < ImageDimension; ++d)
    {
      inverseSpacing[d] = 1.0 / this->m_DisplacementFieldSpacing[d];
    }
    const auto toVoxelVector = [&](const VectorType & physicalVector) {
      VectorType voxelVector;
      for (unsigned int d = 0; d < ImageDimension; ++d)
      {
        RealType localComponent{};
        for (unsigned int j = 0; j < ImageDimension; ++j)
        {
          localComponent += static_cast<RealType>(inverseDirection(d, j)) * physicalVector[j];
        }
        voxelVector[d] = localComponent * inverseSpacing[d];
      }
      return voxelVector;
    };
    constexpr RealType maxVoxelEpsilon = static_cast<RealType>(0.5);
    constexpr RealType minVoxelEpsilon = static_cast<RealType>(1.0 / 64.0);
    constexpr RealType tinyNormThreshold = static_cast<RealType>(1e-6);
    constexpr RealType growthFactor = static_cast<RealType>(1.01);
    constexpr RealType shrinkFactor = static_cast<RealType>(0.9);
    constexpr RealType recoveryFactor = static_cast<RealType>(1.25);

    for (ItE.GoToBegin(),
         ItS.GoToBegin(),
         ItEps.GoToBegin(),
         ItI.GoToBegin(),
         ItPrevI.GoToBegin(),
         ItPrevR.GoToBegin(),
         ItPrevS.GoToBegin();
         !ItE.IsAtEnd();
         ++ItE, ++ItS, ++ItEps, ++ItI, ++ItPrevI, ++ItPrevR, ++ItPrevS)
    {
      VectorType       residual = ItE.Get();
      const VectorType voxelResidual = toVoxelVector(residual);
      RealType         scaledNorm = voxelResidual.GetNorm();

      if (this->m_HasPreviousIteration)
      {
        const VectorType & prevResidual = ItPrevR.Get();
        const VectorType   prevVoxelResidual = toVoxelVector(prevResidual);
        const RealType     prevNorm = ItPrevS.Get();
        RealType           scaledDot = 0.0;
        for (unsigned int d = 0; d < ImageDimension; ++d)
        {
          scaledDot += voxelResidual[d] * prevVoxelResidual[d];
        }
        const bool overshot = (scaledDot < RealType{}) && (scaledNorm > tinyNormThreshold);
        const bool grew = (scaledNorm > prevNorm * growthFactor) && (prevNorm > tinyNormThreshold);
        if (overshot || grew)
        {
          RealType voxelEps = ItEps.Get() * static_cast<RealType>(0.5);
          if (voxelEps < minVoxelEpsilon)
          {
            voxelEps = minVoxelEpsilon;
          }
          ItEps.Set(voxelEps);
        }
        else if (scaledDot > RealType{} && scaledNorm < prevNorm * shrinkFactor)
        {
          RealType voxelEps = ItEps.Get() * recoveryFactor;
          if (voxelEps > maxVoxelEpsilon)
          {
            voxelEps = maxVoxelEpsilon;
          }
          ItEps.Set(voxelEps);
        }
        // Roll back only oscillatory divergence; non-normal shears can grow transiently without sign reversal.
        if (overshot && grew)
        {
          ItI.Set(ItPrevI.Get());
          residual = prevResidual;
          scaledNorm = prevNorm;
        }
      }

      localMean += scaledNorm;
      if (localMax < scaledNorm)
      {
        localMax = scaledNorm;
      }

      ItPrevI.Set(ItI.Get());
      ItPrevR.Set(residual);
      ItPrevS.Set(scaledNorm);
      ItS.Set(scaledNorm);
      ItE.Set(-residual);
    }
    {
      const std::lock_guard<std::mutex> lockGuard(m_Mutex);
      this->m_MeanErrorNorm += localMean;
      if (this->m_MaxErrorNorm < localMax)
      {
        this->m_MaxErrorNorm = localMax;
      }
    }
  }
}

template <typename TInputImage, typename TOutputImage>
void
InvertDisplacementFieldImageFilter<TInputImage, TOutputImage>::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);

  itkPrintSelfObjectMacro(Interpolator);

  os << indent << "Maximum number of iterations: " << this->m_MaximumNumberOfIterations << std::endl;
  os << indent << "Max error tolerance threshold: " << this->m_MaxErrorToleranceThreshold << std::endl;
  os << indent << "Mean error tolerance threshold: " << this->m_MeanErrorToleranceThreshold << std::endl;
}

} // end namespace itk

#endif
