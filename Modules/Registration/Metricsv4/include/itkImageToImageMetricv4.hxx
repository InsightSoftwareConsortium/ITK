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
#ifndef itkImageToImageMetricv4_hxx
#define itkImageToImageMetricv4_hxx

#include "itkCompositeTransform.h"
#include "itkPixelTraits.h"
#include "itkLinearInterpolateImageFunction.h"
#include "itkIdentityTransform.h"

#include <algorithm>

namespace itk
{

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  ImageToImageMetricv4()
  /* Interpolators. Default to linear. */
  : m_FixedInterpolator(LinearInterpolateImageFunction<FixedImageType, CoordinateRepresentationType>::New())
  , m_MovingInterpolator(LinearInterpolateImageFunction<MovingImageType, CoordinateRepresentationType>::New())
  , m_FixedImageGradientInterpolator(FixedImageGradientInterpolatorType::New())
  , m_MovingImageGradientInterpolator(MovingImageGradientInterpolatorType::New())
  , m_UseFixedImageGradientFilter(true)
  , m_UseMovingImageGradientFilter(true)
  , m_DefaultFixedImageGradientFilter(DefaultFixedImageGradientFilter::New())
  , m_DefaultMovingImageGradientFilter(DefaultMovingImageGradientFilter::New())
  , m_DefaultFixedImageGradientCalculator(DefaultFixedImageGradientCalculator::New())
  , m_DefaultMovingImageGradientCalculator(DefaultMovingImageGradientCalculator::New())
  , m_FixedImageGradientCalculator(this->m_DefaultFixedImageGradientCalculator)
  /* Setup default gradient image function */
  , m_MovingImageGradientCalculator(this->m_DefaultMovingImageGradientCalculator)
  /* Interpolators for image gradient filters */
  , m_DerivativeResult(nullptr)
  , m_FloatingPointCorrectionResolution(1e6)
{
  /* Setup default gradient filter. It gets initialized with default
   * parameters during Initialize. */
  this->m_FixedImageGradientFilter = this->m_DefaultFixedImageGradientFilter;
  this->m_MovingImageGradientFilter = this->m_DefaultMovingImageGradientFilter;

  this->m_DefaultFixedImageGradientCalculator->UseImageDirectionOn();
  this->m_DefaultMovingImageGradientCalculator->UseImageDirectionOn();
  this->m_Value = NumericTraits<MeasureType>::max();
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  Initialize()
{
  itkDebugMacro("Initialize entered");

  /* Verify things are connected */
  if (this->m_FixedImage.IsNull())
  {
    itkExceptionStringMacro("FixedImage is not present");
  }
  if (this->m_MovingImage.IsNull())
  {
    itkExceptionStringMacro("MovingImage is not present");
  }
  if (this->m_FixedTransform.IsNull())
  {
    itkExceptionStringMacro("FixedTransform is not present");
  }
  if (this->m_MovingTransform.IsNull())
  {
    itkExceptionStringMacro("MovingTransform is not present");
  }

  // If the image is provided by a source, update the source.
  this->m_MovingImage->UpdateSource();

  // If the image is provided by a source, update the source.
  this->m_FixedImage->UpdateSource();

  /* If a virtual image has not been set or created,
   * create one from fixed image settings */
  if (!this->m_UserHasSetVirtualDomain)
  {
    /* Instantiate a virtual image, but do not call Allocate to allocate
     * the data, to save memory. We don't need data. We'll simply be iterating
     * over the image to get indices and transform to points.
     * Note that it will be safer to have a dedicated VirtualImage class
     * that prevents accidental access of data. */
    /* Just copy information from fixed image */
    const VirtualImagePointer image = VirtualImageType::New();
    image->CopyInformation(this->m_FixedImage);
    /* CopyInformation does not copy buffered region */
    image->SetBufferedRegion(this->m_FixedImage->GetBufferedRegion());
    image->SetRequestedRegion(this->m_FixedImage->GetRequestedRegion());
    this->SetVirtualDomainFromImage(image);
  }

  /*
   * Superclass Initialize.
   * Requires the above actions to already have been taken.
   */
  Superclass::Initialize();

  /* Map the fixed samples into the virtual domain and store in
   * a separate point set. */
  if (this->m_UseSampledPointSet && !this->m_UseVirtualSampledPointSet)
  {
    this->MapFixedSampledPointSetToVirtual();
  }

  /* Initialize interpolators. */
  itkDebugMacro("Initialize Interpolators");
  this->m_FixedInterpolator->SetInputImage(this->m_FixedImage);
  this->m_MovingInterpolator->SetInputImage(this->m_MovingImage);

  /* Setup for image gradient calculations. */
  if (!this->m_UseFixedImageGradientFilter)
  {
    itkDebugMacro("Initialize FixedImageGradientCalculator");
    this->m_FixedImageGradientImage = nullptr;
    this->m_FixedImageGradientCalculator->SetInputImage(this->m_FixedImage);
  }
  if (!this->m_UseMovingImageGradientFilter)
  {
    itkDebugMacro("Initialize MovingImageGradientCalculator");
    this->m_MovingImageGradientImage = nullptr;
    this->m_MovingImageGradientCalculator->SetInputImage(this->m_MovingImage);
  }

  /* Initialize default gradient image filters. */
  itkDebugMacro("InitializeDefaultFixedImageGradientFilter");
  this->InitializeDefaultFixedImageGradientFilter();
  itkDebugMacro("InitializeDefaultMovingImageGradientFilter");
  this->InitializeDefaultMovingImageGradientFilter();

  /* If user set to use a pre-calculated fixed gradient image,
   * and the metric is set to use fixed image gradients,
   * then we need to calculate the gradient image.
   * We only need to compute once. */
  if (this->GetGradientSourceIncludesFixed() && this->m_UseFixedImageGradientFilter)
  {
    itkDebugMacro("Initialize: ComputeFixedImageGradientFilterImage");
    this->ComputeFixedImageGradientFilterImage();
  }

  /* Compute gradient image for moving image. */
  if (this->GetGradientSourceIncludesMoving() && this->m_UseMovingImageGradientFilter)
  {
    itkDebugMacro("Initialize: ComputeMovingImageGradientFilterImage");
    this->ComputeMovingImageGradientFilterImage();
  }

  /* Initialize() can change what the fixed samples map to, so start with an empty cache. */
  this->m_FixedSampleCacheIsEnabled = false;
  this->m_FixedSampleCacheKey = FixedSampleCacheKey{};
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
typename ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  MeasureType
  ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
    GetValue() const
{
  this->m_ComputeDerivative = false;

  DerivativeType local_derivative;
  this->m_DerivativeResult = &local_derivative;
  this->InitializeForIteration();

  // Do the threaded processing using the appropriate
  // GetValueAndDerivativeThreader. Results get written to
  // member vars.
  this->GetValueAndDerivativeExecute();
  this->m_DerivativeResult = nullptr; // Pointer to temporary local_derivative is invalid after function return
  return this->m_Value;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  GetDerivative(DerivativeType & derivative) const
{
  MeasureType value;
  this->GetValueAndDerivative(value, derivative);
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const
{
  // Throw before the derivative is allocated.
  this->VerifyLocalAndFullParameterCountsAgree();
  if (this->HasLocalSupport())
  {
    // Initialize() compares the virtual domain only with the displacement field that was added last.
    using MovingCompositeTransformType = CompositeTransform<CoordinateRepresentationType, MovingImageDimension>;
    const auto * const composite =
      dynamic_cast<const MovingCompositeTransformType *>(this->m_MovingTransform.GetPointer());
    // An empty composite has no local support.
    const bool optimizesFieldAddedLast =
      composite == nullptr || composite->GetNthTransformToOptimize(composite->GetNumberOfTransforms() - 1);
    if (!optimizesFieldAddedLast)
    {
      itkExceptionMacro("The derivative does not fit the moving transform. A CompositeTransform must optimize only the"
                        " displacement field that was added last.");
    }
    const auto * const fieldTransform = this->GetMovingDisplacementFieldTransform();
    if (fieldTransform == nullptr || fieldTransform->GetDisplacementField() == nullptr ||
        this->GetNumberOfLocalParameters() != VirtualImageDimension)
    {
      itkExceptionMacro("The derivative does not fit the moving transform. The optimized transform must be a"
                        " DisplacementFieldTransform that has a displacement field and "
                        << VirtualImageDimension << " local parameters. The moving transform has "
                        << this->GetNumberOfLocalParameters() << " local parameters.");
    }
    const auto & fieldRegion = fieldTransform->GetDisplacementField()->GetBufferedRegion();
    if (fieldRegion != this->GetVirtualRegion())
    {
      itkExceptionMacro("The derivative does not fit the moving transform. The displacement field has index "
                        << fieldRegion.GetIndex() << " and size " << fieldRegion.GetSize()
                        << ", but the virtual domain has index " << this->GetVirtualRegion().GetIndex() << " and size "
                        << this->GetVirtualRegion().GetSize() << '.');
    }
  }

  this->m_ComputeDerivative = true;

  this->m_DerivativeResult = &derivative;
  this->InitializeForIteration();

  // Do the threaded processing using the appropriate
  // GetValueAndDerivativeThreader. Results get written to
  // member vars.
  this->GetValueAndDerivativeExecute();

  value = this->m_Value;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  GetValueAndDerivativeExecute() const
{
  if (this->m_UseSampledPointSet) // sparse sampling
  {
    const SizeValueType numberOfPoints = this->GetNumberOfDomainPoints();
    if (numberOfPoints < 1)
    {
      itkExceptionStringMacro("VirtualSampledPointSet must have 1 or more points.");
    }
    typename ImageToImageMetricv4GetValueAndDerivativeThreader<ThreadedIndexedContainerPartitioner, Self>::DomainType
      range;
    range[0] = 0;
    range[1] = numberOfPoints - 1;
    this->m_SparseGetValueAndDerivativeThreader->Execute(const_cast<Self *>(this), range);
  }
  else // dense sampling
  {
    this->m_DenseGetValueAndDerivativeThreader->Execute(const_cast<Self *>(this), this->GetVirtualRegion());
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  InitializeForIteration() const
{
  if (this->m_ComputeDerivative)
  {
    /* This size always comes from the active transform */
    const FullNumberOfParametersType globalDerivativeSize = this->GetFullNumberOfParameters();
    if (this->m_DerivativeResult->GetSize() != globalDerivativeSize)
    {
      this->m_DerivativeResult->SetSize(globalDerivativeSize);
    }
    /* Clear derivative final result. */
    this->m_DerivativeResult->Fill(DerivativeValueType{});
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
bool
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  InspectFixedTransform(const FixedTransformType * transform, ModifiedTimeType & time, bool & identity)
{
  time = std::max(time, transform->GetMTime());
  if constexpr (VirtualImageDimension == FixedImageDimension)
  {
    using ScalarType = typename FixedTransformType::ScalarType;
    if (dynamic_cast<const IdentityTransform<ScalarType, FixedImageDimension> *>(transform) != nullptr)
    {
      return true;
    }
    // A composite transform keeps its modified time when one of its transforms is modified.
    using MultiTransformType = MultiTransform<ScalarType, FixedImageDimension, FixedImageDimension>;
    if (const auto * const multiTransform = dynamic_cast<const MultiTransformType *>(transform))
    {
      for (SizeValueType n = 0; n < multiTransform->GetNumberOfTransforms(); ++n)
      {
        if (!InspectFixedTransform(multiTransform->GetNthTransformConstPointer(n), time, identity))
        {
          return false;
        }
      }
      return true;
    }
  }
  identity = false;
  return transform->GetTransformCategory() == FixedTransformType::TransformCategoryEnum::Linear;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  UpdateFixedSampleCache(const bool used) const
{
  ModifiedTimeType transformTime{};
  bool             identity = true;
  if (!used || !this->m_UseSampledPointSet || this->m_VirtualSampledPointSet.IsNull() ||
      !InspectFixedTransform(this->m_FixedTransform.GetPointer(), transformTime, identity))
  {
    if (this->m_FixedSampleCacheIsEnabled)
    {
      this->m_FixedSampleCacheIsEnabled = false;
      this->m_FixedSampleCacheKey = FixedSampleCacheKey{};
      std::vector<FixedSampleState>().swap(this->m_FixedSampleStates);
      std::vector<FixedImagePixelType>().swap(this->m_FixedSampleValues);
      std::vector<FixedImagePointType>().swap(this->m_FixedSamplePoints);
    }
    return;
  }

  FixedSampleCacheKey              key;
  const FixedImageMaskType * const mask = this->m_FixedImageMask.GetPointer();
  for (const Object * const object : { static_cast<const Object *>(this->m_FixedImage.GetPointer()),
                                       static_cast<const Object *>(this->m_FixedInterpolator.GetPointer()),
                                       static_cast<const Object *>(mask),
                                       // Moving a mask modifies its world transform, not the mask.
                                       static_cast<const Object *>(mask ? mask->GetObjectToWorldTransform() : nullptr),
                                       static_cast<const Object *>(this->m_VirtualSampledPointSet.GetPointer()),
                                       // SetPoint() modifies the points container, not the point set.
                                       static_cast<const Object *>(this->m_VirtualSampledPointSet->GetPoints()) })
  {
    key.Objects.push_back(object);
    key.Times.push_back(object != nullptr ? object->GetMTime() : ModifiedTimeType{});
  }
  key.Objects.push_back(this->m_FixedTransform.GetPointer());
  key.Times.push_back(transformTime);
  key.NumberOfSamples = this->m_VirtualSampledPointSet->GetNumberOfPoints();

  if (this->m_FixedSampleCacheIsEnabled && key == this->m_FixedSampleCacheKey)
  {
    return;
  }
  this->m_FixedSampleStates.assign(key.NumberOfSamples, FixedSampleState::Unknown);
  this->m_FixedSampleValues.resize(key.NumberOfSamples);
  this->m_FixedSamplePoints.resize(identity ? 0 : key.NumberOfSamples);
  this->m_FixedSampleCacheKey = std::move(key);
  this->m_FixedSampleCacheIsEnabled = true;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
bool
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  TransformAndEvaluateFixedPoint(const VirtualPointType & virtualPoint,
                                 FixedImagePointType &    mappedFixedPoint,
                                 FixedImagePixelType &    mappedFixedPixelValue) const
{
  bool pointIsValid = true;
  mappedFixedPixelValue = FixedImagePixelType{};

  // map the point into fixed space
  this->LocalTransformPoint(virtualPoint, mappedFixedPoint);

  // check against the mask if one is assigned
  if (this->m_FixedImageMask)
  {
    // Check if mapped point is within the support region of the fixed image
    // mask
    pointIsValid = this->m_FixedImageMask->IsInsideInWorldSpace(mappedFixedPoint);
    if (!pointIsValid)
    {
      return pointIsValid;
    }
  }

  // Check if mapped point is inside image buffer
  pointIsValid = this->m_FixedInterpolator->IsInsideBuffer(mappedFixedPoint);

  // Evaluate
  if (pointIsValid)
  {
    mappedFixedPixelValue = this->m_FixedInterpolator->Evaluate(mappedFixedPoint);
  }

  return pointIsValid;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
bool
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  TransformAndEvaluateFixedSample(const SizeValueType      sampleIndex,
                                  const VirtualPointType & virtualPoint,
                                  FixedImagePointType &    mappedFixedPoint,
                                  FixedImagePixelType &    mappedFixedPixelValue) const
{
  if (!this->m_FixedSampleCacheIsEnabled)
  {
    return this->TransformAndEvaluateFixedPoint(virtualPoint, mappedFixedPoint, mappedFixedPixelValue);
  }
  FixedSampleState & state = this->m_FixedSampleStates[sampleIndex];
  if (state == FixedSampleState::Unknown)
  {
    const bool pointIsValid =
      this->TransformAndEvaluateFixedPoint(virtualPoint, mappedFixedPoint, mappedFixedPixelValue);
    this->m_FixedSampleValues[sampleIndex] = mappedFixedPixelValue;
    if (!this->m_FixedSamplePoints.empty())
    {
      this->m_FixedSamplePoints[sampleIndex] = mappedFixedPoint;
    }
    state = pointIsValid ? FixedSampleState::Valid : FixedSampleState::Invalid;
    return pointIsValid;
  }
  if (this->m_FixedSamplePoints.empty())
  {
    this->LocalTransformPoint(virtualPoint, mappedFixedPoint);
  }
  else
  {
    mappedFixedPoint = this->m_FixedSamplePoints[sampleIndex];
  }
  mappedFixedPixelValue = this->m_FixedSampleValues[sampleIndex];
  return state == FixedSampleState::Valid;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
bool
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  TransformAndEvaluateMovingPoint(const VirtualPointType & virtualPoint,
                                  MovingImagePointType &   mappedMovingPoint,
                                  MovingImagePixelType &   mappedMovingPixelValue) const
{
  bool pointIsValid = true;
  mappedMovingPixelValue = MovingImagePixelType{};

  // map the point into moving space

  // Before transforming points, we should convert their types from the ImagePointType (aka Point<double, dim>)
  // to TransformPointType (aka Point<ScalarType, dim>).
  typename MovingTransformType::OutputPointType localVirtualPoint;
  typename MovingTransformType::OutputPointType localMappedMovingPoint;

  localVirtualPoint.CastFrom(virtualPoint);
  localMappedMovingPoint.CastFrom(mappedMovingPoint);

  localMappedMovingPoint = this->m_MovingTransform->TransformPoint(localVirtualPoint);
  mappedMovingPoint.CastFrom(localMappedMovingPoint);

  // check against the mask if one is assigned
  if (this->m_MovingImageMask)
  {
    // Check if mapped point is within the support region of the fixed image
    // mask
    pointIsValid = this->m_MovingImageMask->IsInsideInWorldSpace(mappedMovingPoint);
    if (!pointIsValid)
    {
      return pointIsValid;
    }
  }

  // Check if mapped point is inside image buffer
  pointIsValid = this->m_MovingInterpolator->IsInsideBuffer(mappedMovingPoint);

  // Evaluate
  if (pointIsValid)
  {
    mappedMovingPixelValue = this->m_MovingInterpolator->Evaluate(mappedMovingPoint);
  }

  return pointIsValid;
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  ComputeFixedImageGradientAtPoint(const FixedImagePointType & mappedPoint, FixedImageGradientType & gradient) const
{
  if (this->m_UseFixedImageGradientFilter)
  {
    if (!this->GetGradientSourceIncludesFixed())
    {
      itkExceptionStringMacro(
        "Attempted to retrieve fixed image gradient from gradient image filter, but GradientSource does not include "
        "'fixed', and thus the gradient image has not been calculated.");
    }
    gradient = m_FixedImageGradientInterpolator->Evaluate(mappedPoint);
  }
  else
  {
    // if not using the gradient image
    gradient = this->m_FixedImageGradientCalculator->Evaluate(mappedPoint);
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  ComputeMovingImageGradientAtPoint(const MovingImagePointType & mappedPoint, MovingImageGradientType & gradient) const
{
  if (this->m_UseMovingImageGradientFilter)
  {
    if (!this->GetGradientSourceIncludesMoving())
    {
      itkExceptionStringMacro(
        "Attempted to retrieve moving image gradient from gradient image filter, but GradientSource does not include "
        "'moving', and thus the gradient image has not been calculated.");
    }
    gradient = m_MovingImageGradientInterpolator->Evaluate(mappedPoint);
  }
  else
  {
    // if not using the gradient image
    gradient = this->m_MovingImageGradientCalculator->Evaluate(mappedPoint);
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  ComputeFixedImageGradientFilterImage()
{
  // A graft when the filter would release its input, so that the image stays buffered for the metric.
  if (this->m_FixedImage->ShouldIReleaseData())
  {
    this->m_FixedImageGradientFilter->SetInput(MakeGraft(this->m_FixedImage));
  }
  else
  {
    this->m_FixedImageGradientFilter->SetInput(this->m_FixedImage);
  }
  this->m_FixedImageGradientFilter->Update();
  this->m_FixedImageGradientImage = this->m_FixedImageGradientFilter->GetOutput();
  this->m_FixedImageGradientInterpolator->SetInputImage(this->m_FixedImageGradientImage);
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  ComputeMovingImageGradientFilterImage() const
{
  // A graft when the filter would release its input, so that the image stays buffered for the metric.
  if (this->m_MovingImage->ShouldIReleaseData())
  {
    this->m_MovingImageGradientFilter->SetInput(MakeGraft(this->m_MovingImage));
  }
  else
  {
    this->m_MovingImageGradientFilter->SetInput(this->m_MovingImage);
  }
  this->m_MovingImageGradientFilter->Update();
  this->m_MovingImageGradientImage = this->m_MovingImageGradientFilter->GetOutput();
  this->m_MovingImageGradientInterpolator->SetInputImage(this->m_MovingImageGradientImage);
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  InitializeDefaultFixedImageGradientFilter()
{
  const typename FixedImageType::SpacingType & spacing = this->m_FixedImage->GetSpacing();
  double                                       maximumSpacing = 0.0;
  for (ImageDimensionType i = 0; i < FixedImageDimension; ++i)
  {
    if (spacing[i] > maximumSpacing)
    {
      maximumSpacing = spacing[i];
    }
  }
  this->m_DefaultFixedImageGradientFilter->SetSigma(maximumSpacing);
  this->m_DefaultFixedImageGradientFilter->SetNormalizeAcrossScale(true);
  this->m_DefaultFixedImageGradientFilter->SetNumberOfWorkUnits(this->GetMaximumNumberOfWorkUnits());
  this->m_DefaultFixedImageGradientFilter->SetUseImageDirection(true);
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  InitializeDefaultMovingImageGradientFilter()
{
  const typename MovingImageType::SpacingType & spacing = this->m_MovingImage->GetSpacing();
  double                                        maximumSpacing = 0.0;
  for (ImageDimensionType i = 0; i < MovingImageDimension; ++i)
  {
    if (spacing[i] > maximumSpacing)
    {
      maximumSpacing = spacing[i];
    }
  }
  this->m_DefaultMovingImageGradientFilter->SetSigma(maximumSpacing);
  this->m_DefaultMovingImageGradientFilter->SetNormalizeAcrossScale(true);
  this->m_DefaultMovingImageGradientFilter->SetNumberOfWorkUnits(this->GetMaximumNumberOfWorkUnits());
  this->m_DefaultMovingImageGradientFilter->SetUseImageDirection(true);
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  SetMaximumNumberOfWorkUnits(const ThreadIdType number)
{
  const auto setWorkUnits = [number](auto * threader) {
    threader->SetMaximumNumberOfThreads(number);
    threader->SetNumberOfWorkUnits(number);
  };
  setWorkUnits(this->m_SparseGetValueAndDerivativeThreader.GetPointer());
  setWorkUnits(this->m_DenseGetValueAndDerivativeThreader.GetPointer());
  if (number != this->m_MaximumNumberOfWorkUnits)
  {
    this->m_MaximumNumberOfWorkUnits = number;
    this->Modified();
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
ThreadIdType
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  GetMaximumNumberOfWorkUnits() const
{
  if (this->m_MaximumNumberOfWorkUnits > 0)
  {
    return this->m_MaximumNumberOfWorkUnits;
  }
  if (this->m_UseSampledPointSet)
  {
    return this->m_SparseGetValueAndDerivativeThreader->GetNumberOfWorkUnits();
  }
  return this->m_DenseGetValueAndDerivativeThreader->GetNumberOfWorkUnits();
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
ThreadIdType
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  GetNumberOfWorkUnitsUsed() const
{
  if (this->m_UseSampledPointSet)
  {
    return this->m_SparseGetValueAndDerivativeThreader->GetNumberOfWorkUnitsUsed();
  }

  return this->m_DenseGetValueAndDerivativeThreader->GetNumberOfWorkUnitsUsed();
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  MapFixedSampledPointSetToVirtual()
{
  this->m_VirtualSampledPointSet = VirtualPointSetType::New();
  this->m_VirtualSampledPointSet->Initialize();

  using PointsContainer = typename FixedSampledPointSetType::PointsContainer;
  const typename PointsContainer::ConstPointer points = this->m_FixedSampledPointSet->GetPoints();
  if (points.IsNull())
  {
    itkExceptionStringMacro("Fixed Sample point set is empty.");
  }
  typename PointsContainer::ConstIterator fixedIt = points->Begin();

  const typename FixedTransformType::InverseTransformBasePointer inverseTransform =
    this->m_FixedTransform->GetInverseTransform();
  if (inverseTransform.IsNull())
  {
    itkExceptionStringMacro("Unable to get inverse transform for mapping sampled  point set.");
  }

  this->m_NumberOfSkippedFixedSampledPoints = 0;
  SizeValueType virtualIndex = 0;
  while (fixedIt != points->End())
  {
    const typename FixedSampledPointSetType::PointType point = inverseTransform->TransformPoint(fixedIt.Value());
    typename VirtualImageType::IndexType               tempIndex;
    /* Verify that the point is valid. We may be working with a resized virtual domain,
     * and a fixed sampled point list that was created before the resizing. */
    if (this->TransformPhysicalPointToVirtualIndex(point, tempIndex))
    {
      this->m_VirtualSampledPointSet->SetPoint(virtualIndex, point);
      ++virtualIndex;
    }
    else
    {
      this->m_NumberOfSkippedFixedSampledPoints++;
    }
    ++fixedIt;
  }
  if (this->m_VirtualSampledPointSet->GetNumberOfPoints() == 0)
  {
    itkExceptionStringMacro("The virtual sampled point set has zero points because no fixed sampled points were within "
                            "the virtual domain after mapping. There are no points to evaluate.");
  }
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
SizeValueType
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::
  GetNumberOfDomainPoints() const
{
  if (this->m_UseSampledPointSet)
  {
    // The virtual sampled point set holds the actual points
    // over which we're evaluating over.
    return this->m_VirtualSampledPointSet->GetNumberOfPoints();
  }

  const typename VirtualImageType::RegionType region = this->GetVirtualRegion();
  return region.GetNumberOfPixels();
}

template <typename TFixedImage,
          typename TMovingImage,
          typename TVirtualImage,
          typename TInternalComputationValueType,
          typename TMetricTraits>
void
ImageToImageMetricv4<TFixedImage, TMovingImage, TVirtualImage, TInternalComputationValueType, TMetricTraits>::PrintSelf(
  std::ostream & os,
  Indent         indent) const
{
  Superclass::PrintSelf(os, indent);

  os << indent << "ImageToImageMetricv4: " << std::endl
     << indent << "GetUseFixedImageGradientFilter: " << this->GetUseFixedImageGradientFilter() << std::endl
     << indent << "GetUseMovingImageGradientFilter: " << this->GetUseMovingImageGradientFilter() << std::endl
     << indent << "UseFloatingPointCorrection: " << this->GetUseFloatingPointCorrection() << std::endl
     << indent << "FloatingPointCorrectionResolution: " << this->GetFloatingPointCorrectionResolution() << std::endl;

  itkPrintSelfObjectMacro(FixedImage);
  itkPrintSelfObjectMacro(MovingImage);
  itkPrintSelfObjectMacro(FixedTransform);
  itkPrintSelfObjectMacro(MovingTransform);
  itkPrintSelfObjectMacro(FixedImageMask);
  itkPrintSelfObjectMacro(MovingImageMask);
}

} // namespace itk

#endif
