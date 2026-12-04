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

#include "itkANTSNeighborhoodCorrelationImageToImageMetricv4.h"
#include "itkDisplacementFieldTransform.h"
#include "itkImageMaskSpatialObject.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkGTest.h"

#include <algorithm>
#include <cmath>
#include <vector>

namespace
{

template <typename TImage>
typename TImage::Pointer
MakeSmooth3DImage(const itk::SizeValueType side, const double shiftX, const double scale, const double offset)
{
  auto image = TImage::New();
  using SizeType = typename TImage::SizeType;
  image->SetRegions(SizeType::Filled(side));
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<TImage> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    const auto & idx = it.GetIndex();
    const double x = (static_cast<double>(idx[0]) + shiftX) / static_cast<double>(side);
    const double y = static_cast<double>(idx[1]) / static_cast<double>(side);
    const double z = static_cast<double>(idx[2]) / static_cast<double>(side);
    const double base =
      0.5 + 0.3 * std::sin(2.0 * itk::Math::pi * x) * std::cos(2.0 * itk::Math::pi * y) + 0.2 * std::sin(3.0 * z);
    it.Set(static_cast<typename TImage::PixelType>(scale * base + offset));
  }
  return image;
}

template <typename TComputeType>
typename itk::DisplacementFieldTransform<TComputeType, 3>::Pointer
MakeZeroDisplacementTransform(const itk::ImageBase<3> * domain)
{
  using TransformType = itk::DisplacementFieldTransform<TComputeType, 3>;
  using FieldType = typename TransformType::DisplacementFieldType;
  auto field = FieldType::New();
  field->CopyInformation(domain);
  field->SetRegions(domain->GetLargestPossibleRegion());
  field->AllocateInitialized();

  auto transform = TransformType::New();
  transform->SetDisplacementField(field);
  return transform;
}

template <typename TComputeType>
void
CheckScaleAndOffsetInvariance(const double valueTolerance, const double derivativeTolerance)
{
  constexpr unsigned int Dimension = 3;
  using ImageType = itk::Image<double, Dimension>;
  using MetricType =
    itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType, ImageType, TComputeType>;

  struct MetricResult
  {
    double                              value;
    typename MetricType::DerivativeType derivative;
  };

  const auto evaluate = [](double fixedScale, double fixedOffset, double movingScale, double movingOffset) {
    const auto fixed = MakeSmooth3DImage<ImageType>(14, 0.0, fixedScale, fixedOffset);
    const auto moving = MakeSmooth3DImage<ImageType>(14, 0.6, movingScale, movingOffset);
    const auto transform = MakeZeroDisplacementTransform<TComputeType>(fixed);

    auto metric = MetricType::New();
    metric->SetRadius(MetricType::RadiusType::Filled(2));
    metric->SetFixedImage(fixed);
    metric->SetMovingImage(moving);
    metric->SetMovingTransform(transform);
    metric->SetUseMovingImageGradientFilter(false);
    metric->Initialize();

    typename MetricType::MeasureType    value{};
    typename MetricType::DerivativeType derivative;
    metric->GetValueAndDerivative(value, derivative);
    return MetricResult{ static_cast<double>(value), derivative };
  };

  const auto [refValue, refDeriv] = evaluate(1.0, 0.0, 1.0, 0.0);
  double refMaxDeriv = 0.0;
  for (itk::SizeValueType i = 0; i < refDeriv.GetSize(); ++i)
  {
    refMaxDeriv = std::max(refMaxDeriv, std::abs(static_cast<double>(refDeriv[i])));
  }
  ASSERT_GT(refMaxDeriv, 1e-3);

  struct Case
  {
    const char * name;
    double       fixedScale;
    double       fixedOffset;
    double       movingScale;
    double       movingOffset;
  };
  const std::vector<Case> cases = {
    { "scaled_up_4095", 4095.0, 0.0, 4095.0, 0.0 },
    { "scaled_down_1e-4", 1e-4, 0.0, 1e-4, 0.0 },
    { "large_offset_10000", 1.0, 10000.0, 1.0, 10000.0 },
    { "mixed_scale_and_offset", 4095.0, -1000.0, 1e-4, 0.5 },
  };

  for (const auto & testCase : cases)
  {
    const auto [val, deriv] =
      evaluate(testCase.fixedScale, testCase.fixedOffset, testCase.movingScale, testCase.movingOffset);
    EXPECT_NEAR(val, refValue, valueTolerance) << testCase.name;
    ASSERT_EQ(deriv.GetSize(), refDeriv.GetSize()) << testCase.name;
    double maxDiff = 0.0;
    for (itk::SizeValueType i = 0; i < deriv.GetSize(); ++i)
    {
      ASSERT_TRUE(std::isfinite(deriv[i])) << testCase.name << " at " << i;
      maxDiff = std::max(maxDiff, std::abs(static_cast<double>(deriv[i]) - static_cast<double>(refDeriv[i])));
    }
    EXPECT_LE(maxDiff, derivativeTolerance * refMaxDeriv) << testCase.name;
  }
}

} // namespace

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, RelativeVarianceThresholdDefaultsAndClamps)
{
  using ImageType = itk::Image<double, 3>;
  using MetricType = itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>;

  auto metric = MetricType::New();
  EXPECT_DOUBLE_EQ(metric->GetRelativeVarianceThreshold(), 1e-5);

  metric->SetRelativeVarianceThreshold(1e-3);
  EXPECT_DOUBLE_EQ(metric->GetRelativeVarianceThreshold(), 1e-3);

  metric->SetRelativeVarianceThreshold(-0.5);
  EXPECT_DOUBLE_EQ(metric->GetRelativeVarianceThreshold(), 0.0);
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, SuppressesGradientFilterSpikesNearMaskBorder)
{
  constexpr unsigned int Dimension = 3;
  using ImageType = itk::Image<float, Dimension>;
  using MaskImageType = itk::Image<unsigned char, Dimension>;
  using MaskSpatialObjectType = itk::ImageMaskSpatialObject<Dimension>;
  using MetricType = itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>;

  const auto makeSphereWithTail = [](double centerX) {
    constexpr itk::SizeValueType Side = 28;
    auto                         image = ImageType::New();
    image->SetRegions(ImageType::SizeType::Filled(Side));
    image->Allocate();
    for (itk::ImageRegionIteratorWithIndex<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
    {
      const auto & idx = it.GetIndex();
      const double dx = static_cast<double>(idx[0]) - centerX;
      const double dy = static_cast<double>(idx[1]) - 14.0;
      const double dz = static_cast<double>(idx[2]) - 14.0;
      const double r = std::sqrt(dx * dx + dy * dy + dz * dz);
      if (r <= 7.0)
      {
        const double tex = 0.8 + 0.15 * std::sin(0.6 * dx) * std::cos(0.6 * dy) + 0.05 * std::sin(0.5 * dz);
        it.Set(static_cast<float>(tex));
      }
      else
      {
        // Tiny residual tail outside the sharp object edge, representing interpolation or smoothing leakage.
        const double tail = 1e-7 * std::exp(-0.2 * (r - 7.0));
        it.Set(static_cast<float>(tail));
      }
    }
    return image;
  };

  const auto fixed = makeSphereWithTail(14.0);
  const auto moving = makeSphereWithTail(14.8);

  auto maskImage = MaskImageType::New();
  maskImage->SetRegions(fixed->GetLargestPossibleRegion());
  maskImage->CopyInformation(fixed);
  maskImage->AllocateInitialized();
  for (itk::ImageRegionIteratorWithIndex<MaskImageType> it(maskImage, maskImage->GetBufferedRegion()); !it.IsAtEnd();
       ++it)
  {
    const auto & idx = it.GetIndex();
    const double dx = static_cast<double>(idx[0]) - 14.0;
    const double dy = static_cast<double>(idx[1]) - 14.0;
    const double dz = static_cast<double>(idx[2]) - 14.0;
    if (dx * dx + dy * dy + dz * dz <= 11.0 * 11.0)
    {
      it.Set(1);
    }
  }
  auto mask = MaskSpatialObjectType::New();
  mask->SetImage(maskImage);
  mask->Update();

  struct DerivativeNorms
  {
    double maxAll;
    double maxInterior;
  };

  const auto runWithThreshold = [&](double relThreshold) {
    auto metric = MetricType::New();
    metric->SetRadius(MetricType::RadiusType::Filled(2));
    metric->SetFixedImage(fixed);
    metric->SetMovingImage(moving);
    metric->SetFixedImageMask(mask);
    metric->SetMovingImageMask(mask);
    metric->SetMovingTransform(MakeZeroDisplacementTransform<double>(fixed));
    metric->SetUseMovingImageGradientFilter(true);
    metric->SetRelativeVarianceThreshold(relThreshold);
    metric->Initialize();

    MetricType::MeasureType    value{};
    MetricType::DerivativeType derivative;
    metric->GetValueAndDerivative(value, derivative);

    double maxAll = 0.0;
    double maxInterior = 0.0;
    for (itk::ImageRegionConstIteratorWithIndex<ImageType> it(fixed, fixed->GetBufferedRegion()); !it.IsAtEnd(); ++it)
    {
      const auto &               idx = it.GetIndex();
      const itk::OffsetValueType off = fixed->ComputeOffset(idx);
      double                     norm2 = 0.0;
      for (unsigned int d = 0; d < Dimension; ++d)
      {
        const double g = derivative[off * Dimension + d];
        EXPECT_TRUE(std::isfinite(g));
        norm2 += g * g;
      }
      const double norm = std::sqrt(norm2);
      maxAll = std::max(maxAll, norm);

      const double dx = static_cast<double>(idx[0]) - 14.0;
      const double dy = static_cast<double>(idx[1]) - 14.0;
      const double dz = static_cast<double>(idx[2]) - 14.0;
      if (dx * dx + dy * dy + dz * dz <= 5.0 * 5.0)
      {
        maxInterior = std::max(maxInterior, norm);
      }
    }
    return DerivativeNorms{ maxAll, maxInterior };
  };

  const auto [unfilteredMax, unfilteredInterior] = runWithThreshold(0.0);
  const auto [filteredMax, filteredInterior] = runWithThreshold(1e-5);

  // Without the relative variance floor, the IIR Gaussian gradient filter leaks gradients
  // across the sharp object boundary into the near-constant tail and causes extreme spikes.
  EXPECT_GT(unfilteredMax, 100.0);
  EXPECT_LT(filteredMax, 1.0);
  EXPECT_GT(filteredInterior, 1e-3);
  EXPECT_NEAR(filteredInterior, unfilteredInterior, 1e-6);
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, IsScaleAndOffsetInvariantInDouble)
{
  CheckScaleAndOffsetInvariance<double>(1e-11, 1e-10);
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, IsScaleAndOffsetInvariantInFloat)
{
  CheckScaleAndOffsetInvariance<float>(1e-5, 1e-4);
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, DenseAndSparseThreadersAgree)
{
  constexpr unsigned int Dimension = 3;
  using ImageType = itk::Image<double, Dimension>;
  using MetricType = itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>;

  const auto fixed = MakeSmooth3DImage<ImageType>(12, 0.0, 1.0, 1000.0);
  const auto moving = MakeSmooth3DImage<ImageType>(12, 0.5, 10.0, -500.0);

  auto denseMetric = MetricType::New();
  denseMetric->SetRadius(MetricType::RadiusType::Filled(2));
  denseMetric->SetFixedImage(fixed);
  denseMetric->SetMovingImage(moving);
  denseMetric->SetMovingTransform(MakeZeroDisplacementTransform<double>(fixed));
  denseMetric->SetUseMovingImageGradientFilter(true);
  denseMetric->Initialize();

  MetricType::MeasureType    denseValue{};
  MetricType::DerivativeType denseDeriv;
  denseMetric->GetValueAndDerivative(denseValue, denseDeriv);

  auto               pointSet = MetricType::FixedSampledPointSetType::New();
  itk::SizeValueType ptIdx = 0;
  for (itk::ImageRegionConstIteratorWithIndex<ImageType> it(fixed, fixed->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    ImageType::PointType pt;
    fixed->TransformIndexToPhysicalPoint(it.GetIndex(), pt);
    pointSet->SetPoint(ptIdx++, pt);
  }

  auto sparseMetric = MetricType::New();
  sparseMetric->SetRadius(MetricType::RadiusType::Filled(2));
  sparseMetric->SetFixedImage(fixed);
  sparseMetric->SetMovingImage(moving);
  sparseMetric->SetMovingTransform(MakeZeroDisplacementTransform<double>(fixed));
  sparseMetric->SetUseMovingImageGradientFilter(true);
  sparseMetric->SetFixedSampledPointSet(pointSet);
  sparseMetric->SetUseSampledPointSet(true);
  sparseMetric->Initialize();

  MetricType::MeasureType    sparseValue{};
  MetricType::DerivativeType sparseDeriv;
  sparseMetric->GetValueAndDerivative(sparseValue, sparseDeriv);

  EXPECT_NEAR(denseValue, sparseValue, 1e-12);
  ASSERT_EQ(denseDeriv.GetSize(), sparseDeriv.GetSize());
  for (itk::SizeValueType i = 0; i < denseDeriv.GetSize(); ++i)
  {
    EXPECT_NEAR(denseDeriv[i], sparseDeriv[i], 1e-12) << "at index " << i;
  }
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, ConstantImageProducesUnitCorrelationAndZeroDerivative)
{
  constexpr unsigned int Dimension = 3;
  using ImageType = itk::Image<double, Dimension>;
  using MetricType = itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>;

  auto fixed = ImageType::New();
  fixed->SetRegions(ImageType::SizeType::Filled(10));
  fixed->Allocate();
  fixed->FillBuffer(42.0);

  auto moving = ImageType::New();
  moving->SetRegions(ImageType::SizeType::Filled(10));
  moving->Allocate();
  moving->FillBuffer(1000.0);

  auto metric = MetricType::New();
  metric->SetRadius(MetricType::RadiusType::Filled(2));
  metric->SetFixedImage(fixed);
  metric->SetMovingImage(moving);
  metric->SetMovingTransform(MakeZeroDisplacementTransform<double>(fixed));
  metric->Initialize();

  MetricType::MeasureType    value{};
  MetricType::DerivativeType derivative;
  metric->GetValueAndDerivative(value, derivative);

  EXPECT_DOUBLE_EQ(value, -1.0);
  for (itk::SizeValueType i = 0; i < derivative.GetSize(); ++i)
  {
    EXPECT_DOUBLE_EQ(derivative[i], 0.0);
  }
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, MaskExcludesOutOfMaskOutliersFromVarianceScale)
{
  constexpr unsigned int Dimension = 3;
  using ImageType = itk::Image<double, Dimension>;
  using MaskImageType = itk::Image<unsigned char, Dimension>;
  using MaskSpatialObjectType = itk::ImageMaskSpatialObject<Dimension>;
  using MetricType = itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>;

  const auto makeMaskedImage = [](double shiftX, double outsideValue) {
    auto image = MakeSmooth3DImage<ImageType>(14, shiftX, 1.0, 0.0);
    for (itk::ImageRegionIteratorWithIndex<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
    {
      const auto & idx = it.GetIndex();
      if (idx[0] < 3 || idx[0] > 10 || idx[1] < 3 || idx[1] > 10 || idx[2] < 3 || idx[2] > 10)
      {
        it.Set(outsideValue);
      }
    }
    return image;
  };

  auto maskImage = MaskImageType::New();
  maskImage->SetRegions(ImageType::SizeType::Filled(14));
  maskImage->AllocateInitialized();
  for (itk::ImageRegionIteratorWithIndex<MaskImageType> it(maskImage, maskImage->GetBufferedRegion()); !it.IsAtEnd();
       ++it)
  {
    const auto & idx = it.GetIndex();
    if (idx[0] >= 3 && idx[0] <= 10 && idx[1] >= 3 && idx[1] <= 10 && idx[2] >= 3 && idx[2] <= 10)
    {
      it.Set(1);
    }
  }
  auto mask = MaskSpatialObjectType::New();
  mask->SetImage(maskImage);
  mask->Update();

  struct MetricResult
  {
    MetricType::MeasureType    value;
    MetricType::DerivativeType derivative;
  };

  const auto runWithOutside = [&](double outsideValue) {
    const auto fixed = makeMaskedImage(0.0, outsideValue);
    const auto moving = makeMaskedImage(0.4, outsideValue);
    auto       metric = MetricType::New();
    metric->SetRadius(MetricType::RadiusType::Filled(2));
    metric->SetFixedImage(fixed);
    metric->SetMovingImage(moving);
    metric->SetFixedImageMask(mask);
    metric->SetMovingImageMask(mask);
    metric->SetMovingTransform(MakeZeroDisplacementTransform<double>(fixed));
    metric->SetUseMovingImageGradientFilter(false);
    metric->Initialize();

    MetricType::MeasureType    value{};
    MetricType::DerivativeType derivative;
    metric->GetValueAndDerivative(value, derivative);
    return MetricResult{ value, derivative };
  };

  // Use interior box [4..9] so central-difference gradients at mask boundaries do not read outsideValue.
  const auto [valZero, derivZero] = runWithOutside(0.0);
  const auto [valOutlier, derivOutlier] = runWithOutside(1e6);

  EXPECT_NEAR(valZero, valOutlier, 1e-12);
  ASSERT_EQ(derivZero.GetSize(), derivOutlier.GetSize());
  double maxInteriorDeriv = 0.0;
  for (itk::IndexValueType z = 4; z <= 9; ++z)
  {
    for (itk::IndexValueType y = 4; y <= 9; ++y)
    {
      for (itk::IndexValueType x = 4; x <= 9; ++x)
      {
        const itk::OffsetValueType off = maskImage->ComputeOffset({ { x, y, z } });
        for (unsigned int d = 0; d < Dimension; ++d)
        {
          maxInteriorDeriv = std::max(maxInteriorDeriv, std::abs(derivOutlier[off * Dimension + d]));
          EXPECT_NEAR(derivZero[off * Dimension + d], derivOutlier[off * Dimension + d], 1e-12);
        }
      }
    }
  }
  EXPECT_GT(maxInteriorDeriv, 1e-3);
}

TEST(ANTSNeighborhoodCorrelationImageToImageMetricv4, ParallelStatisticsAgreeAcrossWorkUnits)
{
  constexpr unsigned int Dimension = 3;
  using ImageType = itk::Image<float, Dimension>;
  using MaskImageType = itk::Image<unsigned char, Dimension>;
  using MaskSpatialObjectType = itk::ImageMaskSpatialObject<Dimension>;
  using MetricType = itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>;

  // 20^3 = 8000 voxels exceeds the parallel statistics threshold in Initialize().
  const auto fixed = MakeSmooth3DImage<ImageType>(20, 0.0, 100.0, 5000.0);
  const auto moving = MakeSmooth3DImage<ImageType>(20, 0.5, 100.0, 5000.0);

  auto maskImage = MaskImageType::New();
  maskImage->SetRegions(fixed->GetLargestPossibleRegion());
  maskImage->AllocateInitialized();
  for (itk::ImageRegionIteratorWithIndex<MaskImageType> it(maskImage, maskImage->GetBufferedRegion()); !it.IsAtEnd();
       ++it)
  {
    const auto & idx = it.GetIndex();
    if (idx[0] >= 3 && idx[0] <= 16 && idx[1] >= 3 && idx[1] <= 16 && idx[2] >= 3 && idx[2] <= 16)
    {
      it.Set(1);
    }
  }
  auto mask = MaskSpatialObjectType::New();
  mask->SetImage(maskImage);
  mask->Update();

  struct MetricResult
  {
    MetricType::MeasureType    value;
    MetricType::DerivativeType derivative;
  };

  const auto runWithWorkUnits = [&](const itk::ThreadIdType workUnits, const bool useMask) {
    auto metric = MetricType::New();
    metric->SetRadius(MetricType::RadiusType::Filled(2));
    metric->SetFixedImage(fixed);
    metric->SetMovingImage(moving);
    if (useMask)
    {
      metric->SetFixedImageMask(mask);
      metric->SetMovingImageMask(mask);
    }
    metric->SetMovingTransform(MakeZeroDisplacementTransform<double>(fixed));
    metric->SetUseMovingImageGradientFilter(false);
    metric->SetMaximumNumberOfWorkUnits(workUnits);
    metric->Initialize();

    MetricType::MeasureType    value{};
    MetricType::DerivativeType derivative;
    metric->GetValueAndDerivative(value, derivative);
    return MetricResult{ value, derivative };
  };

  for (const bool useMask : { false, true })
  {
    const auto [val1, deriv1] = runWithWorkUnits(1, useMask);
    const auto [val4, deriv4] = runWithWorkUnits(4, useMask);
    EXPECT_NEAR(val1, val4, 1e-12) << "useMask=" << useMask;
    ASSERT_EQ(deriv1.GetSize(), deriv4.GetSize());
    for (itk::SizeValueType i = 0; i < deriv1.GetSize(); ++i)
    {
      EXPECT_NEAR(deriv1[i], deriv4[i], 1e-12) << "useMask=" << useMask << " index=" << i;
    }
  }
}
