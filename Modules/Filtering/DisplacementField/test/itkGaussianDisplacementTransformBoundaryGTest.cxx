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

#include "itkGaussianExponentialDiffeomorphicTransform.h"
#include "itkGaussianSmoothingOnUpdateDisplacementFieldTransform.h"
#include "itkGaussianSmoothingOnUpdateTimeVaryingVelocityFieldTransform.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkGTest.h"

namespace
{

template <typename TField, unsigned int VCheckedDimensions>
void
VerifyZeroBoundariesAndNonZeroInterior(const TField * field, const typename TField::IndexType & interiorIndex)
{
  const auto region = field->GetLargestPossibleRegion();
  const auto start = region.GetIndex();
  const auto upper = region.GetUpperIndex();

  for (itk::ImageRegionConstIteratorWithIndex<TField> it(field, region); !it.IsAtEnd(); ++it)
  {
    const auto & idx = it.GetIndex();
    bool         onBoundary = false;
    for (unsigned int d = 0; d < VCheckedDimensions; ++d)
    {
      if (idx[d] == start[d] || idx[d] == upper[d])
      {
        onBoundary = true;
        break;
      }
    }
    if (onBoundary)
    {
      EXPECT_EQ(it.Get(), typename TField::PixelType{}) << "boundary voxel " << idx;
    }
  }

  EXPECT_GT(field->GetPixel(interiorIndex).GetNorm(), 0.2);
}

template <typename TField>
typename TField::Pointer
MakeConstantField(const typename TField::RegionType & region)
{
  auto field = TField::New();
  field->SetRegions(region);
  field->Allocate();
  typename TField::PixelType value{};
  value[0] = 1.0;
  value[1] = -0.5;
  field->FillBuffer(value);
  return field;
}

} // namespace

TEST(GaussianDisplacementTransformBoundary, GaussianSmoothingOnUpdateDisplacementFieldNonZeroStartIndex)
{
  using TransformType = itk::GaussianSmoothingOnUpdateDisplacementFieldTransform<double, 2>;
  using FieldType = TransformType::DisplacementFieldType;

  FieldType::RegionType region;
  region.SetIndex(FieldType::IndexType{ { 5, 7 } });
  region.SetSize(FieldType::SizeType{ { 14, 16 } });

  auto transform = TransformType::New();
  for (const double variance : { 0.25, 2.0 })
  {
    auto       field = MakeConstantField<FieldType>(region);
    const auto smoothed = transform->GaussianSmoothDisplacementField(field, variance);
    VerifyZeroBoundariesAndNonZeroInterior<FieldType, 2>(smoothed, FieldType::IndexType{ { 8, 8 } });
  }
}

TEST(GaussianDisplacementTransformBoundary, GaussianExponentialDiffeomorphicNonZeroStartIndex)
{
  using TransformType = itk::GaussianExponentialDiffeomorphicTransform<double, 2>;
  using FieldType = TransformType::ConstantVelocityFieldType;

  FieldType::RegionType region;
  region.SetIndex(FieldType::IndexType{ { 5, 7 } });
  region.SetSize(FieldType::SizeType{ { 14, 16 } });

  auto transform = TransformType::New();
  for (const double variance : { 0.25, 2.0 })
  {
    auto       field = MakeConstantField<FieldType>(region);
    const auto smoothed = transform->GaussianSmoothConstantVelocityField(field, variance);
    VerifyZeroBoundariesAndNonZeroInterior<FieldType, 2>(smoothed, FieldType::IndexType{ { 8, 8 } });
  }
}

TEST(GaussianDisplacementTransformBoundary, GaussianSmoothingOnUpdateTimeVaryingVelocityFieldNonZeroStartIndex)
{
  using TransformType = itk::GaussianSmoothingOnUpdateTimeVaryingVelocityFieldTransform<double, 2>;
  using FieldType = TransformType::TimeVaryingVelocityFieldType;

  FieldType::RegionType region;
  region.SetIndex(FieldType::IndexType{ { 5, 7, 0 } });
  region.SetSize(FieldType::SizeType{ { 14, 16, 4 } });

  auto transform = TransformType::New();
  for (const double spatialVariance : { 0.25, 2.0 })
  {
    auto       field = MakeConstantField<FieldType>(region);
    const auto smoothed = transform->GaussianSmoothTimeVaryingVelocityField(field, spatialVariance, 0.5);
    VerifyZeroBoundariesAndNonZeroInterior<FieldType, 2>(smoothed, FieldType::IndexType{ { 8, 8, 2 } });
  }
}
