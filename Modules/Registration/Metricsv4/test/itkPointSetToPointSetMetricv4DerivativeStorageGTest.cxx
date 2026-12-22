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

#include "itkEuclideanDistancePointSetToPointSetMetricv4.h"
#include "itkAffineTransform.h"
#include "itkCompositeTransform.h"
#include "itkDisplacementFieldTransform.h"
#include "itkGTest.h"
#include "itkTranslationTransform.h"

#include <string>

namespace
{
constexpr unsigned int Dimension = 3;
constexpr unsigned int SideLength = 8;
// Dimension * NumberOfPoints must differ from the 12 affine parameters.
constexpr unsigned int NumberOfPoints = 5;
using PointSetType = itk::PointSet<float, Dimension>;
using MetricType = itk::EuclideanDistancePointSetToPointSetMetricv4<PointSetType>;
using TransformType = itk::Transform<double, Dimension, Dimension>;
using AffineType = itk::AffineTransform<double, Dimension>;
using TranslationType = itk::TranslationTransform<double, Dimension>;
using FieldTransformType = itk::DisplacementFieldTransform<double, Dimension>;
using FieldType = FieldTransformType::DisplacementFieldType;
using CompositeType = itk::CompositeTransform<double, Dimension>;

FieldTransformType::Pointer
MakeFieldTransform(const unsigned int sideLength = SideLength)
{
  auto field = FieldType::New();
  field->SetRegions(FieldType::SizeType::Filled(sideLength));
  field->AllocateInitialized();
  auto transform = FieldTransformType::New();
  transform->SetDisplacementField(field);
  // The zero field is its own inverse. The tangent space maps points through the inverse.
  transform->SetInverseDisplacementField(field);
  return transform;
}

CompositeType::Pointer
MakeFullyOptimizedComposite(TransformType * first, TransformType * second)
{
  auto composite = CompositeType::New();
  composite->AddTransform(first);
  composite->AddTransform(second);
  composite->SetAllTransformsToOptimizeOn();
  return composite;
}

MetricType::DerivativeType
ComputeDerivative(TransformType * transform,
                  const bool      tangentSpace,
                  const bool      sparseField,
                  const float     firstCoordinate = 1.0F,
                  const bool      setVirtualDomain = true)
{
  auto fixedPoints = PointSetType::New();
  auto movingPoints = PointSetType::New();
  for (unsigned int n = 0; n < NumberOfPoints; ++n)
  {
    auto point = itk::MakeFilled<PointSetType::PointType>(firstCoordinate + n);
    fixedPoints->SetPoint(n, point);
    point[0] += 0.5F;
    movingPoints->SetPoint(n, point);
  }

  FieldType::DirectionType direction;
  direction.SetIdentity();

  auto metric = MetricType::New();
  metric->SetFixedPointSet(fixedPoints);
  metric->SetMovingPointSet(movingPoints);
  if (setVirtualDomain)
  {
    metric->SetVirtualDomain(itk::MakeFilled<FieldType::SpacingType>(1.0),
                             FieldType::PointType{},
                             direction,
                             FieldType::RegionType{ FieldType::SizeType::Filled(SideLength) });
  }
  metric->SetMovingTransform(transform);
  metric->SetCalculateValueAndDerivativeInTangentSpace(tangentSpace);
  metric->SetStoreDerivativeAsSparseFieldForLocalSupportTransforms(sparseField);
  metric->Initialize();

  MetricType::MeasureType    value{};
  MetricType::DerivativeType derivative;
  metric->GetValueAndDerivative(value, derivative);
  return derivative;
}
} // namespace

class PointSetToPointSetMetricv4TangentSpace : public testing::TestWithParam<bool>
{};

INSTANTIATE_TEST_SUITE_P(SparseField, PointSetToPointSetMetricv4TangentSpace, testing::Bool());

TEST_P(PointSetToPointSetMetricv4TangentSpace, ThrowsForAffine)
{
  // A global transform does not need a virtual domain.
  for (const bool setVirtualDomain : { true, false })
  {
    try
    {
      ComputeDerivative(AffineType::New(), true, GetParam(), 1.0F, setVirtualDomain);
      ADD_FAILURE() << "Expected an exception for a global transform in tangent space.";
    }
    catch (const itk::ExceptionObject & exception)
    {
      EXPECT_NE(std::string(exception.GetDescription()).find("Turn off CalculateValueAndDerivativeInTangentSpace"),
                std::string::npos)
        << exception.GetDescription();
    }
  }
}

TEST_P(PointSetToPointSetMetricv4TangentSpace, ThrowsForAffineOptimizedWithDenseField)
{
  const auto composite = MakeFullyOptimizedComposite(AffineType::New(), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative(composite, true, GetParam()), itk::ExceptionObject);
}

TEST_P(PointSetToPointSetMetricv4TangentSpace, ThrowsForTwoDenseFieldsOptimizedTogether)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative(composite, true, GetParam()), itk::ExceptionObject);
}

TEST_P(PointSetToPointSetMetricv4TangentSpace, AcceptsDenseFieldOptimizedOverFixedAffine)
{
  const auto composite = MakeFullyOptimizedComposite(AffineType::New(), MakeFieldTransform());
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  const bool sparseField = GetParam();
  const auto derivative = ComputeDerivative(composite, true, sparseField);
  ASSERT_EQ(derivative.GetSize(),
            sparseField ? composite->GetNumberOfParameters() : itk::SizeValueType{ Dimension * NumberOfPoints });
  // The moving points are shifted by 0.5 along the first axis only.
  for (unsigned int n = 0; n < NumberOfPoints; ++n)
  {
    const auto voxel = (n + 1) * (1 + SideLength + SideLength * SideLength);
    const auto offset = Dimension * (sparseField ? voxel : n);
    EXPECT_NEAR(derivative[offset], 0.5, 1e-6);
    EXPECT_NEAR(derivative[offset + 1], 0.0, 1e-6);
    EXPECT_NEAR(derivative[offset + 2], 0.0, 1e-6);
  }
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, TangentSpaceThrowsForTranslationStoredAsSparseField)
{
  EXPECT_THROW(ComputeDerivative(TranslationType::New(), true, true), itk::ExceptionObject);
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, TangentSpaceAcceptsTranslationStoredPerPoint)
{
  EXPECT_EQ(ComputeDerivative(TranslationType::New(), true, false).GetSize(), Dimension * NumberOfPoints);
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, TangentSpaceAcceptsTranslationWithoutVirtualDomain)
{
  const auto derivative = ComputeDerivative(TranslationType::New(), true, false, 1.0F, false);
  ASSERT_EQ(derivative.GetSize(), Dimension * NumberOfPoints);
  // The moving points are shifted by 0.5 along the first axis only.
  for (unsigned int n = 0; n < NumberOfPoints; ++n)
  {
    EXPECT_NEAR(derivative[Dimension * n], 0.5, 1e-6);
    EXPECT_NEAR(derivative[Dimension * n + 1], 0.0, 1e-6);
    EXPECT_NEAR(derivative[Dimension * n + 2], 0.0, 1e-6);
  }
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, ThrowsForTwoDenseFieldsStoredPerPoint)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative(composite, false, false), itk::ExceptionObject);
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, ThrowsForTwoDenseFieldsStoredAsSparseField)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative(composite, false, true), itk::ExceptionObject);
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, ThrowsForTwoDenseFieldsOfDifferentSizeStoredAsSparseField)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(SideLength / 2), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative(composite, false, true), itk::ExceptionObject);
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, ThrowsForOptimizedFieldSmallerThanVirtualDomain)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(SideLength / 2), MakeFieldTransform());
  // Only the field that was added last is compared with the virtual domain.
  composite->SetNthTransformToOptimizeOff(1);
  EXPECT_THROW(ComputeDerivative(composite, false, true), itk::ExceptionObject);
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, AcceptsAffineOutsideTangentSpace)
{
  const auto affine = AffineType::New();
  EXPECT_EQ(ComputeDerivative(affine, false, true).GetSize(), affine->GetNumberOfParameters());
  EXPECT_EQ(ComputeDerivative(affine, false, false).GetSize(), affine->GetNumberOfParameters());
}

TEST(PointSetToPointSetMetricv4DerivativeStorage, AffineDerivativeKeepsItsSizeWithoutValidPoints)
{
  const auto      affine = AffineType::New();
  constexpr float outside = 10.0F * SideLength;
  EXPECT_EQ(ComputeDerivative(affine, false, true, outside).GetSize(), affine->GetNumberOfParameters());
  EXPECT_EQ(ComputeDerivative(affine, false, false, outside).GetSize(), affine->GetNumberOfParameters());
}
