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

#include "itkInvertDisplacementFieldImageFilter.h"
#include "itkComposeDisplacementFieldsImageFilter.h"
#include "itkImageRegionConstIterator.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkGTest.h"

#include <algorithm>
#include <cmath>
#include <limits>

namespace
{
constexpr unsigned int Dimension = 3;
using FieldType = itk::Image<itk::Vector<double, Dimension>, Dimension>;
using FloatFieldType = itk::Image<itk::Vector<float, Dimension>, Dimension>;

// A smooth field large enough that the inversion runs for several iterations.
template <typename TField = FieldType>
typename TField::Pointer
MakeField()
{
  using ValueType = typename TField::PixelType::ValueType;
  auto field = TField::New();
  field->SetRegions(TField::SizeType::Filled(16));
  field->Allocate();
  for (itk::ImageRegionIteratorWithIndex<TField> it(field, field->GetLargestPossibleRegion()); !it.IsAtEnd(); ++it)
  {
    const typename TField::IndexType & index = it.GetIndex();
    typename TField::PixelType         v;
    v[0] = static_cast<ValueType>(1.5 * std::sin(0.4 * index[0] + 0.2 * index[1]));
    v[1] = static_cast<ValueType>(-1.0 * std::cos(0.3 * index[1]) * std::sin(0.25 * index[2]));
    v[2] = static_cast<ValueType>(0.8 * std::sin(0.35 * index[2] - 0.1 * index[0]));
    it.Set(v);
  }
  return field;
}

template <typename TField>
typename itk::InvertDisplacementFieldImageFilter<TField>::Pointer
MakeInverter(const TField * field)
{
  auto inverter = itk::InvertDisplacementFieldImageFilter<TField>::New();
  inverter->SetInput(field);
  inverter->SetMaximumNumberOfIterations(10);
  inverter->SetMeanErrorToleranceThreshold(0.0);
  inverter->SetMaxErrorToleranceThreshold(0.0);
  return inverter;
}

template <typename TField>
void
ExpectSameField(const TField * expected, const TField * actual)
{
  ASSERT_EQ(expected->GetBufferedRegion(), actual->GetBufferedRegion());
  itk::ImageRegionConstIterator<TField> itE(expected, expected->GetBufferedRegion());
  itk::ImageRegionConstIterator<TField> itA(actual, actual->GetBufferedRegion());
  for (; !itE.IsAtEnd(); ++itE, ++itA)
  {
    ASSERT_EQ(itE.Get(), itA.Get()) << "at " << itE.ComputeIndex();
  }
}

// Largest displacement norm away from the border.
template <typename TField>
double
MaximumInteriorNorm(const TField * field)
{
  typename TField::RegionType interior = field->GetLargestPossibleRegion();
  interior.ShrinkByRadius(4);
  double maximum = 0.0;
  for (itk::ImageRegionConstIterator<TField> it(field, interior); !it.IsAtEnd(); ++it)
  {
    maximum = std::max(maximum, static_cast<double>(it.Get().GetNorm()));
  }
  return maximum;
}

// Largest displacement left after applying the inverse and then the field, away from the border.
template <typename TField>
double
MaximumInteriorCompositionError(const TField * field, const TField * inverse)
{
  auto composer = itk::ComposeDisplacementFieldsImageFilter<TField>::New();
  composer->SetDisplacementField(field);
  composer->SetWarpingField(inverse);
  composer->Update();
  return MaximumInteriorNorm(composer->GetOutput());
}

class GlobalReleaseDataFlagGuard
{
public:
  GlobalReleaseDataFlagGuard()
    : m_Previous(itk::DataObject::GetGlobalReleaseDataFlag())
  {
    itk::DataObject::SetGlobalReleaseDataFlag(true);
  }
  ~GlobalReleaseDataFlagGuard() { itk::DataObject::SetGlobalReleaseDataFlag(m_Previous); }

private:
  bool m_Previous;
};
} // namespace

// Applying the inverse and then the field leaves almost no displacement, away from the border.
TEST(InvertDisplacementFieldImageFilter, InverseUndoesTheField)
{
  const auto field = MakeField();
  auto       inverter = MakeInverter(field.GetPointer());
  inverter->Update();

  const double residual = MaximumInteriorCompositionError(field.GetPointer(), inverter->GetOutput());
  EXPECT_LT(residual, 0.05 * MaximumInteriorNorm(field.GetPointer())) << "residual " << residual;
}

// With GlobalReleaseDataFlag on, the internal composer releases its inputs after every iteration's Update().
TEST(InvertDisplacementFieldImageFilter, GlobalReleaseDataFlagGivesTheSameInverse)
{
  const auto field = MakeField();
  auto       reference = MakeInverter(field.GetPointer());
  reference->Update();

  // A separate input, because the flag also releases the input after released->Update().
  const auto                       releasedField = MakeField();
  const GlobalReleaseDataFlagGuard releaseData;
  auto                             released = MakeInverter(releasedField.GetPointer());
  released->Update();

  ASSERT_NO_FATAL_FAILURE(ExpectSameField(reference->GetOutput(), released->GetOutput()));
}

// A second Update() of the same filter, after its input changes, runs the inversion again from the start.
TEST(InvertDisplacementFieldImageFilter, RepeatedUpdateGivesTheSameInverse)
{
  const auto field = MakeField();
  auto       inverter = MakeInverter(field.GetPointer());
  inverter->Update();
  for (itk::ImageRegionIteratorWithIndex<FieldType> it(field, field->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(it.Get() * 0.5);
  }
  field->Modified();
  inverter->Update();

  auto fresh = MakeInverter(field.GetPointer());
  fresh->Update();

  ASSERT_NO_FATAL_FAILURE(ExpectSameField(fresh->GetOutput(), inverter->GetOutput()));
}

// Initial estimate, float, no boundary condition: estimate left unchanged, inverse correct, release flag agrees.
TEST(InvertDisplacementFieldImageFilter, InitialEstimateInFloat)
{
  const auto makeEstimate = [](const FloatFieldType * field) {
    auto estimate = FloatFieldType::New();
    estimate->CopyInformation(field);
    estimate->SetRegions(field->GetLargestPossibleRegion());
    estimate->Allocate();
    itk::ImageRegionConstIterator<FloatFieldType> itF(field, field->GetLargestPossibleRegion());
    itk::ImageRegionIterator<FloatFieldType>      itE(estimate, estimate->GetLargestPossibleRegion());
    for (; !itF.IsAtEnd(); ++itF, ++itE)
    {
      itE.Set(itF.Get() * -0.5f);
    }
    return estimate;
  };
  const auto run = [](const FloatFieldType * field, FloatFieldType * estimate) {
    auto inverter = MakeInverter(field);
    inverter->SetInverseFieldInitialEstimate(estimate);
    inverter->SetEnforceBoundaryCondition(false);
    inverter->Update();
    return inverter;
  };

  const auto field = MakeField<FloatFieldType>();
  const auto estimate = makeEstimate(field.GetPointer());
  const auto inverter = run(field.GetPointer(), estimate.GetPointer());
  ASSERT_NO_FATAL_FAILURE(ExpectSameField(makeEstimate(field.GetPointer()).GetPointer(), estimate.GetPointer()));
  const double residual = MaximumInteriorCompositionError(field.GetPointer(), inverter->GetOutput());
  EXPECT_LT(residual, 0.05 * MaximumInteriorNorm(field.GetPointer())) << "residual " << residual;

  const auto                       releasedField = MakeField<FloatFieldType>();
  const auto                       releasedEstimate = makeEstimate(releasedField.GetPointer());
  const GlobalReleaseDataFlagGuard releaseData;
  const auto                       released = run(releasedField.GetPointer(), releasedEstimate.GetPointer());
  ASSERT_NO_FATAL_FAILURE(ExpectSameField(inverter->GetOutput(), released->GetOutput()));
}

namespace
{
double
MinimumCentralDifferenceJacobianDeterminant(const FieldType * field)
{
  const auto region = field->GetLargestPossibleRegion();
  const auto size = region.GetSize();
  const auto start = region.GetIndex();
  double     minDet = std::numeric_limits<double>::max();
  for (itk::IndexValueType z = start[2] + 1; z < start[2] + static_cast<itk::IndexValueType>(size[2]) - 1; ++z)
  {
    for (itk::IndexValueType y = start[1] + 1; y < start[1] + static_cast<itk::IndexValueType>(size[1]) - 1; ++y)
    {
      for (itk::IndexValueType x = start[0] + 1; x < start[0] + static_cast<itk::IndexValueType>(size[0]) - 1; ++x)
      {
        const auto   dx = (field->GetPixel({ { x + 1, y, z } }) - field->GetPixel({ { x - 1, y, z } })) * 0.5;
        const auto   dy = (field->GetPixel({ { x, y + 1, z } }) - field->GetPixel({ { x, y - 1, z } })) * 0.5;
        const auto   dz = (field->GetPixel({ { x, y, z + 1 } }) - field->GetPixel({ { x, y, z - 1 } })) * 0.5;
        const double j00 = 1.0 + dx[0];
        const double j01 = dy[0];
        const double j02 = dz[0];
        const double j10 = dx[1];
        const double j11 = 1.0 + dy[1];
        const double j12 = dz[1];
        const double j20 = dx[2];
        const double j21 = dy[2];
        const double j22 = 1.0 + dz[2];
        const double det =
          j00 * (j11 * j22 - j12 * j21) - j01 * (j10 * j22 - j12 * j20) + j02 * (j10 * j21 - j11 * j20);
        minDet = std::min(minDet, det);
      }
    }
  }
  return minDet;
}
} // namespace

TEST(InvertDisplacementFieldImageFilter, ConvergesOnHighStretchDiffeomorphism)
{
  constexpr itk::SizeValueType N = 32;
  constexpr double             center = 15.5;
  constexpr double             sigma = 0.9;
  constexpr double             amplitude = 9.0 * sigma;

  auto field = FieldType::New();
  field->SetRegions(FieldType::SizeType::Filled(N));
  field->AllocateInitialized();

  auto initialEstimate = FieldType::New();
  initialEstimate->SetRegions(FieldType::SizeType::Filled(N));
  initialEstimate->AllocateInitialized();

  const auto smoothWindow = [&](double coord) {
    const double t = (coord - center) / 10.0;
    return std::exp(-t * t);
  };

  for (itk::ImageRegionIteratorWithIndex<FieldType> it(field, field->GetLargestPossibleRegion()); !it.IsAtEnd(); ++it)
  {
    const auto & idx = it.GetIndex();
    const double x = static_cast<double>(idx[0]);
    const double y = static_cast<double>(idx[1]);
    const double z = static_cast<double>(idx[2]);
    if (idx[0] == 0 || idx[0] == static_cast<itk::IndexValueType>(N - 1) || idx[1] == 0 ||
        idx[1] == static_cast<itk::IndexValueType>(N - 1) || idx[2] == 0 ||
        idx[2] == static_cast<itk::IndexValueType>(N - 1))
    {
      continue;
    }
    const double         wy = smoothWindow(y);
    const double         wz = smoothWindow(z);
    const double         wx = std::exp(-((x - center) * (x - center)) / 80.0);
    const double         ux = amplitude * std::tanh((x - center) / sigma) * wy * wz * wx;
    FieldType::PixelType v{};
    v[0] = ux;
    it.Set(v);

    // Solve y + v_x = x where x + u(x) = y by bisection, then perturb by 0.05 voxels.
    double lo = 1.0;
    double hi = static_cast<double>(N - 2);
    for (int iter = 0; iter < 50; ++iter)
    {
      const double mid = 0.5 * (lo + hi);
      const double fMid = mid + amplitude * std::tanh((mid - center) / sigma) * wy * wz *
                                  std::exp(-((mid - center) * (mid - center)) / 80.0);
      if (fMid < x)
      {
        lo = mid;
      }
      else
      {
        hi = mid;
      }
    }
    FieldType::PixelType inv{};
    inv[0] = (0.5 * (lo + hi) - x) + 0.05;
    initialEstimate->SetPixel(idx, inv);
  }

  ASSERT_GT(MinimumCentralDifferenceJacobianDeterminant(field.GetPointer()), 0.1);

  auto inverter = itk::InvertDisplacementFieldImageFilter<FieldType>::New();
  inverter->SetInput(field);
  inverter->SetInverseFieldInitialEstimate(initialEstimate);
  inverter->SetMaximumNumberOfIterations(20);
  inverter->SetMeanErrorToleranceThreshold(0.0);
  inverter->SetMaxErrorToleranceThreshold(0.0);
  inverter->Update();

  EXPECT_LT(inverter->GetMaxErrorNorm(), 0.05);
  EXPECT_LT(MaximumInteriorCompositionError(field.GetPointer(), inverter->GetOutput()), 0.05);
  EXPECT_GT(MinimumCentralDifferenceJacobianDeterminant(inverter->GetOutput()), 0.05);

  // Verify GlobalReleaseDataFlag produces the identical output when rollback occurs.
  const GlobalReleaseDataFlagGuard releaseData;
  auto                             released = itk::InvertDisplacementFieldImageFilter<FieldType>::New();
  released->SetInput(field);
  released->SetInverseFieldInitialEstimate(initialEstimate);
  released->SetMaximumNumberOfIterations(20);
  released->SetMeanErrorToleranceThreshold(0.0);
  released->SetMaxErrorToleranceThreshold(0.0);
  released->Update();
  ASSERT_NO_FATAL_FAILURE(ExpectSameField(inverter->GetOutput(), released->GetOutput()));
}

TEST(InvertDisplacementFieldImageFilter, StaysBoundedOnBoundaryWallFold)
{
  constexpr itk::SizeValueType N = 32;
  constexpr double             center = 15.5;

  auto field = FieldType::New();
  field->SetRegions(FieldType::SizeType::Filled(N));
  field->AllocateInitialized();

  for (itk::ImageRegionIteratorWithIndex<FieldType> it(field, field->GetLargestPossibleRegion()); !it.IsAtEnd(); ++it)
  {
    const auto & idx = it.GetIndex();
    if (idx[0] > 0 && idx[0] + 1 < static_cast<itk::IndexValueType>(N) && idx[1] > 0 &&
        idx[1] + 1 < static_cast<itk::IndexValueType>(N) && idx[2] > 0 &&
        idx[2] + 1 < static_cast<itk::IndexValueType>(N))
    {
      const double         dy = (static_cast<double>(idx[1]) - center) / 10.0;
      const double         dz = (static_cast<double>(idx[2]) - center) / 10.0;
      FieldType::PixelType v{};
      v[0] = -2.2 * std::exp(-(dy * dy + dz * dz)) * std::exp(-static_cast<double>(idx[0] - 1) / 6.0);
      it.Set(v);
    }
  }

  auto inverter = itk::InvertDisplacementFieldImageFilter<FieldType>::New();
  inverter->SetInput(field);
  inverter->SetMaximumNumberOfIterations(20);
  inverter->SetMeanErrorToleranceThreshold(0.0);
  inverter->SetMaxErrorToleranceThreshold(0.0);
  inverter->Update();

  EXPECT_LT(inverter->GetMaxErrorNorm(), 0.2);
  EXPECT_LT(MaximumInteriorCompositionError(field.GetPointer(), inverter->GetOutput()), 0.25);
  EXPECT_GT(MinimumCentralDifferenceJacobianDeterminant(inverter->GetOutput()), 0.0);
}

TEST(InvertDisplacementFieldImageFilter, ConvergesOnStrongInvertibleShear)
{
  using Field2DType = itk::Image<itk::Vector<double, 2>, 2>;
  constexpr itk::SizeValueType N = 32;
  constexpr double             center = 15.0;

  auto field = Field2DType::New();
  field->SetRegions(Field2DType::SizeType::Filled(N));
  field->AllocateInitialized();

  for (itk::ImageRegionIteratorWithIndex<Field2DType> it(field, field->GetLargestPossibleRegion()); !it.IsAtEnd(); ++it)
  {
    const auto &           idx = it.GetIndex();
    Field2DType::PixelType v{};
    v[0] = 20.0 * (static_cast<double>(idx[1]) - center);
    v[1] = 0.1;
    it.Set(v);
  }

  auto inverter = itk::InvertDisplacementFieldImageFilter<Field2DType>::New();
  inverter->SetInput(field);
  inverter->SetMaximumNumberOfIterations(40);
  inverter->SetMeanErrorToleranceThreshold(0.0);
  inverter->SetMaxErrorToleranceThreshold(0.0);
  inverter->SetEnforceBoundaryCondition(false);
  inverter->Update();

  const Field2DType::IndexType probe{ { 15, 15 } };
  const auto                   inv = inverter->GetOutput()->GetPixel(probe);
  EXPECT_NEAR(inv[0], 2.0, 0.05);
  EXPECT_NEAR(inv[1], -0.1, 0.01);

  auto composer = itk::ComposeDisplacementFieldsImageFilter<Field2DType>::New();
  composer->SetDisplacementField(field);
  composer->SetWarpingField(inverter->GetOutput());
  composer->Update();
  EXPECT_LT(composer->GetOutput()->GetPixel(probe).GetNorm(), 0.05);
}

TEST(InvertDisplacementFieldImageFilter, ClampsVoxelStepOnRotatedAnisotropicImage)
{
  using Field2DType = itk::Image<itk::Vector<double, 2>, 2>;
  auto field = Field2DType::New();
  field->SetRegions(Field2DType::SizeType::Filled(16));

  Field2DType::SpacingType spacing;
  spacing[0] = 1.0;
  spacing[1] = 10.0;
  field->SetSpacing(spacing);

  // 90-degree rotation maps image axis 0 (spacing 1) to physical y, and image axis 1 (spacing 10) to physical -x.
  Field2DType::DirectionType direction;
  direction.SetIdentity();
  direction(0, 0) = 0.0;
  direction(0, 1) = -1.0;
  direction(1, 0) = 1.0;
  direction(1, 1) = 0.0;
  field->SetDirection(direction);
  field->Allocate();

  Field2DType::PixelType disp{};
  disp[0] = 0.0;
  disp[1] = 5.0; // 5 voxels along rotated image axis 0
  field->FillBuffer(disp);

  auto inverter = itk::InvertDisplacementFieldImageFilter<Field2DType>::New();
  inverter->SetInput(field);
  inverter->SetMaximumNumberOfIterations(1);
  inverter->SetMeanErrorToleranceThreshold(0.0);
  inverter->SetMaxErrorToleranceThreshold(0.0);
  inverter->SetEnforceBoundaryCondition(false);
  inverter->Update();

  const Field2DType::IndexType probe{ { 8, 8 } };
  const auto                   step = inverter->GetOutput()->GetPixel(probe);
  EXPECT_NEAR(step[0], 0.0, 1e-12);
  EXPECT_NEAR(std::abs(step[1]), 0.5, 1e-6);
}

TEST(InvertDisplacementFieldImageFilter, EnforcesBoundaryConditionOnEarlyExit)
{
  auto field = FieldType::New();
  field->SetRegions(FieldType::SizeType::Filled(8));
  field->AllocateInitialized();

  auto initialEstimate = FieldType::New();
  initialEstimate->SetRegions(field->GetLargestPossibleRegion());
  initialEstimate->Allocate();
  FieldType::PixelType tiny{};
  tiny.Fill(1e-4);
  initialEstimate->FillBuffer(tiny);

  auto inverter = itk::InvertDisplacementFieldImageFilter<FieldType>::New();
  inverter->SetInput(field);
  inverter->SetInverseFieldInitialEstimate(initialEstimate);
  inverter->SetEnforceBoundaryCondition(true);
  inverter->Update();

  const auto * out = inverter->GetOutput();
  const auto   region = out->GetLargestPossibleRegion();
  const auto   start = region.GetIndex();
  const auto   upper = region.GetUpperIndex();
  for (itk::ImageRegionConstIteratorWithIndex<FieldType> it(out, region); !it.IsAtEnd(); ++it)
  {
    const auto & idx = it.GetIndex();
    if (idx[0] == start[0] || idx[0] == upper[0] || idx[1] == start[1] || idx[1] == upper[1] || idx[2] == start[2] ||
        idx[2] == upper[2])
    {
      EXPECT_EQ(it.Get(), FieldType::PixelType{}) << "boundary voxel " << idx;
    }
  }
}
