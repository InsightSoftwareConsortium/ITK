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

// First include the header file to be tested:
#include "itkRegistrationParameterScalesFromJacobian.h"

#include "itkAffineTransform.h"
#include "itkCompositeTransform.h"
#include "itkDisplacementFieldTransform.h"
#include "itkGTest.h"
#include "itkMeanSquaresImageToImageMetricv4.h"

#include <cmath>

namespace
{
constexpr unsigned int Dimension = 2;

// Checks in every build type what CompositeTransform only asserts.
class SizeCheckingCompositeTransform : public itk::CompositeTransform<double, Dimension>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(SizeCheckingCompositeTransform);
  using Self = SizeCheckingCompositeTransform;
  using Superclass = itk::CompositeTransform<double, Dimension>;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(SizeCheckingCompositeTransform);

  void
  ComputeJacobianWithRespectToParametersCachedTemporaries(const InputPointType & point,
                                                          JacobianType &         jacobian,
                                                          JacobianType &         cache) const override
  {
    if (jacobian.cols() != this->GetNumberOfLocalParameters())
    {
      itkExceptionMacro("The Jacobian has " << jacobian.cols() << " columns for " << this->GetNumberOfLocalParameters()
                                            << " local parameters.");
    }
    Superclass::ComputeJacobianWithRespectToParametersCachedTemporaries(point, jacobian, cache);
  }

protected:
  SizeCheckingCompositeTransform() = default;
  ~SizeCheckingCompositeTransform() override = default;
};
} // namespace

// The composite optimizes only its displacement field, so its local count is much smaller than its full count.
TEST(RegistrationParameterScalesFromJacobian, EstimatesStepScaleOfFieldOptimizedOverFixedAffine)
{
  using ImageType = itk::Image<double, Dimension>;
  using MetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>;
  using FieldTransformType = itk::DisplacementFieldTransform<double, Dimension>;
  using EstimatorType = itk::RegistrationParameterScalesFromJacobian<MetricType>;

  const auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType::Filled(8));
  image->AllocateInitialized();

  const auto field = FieldTransformType::DisplacementFieldType::New();
  field->SetRegions(image->GetBufferedRegion());
  field->AllocateInitialized();
  const auto fieldTransform = FieldTransformType::New();
  fieldTransform->SetDisplacementField(field);

  constexpr double scale = 3.0;
  const auto       affine = itk::AffineTransform<double, Dimension>::New();
  affine->Scale(scale);

  const auto composite = SizeCheckingCompositeTransform::New();
  composite->AddTransform(affine);
  composite->AddTransform(fieldTransform);
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  ASSERT_LT(composite->GetNumberOfLocalParameters(), composite->GetNumberOfParameters());

  const auto metric = MetricType::New();
  metric->SetVirtualDomainFromImage(image);
  metric->SetFixedImage(image);
  metric->SetMovingImage(image);
  metric->SetFixedTransform(composite);
  metric->SetMovingTransform(composite);

  // The affine scales the step at each voxel.
  const EstimatorType::ParametersType step(composite->GetNumberOfParameters(), 1.0);
  const double                        expected = scale * std::sqrt(static_cast<double>(Dimension));

  const auto estimator = EstimatorType::New();
  estimator->SetMetric(metric);
  for (const bool forward : { true, false })
  {
    SCOPED_TRACE(forward ? "moving transform" : "fixed transform");
    estimator->SetTransformForward(forward);
    EXPECT_NEAR(estimator->EstimateStepScale(step), expected, 1e-10);

    EstimatorType::ScalesType localStepScales;
    estimator->EstimateLocalStepScales(step, localStepScales);
    ASSERT_EQ(localStepScales.GetSize(), image->GetBufferedRegion().GetNumberOfPixels());
    for (const double localStepScale : localStepScales)
    {
      EXPECT_NEAR(localStepScale, expected, 1e-10);
    }
  }
}
