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
#include "itkQuasiNewtonOptimizerv4.h"

#include "itkGTest.h"
#include "itkObjectToObjectMetricBase.h"

namespace
{
// A separable quadratic: 0.5 * sum(c_i * (x_i - t_i)^2), with its minimum at t.
// Optionally, its second term is linear instead: slope * x_1.
class SeparableQuadraticMetric : public itk::ObjectToObjectMetricBase
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(SeparableQuadraticMetric);
  using Self = SeparableQuadraticMetric;
  using Superclass = itk::ObjectToObjectMetricBase;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(SeparableQuadraticMetric);

  static constexpr unsigned int Size = 2;
  static constexpr double       Minimum[Size]{ 2.0, -2.0 };

  void
  SetNumberOfLocalParameters(unsigned int count)
  {
    m_NumberOfLocalParameters = count;
  }

  void
  MakeSecondTermLinear(double slope)
  {
    m_Curvature[1] = 0.0;
    m_Slope[1] = slope;
  }

  void
  Initialize() override
  {}

  MeasureType
  GetValue() const override
  {
    MeasureType value{};
    for (unsigned int i = 0; i < Size; ++i)
    {
      const double distance = m_Parameters[i] - Minimum[i];
      value += 0.5 * m_Curvature[i] * distance * distance + m_Slope[i] * m_Parameters[i];
    }
    return value;
  }

  void
  GetDerivative(DerivativeType & derivative) const override
  {
    derivative.SetSize(Size);
    for (unsigned int i = 0; i < Size; ++i)
    {
      // The v4 metrics return the negated gradient.
      derivative[i] = -m_Curvature[i] * (m_Parameters[i] - Minimum[i]) - m_Slope[i];
    }
  }

  void
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const override
  {
    value = this->GetValue();
    this->GetDerivative(derivative);
  }

  void
  UpdateTransformParameters(const DerivativeType & update, ParametersValueType factor) override
  {
    for (unsigned int i = 0; i < Size; ++i)
    {
      m_Parameters[i] += factor * update[i];
    }
  }

  unsigned int
  GetNumberOfParameters() const override
  {
    return Size;
  }

  unsigned int
  GetNumberOfLocalParameters() const override
  {
    return m_NumberOfLocalParameters;
  }

  void
  SetParameters(ParametersType & parameters) override
  {
    m_Parameters = parameters;
  }

  const ParametersType &
  GetParameters() const override
  {
    return m_Parameters;
  }

  bool
  HasLocalSupport() const override
  {
    return m_NumberOfLocalParameters != Size;
  }

protected:
  SeparableQuadraticMetric() = default;
  ~SeparableQuadraticMetric() override = default;

private:
  ParametersType m_Parameters{ ParametersType(Size, 0.0) };
  unsigned int   m_NumberOfLocalParameters{ Size };
  double         m_Curvature[Size]{ 3.0, 6.0 };
  double         m_Slope[Size]{};
};

} // namespace

TEST(QuasiNewtonOptimizerv4, ConvergesWithoutScalesEstimator)
{
  const auto metric = SeparableQuadraticMetric::New();
  const auto optimizer = itk::QuasiNewtonOptimizerv4Template<double>::New();
  optimizer->SetMetric(metric);
  optimizer->SetNumberOfIterations(50);
  optimizer->StartOptimization();

  // The first Newton step is taken in the second iteration.
  EXPECT_GT(optimizer->GetCurrentIteration(), 1U);
  for (unsigned int i = 0; i < SeparableQuadraticMetric::Size; ++i)
  {
    EXPECT_NEAR(metric->GetParameters()[i], SeparableQuadraticMetric::Minimum[i], 1e-6);
  }
}

TEST(QuasiNewtonOptimizerv4, DoesNotRescaleGradientStepsWithoutScalesEstimator)
{
  constexpr double       slope = 0.25;
  constexpr unsigned int numberOfIterations = 3;

  const auto metric = SeparableQuadraticMetric::New();
  metric->SetNumberOfLocalParameters(1);
  // A constant gradient never gives a valid Newton step, so this parameter takes gradient steps
  // while the other one takes Newton steps.
  metric->MakeSecondTermLinear(slope);

  const auto optimizer = itk::QuasiNewtonOptimizerv4Template<double>::New();
  optimizer->SetMetric(metric);
  optimizer->SetNumberOfIterations(numberOfIterations);
  optimizer->StartOptimization();

  EXPECT_NEAR(metric->GetParameters()[0], SeparableQuadraticMetric::Minimum[0], 1e-6);
  EXPECT_DOUBLE_EQ(metric->GetParameters()[1], -slope * numberOfIterations);
}
