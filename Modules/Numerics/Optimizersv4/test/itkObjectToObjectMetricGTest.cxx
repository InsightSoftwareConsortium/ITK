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
#include "itkObjectToObjectMetric.h"

#include "itkConjugateGradientLineSearchOptimizerv4.h"
#include "itkGTest.h"
#include "itkIdentityTransform.h"
#include "itkQuasiNewtonOptimizerv4.h"
#include "itkRegularStepGradientDescentOptimizerv4.h"
#include <limits>

namespace
{
class CountTransform : public itk::IdentityTransform<double, 3>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(CountTransform);
  using Self = CountTransform;
  using Superclass = itk::IdentityTransform<double, 3>;
  using Pointer = itk::SmartPointer<Self>;
  using NumberOfParametersType = Superclass::NumberOfParametersType;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(CountTransform);

  void
  SetCount(NumberOfParametersType count)
  {
    m_Count = count;
  }

  NumberOfParametersType
  GetNumberOfParameters() const override
  {
    return m_Count;
  }

  void
  SetLocalCount(NumberOfParametersType count)
  {
    m_LocalCount = count;
  }

  NumberOfParametersType
  GetNumberOfLocalParameters() const override
  {
    return m_LocalCount == 0 ? m_Count : m_LocalCount;
  }

protected:
  CountTransform() = default;
  ~CountTransform() override = default;

private:
  NumberOfParametersType m_Count{};
  NumberOfParametersType m_LocalCount{};
};

class CountMetric : public itk::ObjectToObjectMetric<3, 3>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(CountMetric);
  using Self = CountMetric;
  using Superclass = itk::ObjectToObjectMetric<3, 3>;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(CountMetric);

  MeasureType
  GetValue() const override
  {
    return 0.0;
  }

  void
  GetDerivative(DerivativeType & derivative) const override
  {
    derivative.SetSize(0);
  }

  void
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const override
  {
    value = this->GetValue();
    this->GetDerivative(derivative);
  }

  bool
  SupportsArbitraryVirtualDomainSamples() const override
  {
    return false;
  }

protected:
  CountMetric() = default;
  ~CountMetric() override = default;
};

class LegacyCountMetric : public itk::ObjectToObjectMetricBase
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(LegacyCountMetric);

  using Self = LegacyCountMetric;
  using Superclass = itk::ObjectToObjectMetricBase;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(LegacyCountMetric);

  void
  Initialize() override
  {}
  MeasureType
  GetValue() const override
  {
    return 0.0;
  }
  void
  GetDerivative(DerivativeType &) const override
  {}
  void
  GetValueAndDerivative(MeasureType &, DerivativeType &) const override
  {}
  unsigned int
  GetNumberOfParameters() const override
  {
    return 17;
  }
  unsigned int
  GetNumberOfLocalParameters() const override
  {
    return 1;
  }
  void
  SetParameters(ParametersType &) override
  {}
  const ParametersType &
  GetParameters() const override
  {
    return m_Parameters;
  }
  bool
  HasLocalSupport() const override
  {
    return false;
  }
  void
  UpdateTransformParameters(const DerivativeType &, ParametersValueType) override
  {}

protected:
  LegacyCountMetric() = default;
  ~LegacyCountMetric() override = default;

private:
  ParametersType m_Parameters{};
};

// Only the full count is available, as for a dense field with more than 2^32 - 1 parameters.
class FullCountOnlyMetric : public itk::ObjectToObjectMetricBase
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(FullCountOnlyMetric);

  using Self = FullCountOnlyMetric;
  using Superclass = itk::ObjectToObjectMetricBase;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(FullCountOnlyMetric);

  void
  Initialize() override
  {}
  MeasureType
  GetValue() const override
  {
    return m_Parameters.squared_magnitude() / 4.0;
  }
  void
  GetDerivative(DerivativeType & derivative) const override
  {
    // v4 metrics return the direction that lowers the value.
    derivative = m_Parameters * -0.5;
  }
  void
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const override
  {
    value = this->GetValue();
    this->GetDerivative(derivative);
  }
  unsigned int
  GetNumberOfParameters() const override
  {
    itkExceptionStringMacro("The parameter count does not fit in 32 bits.");
  }
  FullNumberOfParametersType
  GetFullNumberOfParameters() const override
  {
    return m_Parameters.GetSize();
  }
  unsigned int
  GetNumberOfLocalParameters() const override
  {
    return 2;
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
    return true;
  }
  void
  UpdateTransformParameters(const DerivativeType & update, ParametersValueType factor) override
  {
    m_Parameters += update * factor;
  }

protected:
  FullCountOnlyMetric() { m_Parameters.Fill(4.0); }
  ~FullCountOnlyMetric() override = default;

private:
  ParametersType m_Parameters{ 6 };
};

// Has no local support, and its small local count differs from its oversized full count.
class OversizedMixedCompositeMetric : public FullCountOnlyMetric
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(OversizedMixedCompositeMetric);

  using Self = OversizedMixedCompositeMetric;
  using Superclass = FullCountOnlyMetric;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(OversizedMixedCompositeMetric);

  FullNumberOfParametersType
  GetFullNumberOfParameters() const override
  {
    ADD_FAILURE() << "An oversized count without local support must be rejected first.";
    return Superclass::GetFullNumberOfParameters();
  }
  bool
  HasLocalSupport() const override
  {
    return false;
  }

protected:
  OversizedMixedCompositeMetric() = default;
  ~OversizedMixedCompositeMetric() override = default;
};

template <typename TOptimizer>
class Optimizerv4FullParameterCount : public testing::Test
{};

using FullCountOptimizerTypes =
  testing::Types<itk::ConjugateGradientLineSearchOptimizerv4, itk::QuasiNewtonOptimizerv4>;
TYPED_TEST_SUITE(Optimizerv4FullParameterCount, FullCountOptimizerTypes);

using TransformCountType = CountTransform::NumberOfParametersType;
using MetricCountType = CountMetric::NumberOfParametersType;
constexpr auto MetricCountMaximum = static_cast<TransformCountType>(std::numeric_limits<MetricCountType>::max());

class ObjectToObjectMetricWideCount : public testing::Test
{
protected:
  void
  SetUp() override
  {
    if (std::numeric_limits<TransformCountType>::digits <= std::numeric_limits<MetricCountType>::digits)
    {
      GTEST_SKIP() << "The transform count type is not wider than the metric count type";
    }
    m_Metric->SetMovingTransform(m_Transform);
  }

  CountTransform::Pointer m_Transform{ CountTransform::New() };
  CountMetric::Pointer    m_Metric{ CountMetric::New() };
};
} // namespace

TEST(ObjectToObjectMetric, PreservesRepresentableParameterCounts)
{
  const auto transform = CountTransform::New();
  const auto metric = CountMetric::New();
  metric->SetMovingTransform(transform);
  using CountType = CountMetric::NumberOfParametersType;
  for (const CountType count : { CountType{ 0 }, CountType{ 17 }, std::numeric_limits<CountType>::max() })
  {
    transform->SetCount(count);
    EXPECT_EQ(metric->GetNumberOfParameters(), count);
    EXPECT_EQ(metric->GetFullNumberOfParameters(), count);
    EXPECT_EQ(metric->GetNumberOfLocalParameters(), count);
  }
}

TEST(ObjectToObjectMetric, FullParameterCountDefaultsToLegacyOverride)
{
  const auto                                   metric = LegacyCountMetric::New();
  const itk::ObjectToObjectMetricBase::Pointer base = metric.GetPointer();
  EXPECT_EQ(base->GetFullNumberOfParameters(), 17u);
}

TEST_F(ObjectToObjectMetricWideCount, ReportsFullParameterCountBeyond32Bits)
{
  const TransformCountType count = MetricCountMaximum + 4;
  m_Transform->SetCount(count);
  EXPECT_EQ(m_Metric->GetFullNumberOfParameters(), count);
  EXPECT_THROW(m_Metric->GetNumberOfParameters(), itk::ExceptionObject);
  EXPECT_THROW(m_Metric->GetNumberOfLocalParameters(), itk::ExceptionObject);
}

TEST_F(ObjectToObjectMetricWideCount, DenseFieldKeepsItsLocalCountBeyond32Bits)
{
  constexpr TransformCountType localCount{ 3 };
  constexpr TransformCountType numberOfVoxels = MetricCountMaximum + 1;
  m_Transform->SetCount(numberOfVoxels * localCount);
  m_Transform->SetLocalCount(localCount);
  EXPECT_EQ(m_Metric->GetFullNumberOfParameters(), numberOfVoxels * localCount);
  EXPECT_EQ(m_Metric->GetNumberOfLocalParameters(), localCount);
  EXPECT_THROW(m_Metric->GetNumberOfParameters(), itk::ExceptionObject);
}

TEST_F(ObjectToObjectMetricWideCount, RejectsParameterCountOverflow)
{
  m_Transform->SetCount(MetricCountMaximum + 1);
  EXPECT_THROW(m_Metric->GetNumberOfParameters(), itk::ExceptionObject);
}

TYPED_TEST(Optimizerv4FullParameterCount, OptimizesWithOnlyTheFullCountAvailable)
{
  const auto metric = FullCountOnlyMetric::New();
  const auto initialValue = metric->GetValue();

  const auto optimizer = TypeParam::New();
  optimizer->SetMetric(metric);
  optimizer->SetLearningRate(0.1);
  optimizer->SetNumberOfIterations(3);
  ASSERT_NO_THROW(optimizer->StartOptimization());
  EXPECT_LT(metric->GetValue(), initialValue);
}

TEST(RegularStepGradientDescentOptimizerv4ParameterCount, ThrowsBeforeAllocatingItsGradients)
{
  const auto optimizer = itk::RegularStepGradientDescentOptimizerv4<double>::New();
  optimizer->SetMetric(FullCountOnlyMetric::New());
  EXPECT_THROW(optimizer->StartOptimization(), itk::ExceptionObject);
  EXPECT_EQ(optimizer->GetGradient().GetSize(), 0U);
}

TYPED_TEST(Optimizerv4FullParameterCount, RejectsAnOversizedCountWithoutLocalSupport)
{
  const auto optimizer = TypeParam::New();
  optimizer->SetMetric(OversizedMixedCompositeMetric::New());
  EXPECT_THROW(optimizer->StartOptimization(), itk::ExceptionObject);
}
