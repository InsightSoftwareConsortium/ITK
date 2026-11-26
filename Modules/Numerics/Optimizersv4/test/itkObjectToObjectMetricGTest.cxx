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

#include "itkGTest.h"
#include "itkIdentityTransform.h"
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

TEST(ObjectToObjectMetric, ReportsFullParameterCountBeyond32Bits)
{
  using TransformCountType = CountTransform::NumberOfParametersType;
  using MetricCountType = CountMetric::NumberOfParametersType;
  if constexpr (std::numeric_limits<TransformCountType>::digits <= std::numeric_limits<MetricCountType>::digits)
  {
    GTEST_SKIP() << "The transform count type is not wider than the metric count type";
  }
  else
  {
    const auto transform = CountTransform::New();
    const auto metric = CountMetric::New();
    metric->SetMovingTransform(transform);
    const auto count = static_cast<TransformCountType>(std::numeric_limits<MetricCountType>::max()) + 4;
    transform->SetCount(count);
    EXPECT_EQ(metric->GetFullNumberOfParameters(), count);
    EXPECT_THROW(metric->GetNumberOfParameters(), itk::ExceptionObject);
    EXPECT_THROW(metric->GetNumberOfLocalParameters(), itk::ExceptionObject);
  }
}

TEST(ObjectToObjectMetric, DenseFieldKeepsItsLocalCountBeyond32Bits)
{
  using TransformCountType = CountTransform::NumberOfParametersType;
  using MetricCountType = CountMetric::NumberOfParametersType;
  if constexpr (std::numeric_limits<TransformCountType>::digits <= std::numeric_limits<MetricCountType>::digits)
  {
    GTEST_SKIP() << "The transform count type is not wider than the metric count type";
  }
  else
  {
    const auto transform = CountTransform::New();
    const auto metric = CountMetric::New();
    metric->SetMovingTransform(transform);
    constexpr TransformCountType localCount{ 3 };
    const auto                   numberOfVoxels =
      static_cast<TransformCountType>(std::numeric_limits<MetricCountType>::max()) + TransformCountType{ 1 };
    transform->SetCount(numberOfVoxels * localCount);
    transform->SetLocalCount(localCount);
    EXPECT_EQ(metric->GetFullNumberOfParameters(), numberOfVoxels * localCount);
    EXPECT_EQ(metric->GetNumberOfLocalParameters(), localCount);
    EXPECT_THROW(metric->GetNumberOfParameters(), itk::ExceptionObject);
  }
}

TEST(ObjectToObjectMetric, RejectsParameterCountOverflow)
{
  using TransformCountType = CountTransform::NumberOfParametersType;
  using MetricCountType = CountMetric::NumberOfParametersType;
  if constexpr (std::numeric_limits<TransformCountType>::digits <= std::numeric_limits<MetricCountType>::digits)
  {
    GTEST_SKIP() << "The transform count type is not wider than the metric count type";
  }
  else
  {
    const auto transform = CountTransform::New();
    const auto metric = CountMetric::New();
    metric->SetMovingTransform(transform);
    const auto maximum = static_cast<TransformCountType>(std::numeric_limits<MetricCountType>::max());
    transform->SetCount(maximum + TransformCountType{ 1 });
    EXPECT_THROW(metric->GetNumberOfParameters(), itk::ExceptionObject);
  }
}
