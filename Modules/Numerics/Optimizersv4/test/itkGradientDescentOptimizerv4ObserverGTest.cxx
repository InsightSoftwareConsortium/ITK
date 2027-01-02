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

#include "itkCommand.h"
#include "itkConjugateGradientLineSearchOptimizerv4.h"
#include "itkGradientDescentLineSearchOptimizerv4.h"
#include "itkGradientDescentOptimizerv4.h"
#include "itkObjectToObjectMetricBase.h"
#include "itkQuasiNewtonOptimizerv4.h"
#include "itkRegularStepGradientDescentOptimizerv4.h"

#include "itkGTest.h"

#include <functional>
#include <limits>


namespace
{

// Quadratic 1/2 x^T A x - b^T x with A = [[3,2],[2,6]], b = [2,-8].
// Minimum at x = [2, -2]. Used by Optimizersv4 tests for decades.
class QuadraticMetric : public itk::ObjectToObjectMetricBase
{
public:
  using Self = QuadraticMetric;
  using Superclass = itk::ObjectToObjectMetricBase;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(QuadraticMetric);

  using ParametersType = Superclass::ParametersType;
  using ParametersValueType = Superclass::ParametersValueType;
  using DerivativeType = Superclass::DerivativeType;
  using MeasureType = Superclass::MeasureType;
  static constexpr unsigned int SpaceDimension = 2;

  QuadraticMetric()
  {
    m_Parameters.SetSize(SpaceDimension);
    m_Parameters.Fill(0);
  }

  void
  Initialize() override
  {}

  void
  GetDerivative(DerivativeType & derivative) const override
  {
    MeasureType v = NAN;
    GetValueAndDerivative(v, derivative);
  }

  static MeasureType
  EvaluateAt(const ParametersType & p)
  {
    const double x = p[0];
    const double y = p[1];
    return 0.5 * (3 * x * x + 4 * x * y + 6 * y * y) - 2 * x + 8 * y;
  }

  void
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const override
  {
    if (derivative.Size() != SpaceDimension)
    {
      derivative.SetSize(SpaceDimension);
    }
    value = EvaluateAt(m_Parameters);
    derivative[0] = -(3 * m_Parameters[0] + 2 * m_Parameters[1] - 2);
    derivative[1] = -(2 * m_Parameters[0] + 6 * m_Parameters[1] + 8);
  }

  MeasureType
  GetValue() const override
  {
    return EvaluateAt(m_Parameters);
  }

  void
  UpdateTransformParameters(const DerivativeType & update, ParametersValueType factor) override
  {
    for (unsigned int i = 0; i < SpaceDimension; ++i)
    {
      m_Parameters[i] += factor * update[i];
    }
    m_LastUpdatePosition = m_Parameters;
  }

  const ParametersType &
  GetLastUpdatePosition() const
  {
    return m_LastUpdatePosition;
  }

  unsigned int
  GetNumberOfParameters() const override
  {
    return SpaceDimension;
  }
  unsigned int
  GetNumberOfLocalParameters() const override
  {
    return SpaceDimension;
  }
  void
  SetParameters(ParametersType & p) override
  {
    m_Parameters = p;
  }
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

private:
  ParametersType m_Parameters;
  ParametersType m_LastUpdatePosition;
};


// Captures (value, position) pairs at every IterationEvent.
template <typename TOptimizer>
class IterationCapture : public itk::Command
{
public:
  using Self = IterationCapture;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);

  struct Record
  {
    typename TOptimizer::MeasureType    reported_value;
    typename TOptimizer::ParametersType reported_position;
  };
  std::vector<Record> records;

  void
  Execute(itk::Object * caller, const itk::EventObject & event) override
  {
    Execute(const_cast<const itk::Object *>(caller), event);
  }

  void
  Execute(const itk::Object * caller, const itk::EventObject & event) override
  {
    if (!itk::IterationEvent().CheckEvent(&event))
    {
      return;
    }
    const auto * opt = dynamic_cast<const TOptimizer *>(caller);
    ASSERT_NE(opt, nullptr);
    records.push_back({ opt->GetCurrentMetricValue(), opt->GetCurrentPosition() });
  }
};

template <typename TOptimizer>
void
RunAndAssertObserverConsistency()
{
  auto                            metric = QuadraticMetric::New();
  QuadraticMetric::ParametersType initial(2);
  initial[0] = 100.0;
  initial[1] = -100.0;
  metric->SetParameters(initial);

  auto opt = TOptimizer::New();
  opt->SetMetric(metric);
  opt->SetNumberOfIterations(5);
  opt->SetLearningRate(0.01);

  auto capture = IterationCapture<TOptimizer>::New();
  opt->AddObserver(itk::IterationEvent(), capture);

  opt->StartOptimization();

  ASSERT_GT(capture->records.size(), 0u);

  for (size_t i = 0; i < capture->records.size(); ++i)
  {
    const auto & r = capture->records[i];
    const auto   actual_at_reported_pos = QuadraticMetric::EvaluateAt(r.reported_position);
    EXPECT_NEAR(r.reported_value, actual_at_reported_pos, 1e-6)
      << "Iteration " << i << ": observer reported value " << r.reported_value << " at position " << r.reported_position
      << " but metric at that position is " << actual_at_reported_pos
      << " — observer's (value, position) pair is inconsistent (issue #2570).";
  }
}

template <typename TOptimizer>
auto
MakeBestTrackingOptimizer(QuadraticMetric * metric)
{
  auto opt = TOptimizer::New();
  opt->SetMetric(metric);
  opt->SetNumberOfIterations(1);
  opt->SetReturnBestParametersAndValue(true);
  return opt;
}

template <typename TOptimizer>
void
RunAndAssertBestParametersConsistency()
{
  auto       metric = QuadraticMetric::New();
  const auto initialPosition = metric->GetParameters();
  auto       opt = MakeBestTrackingOptimizer<TOptimizer>(metric);
  opt->SetLearningRate(10.0);

  opt->StartOptimization();

  EXPECT_EQ(opt->GetCurrentIteration(), 1u);
  ASSERT_EQ(metric->GetLastUpdatePosition().Size(), initialPosition.Size());
  EXPECT_GT(QuadraticMetric::EvaluateAt(metric->GetLastUpdatePosition()), QuadraticMetric::EvaluateAt(initialPosition));
  EXPECT_EQ(opt->GetCurrentPosition(), initialPosition);
  EXPECT_DOUBLE_EQ(opt->GetCurrentMetricValue(), metric->GetValue());
}

// Calls functions during evaluations and steps, which may change a value, throw, or stop the optimizer.
class InterceptedMetric : public QuadraticMetric
{
public:
  using Self = InterceptedMetric;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);

  using InterceptorType = std::function<MeasureType(MeasureType)>;
  InterceptorType m_InterceptValue{ [](MeasureType value) { return value; } };
  InterceptorType m_InterceptValueAndDerivative{ [](MeasureType value) { return value; } };

  std::function<void()> m_BeforeUpdate{ [] {} };

  void
  UpdateTransformParameters(const DerivativeType & update, ParametersValueType factor) override
  {
    m_BeforeUpdate();
    QuadraticMetric::UpdateTransformParameters(update, factor);
  }

  MeasureType
  GetValue() const override
  {
    return m_InterceptValue(QuadraticMetric::GetValue());
  }

  void
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const override
  {
    MeasureType computed{};
    QuadraticMetric::GetValueAndDerivative(computed, derivative);
    value = m_InterceptValueAndDerivative(computed);
  }
};

QuadraticMetric::ParametersType
MakePosition(double x, double y)
{
  QuadraticMetric::ParametersType position(QuadraticMetric::SpaceDimension);
  position[0] = x;
  position[1] = y;
  return position;
}

template <typename TOptimizer>
class GradientDescentOptimizerv4BestResult : public testing::Test
{};

using BestResultOptimizers = testing::Types<itk::GradientDescentOptimizerv4,
                                            itk::RegularStepGradientDescentOptimizerv4<double>,
                                            itk::GradientDescentLineSearchOptimizerv4,
                                            itk::ConjugateGradientLineSearchOptimizerv4>;
TYPED_TEST_SUITE(GradientDescentOptimizerv4BestResult, BestResultOptimizers);

} // namespace


TYPED_TEST(GradientDescentOptimizerv4BestResult, IncludesTheLastStep)
{
  auto       metric = QuadraticMetric::New();
  const auto initialValue = metric->GetValue();
  auto       optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetLearningRate(0.1);
  optimizer->StartOptimization();

  EXPECT_LT(metric->GetValue(), initialValue);
  EXPECT_EQ(optimizer->GetCurrentPosition(), metric->GetLastUpdatePosition());
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), metric->GetValue());
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, StoppingBeforeAnyEvaluationKeepsThePosition)
{
  auto metric = QuadraticMetric::New();
  auto optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetLearningRate(0.1);
  optimizer->StartOptimization();

  optimizer->StartOptimization(true);
  auto position = MakePosition(5.0, 5.0);
  metric->SetParameters(position);
  optimizer->StopOptimization();

  EXPECT_EQ(optimizer->GetCurrentPosition(), position);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), std::numeric_limits<double>::max());
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, ReusedOptimizerForgetsTheEarlierRun)
{
  auto metric = QuadraticMetric::New();
  auto optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetLearningRate(0.1);
  optimizer->StartOptimization();
  const auto firstValue = optimizer->GetCurrentMetricValue();

  auto position = MakePosition(100.0, 100.0);
  metric->SetParameters(position);
  optimizer->SetReturnBestParametersAndValue(false);
  optimizer->StartOptimization(true);
  optimizer->SetReturnBestParametersAndValue(true);
  optimizer->ResumeOptimization();

  EXPECT_GT(optimizer->GetCurrentMetricValue(), firstValue);
  EXPECT_LT(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(position));
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), metric->GetValue());

  const auto bestPosition = optimizer->GetCurrentPosition();
  metric->SetParameters(position);
  optimizer->StopOptimization();
  EXPECT_EQ(optimizer->GetCurrentPosition(), bestPosition);
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, StoppingDuringAnEvaluationKeepsValueAndPositionTogether)
{
  auto       metric = InterceptedMetric::New();
  const auto initialPosition = metric->GetParameters();
  auto       optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetNumberOfIterations(5);
  optimizer->SetLearningRate(0.1);
  metric->m_InterceptValueAndDerivative = [&optimizer](double value) {
    if (optimizer->GetCurrentIteration() == 1)
    {
      optimizer->StopOptimization();
    }
    return value;
  };
  optimizer->StartOptimization();

  EXPECT_EQ(optimizer->GetCurrentIteration(), 1u);
  EXPECT_EQ(optimizer->GetCurrentPosition(), initialPosition);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(initialPosition));

  optimizer->StopOptimization();
  EXPECT_EQ(optimizer->GetCurrentPosition(), initialPosition);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(initialPosition));
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, StoppingDuringTheLastEvaluationStopsOnce)
{
  auto       metric = InterceptedMetric::New();
  const auto initialPosition = metric->GetParameters();
  auto       optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetLearningRate(0.1);
  metric->m_InterceptValue = [&optimizer](double value) {
    if (optimizer->GetCurrentIteration() == 1)
    {
      optimizer->StopOptimization();
    }
    return value;
  };
  unsigned int numberOfEndEvents = 0;
  optimizer->AddObserver(itk::EndEvent(), [&numberOfEndEvents](const itk::EventObject &) { ++numberOfEndEvents; });
  optimizer->StartOptimization();

  EXPECT_EQ(numberOfEndEvents, 1u);
  EXPECT_EQ(optimizer->GetCurrentPosition(), initialPosition);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(initialPosition));
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, StoppingDuringTheFirstEvaluationKeepsItsValue)
{
  auto       metric = InterceptedMetric::New();
  const auto initialPosition = metric->GetParameters();
  auto       optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  metric->m_InterceptValueAndDerivative = [&optimizer](double value) {
    optimizer->StopOptimization();
    return value;
  };
  optimizer->StartOptimization();

  EXPECT_EQ(optimizer->GetCurrentPosition(), initialPosition);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(initialPosition));
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, StoppingDuringAStepKeepsValueAndPositionTogether)
{
  auto metric = InterceptedMetric::New();
  auto optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetNumberOfIterations(5);
  optimizer->SetLearningRate(0.1);
  metric->m_BeforeUpdate = [&optimizer] {
    if (optimizer->GetCurrentIteration() == 1)
    {
      optimizer->StopOptimization();
    }
  };
  optimizer->StartOptimization();

  EXPECT_LT(optimizer->GetCurrentIteration(), 5u);
  EXPECT_NE(optimizer->GetCurrentPosition(), metric->GetLastUpdatePosition());
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(optimizer->GetCurrentPosition()));
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, StoppingFromAnObserverAndResumingKeepsValueAndPositionTogether)
{
  auto metric = QuadraticMetric::New();
  auto optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetNumberOfIterations(4);
  optimizer->SetLearningRate(0.1);
  const auto tag = optimizer->AddObserver(itk::IterationEvent(), [&optimizer](const itk::EventObject &) {
    if (optimizer->GetCurrentIteration() == 2)
    {
      optimizer->StopOptimization();
    }
  });
  optimizer->StartOptimization();

  EXPECT_EQ(optimizer->GetCurrentIteration(), 2u);
  const auto valueAtStop = optimizer->GetCurrentMetricValue();
  EXPECT_EQ(valueAtStop, metric->GetValue());

  optimizer->RemoveObserver(tag);
  optimizer->ResumeOptimization();
  EXPECT_EQ(optimizer->GetCurrentIteration(), 4u);
  EXPECT_LE(optimizer->GetCurrentMetricValue(), valueAtStop);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), metric->GetValue());
}


TYPED_TEST(GradientDescentOptimizerv4BestResult, KeepsTheStartingPositionIfNoValueIsUsable)
{
  auto       metric = InterceptedMetric::New();
  const auto initialPosition = metric->GetParameters();
  metric->m_InterceptValue = [](double) { return std::numeric_limits<double>::quiet_NaN(); };
  metric->m_InterceptValueAndDerivative = metric->m_InterceptValue;
  auto optimizer = MakeBestTrackingOptimizer<TypeParam>(metric);
  optimizer->SetLearningRate(0.1);
  optimizer->StartOptimization();

  EXPECT_EQ(optimizer->GetCurrentPosition(), initialPosition);
}


TEST(QuasiNewtonOptimizerv4BestResult, BestParametersMatchReportedValue)
{
  RunAndAssertBestParametersConsistency<itk::QuasiNewtonOptimizerv4>();
}


TEST(GradientDescentOptimizerv4, ReplacesAnUnusableBestValue)
{
  auto metric = InterceptedMetric::New();
  metric->m_InterceptValueAndDerivative = [](double) { return std::numeric_limits<double>::quiet_NaN(); };
  auto optimizer = MakeBestTrackingOptimizer<itk::GradientDescentOptimizerv4>(metric);
  optimizer->SetLearningRate(0.1);
  optimizer->StartOptimization();

  EXPECT_EQ(optimizer->GetCurrentPosition(), metric->GetLastUpdatePosition());
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), metric->GetValue());
}


// Regression guard for issue #2570: at every IterationEvent, the value reported by
// GetCurrentMetricValue() must equal the metric evaluated at GetCurrentPosition().
TEST(GradientDescentOptimizerv4, ObserverReportsConsistentValueAndPosition)
{
  RunAndAssertObserverConsistency<itk::GradientDescentOptimizerv4>();
}

TEST(RegularStepGradientDescentOptimizerv4, ObserverReportsConsistentValueAndPosition)
{
  RunAndAssertObserverConsistency<itk::RegularStepGradientDescentOptimizerv4<double>>();
}

TEST(GradientDescentOptimizerv4, BestParametersMatchReportedValue)
{
  RunAndAssertBestParametersConsistency<itk::GradientDescentOptimizerv4>();
}

TEST(RegularStepGradientDescentOptimizerv4, BestParametersMatchReportedValue)
{
  RunAndAssertBestParametersConsistency<itk::RegularStepGradientDescentOptimizerv4<double>>();
}


TEST(GradientDescentOptimizerv4, KeepsTheBestResultIfTheLastEvaluationFails)
{
  auto metric = InterceptedMetric::New();
  metric->m_InterceptValue = [](double) -> double { itkGenericExceptionMacro("No value"); };
  const auto initialPosition = metric->GetParameters();
  auto       optimizer = MakeBestTrackingOptimizer<itk::GradientDescentOptimizerv4>(metric);
  optimizer->SetLearningRate(0.1);

  EXPECT_NO_THROW(optimizer->StartOptimization());
  EXPECT_EQ(optimizer->GetCurrentPosition(), initialPosition);
  EXPECT_EQ(optimizer->GetCurrentMetricValue(), QuadraticMetric::EvaluateAt(initialPosition));
}
