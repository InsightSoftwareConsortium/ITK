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

#include "itkEuclideanDistancePointMetric.h"
#include "itkGTest.h"
#include "itkIdentityTransform.h"
#include "itkImage.h"
#include "itkImageToSpatialObjectMetric.h"
#include "itkKullbackLeiblerCompareHistogramImageToImageMetric.h"
#include "itkMeanSquaresImageToImageMetric.h"
#include "itkMeanSquaresPointSetToImageMetric.h"
#include "itkPointSet.h"
#include "itkSpatialObject.h"
#include <limits>

namespace
{
constexpr unsigned int Dimension = 3;
using ImageType = itk::Image<float, Dimension>;
using PointSetType = itk::PointSet<float, Dimension>;
using SpatialObjectType = itk::SpatialObject<Dimension>;

class CountTransform : public itk::IdentityTransform<double, Dimension>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(CountTransform);
  using Self = CountTransform;
  using Superclass = itk::IdentityTransform<double, Dimension>;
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

protected:
  CountTransform() = default;
  ~CountTransform() override = default;

private:
  NumberOfParametersType m_Count{};
};

class CountSpatialObjectMetric : public itk::ImageToSpatialObjectMetric<ImageType, SpatialObjectType>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(CountSpatialObjectMetric);
  using Self = CountSpatialObjectMetric;
  using Superclass = itk::ImageToSpatialObjectMetric<ImageType, SpatialObjectType>;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(CountSpatialObjectMetric);

  MeasureType
  GetValue(const ParametersType &) const override
  {
    return 0.0;
  }
  void
  GetDerivative(const ParametersType &, DerivativeType &) const override
  {}
  void
  GetValueAndDerivative(const ParametersType &, MeasureType &, DerivativeType &) const override
  {}

protected:
  CountSpatialObjectMetric() = default;
  ~CountSpatialObjectMetric() override = default;
};

template <typename TMetric, typename TGetNumberOfParameters>
void
CheckParameterCountConversion(TMetric * metric, TGetNumberOfParameters getNumberOfParameters)
{
  const auto transform = CountTransform::New();
  metric->SetTransform(transform);
  using CountType = CountTransform::NumberOfParametersType;
  constexpr auto metricMax = std::numeric_limits<unsigned int>::max();
  for (const CountType count : { CountType{ 0 }, CountType{ 17 }, CountType{ metricMax } })
  {
    transform->SetCount(count);
    EXPECT_EQ(getNumberOfParameters(), count);
  }
  if constexpr (std::numeric_limits<CountType>::digits > std::numeric_limits<unsigned int>::digits)
  {
    transform->SetCount(CountType{ metricMax } + 1);
    EXPECT_THROW([[maybe_unused]] const auto numberOfParameters = getNumberOfParameters(), itk::RangeError);
  }
}

template <typename TMetric>
void
CheckParameterCountConversion(TMetric * metric)
{
  CheckParameterCountConversion(metric, [metric] { return metric->GetNumberOfParameters(); });
}
} // namespace

TEST(MetricParameterCount, ImageToImageMetric)
{
  CheckParameterCountConversion(itk::MeanSquaresImageToImageMetric<ImageType, ImageType>::New().GetPointer());
}

TEST(MetricParameterCount, CompareHistogramImageToImageMetric)
{
  using MetricType = itk::KullbackLeiblerCompareHistogramImageToImageMetric<ImageType, ImageType>;
  const auto metric = MetricType::New();
  CheckParameterCountConversion(metric.GetPointer());
  using BaseType = itk::CompareHistogramImageToImageMetric<ImageType, ImageType>;
  CheckParameterCountConversion(metric.GetPointer(), [&metric] { return metric->BaseType::GetNumberOfParameters(); });
}

TEST(MetricParameterCount, PointSetToImageMetric)
{
  CheckParameterCountConversion(itk::MeanSquaresPointSetToImageMetric<PointSetType, ImageType>::New().GetPointer());
}

TEST(MetricParameterCount, PointSetToPointSetMetric)
{
  CheckParameterCountConversion(itk::EuclideanDistancePointMetric<PointSetType, PointSetType>::New().GetPointer());
}

TEST(MetricParameterCount, ImageToSpatialObjectMetric)
{
  CheckParameterCountConversion(CountSpatialObjectMetric::New().GetPointer());
}
