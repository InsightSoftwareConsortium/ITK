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

#include "itkImageRegistrationMethodv4.h"
#include "itkGradientDescentOptimizerv4.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkOutputWindow.h"
#include "itkTranslationTransform.h"
#include "itkGTest.h"

#include <cmath>
#include <string>
#include <vector>

namespace
{
constexpr unsigned int Dimension = 2;
using ImageType = itk::Image<float, Dimension>;
using TransformType = itk::TranslationTransform<double, Dimension>;
using RegistrationType = itk::ImageRegistrationMethodv4<ImageType, ImageType, TransformType>;

// Records the text of every warning, then restores the previous output window.
class WarningRecorder : public itk::OutputWindow
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(WarningRecorder);

  using Self = WarningRecorder;
  using Superclass = itk::OutputWindow;
  using Pointer = itk::SmartPointer<Self>;

  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(WarningRecorder);

  // Keep the other OutputWindow overload visible; hiding it triggers
  // -Woverloaded-virtual in the CI warning build.
  using Superclass::DisplayWarningText;

  void
  DisplayWarningText(const char * text) override
  {
    m_Warnings.emplace_back(text);
  }

  const std::vector<std::string> &
  GetWarnings() const
  {
    return m_Warnings;
  }

protected:
  WarningRecorder() = default;
  ~WarningRecorder() override = default;

private:
  std::vector<std::string> m_Warnings;
};

class ScopedWarningRecorder
{
public:
  ScopedWarningRecorder()
    : m_PreviousWindow(itk::OutputWindow::GetInstance())
    , m_PreviousDisplayState(itk::Object::GetGlobalWarningDisplay())
  {
    itk::Object::SetGlobalWarningDisplay(true);
    itk::OutputWindow::SetInstance(m_Recorder);
  }

  ~ScopedWarningRecorder()
  {
    itk::OutputWindow::SetInstance(m_PreviousWindow);
    itk::Object::SetGlobalWarningDisplay(m_PreviousDisplayState);
  }

  ITK_DISALLOW_COPY_AND_MOVE(ScopedWarningRecorder);

  [[nodiscard]] const std::vector<std::string> &
  GetWarnings() const
  {
    return m_Recorder->GetWarnings();
  }

private:
  WarningRecorder::Pointer   m_Recorder{ WarningRecorder::New() };
  itk::OutputWindow::Pointer m_PreviousWindow;
  const bool                 m_PreviousDisplayState;
};

ImageType::Pointer
MakeBlobImage(const double centerX)
{
  auto image = ImageType::New();
  image->SetRegions(ImageType::RegionType(ImageType::SizeType::Filled(32)));
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    const double dx = it.GetIndex()[0] - centerX;
    const double dy = it.GetIndex()[1] - 16.0;
    it.Set(static_cast<float>(100.0 * std::exp(-(dx * dx + dy * dy) / 50.0)));
  }
  return image;
}

RegistrationType::Pointer
MakeRegistration()
{
  const auto metric = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>::New();

  const auto optimizer = itk::GradientDescentOptimizerv4::New();
  optimizer->SetNumberOfIterations(1);

  const auto registration = RegistrationType::New();
  registration->SetFixedImage(MakeBlobImage(16.0));
  registration->SetMovingImage(MakeBlobImage(17.0));
  registration->SetMetric(metric);
  registration->SetOptimizer(optimizer);
  return registration;
}
} // namespace

TEST(ImageRegistrationMethodv4SamplingWarning, SetNumberOfLevelsReportsDiscardedSamplingPercentage)
{
  const ScopedWarningRecorder recorder;
  const auto                  registration = MakeRegistration();

  registration->SetMetricSamplingPercentage(0.25);
  ASSERT_TRUE(recorder.GetWarnings().empty());

  registration->SetNumberOfLevels(4);

  ASSERT_EQ(recorder.GetWarnings().size(), 1);
  EXPECT_NE(recorder.GetWarnings()[0].find("SetNumberOfLevels"), std::string::npos);
  EXPECT_EQ(registration->GetMetricSamplingPercentagePerLevel()[0], 1.0);
}

TEST(ImageRegistrationMethodv4SamplingWarning, SetNumberOfLevelsKeepsSamplingPercentageAtOneQuiet)
{
  const ScopedWarningRecorder recorder;
  const auto                  registration = MakeRegistration();

  registration->SetMetricSamplingPercentage(1.0);
  registration->SetNumberOfLevels(2);

  EXPECT_TRUE(recorder.GetWarnings().empty());
}

TEST(ImageRegistrationMethodv4SamplingWarning, SamplingAfterSetNumberOfLevelsSurvives)
{
  const ScopedWarningRecorder recorder;
  const auto                  registration = MakeRegistration();

  registration->SetNumberOfLevels(2);
  registration->SetMetricSamplingPercentage(0.5);

  EXPECT_TRUE(recorder.GetWarnings().empty());
  EXPECT_EQ(registration->GetMetricSamplingPercentagePerLevel()[0], 0.5);
  EXPECT_EQ(registration->GetMetricSamplingPercentagePerLevel()[1], 0.5);
}

TEST(ImageRegistrationMethodv4SamplingWarning, SamplingPercentageWithoutSamplingStrategyReports)
{
  const ScopedWarningRecorder recorder;
  const auto                  registration = MakeRegistration();

  registration->SetNumberOfLevels(1);
  registration->SetMetricSamplingPercentage(0.5);
  ASSERT_TRUE(recorder.GetWarnings().empty());

  ASSERT_NO_THROW(registration->Update());

  ASSERT_EQ(recorder.GetWarnings().size(), 1);
  EXPECT_NE(recorder.GetWarnings()[0].find("NONE"), std::string::npos);
}

TEST(ImageRegistrationMethodv4SamplingWarning, NoReportWithSamplingStrategy)
{
  const ScopedWarningRecorder recorder;
  const auto                  registration = MakeRegistration();

  registration->SetNumberOfLevels(1);
  registration->SetMetricSamplingStrategy(RegistrationType::MetricSamplingStrategyEnum::REGULAR);
  registration->SetMetricSamplingPercentage(0.5);

  ASSERT_NO_THROW(registration->Update());

  EXPECT_TRUE(recorder.GetWarnings().empty());
}
