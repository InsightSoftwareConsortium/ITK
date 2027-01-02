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

#include "itkBresenhamLine.h"
#include "itkFlatStructuringElement.h"
#include "itkGTest.h"
#include "itkGrayscaleDilateImageFilter.h"
#include "itkGrayscaleErodeImageFilter.h"
#include "itkImage.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkIndexRange.h"
#include "itkSharedMorphologyUtilities.h"

#include <algorithm>
#include <cmath>
#include <random>

namespace
{
// Compares ComputeStartEnd with a scan of the whole line, for all lines that the anchor and van Herk/Gil-Werman
// filters start from the enlarged face of `region`.
template <unsigned int VDimension>
void
ExpectStartAndEndMatchScan(const itk::ImageRegion<VDimension> & region, const itk::Vector<float, VDimension> & line)
{
  using ImageType = itk::Image<unsigned char, VDimension>;
  using BresenhamLineType = itk::BresenhamLine<VDimension>;
  using LineType = itk::Vector<float, VDimension>;

  // As in the filters: the buffer has room for the longest line through the region.
  itk::IdentifierType bufferLength = 2;
  for (unsigned int i = 0; i < VDimension; ++i)
  {
    bufferLength += region.GetSize(i);
  }
  BresenhamLineType bresenhamLine;
  const auto        offsets = bresenhamLine.BuildLine(line, bufferLength);
  const auto        face = itk::MakeEnlargedFace<ImageType, LineType>(typename ImageType::ConstPointer{}, region, line);
  LineType          unitLine = line;
  unitLine.Normalize();
  const float tolerance = 1.0F / offsets.size();

  for (const auto & index : itk::MakeIndexRange(face))
  {
    unsigned int expectedStart = 0;
    unsigned int expectedEnd = 0;
    unsigned int numberOfPositionsInside = 0;
    for (unsigned int i = 0; i < offsets.size(); ++i)
    {
      if (region.IsInside(index + offsets[i]))
      {
        if (numberOfPositionsInside == 0)
        {
          expectedStart = i;
        }
        expectedEnd = i;
        ++numberOfPositionsInside;
      }
    }
    unsigned int start = 0;
    unsigned int end = 0;
    const int    found = itk::ComputeStartEnd<ImageType, BresenhamLineType, LineType>(
      index, unitLine, tolerance, offsets, region, start, end);

    ASSERT_EQ(found != 0, numberOfPositionsInside != 0)
      << "region " << region << " line " << line << " index " << index;
    ASSERT_EQ(start, expectedStart) << "region " << region << " line " << line << " index " << index;
    ASSERT_EQ(end, expectedEnd) << "region " << region << " line " << line << " index " << index;
  }
}

using ImageType = itk::Image<unsigned char, 2>;
using KernelType = itk::FlatStructuringElement<2>;

template <typename TFilter>
void
ExpectVanHerkGilWermanEqualsBasic(const ImageType * image, const KernelType & kernel)
{
  const auto run = [image, &kernel](const itk::MathematicalMorphologyEnums::Algorithm algorithm) {
    const auto filter = TFilter::New();
    filter->SetInput(image);
    filter->SetKernel(kernel);
    filter->SetAlgorithm(algorithm);
    filter->SetNumberOfWorkUnits(1);
    filter->Update();
    return ImageType::Pointer(filter->GetOutput());
  };
  const auto output = run(itk::MathematicalMorphologyEnums::Algorithm::VHGW);
  const auto expectedOutput = run(itk::MathematicalMorphologyEnums::Algorithm::BASIC);

  for (itk::ImageRegionConstIteratorWithIndex<ImageType> it(expectedOutput, image->GetBufferedRegion()); !it.IsAtEnd();
       ++it)
  {
    EXPECT_EQ(output->GetPixel(it.GetIndex()), it.Get()) << "at " << it.GetIndex();
  }
}
} // namespace


TEST(SharedMorphologyUtilities, ComputeStartEndMatchesScanIn2D)
{
  constexpr double pi = 3.14159265358979323846;
  for (const itk::SizeValueType width : { 1, 2, 3, 8, 25 })
  {
    for (const itk::SizeValueType height : { 1, 2, 3, 8, 25 })
    {
      const itk::ImageRegion<2> region({ { -7, 10 } }, { { width, height } });
      for (unsigned int step = 0; step < 72; ++step)
      {
        for (const float length : { 1.0F, 7.5F })
        {
          itk::Vector<float, 2> line;
          line[0] = static_cast<float>(length * std::cos(step * pi / 36));
          line[1] = static_cast<float>(length * std::sin(step * pi / 36));
          ASSERT_NO_FATAL_FAILURE(ExpectStartAndEndMatchScan(region, line));
        }
      }
    }
  }
}


TEST(SharedMorphologyUtilities, ComputeStartEndMatchesScanIn3D)
{
  for (const itk::SizeValueType width : { 1, 2, 4, 9 })
  {
    for (const itk::SizeValueType height : { 1, 2, 4, 9 })
    {
      for (const itk::SizeValueType depth : { 1, 2, 4, 9 })
      {
        const itk::ImageRegion<3> region({ { -2, 5, 0 } }, { { width, height, depth } });
        for (int x = -3; x <= 3; ++x)
        {
          for (int y = -3; y <= 3; ++y)
          {
            for (int z = -3; z <= 3; ++z)
            {
              if (x == 0 && y == 0 && z == 0)
              {
                continue;
              }
              itk::Vector<float, 3> line;
              line[0] = x * 1.3F;
              line[1] = y * 0.9F;
              line[2] = z * 1.1F;
              ASSERT_NO_FATAL_FAILURE(ExpectStartAndEndMatchScan(region, line));
            }
          }
        }
      }
    }
  }
}


// The lines of this kernel are one pixel long, so the result is the input, as it is for BASIC.
TEST(SharedMorphologyUtilities, VanHerkGilWermanWithPolygonOnImageOfOneRow)
{
  const auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType{ { 25, 1 } });
  image->Allocate();
  std::mt19937 generator(1);
  std::generate_n(image->GetBufferPointer(), image->GetBufferedRegion().GetNumberOfPixels(), [&generator] {
    return static_cast<unsigned char>(generator() % 256);
  });
  const KernelType kernel = KernelType::Polygon(KernelType::RadiusType{ { 1, 1 } }, 5);

  ExpectVanHerkGilWermanEqualsBasic<itk::GrayscaleDilateImageFilter<ImageType, ImageType, KernelType>>(image, kernel);
  ExpectVanHerkGilWermanEqualsBasic<itk::GrayscaleErodeImageFilter<ImageType, ImageType, KernelType>>(image, kernel);
}
