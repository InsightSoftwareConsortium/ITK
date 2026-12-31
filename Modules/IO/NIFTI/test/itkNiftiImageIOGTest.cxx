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
#include "itkDiffusionTensor3D.h"
#include "itkGTest.h"
#include "itkImageFileReader.h"
#include "itkImageFileWriter.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkNiftiImageIO.h"
#include "itkRGBPixel.h"
#include "itkVectorImage.h"

#include <string>

#define _STRING(s) #s
#define TOSTRING(s) std::string(_STRING(s))

namespace
{
std::string
OutputPath(const std::string & name)
{
  return TOSTRING(ITK_TEST_OUTPUT_DIR) + "/" + name;
}

// Fills the image with distinct components and checks that every region of the file reads back exactly.
template <typename TImage>
void
ExpectRegionReadsMatchImage(TImage * image, const std::string & path)
{
  using ComponentType = typename itk::NumericTraits<typename TImage::PixelType>::ValueType;
  constexpr unsigned int                    Dimension = TImage::ImageDimension;
  const typename TImage::RegionType         wholeRegion = image->GetLargestPossibleRegion();
  const unsigned int                        numComponents = image->GetNumberOfComponentsPerPixel();
  itk::ImageRegionIteratorWithIndex<TImage> it(image, wholeRegion);
  for (int value = 1; !it.IsAtEnd(); ++it)
  {
    typename TImage::PixelType pixel = it.Get();
    for (unsigned int c = 0; c < numComponents; ++c)
    {
      pixel[c] = static_cast<ComponentType>(value++);
    }
    it.Set(pixel);
  }
  auto writer = itk::ImageFileWriter<TImage>::New();
  writer->SetImageIO(itk::NiftiImageIO::New());
  writer->SetFileName(path);
  writer->SetInput(image);
  ASSERT_NO_THROW(writer->Update());

  // For each dimension: the whole extent, the first element, the last one, and all but the ends.
  unsigned int numberOfRegions = 1;
  for (unsigned int d = 0; d < Dimension; ++d)
  {
    numberOfRegions *= 4;
  }
  for (unsigned int n = 0; n < numberOfRegions; ++n)
  {
    typename TImage::RegionType region = wholeRegion;
    for (unsigned int d = 0, code = n; d < Dimension; ++d, code /= 4)
    {
      const auto size = static_cast<itk::IndexValueType>(wholeRegion.GetSize(d));
      if (code % 4 != 0)
      {
        region.SetIndex(d, code % 4 == 1 ? 0 : (code % 4 == 2 ? size - 1 : 1));
        region.SetSize(d, code % 4 == 3 ? size - 2 : 1);
      }
    }
    auto reader = itk::ImageFileReader<TImage>::New();
    reader->SetImageIO(itk::NiftiImageIO::New());
    reader->SetFileName(path);
    reader->UpdateOutputInformation();
    reader->GetOutput()->SetRequestedRegion(region);
    ASSERT_NO_THROW(reader->Update());
    ASSERT_EQ(reader->GetOutput()->GetBufferedRegion(), region);
    for (itk::ImageRegionConstIteratorWithIndex<TImage> rit(reader->GetOutput(), region); !rit.IsAtEnd(); ++rit)
    {
      const auto expected = image->GetPixel(rit.GetIndex());
      const auto actual = rit.Get();
      for (unsigned int c = 0; c < numComponents; ++c)
      {
        ASSERT_EQ(actual[c], expected[c])
          << path << ", region " << region << ", index " << rit.GetIndex() << ", component " << c;
      }
    }
  }
}

template <typename TImage>
typename TImage::Pointer
MakeImage(const typename TImage::SizeType & size, unsigned int numComponents = 0)
{
  auto image = TImage::New();
  image->SetRegions(size);
  if (numComponents > 0)
  {
    image->SetNumberOfComponentsPerPixel(numComponents);
  }
  image->Allocate(true);
  return image;
}
} // namespace

TEST(NiftiImageIO, RegionReadOfDisplacementField)
{
  using ImageType = itk::Image<itk::Vector<float, 3>, 3>;
  const auto image = MakeImage<ImageType>(ImageType::SizeType{ { 6, 5, 4 } });
  ExpectRegionReadsMatchImage(image.GetPointer(), OutputPath("region_displacement.nii"));
  ExpectRegionReadsMatchImage(image.GetPointer(), OutputPath("region_displacement.nii.gz"));
}

TEST(NiftiImageIO, RegionReadOfSymmetricTensorImage)
{
  using ImageType = itk::Image<itk::DiffusionTensor3D<double>, 3>;
  const auto image = MakeImage<ImageType>(ImageType::SizeType{ { 6, 5, 4 } });
  ExpectRegionReadsMatchImage(image.GetPointer(), OutputPath("region_tensor.nii"));
}

TEST(NiftiImageIO, RegionReadOfVectorImage2DAnd4D)
{
  using Image2DType = itk::VectorImage<unsigned char, 2>;
  const auto image2D = MakeImage<Image2DType>(Image2DType::SizeType{ { 7, 5 } }, 2);
  ExpectRegionReadsMatchImage(image2D.GetPointer(), OutputPath("region_vector_2d.nii"));

  using Image4DType = itk::VectorImage<short, 4>;
  const auto image4D = MakeImage<Image4DType>(Image4DType::SizeType{ { 5, 4, 3, 4 } }, 5);
  ExpectRegionReadsMatchImage(image4D.GetPointer(), OutputPath("region_vector_4d.nii"));
}

TEST(NiftiImageIO, RegionReadOfRGBImage)
{
  using ImageType = itk::Image<itk::RGBPixel<unsigned char>, 3>;
  const auto image = MakeImage<ImageType>(ImageType::SizeType{ { 5, 4, 3 } });
  ExpectRegionReadsMatchImage(image.GetPointer(), OutputPath("region_rgb.nii"));
}

// The fifth dimension shares its place in the NIfTI header with the components of a vector image.
TEST(NiftiImageIO, RegionReadOf5DRGBImage)
{
  using ImageType = itk::Image<itk::RGBPixel<unsigned char>, 5>;
  const auto image = MakeImage<ImageType>(ImageType::SizeType{ { 4, 3, 3, 3, 4 } });
  ExpectRegionReadsMatchImage(image.GetPointer(), OutputPath("region_rgb_5d.nii"));
}
