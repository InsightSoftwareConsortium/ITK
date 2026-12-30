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
#include "gtest/gtest.h"
#include "itkDiffusionTensor3D.h"
#include "itkImageFileReader.h"
#include "itkImageFileWriter.h"
#include "itkMetaDataObject.h"
#include "itkNiftiImageIO.h"
#include "itkVectorImage.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionConstIterator.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkRGBPixel.h"

#include <array>
#include <cmath>
#include <limits>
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

template <typename TComponent>
typename itk::VectorImage<TComponent, 3>::Pointer
MakeVectorImage(const itk::Size<3> & size, unsigned int numComponents)
{
  using ImageType = itk::VectorImage<TComponent, 3>;
  auto image = ImageType::New();
  image->SetNumberOfComponentsPerPixel(numComponents);
  image->SetRegions(typename ImageType::RegionType(size));
  image->Allocate();
  return image;
}

template <typename TImage>
void
WriteWithRescale(TImage * image, const std::string & path, double slope, double intercept)
{
  auto writer = itk::ImageFileWriter<TImage>::New();
  auto io = itk::NiftiImageIO::New();
  io->SetRescaleSlope(slope);
  io->SetRescaleIntercept(intercept);
  writer->SetImageIO(io);
  writer->SetInput(image);
  writer->SetFileName(path);
  ASSERT_NO_THROW(writer->Update());
}

template <typename TImage>
typename TImage::Pointer
ReadVectorImage(const std::string & path)
{
  auto reader = itk::ImageFileReader<TImage>::New();
  reader->SetImageIO(itk::NiftiImageIO::New());
  reader->SetFileName(path);
  EXPECT_NO_THROW(reader->Update());
  return reader->GetOutput();
}

// Fills the image with distinct components and checks that every region of the file reads back exactly.
template <typename TImage>
void
ExpectRegionReadsMatchImage(TImage * image, const std::string & path, double slope = 1.0)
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
  WriteWithRescale(image, path, slope, 0.0);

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
        ASSERT_EQ(actual[c], static_cast<ComponentType>(expected[c] * slope))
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
  image->AllocateInitialized();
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

TEST(NiftiImageIO, RegionReadOfRescaledVectorImage)
{
  using ImageType = itk::VectorImage<short, 3>;
  const auto image = MakeImage<ImageType>(ImageType::SizeType{ { 6, 5, 4 } }, 4);
  ExpectRegionReadsMatchImage(image.GetPointer(), OutputPath("region_vector_rescaled.nii"), 2.0);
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

TEST(NiftiImageIO, RescaleCastOfMultiComponentImageStaysWithinCastBuffer)
{
  using OnDiskImageType = itk::VectorImage<short, 3>;
  using TargetImageType = itk::VectorImage<float, 3>;
  constexpr unsigned int numComponents = 4;

  const itk::Size<3>                        size{ { 5, 4, 3 } };
  auto                                      image = MakeVectorImage<short>(size, numComponents);
  itk::ImageRegionIterator<OnDiskImageType> it(image, image->GetLargestPossibleRegion());
  short                                     value = 0;
  for (it.GoToBegin(); !it.IsAtEnd(); ++it)
  {
    OnDiskImageType::PixelType pixel(numComponents);
    for (unsigned int c = 0; c < numComponents; ++c)
    {
      pixel[c] = value++;
    }
    it.Set(pixel);
  }

  const std::string path = OutputPath("b48_rescale_cast_multicomponent.nii");
  WriteWithRescale(image.GetPointer(), path, 2.0, 0.0);

  const auto readBack = ReadVectorImage<TargetImageType>(path);
  ASSERT_EQ(readBack->GetNumberOfComponentsPerPixel(), numComponents);
  ASSERT_EQ(readBack->GetLargestPossibleRegion().GetSize(), image->GetLargestPossibleRegion().GetSize());
}

TEST(NiftiImageIO, RescaleAppliesToEveryComponentOfEveryVoxel)
{
  using ImageType = itk::VectorImage<float, 3>;
  constexpr unsigned int numComponents = 3;
  constexpr double       slope = 2.0;
  constexpr double       intercept = 1.0;

  const itk::Size<3>                  size{ { 4, 3, 2 } };
  auto                                image = MakeVectorImage<float>(size, numComponents);
  itk::ImageRegionIterator<ImageType> it(image, image->GetLargestPossibleRegion());
  float                               value = 0.0f;
  for (it.GoToBegin(); !it.IsAtEnd(); ++it)
  {
    ImageType::PixelType pixel(numComponents);
    for (unsigned int c = 0; c < numComponents; ++c)
    {
      pixel[c] = value++;
    }
    it.Set(pixel);
  }

  const std::string path = OutputPath("b49_rescale_all_components.nii");
  WriteWithRescale(image.GetPointer(), path, slope, intercept);

  const auto readBack = ReadVectorImage<ImageType>(path);
  ASSERT_EQ(readBack->GetNumberOfComponentsPerPixel(), numComponents);

  itk::ImageRegionIterator<ImageType> original(image, image->GetLargestPossibleRegion());
  itk::ImageRegionIterator<ImageType> rescaled(readBack, readBack->GetLargestPossibleRegion());
  for (original.GoToBegin(), rescaled.GoToBegin(); !original.IsAtEnd(); ++original, ++rescaled)
  {
    for (unsigned int c = 0; c < numComponents; ++c)
    {
      EXPECT_FLOAT_EQ(rescaled.Get()[c], original.Get()[c] * slope + intercept);
    }
  }
}

// Issue #6750: Ensure that scl_slope can make a read/write round trip and
// be recovered with full precision. Regression test for Issue #6003.
TEST(NiftiImageIO, SclSlopeInterceptRoundTripsAtFullPrecision)
{
  using WriteImageType = itk::Image<unsigned char, 3>;
  constexpr float slope = 1.0 / 3.0;
  constexpr float intercept = 5.333333;

  const std::string path = OutputPath("nifti_scl_slope_precision.nii");

  auto                     writeImage = WriteImageType::New();
  WriteImageType::SizeType size;
  size.Fill(10);
  WriteImageType::IndexType index;
  index.Fill(0);

  WriteImageType::RegionType region;
  region.SetIndex(index);
  region.SetSize(size);

  writeImage->SetRegions(region);
  writeImage->Allocate();

  writeImage->FillBuffer(231);

  auto writer = itk::ImageFileWriter<WriteImageType>::New();
  auto writerIo = itk::NiftiImageIO::New();
  writerIo->SetRescaleSlope(slope);
  writerIo->SetRescaleIntercept(intercept);
  writer->SetImageIO(writerIo);
  writer->SetInput(writeImage);
  writer->SetFileName(path);
  ASSERT_NO_THROW(writer->Update());

  using ReadImageType = itk::Image<float, 3>;
  auto reader = itk::ImageFileReader<ReadImageType>::New();
  auto readerIo = itk::NiftiImageIO::New();
  reader->SetImageIO(readerIo);
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  ReadImageType::Pointer readImage = reader->GetOutput();

  using IteratorType = itk::ImageRegionConstIterator<ReadImageType>;
  IteratorType it(readImage, readImage->GetLargestPossibleRegion());

  for (it.GoToBegin(); !it.IsAtEnd(); ++it)
  {
    ASSERT_EQ(it.Get(), static_cast<float>(231) * slope + intercept);
  }

  const auto & metadata = reader->GetOutput()->GetMetaDataDictionary();

  std::string slopeString;
  ASSERT_TRUE(itk::ExposeMetaData<std::string>(metadata, "scl_slope", slopeString));
  EXPECT_EQ(std::stof(slopeString), slope);

  std::string interceptString;
  ASSERT_TRUE(itk::ExposeMetaData<std::string>(metadata, "scl_inter", interceptString));
  EXPECT_EQ(std::stof(interceptString), intercept);
}

TEST(NiftiImageIO, RASConversionRejectsNonThreeComponentVector)
{
  using ImageType = itk::VectorImage<float, 3>;
  constexpr unsigned int numComponents = 2;

  const itk::Size<3>   size{ { 3, 2, 2 } };
  auto                 image = MakeVectorImage<float>(size, numComponents);
  ImageType::PixelType fillPixel(numComponents);
  fillPixel.Fill(1.0f);
  image->FillBuffer(fillPixel);

  const std::string path = OutputPath("b50_ras_non_3_component.nii");
  {
    auto writer = itk::ImageFileWriter<ImageType>::New();
    writer->SetImageIO(itk::NiftiImageIO::New());
    writer->SetInput(image);
    writer->SetFileName(path);
    ASSERT_NO_THROW(writer->Update());
  }

  auto reader = itk::ImageFileReader<ImageType>::New();
  auto io = itk::NiftiImageIO::New();
  io->SetConvertRASVectors(true);
  reader->SetImageIO(io);
  reader->SetFileName(path);
  EXPECT_THROW(reader->Update(), itk::ExceptionObject);
}

// m_ConvertRASDisplacementVectors defaults to true, so a 2-D displacement
// field (a legitimate, common layout) must not throw on a plain read with
// no explicit opt-in: the RAS<->LPS flip only applies to 3-component data
// and must simply not trigger for 2-component data (issue #6575, B50).
TEST(NiftiImageIO, TwoComponentDisplacementFieldReadsWithoutRASConversion)
{
  using ImageType = itk::VectorImage<float, 3>;
  constexpr unsigned int numComponents = 2;

  const itk::Size<3>   size{ { 3, 2, 2 } };
  auto                 image = MakeVectorImage<float>(size, numComponents);
  ImageType::PixelType fillPixel(numComponents);
  fillPixel[0] = 1.0f;
  fillPixel[1] = 2.0f;
  image->FillBuffer(fillPixel);
  itk::EncapsulateMetaData<std::string>(image->GetMetaDataDictionary(), "intent_code", "1006"); // NIFTI_INTENT_DISPVECT

  const std::string path = OutputPath("b50_dispvect_2_component.nii");
  {
    auto writer = itk::ImageFileWriter<ImageType>::New();
    writer->SetImageIO(itk::NiftiImageIO::New());
    writer->SetInput(image);
    writer->SetFileName(path);
    ASSERT_NO_THROW(writer->Update());
  }

  // Default-constructed IO: SetConvertRASDisplacementVectors is never called,
  // exercising the true default.
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::NiftiImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer output = reader->GetOutput();
  ASSERT_EQ(output->GetNumberOfComponentsPerPixel(), numComponents);
  const ImageType::IndexType idx{ { 0, 0, 0 } };
  const ImageType::PixelType readPixel = output->GetPixel(idx);
  EXPECT_FLOAT_EQ(readPixel[0], 1.0f);
  EXPECT_FLOAT_EQ(readPixel[1], 2.0f);
}

// Issue #6575 item B52: nifti_read_buffer() replaced every non-finite value
// with 0.  NaN and +/-Inf are legal IEEE-754 values that carry meaning (e.g.
// out-of-mask voxels of a statistical map), so they must survive a round trip.
template <typename TPixel>
void
ExpectNonFiniteRoundTrip(const std::string & fileName)
{
  using ImageType = itk::Image<TPixel, 3>;
  constexpr auto quietNaN = std::numeric_limits<TPixel>::quiet_NaN();
  constexpr auto infinity = std::numeric_limits<TPixel>::infinity();

  auto image = ImageType::New();
  image->SetRegions(typename ImageType::RegionType(itk::Size<3>{ { 4, 1, 1 } }));
  image->Allocate();

  const std::array<TPixel, 4> written{ TPixel{ 1.5 }, quietNaN, infinity, -infinity };
  {
    itk::ImageRegionIterator<ImageType> it(image, image->GetLargestPossibleRegion());
    for (size_t i = 0; !it.IsAtEnd(); ++it, ++i)
    {
      it.Set(written[i]);
    }
  }

  const std::string path = OutputPath(fileName);
  {
    auto writer = itk::ImageFileWriter<ImageType>::New();
    writer->SetImageIO(itk::NiftiImageIO::New());
    writer->SetInput(image);
    writer->SetFileName(path);
    ASSERT_NO_THROW(writer->Update());
  }

  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::NiftiImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const typename ImageType::Pointer        output = reader->GetOutput();
  itk::ImageRegionConstIterator<ImageType> it(output, output->GetLargestPossibleRegion());

  EXPECT_EQ(it.Get(), written[0]);
  ++it;
  EXPECT_TRUE(std::isnan(it.Get())) << "NaN was overwritten with " << it.Get();
  ++it;
  EXPECT_EQ(it.Get(), infinity) << "+Inf was overwritten with " << it.Get();
  ++it;
  EXPECT_EQ(it.Get(), -infinity) << "-Inf was overwritten with " << it.Get();
}

TEST(NiftiImageIO, NonFiniteFloatPixelsSurviveRoundTrip) { ExpectNonFiniteRoundTrip<float>("b52_nonfinite_float.nii"); }

TEST(NiftiImageIO, NonFiniteDoublePixelsSurviveRoundTrip)
{
  ExpectNonFiniteRoundTrip<double>("b52_nonfinite_double.nii");
}

// ZeroNonFinitePixels restores the pre-ITK-6 behavior for callers that relied on it.
TEST(NiftiImageIO, ZeroNonFinitePixelsOverwritesNonFiniteValues)
{
  using ImageType = itk::Image<float, 3>;
  constexpr auto quietNaN = std::numeric_limits<float>::quiet_NaN();
  constexpr auto infinity = std::numeric_limits<float>::infinity();

  auto image = ImageType::New();
  image->SetRegions(ImageType::RegionType(itk::Size<3>{ { 4, 1, 1 } }));
  image->Allocate();
  {
    const std::array<float, 4>          written{ 1.5f, quietNaN, infinity, -infinity };
    itk::ImageRegionIterator<ImageType> it(image, image->GetLargestPossibleRegion());
    for (size_t i = 0; !it.IsAtEnd(); ++it, ++i)
    {
      it.Set(written[i]);
    }
  }

  const std::string path = OutputPath("b52_nonfinite_zeroed.nii");
  {
    auto writer = itk::ImageFileWriter<ImageType>::New();
    writer->SetImageIO(itk::NiftiImageIO::New());
    writer->SetInput(image);
    writer->SetFileName(path);
    ASSERT_NO_THROW(writer->Update());
  }

  auto imageIO = itk::NiftiImageIO::New();
  EXPECT_FALSE(imageIO->GetZeroNonFinitePixels()) << "preserving non-finite values must be the default";
  imageIO->ZeroNonFinitePixelsOn();

  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(imageIO);
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer                 output = reader->GetOutput();
  itk::ImageRegionConstIterator<ImageType> it(output, output->GetLargestPossibleRegion());
  EXPECT_EQ(it.Get(), 1.5f);
  for (++it; !it.IsAtEnd(); ++it)
  {
    EXPECT_EQ(it.Get(), 0.0f) << "opting in should overwrite every non-finite value";
  }
}
