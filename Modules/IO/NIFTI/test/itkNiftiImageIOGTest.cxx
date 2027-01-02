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
#include "itkImageFileReader.h"
#include "itkImageFileWriter.h"
#include "itkMetaDataObject.h"
#include "itkNiftiImageIO.h"
#include "itkVectorImage.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionConstIterator.h"

#include <array>
#include <cmath>
#include <cstdint>
#include <filesystem>
#include <fstream>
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
} // namespace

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

TEST(NiftiImageIO, ReadingTruncatedFileThrows)
{
  using ImageType = itk::Image<short, 3>;
  auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType::Filled(32));
  image->Allocate();
  // Values that compress poorly, so that half of the compressed file still holds the header.
  unsigned int value = 1;
  for (itk::ImageRegionIterator<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    value = (value * 75) % 65537;
    it.Set(static_cast<short>(value % 32749));
  }

  for (const std::string name : { "truncated.nii", "truncated_compressed.nii.gz" })
  {
    const std::string path = OutputPath(name);
    WriteWithRescale(image.GetPointer(), path, 1.0, 0.0);
    const auto read = [&path] {
      auto reader = itk::ImageFileReader<ImageType>::New();
      reader->SetImageIO(itk::NiftiImageIO::New());
      reader->SetFileName(path);
      reader->Update();
    };
    EXPECT_NO_THROW(read()) << path;

    std::filesystem::resize_file(path, std::filesystem::file_size(path) / 2);
    EXPECT_THROW(read(), itk::ExceptionObject) << path;
  }
}

TEST(NiftiImageIO, HeaderWithOverflowingSizeThrows)
{
  auto image = itk::Image<short, 3>::New();
  image->SetRegions(itk::Size<3>::Filled(8));
  image->AllocateInitialized();
  const std::string path = OutputPath("overflowing_size.nii");
  WriteWithRescale(image.GetPointer(), path, 1.0, 0.0);

  const auto readInformation = [&path] {
    auto io = itk::NiftiImageIO::New();
    io->SetFileName(path);
    io->ReadImageInformation();
  };
  const auto setDimensions = [&path](const std::array<int16_t, 6> & dim) {
    constexpr std::streamoff dimOffset = 40;
    std::fstream             file(path, std::ios::in | std::ios::out | std::ios::binary);
    file.seekp(dimOffset);
    file.write(reinterpret_cast<const char *>(dim.data()), sizeof(dim));
    file.close();
    ASSERT_TRUE(file.good());
  };

  setDimensions({ 5, 2, 2, 2, 2, 2 });
  EXPECT_NO_THROW(readInformation());

  // The number of voxels is 418 modulo 2^64.
  setDimensions({ 5, 3338, 5821, 5971, 7621, 20863 });
  EXPECT_THROW(readInformation(), itk::ExceptionObject);

  // 2^63 voxels of two bytes each: with a 64-bit size_t, only the number of bytes overflows.
  setDimensions({ 5, 16384, 16384, 16384, 16384, 128 });
  EXPECT_THROW(readInformation(), itk::ExceptionObject);
}
