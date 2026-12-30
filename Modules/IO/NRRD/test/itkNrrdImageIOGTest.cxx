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

#include "itkNrrdImageIO.h"
#include "itkImageFileReader.h"
#include "itkImageFileWriter.h"
#include "itkMetaDataObject.h"
#include "itkGTest.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkRGBPixel.h"
#include "itkSymmetricSecondRankTensor.h"
#include "itkVectorImage.h"
#include <fstream>
#include <vector>

namespace
{
using ImageType = itk::Image<unsigned char, 3>;

std::string
WriteFile(const std::string & path, const std::string & content)
{
  std::ofstream file(path, std::ios::binary);
  file << content;
  return path;
}

ImageType::Pointer
ReadNrrd(const std::string & path)
{
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetFileName(path);
  reader->SetImageIO(itk::NrrdImageIO::New());
  reader->Update();
  return reader->GetOutput();
}

std::string
WriteRaw(const std::string & path, const std::size_t numberOfBytes)
{
  std::ofstream     file(path, std::ios::binary);
  const std::string zeros(numberOfBytes, '\0');
  file << zeros;
  return path;
}

// Returns distinct unsigned short values in the given byte order.
std::string
MakePixels(const unsigned int numberOfValues, const bool bigEndian = false)
{
  std::string bytes;
  for (unsigned int i = 0; i < numberOfValues; ++i)
  {
    const unsigned int value = 1 + 263 * i;
    const char         low = static_cast<char>(value & 0xff);
    const char         high = static_cast<char>((value >> 8) & 0xff);
    bytes += bigEndian ? high : low;
    bytes += bigEndian ? low : high;
  }
  return bytes;
}

std::string
MakeHeader(const std::string & fields, const std::string & endian = "little")
{
  return "NRRD0004\ntype: ushort\nencoding: raw\nendian: " + endian + '\n' + fields;
}

const std::string scalarFields = "dimension: 3\nsizes: 5 4 3\n";

// Compares region reads with a read of the whole image. If the format allows it, only the region may be read.
template <typename TImage>
void
ExpectRegionReadsMatchImage(const std::string &        path,
                            const bool                 readsOnlyRegion,
                            const itk::AxesReorderEnum reorder = itk::AxesReorderEnum::UseAnyRangeAxisAsPixel)
{
  using RegionType = typename TImage::RegionType;
  const auto makeReader = [&] {
    auto io = itk::NrrdImageIO::New();
    io->SetAxesReorder(reorder);
    auto reader = itk::ImageFileReader<TImage>::New();
    reader->SetFileName(path);
    reader->SetImageIO(io);
    return reader;
  };
  const auto wholeReader = makeReader();
  ASSERT_NO_THROW(wholeReader->Update());
  const TImage * const whole = wholeReader->GetOutput();
  const auto           largest = whole->GetLargestPossibleRegion();
  ASSERT_EQ(whole->GetBufferedRegion(), largest);

  constexpr unsigned int  dimension = TImage::ImageDimension;
  std::vector<RegionType> regions;
  for (unsigned int d = 0; d < dimension; ++d)
  {
    RegionType slab = largest;
    slab.SetIndex(d, largest.GetSize(d) - 1);
    slab.SetSize(d, 1);
    regions.push_back(slab);
  }
  RegionType inner = largest;
  for (unsigned int d = 0; d < dimension; ++d)
  {
    if (largest.GetSize(d) > 1)
    {
      inner.SetIndex(d, 1);
      inner.SetSize(d, largest.GetSize(d) - 1);
    }
  }
  inner.SetSize(0, 2);
  regions.push_back(inner);

  for (const RegionType & region : regions)
  {
    const auto reader = makeReader();
    reader->UpdateOutputInformation();
    TImage * const part = reader->GetOutput();
    part->SetRequestedRegion(region);
    ASSERT_NO_THROW(reader->Update());
    EXPECT_EQ(part->GetBufferedRegion(), readsOnlyRegion ? region : largest);
    for (itk::ImageRegionConstIteratorWithIndex<TImage> it(part, region); !it.IsAtEnd(); ++it)
    {
      ASSERT_EQ(it.Get(), whole->GetPixel(it.GetIndex())) << "at " << it.GetIndex() << " of region " << region;
    }
  }
}
} // namespace

// A 16-dimensional header whose sizes line holds a 17th token previously wrote one
// element past a 16-element stack array in the vendored parser (issue #6575, B67).
TEST(NrrdImageIO, RejectsExcessSizesAtMaximumDimension)
{
  const std::string dir = ::testing::TempDir();
  const std::string header = WriteFile(dir + "/b67.nhdr",
                                       "NRRD0004\n"
                                       "type: uchar\n"
                                       "dimension: 16\n"
                                       "sizes: 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1\n"
                                       "encoding: raw\n"
                                       "data file: b67.raw\n");
  WriteRaw(dir + "/b67.raw", 1);

  auto io = itk::NrrdImageIO::New();
  io->SetFileName(header);
  EXPECT_THROW(io->ReadImageInformation(), itk::ExceptionObject);
}

// nrrdOriginCalculate tested axis 0's min for every axis, so a usable first-axis min
// with NaN mins elsewhere produced a NaN origin (issue #6575, B68).
TEST(NrrdImageIO, PartialAxisMinsYieldFiniteOrigin)
{
  const std::string dir = ::testing::TempDir();
  const std::string header = WriteFile(dir + "/b68.nhdr",
                                       "NRRD0004\n"
                                       "type: uchar\n"
                                       "dimension: 3\n"
                                       "sizes: 2 2 2\n"
                                       "spacings: 1 1 1\n"
                                       "axis mins: 0 nan nan\n"
                                       "encoding: raw\n"
                                       "data file: b68.raw\n");
  WriteRaw(dir + "/b68.raw", 8);

  const auto image = ReadNrrd(header);
  for (unsigned int i = 0; i < 3; ++i)
  {
    EXPECT_TRUE(std::isfinite(image->GetOrigin()[i])) << " axis " << i;
  }
}

// The `none` arm of the kinds parser assigned the axis's centering instead of its kind,
// clobbering a previously parsed centers line (issue #6575, B69).
TEST(NrrdImageIO, KindsNoneDoesNotClobberCentering)
{
  const std::string dir = ::testing::TempDir();
  const std::string header = WriteFile(dir + "/b69.nhdr",
                                       "NRRD0004\n"
                                       "type: uchar\n"
                                       "dimension: 3\n"
                                       "sizes: 2 2 2\n"
                                       "centerings: cell cell cell\n"
                                       "kinds: none domain domain\n"
                                       "encoding: raw\n"
                                       "data file: b69.raw\n");
  WriteRaw(dir + "/b69.raw", 8);

  const auto  image = ReadNrrd(header);
  std::string centering;
  ASSERT_TRUE(itk::ExposeMetaData(image->GetMetaDataDictionary(), "NRRD_centerings[0]", centering));
  EXPECT_EQ(centering, "cell");
}

// Reserved-key dispatch matched by prefix and ignored its result: an unmatched NRRD_
// key was silently dropped on a read-write round trip (issue #6575, B63).
TEST(NrrdImageIO, UnmatchedReservedKeySurvivesRoundTrip)
{
  const std::string dir = ::testing::TempDir();
  auto              image = ImageType::New();
  image->SetRegions(ImageType::RegionType{ ImageType::IndexType{}, ImageType::SizeType::Filled(2) });
  image->Allocate();
  image->FillBuffer(0);
  itk::EncapsulateMetaData<int>(image->GetMetaDataDictionary(), "NRRD_pixel_original_axis", 2);

  const std::string file = dir + "/b63.nrrd";
  auto              writer = itk::ImageFileWriter<ImageType>::New();
  writer->SetFileName(file);
  writer->SetInput(image);
  writer->SetImageIO(itk::NrrdImageIO::New());
  writer->Update();
  const auto restored = ReadNrrd(file);

  std::string value;
  EXPECT_TRUE(itk::ExposeMetaData(restored->GetMetaDataDictionary(), "NRRD_pixel_original_axis", value));
}

// A custom key whose prefix is a per-axis reserved field followed by a valid "[axis]"
// suffix plus trailing text (e.g. NRRD_kinds[0]_vendor) was consumed as reserved and
// silently dropped; exact-suffix dispatch must let it survive the round trip (B63).
TEST(NrrdImageIO, PerAxisPrefixedCustomKeySurvivesRoundTrip)
{
  const std::string dir = ::testing::TempDir();
  auto              image = ImageType::New();
  image->SetRegions(ImageType::RegionType{ ImageType::IndexType{}, ImageType::SizeType::Filled(2) });
  image->Allocate();
  image->FillBuffer(0);
  itk::EncapsulateMetaData<std::string>(image->GetMetaDataDictionary(), "NRRD_kinds[0]_vendor", "acme");

  const std::string file = dir + "/b63-peraxis.nrrd";
  auto              writer = itk::ImageFileWriter<ImageType>::New();
  writer->SetFileName(file);
  writer->SetInput(image);
  writer->SetImageIO(itk::NrrdImageIO::New());
  writer->Update();
  const auto restored = ReadNrrd(file);

  std::string value;
  EXPECT_TRUE(itk::ExposeMetaData(restored->GetMetaDataDictionary(), "NRRD_kinds[0]_vendor", value));
}

TEST(NrrdImageIO, RegionReadOfRawFile)
{
  const std::string dir = ::testing::TempDir();
  using UShortImageType = itk::Image<unsigned short, 3>;
  for (const bool bigEndian : { false, true })
  {
    const auto path =
      WriteFile(dir + "/region_raw.nrrd",
                MakeHeader(scalarFields, bigEndian ? "big" : "little") + '\n' + MakePixels(60, bigEndian));
    ExpectRegionReadsMatchImage<UShortImageType>(path, true);

    // check the values themselves once, both reads could be wrong
    auto reader = itk::ImageFileReader<UShortImageType>::New();
    reader->SetFileName(path);
    reader->SetImageIO(itk::NrrdImageIO::New());
    reader->UpdateOutputInformation();
    reader->GetOutput()->SetRequestedRegion({ { { 3, 2, 1 } }, { { 1, 1, 1 } } });
    reader->Update();
    EXPECT_EQ(reader->GetOutput()->GetPixel({ { 3, 2, 1 } }), 1 + 263 * (3 + 5 * (2 + 4 * 1)));
  }
}

TEST(NrrdImageIO, RegionReadOf2DFileAs3DImage)
{
  const auto path = WriteFile(std::string(::testing::TempDir()) + "/region_2d.nrrd",
                              MakeHeader("dimension: 2\nsizes: 5 4\n") + '\n' + MakePixels(20));
  using UShortImageType = itk::Image<unsigned short, 3>;
  ExpectRegionReadsMatchImage<UShortImageType>(path, true);

  auto reader = itk::ImageFileReader<UShortImageType>::New();
  reader->SetFileName(path);
  reader->SetImageIO(itk::NrrdImageIO::New());
  reader->UpdateOutputInformation();
  reader->GetOutput()->SetRequestedRegion({ { { 1, 2, 0 } }, { { 2, 1, 1 } } });
  reader->Update();
  EXPECT_EQ(reader->GetOutput()->GetPixel({ { 2, 2, 0 } }), 1 + 263 * (2 + 5 * 2));
}

TEST(NrrdImageIO, RegionReadOfDetachedDataFile)
{
  const std::string dir = ::testing::TempDir();
  using UShortImageType = itk::Image<unsigned short, 3>;
  WriteFile(dir + "/region_plain.raw", MakePixels(60));
  ExpectRegionReadsMatchImage<UShortImageType>(
    WriteFile(dir + "/region_plain.nhdr", MakeHeader(scalarFields + "data file: region_plain.raw\n")), true);

  WriteFile(dir + "/region_skip.raw", "first\nsecond\nabc" + MakePixels(60));
  ExpectRegionReadsMatchImage<UShortImageType>(
    WriteFile(dir + "/region_skip.nhdr",
              MakeHeader(scalarFields + "line skip: 2\nbyte skip: 3\ndata file: region_skip.raw\n")),
    true);
  ExpectRegionReadsMatchImage<UShortImageType>(
    WriteFile(dir + "/region_end.nhdr", MakeHeader(scalarFields + "byte skip: -1\ndata file: region_skip.raw\n")),
    true);
}

TEST(NrrdImageIO, RegionReadOfMultiComponentImage)
{
  const std::string dir = ::testing::TempDir();
  const auto        write = [&dir](const std::string & name, const std::string & fields, const unsigned int count) {
    return WriteFile(dir + '/' + name, MakeHeader(fields) + '\n' + MakePixels(count));
  };
  ExpectRegionReadsMatchImage<itk::Image<itk::RGBPixel<unsigned short>, 3>>(
    write("region_rgb.nrrd", "dimension: 4\nsizes: 3 5 4 3\nkinds: RGB-color domain domain domain\n", 180), true);
  ExpectRegionReadsMatchImage<itk::VectorImage<unsigned short, 3>>(
    write("region_vector.nrrd", "dimension: 4\nsizes: 2 5 4 3\nkinds: list domain domain domain\n", 120), true);
  ExpectRegionReadsMatchImage<itk::Image<itk::SymmetricSecondRankTensor<unsigned short, 3>, 3>>(
    write("region_tensor.nrrd", "dimension: 4\nsizes: 6 5 4 3\nkinds: 3D-symmetric-matrix domain domain domain\n", 360),
    true);

  // a time sequence as a 4D image
  const auto sequence =
    write("region_sequence.nrrd", "dimension: 4\nsizes: 5 4 3 2\nkinds: domain domain domain list\n", 120);
  ExpectRegionReadsMatchImage<itk::Image<unsigned short, 4>>(
    sequence, true, itk::AxesReorderEnum::UseNonListRangeAxisAsPixel);
}

TEST(NrrdImageIO, RegionReadOfOtherLayoutsReadsWholeImage)
{
  const std::string dir = ::testing::TempDir();
  using UShortImageType = itk::Image<unsigned short, 3>;

  // the components of a pixel are not next to each other
  ExpectRegionReadsMatchImage<itk::VectorImage<unsigned short, 3>>(
    WriteFile(dir + "/region_permuted.nrrd",
              MakeHeader("dimension: 4\nsizes: 5 4 3 2\nkinds: domain domain domain list\n\n") + MakePixels(120)),
    false);

  // the file has a mask in front of the six components
  ExpectRegionReadsMatchImage<itk::Image<itk::SymmetricSecondRankTensor<unsigned short, 3>, 3>>(
    WriteFile(dir + "/region_masked.nrrd",
              MakeHeader("dimension: 4\nsizes: 7 5 4 3\nkinds: 3D-masked-symmetric-matrix domain domain domain\n\n") +
                MakePixels(420)),
    false);

  // one file for each slice
  const std::string pixels = MakePixels(60);
  for (unsigned int i = 0; i < 3; ++i)
  {
    WriteFile(dir + "/region_slice" + std::to_string(i) + ".raw", pixels.substr(i * 40, 40));
  }
  ExpectRegionReadsMatchImage<UShortImageType>(
    WriteFile(dir + "/region_list.nhdr",
              MakeHeader(scalarFields + "data file: LIST\nregion_slice0.raw\nregion_slice1.raw\nregion_slice2.raw\n")),
    false);
  ExpectRegionReadsMatchImage<UShortImageType>(
    WriteFile(dir + "/region_numbered.nhdr", MakeHeader(scalarFields + "data file: region_slice%d.raw 0 2 1\n")),
    false);

  auto reader = itk::ImageFileReader<UShortImageType>::New();
  reader->SetImageIO(itk::NrrdImageIO::New());
  reader->SetFileName(dir + "/region_numbered.nhdr");
  auto writer = itk::ImageFileWriter<UShortImageType>::New();
  writer->SetImageIO(itk::NrrdImageIO::New());
  writer->SetFileName(dir + "/region_gzip.nrrd");
  writer->SetInput(reader->GetOutput());
  writer->UseCompressionOn();
  ASSERT_NO_THROW(writer->Update());
  ExpectRegionReadsMatchImage<UShortImageType>(dir + "/region_gzip.nrrd", false);
}

TEST(NrrdImageIO, ReadWithoutIORegionReadsWholeImage)
{
  const auto path =
    WriteFile(::testing::TempDir() + "/no_region.nrrd", MakeHeader(scalarFields) + '\n' + MakePixels(60));
  auto io = itk::NrrdImageIO::New();
  io->SetFileName(path);
  io->ReadImageInformation();
  std::vector<unsigned short> buffer(60);
  io->Read(buffer.data());
  EXPECT_EQ(buffer.front(), 1);
  EXPECT_EQ(buffer.back(), 1 + 263 * 59);
}
