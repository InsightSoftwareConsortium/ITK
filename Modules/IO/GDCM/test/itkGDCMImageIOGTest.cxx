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

#include "itkImage.h"
#include "itkImageFileWriter.h"
#include "itkImageFileReader.h"
#include "itkGDCMImageIO.h"
#include "itkGDCMSeriesFileNames.h"
#include "itkMetaDataObject.h"
#include "itkGTest.h"
#include "itksys/SystemTools.hxx"
#include "itkImageSeriesReader.h"
#include "gdcmReader.h"
#include "gdcmWriter.h"
#include "gdcmAttribute.h"
#include "gdcmImageHelper.h"
#include "gdcmDataSet.h"
#include "gdcmDataElement.h"
#include "gdcmMediaStorage.h"
#include "gdcmSequenceOfItems.h"
#include "itkOutputWindow.h"
#include <cstdint>
#include <string>
#include <vector>


#define _STRING(s) #s
#define TOSTRING(s) std::string(_STRING(s))

namespace
{

struct ITKGDCMImageIO : public ::testing::Test
{
  void
  SetUp() override
  {
    // CTest may run TEST_F cases from this fixture concurrently; a shared
    // scratch directory lets one test's TearDown remove the directory
    // another test is still writing into. Suffix with the test name so
    // each process owns its own scratch directory.
    const auto * info = ::testing::UnitTest::GetInstance()->current_test_info();
    m_TempDir = TOSTRING(ITK_TEST_OUTPUT_DIR) + "/ITKGDCMImageIO_" + info->name();
    itksys::SystemTools::MakeDirectory(m_TempDir);
  }

  void
  TearDown() override
  {
    itksys::SystemTools::RemoveADirectory(m_TempDir);
  }

  std::string       m_TempDir;
  const std::string m_DicomSeriesInput{ TOSTRING(DICOM_SERIES_INPUT) };
};

class ITKGDCMSeriesTestData : public ITKGDCMImageIO
{
public:
  using PixelType = uint16_t;
  static constexpr unsigned int Dimension = 2;
  using ImageType = itk::Image<PixelType, Dimension>;
  using WriterType = itk::ImageFileWriter<ImageType>;

  void
  SetUp() override
  {
    // CTest runs each TEST_F in a separate process and may run them
    // concurrently.  Suffix the scratch directory with the running test
    // name so each process owns its own scratch directory; otherwise one
    // test's TearDown races with another test's body.
    const auto * info = ::testing::UnitTest::GetInstance()->current_test_info();
    m_SeriesTempDir = std::string(TOSTRING(ITK_TEST_OUTPUT_DIR)) + "/ITKGDCMSeriesTestData_" + info->name();
    itksys::SystemTools::MakeDirectory(m_SeriesTempDir);
    CreateTestDicomSeries();
  }

  void
  TearDown() override
  {
    itksys::SystemTools::RemoveADirectory(m_SeriesTempDir);
  }

protected:
  std::string              m_SeriesTempDir;
  std::vector<std::string> m_DicomFiles;


private:
  void
  CreateTestDicomSeries()
  {
    // DICOM meta-data values from the report
    const std::vector<std::string> positions = {
      "-216.500\\-216.500\\70.000",   // slice 1 (top)
      "-216.500\\-216.500\\-187.500", // slice 2 (middle)
      "-216.500\\-216.500\\-445.000"  // slice 3 (bottom)
    };

    const std::string orientation = "1.000000\\0.000000\\0.000000\\0.000000\\1.000000\\0.000000";

    // Create a 2x2 image for each slice (equivalent to 3D [2,2,3] sliced)
    ImageType::SizeType size;
    size[0] = 2;
    size[1] = 2;

    ImageType::IndexType start;
    start.Fill(0);

    ImageType::RegionType region(start, size);

    auto gdcmIO = itk::GDCMImageIO::New();
    gdcmIO->KeepOriginalUIDOn();
    auto writer = WriterType::New();
    writer->SetImageIO(gdcmIO);

    // Write each slice as a DICOM file with appropriate tags
    for (size_t i = 0; i < positions.size(); ++i)
    {
      auto image = ImageType::New();
      image->SetRegions(region);
      image->Allocate();
      image->FillBuffer(100); // Just to have nonzero pixel values

      // Get the metadata dictionary
      auto & dict = image->GetMetaDataDictionary();

      // Set required DICOM tags
      itk::EncapsulateMetaData<std::string>(dict, "0020|0032", positions[i]);          // ImagePositionPatient
      itk::EncapsulateMetaData<std::string>(dict, "0020|0037", orientation);           // ImageOrientationPatient
      itk::EncapsulateMetaData<std::string>(dict, "0008|0060", "CT");                  // Modality
      itk::EncapsulateMetaData<std::string>(dict, "0020|0013", std::to_string(i + 1)); // InstanceNumber
      itk::EncapsulateMetaData<std::string>(dict, "0010|0010", "Test^Patient");        // PatientName
      itk::EncapsulateMetaData<std::string>(
        dict, "0020|000e", "1.2.3.4.5.6.7.8"); // SeriesInstanceUID (same for all slices)

      // Additional required DICOM tags for proper series
      itk::EncapsulateMetaData<std::string>(
        dict, "0008|0016", "1.2.840.10008.5.1.4.1.1.2"); // SOPClassUID (CT Image Storage)
      itk::EncapsulateMetaData<std::string>(
        dict, "0008|0018", "1.2.3.4.5.6.7.8.9." + std::to_string(i + 1));          // SOPInstanceUID
      itk::EncapsulateMetaData<std::string>(dict, "0020|000d", "1.2.3.4.5.6.7.8"); // StudyInstanceUID
      itk::EncapsulateMetaData<std::string>(dict, "0010|0020", "12345");           // PatientID
      itk::EncapsulateMetaData<std::string>(dict, "0008|0020", "20240101");        // StudyDate
      itk::EncapsulateMetaData<std::string>(dict, "0008|0030", "120000");          // StudyTime

      const std::string filename = m_SeriesTempDir + "/slice_" + std::to_string(i + 1) + ".dcm";
      writer->SetFileName(filename);
      writer->SetInput(image);
      writer->Update();

      m_DicomFiles.push_back(filename);
    }
  }
};

// DICOM PS3.5 packs 1-bit Pixel Data contiguously (no per-row byte padding):
// bit i of the pixel stream is bit (i % 8) of byte (i / 8).
std::vector<uint8_t>
PackContiguousBits(const std::vector<uint8_t> & pixels)
{
  std::vector<uint8_t> packed((pixels.size() + 7) / 8, 0);
  for (size_t i = 0; i < pixels.size(); ++i)
  {
    if (pixels[i] != 0)
    {
      packed[i / 8] |= static_cast<uint8_t>(1u << (i % 8));
    }
  }
  return packed;
}

std::string
WriteSingleBitDicom(const std::string &          dir,
                    size_t                       width,
                    size_t                       height,
                    const std::vector<uint8_t> & pixels,
                    size_t                       frames = 1,
                    gdcm::MediaStorage::MSType   sopClass = gdcm::MediaStorage::MS_END)
{
  using ImageType = itk::Image<unsigned char, 2>;
  auto                image = ImageType::New();
  ImageType::SizeType size{ { static_cast<itk::SizeValueType>(width), static_cast<itk::SizeValueType>(height) } };
  image->SetRegions(ImageType::RegionType(size));
  image->Allocate();
  image->FillBuffer(0);

  auto & dict = image->GetMetaDataDictionary();
  itk::EncapsulateMetaData<std::string>(dict, "0008|0060", "OT");
  itk::EncapsulateMetaData<std::string>(dict, "0010|0010", "Test^Patient");
  itk::EncapsulateMetaData<std::string>(dict, "0010|0020", "12345");

  auto gdcmIO = itk::GDCMImageIO::New();
  auto writer = itk::ImageFileWriter<ImageType>::New();
  writer->SetImageIO(gdcmIO);
  writer->SetInput(image);
  const std::string basePath = dir + "/singlebit_base.dcm";
  writer->SetFileName(basePath);
  writer->Update();

  gdcm::Reader reader;
  reader.SetFileName(basePath.c_str());
  if (!reader.Read())
  {
    return {};
  }
  gdcm::DataSet & ds = reader.GetFile().GetDataSet();

  gdcm::Attribute<0x0028, 0x0002> samplesPerPixel;
  samplesPerPixel.SetValue(1);
  ds.Replace(samplesPerPixel.GetAsDataElement());

  gdcm::Attribute<0x0028, 0x0100> bitsAllocated;
  bitsAllocated.SetValue(1);
  ds.Replace(bitsAllocated.GetAsDataElement());

  gdcm::Attribute<0x0028, 0x0101> bitsStored;
  bitsStored.SetValue(1);
  ds.Replace(bitsStored.GetAsDataElement());

  gdcm::Attribute<0x0028, 0x0102> highBit;
  highBit.SetValue(0);
  ds.Replace(highBit.GetAsDataElement());

  gdcm::Attribute<0x0028, 0x0103> pixelRepresentation;
  pixelRepresentation.SetValue(0);
  ds.Replace(pixelRepresentation.GetAsDataElement());

  if (frames > 1 || sopClass != gdcm::MediaStorage::MS_END)
  {
    gdcm::Attribute<0x0028, 0x0008> numberOfFrames;
    numberOfFrames.SetValue(static_cast<int>(frames));
    ds.Replace(numberOfFrames.GetAsDataElement());
  }

  if (sopClass != gdcm::MediaStorage::MS_END)
  {
    gdcm::Attribute<0x0008, 0x0016> sopClassUid;
    sopClassUid.SetValue(gdcm::MediaStorage::GetMSString(sopClass));
    ds.Replace(sopClassUid.GetAsDataElement());
  }

  const std::vector<uint8_t> packed = PackContiguousBits(pixels);
  gdcm::DataElement          pixelData{ gdcm::Tag(0x7fe0, 0x0010) };
  pixelData.SetVR(gdcm::VR::OB);
  pixelData.SetByteValue(reinterpret_cast<const char *>(packed.data()), static_cast<uint32_t>(packed.size()));
  ds.Replace(pixelData);

  const std::string outPath = dir + "/singlebit.dcm";
  gdcm::Writer      gdcmWriter;
  gdcmWriter.SetFileName(outPath.c_str());
  gdcmWriter.SetFile(reader.GetFile());
  if (!gdcmWriter.Write())
  {
    return {};
  }
  return outPath;
}

std::string
WriteHardcopyDicomWithPixelSpacing(const std::string & dir, const std::string & pixelSpacingValue)
{
  using ImageType = itk::Image<unsigned char, 2>;
  auto                image = ImageType::New();
  ImageType::SizeType size{ { 4, 4 } };
  image->SetRegions(ImageType::RegionType(size));
  image->Allocate();
  image->FillBuffer(0);

  auto & dict = image->GetMetaDataDictionary();
  itk::EncapsulateMetaData<std::string>(dict, "0008|0060", "OT");
  itk::EncapsulateMetaData<std::string>(dict, "0010|0010", "Test^Patient");
  itk::EncapsulateMetaData<std::string>(dict, "0010|0020", "12345");

  auto gdcmIO = itk::GDCMImageIO::New();
  auto writer = itk::ImageFileWriter<ImageType>::New();
  writer->SetImageIO(gdcmIO);
  writer->SetInput(image);
  const std::string basePath = dir + "/pixelspacing_base.dcm";
  writer->SetFileName(basePath);
  writer->Update();

  gdcm::Reader reader;
  reader.SetFileName(basePath.c_str());
  if (!reader.Read())
  {
    return {};
  }
  gdcm::DataSet & ds = reader.GetFile().GetDataSet();

  const std::string sopClassUIDValue = "1.2.840.10008.5.1.1.29"; // HardcopyGrayscaleImageStorage
  gdcm::DataElement sopClassUID{ gdcm::Tag(0x0008, 0x0016) };
  sopClassUID.SetVR(gdcm::VR::UI);
  sopClassUID.SetByteValue(sopClassUIDValue.c_str(), static_cast<uint32_t>(sopClassUIDValue.size()));
  ds.Replace(sopClassUID);

  gdcm::DataElement pixelSpacing{ gdcm::Tag(0x0028, 0x0030) };
  pixelSpacing.SetVR(gdcm::VR::DS);
  pixelSpacing.SetByteValue(pixelSpacingValue.c_str(), static_cast<uint32_t>(pixelSpacingValue.size()));
  ds.Replace(pixelSpacing);

  const std::string outPath = dir + "/pixelspacing.dcm";
  gdcm::Writer      gdcmWriter;
  gdcmWriter.SetFileName(outPath.c_str());
  gdcmWriter.SetFile(reader.GetFile());
  if (!gdcmWriter.Write())
  {
    return {};
  }
  return outPath;
}

gdcm::DataElement
MakeSequence(const gdcm::Tag & tag, const std::vector<gdcm::DataSet> & nestedDataSets)
{
  const auto sequence = gdcm::SequenceOfItems::New();
  for (const auto & nestedDataSet : nestedDataSets)
  {
    gdcm::Item item;
    item.SetNestedDataSet(nestedDataSet);
    item.SetVLToUndefined();
    sequence->AddItem(item);
  }
  gdcm::DataElement element{ tag };
  element.SetVR(gdcm::VR::SQ);
  element.SetValue(*sequence);
  element.SetVLToUndefined();
  return element;
}

class WarningCounter : public itk::OutputWindow
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(WarningCounter);
  using Self = WarningCounter;
  using Superclass = itk::OutputWindow;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);

  void
  DisplayText(const char *) override
  {
    ++m_Count;
  }

  size_t m_Count{ 0 };

protected:
  WarningCounter() = default;
  ~WarningCounter() override = default;
};

struct FrameRescale
{
  double intercept{ 0.0 };
  double slope{ 1.0 };
  bool   isInFile{ true };
};

// Each frame gets its own intercept and slope, if any, in the Per-frame Functional Groups Sequence.
std::string
WriteEnhancedMRDicom(const std::string &               dir,
                     const itk::Image<uint16_t, 3> *   storedImage,
                     const std::vector<FrameRescale> & frameRescales)
{
  const std::string path = dir + "/enhanced_mr.dcm";
  auto              writer = itk::ImageFileWriter<itk::Image<uint16_t, 3>>::New();
  writer->SetImageIO(itk::GDCMImageIO::New());
  writer->SetInput(storedImage);
  writer->SetFileName(path);
  writer->Update();

  gdcm::Reader reader;
  reader.SetFileName(path.c_str());
  if (!reader.Read())
  {
    return {};
  }
  gdcm::DataSet & ds = reader.GetFile().GetDataSet();

  gdcm::Attribute<0x0008, 0x0016> sopClassUid;
  sopClassUid.SetValue(gdcm::MediaStorage::GetMSString(gdcm::MediaStorage::EnhancedMRImageStorage));
  ds.Replace(sopClassUid.GetAsDataElement());

  std::vector<gdcm::DataSet> frames;
  for (const auto & frameRescale : frameRescales)
  {
    gdcm::DataSet frame;
    if (frameRescale.isInFile)
    {
      gdcm::Attribute<0x0028, 0x1052> rescaleIntercept;
      rescaleIntercept.SetValue(frameRescale.intercept);
      gdcm::Attribute<0x0028, 0x1053> rescaleSlope;
      rescaleSlope.SetValue(frameRescale.slope);
      gdcm::DataSet transformation;
      transformation.Insert(rescaleIntercept.GetAsDataElement());
      transformation.Insert(rescaleSlope.GetAsDataElement());
      frame.Insert(MakeSequence(gdcm::Tag(0x0028, 0x9145), { transformation }));
    }
    frames.push_back(frame);
  }
  ds.Replace(MakeSequence(gdcm::Tag(0x5200, 0x9230), frames));

  gdcm::Writer gdcmWriter;
  gdcmWriter.SetFileName(path.c_str());
  gdcmWriter.SetFile(reader.GetFile());
  return gdcmWriter.Write() ? path : std::string{};
}

} // namespace

TEST_F(ITKGDCMSeriesTestData, ReadSlicesReverseOrder)
{
  // This test image series has non-unit meta-data:
  // spacing: [0.859375, 0.85939, 1.60016]
  // origin:[-112, -21.688, 126.894]
  // direction:
  //  [1 0 0,
  //   0 0.466651 0.884442,
  //   0 -0.884442 0.466651]
  constexpr unsigned int VolumeDimension = 3;
  using VolumeImageType = itk::Image<PixelType, VolumeDimension>;

  using NamesGeneratorType = itk::GDCMSeriesFileNames;
  auto namesGenerator = NamesGeneratorType::New();
  namesGenerator->SetDirectory(m_DicomSeriesInput);
  namesGenerator->SetUseSeriesDetails(true);
  std::vector<std::string> fileNames = namesGenerator->GetInputFileNames();

  using SeriesReaderType = itk::ImageSeriesReader<VolumeImageType>;
  auto seriesReader = SeriesReaderType::New();
  seriesReader->SetFileNames(fileNames);
  auto gdcmIO = itk::GDCMImageIO::New();
  seriesReader->SetImageIO(gdcmIO);
  ASSERT_NO_THROW(seriesReader->UpdateLargestPossibleRegion());

  VolumeImageType::Pointer outputImage = seriesReader->GetOutput();
  outputImage->DisconnectPipeline();

  seriesReader->ReverseOrderOn();
  ASSERT_NO_THROW(seriesReader->UpdateLargestPossibleRegion());
  VolumeImageType::Pointer reversedOutputImage = seriesReader->GetOutput();
  reversedOutputImage->DisconnectPipeline();

  std::cout << "baseline direction: " << outputImage->GetDirection() << std::endl;
  std::cout << "reversed direction: " << reversedOutputImage->GetDirection() << std::endl;
  EXPECT_EQ(outputImage->GetLargestPossibleRegion().GetSize(),
            reversedOutputImage->GetLargestPossibleRegion().GetSize());
  ITK_EXPECT_VECTOR_NEAR(outputImage->GetSpacing(), reversedOutputImage->GetSpacing(), 1e-6);
  EXPECT_NE(outputImage->GetOrigin(), reversedOutputImage->GetOrigin());

  // calculate the index at the middle of the image
  VolumeImageType::IndexType middleIndex;
  for (unsigned int d = 0; d < VolumeDimension; ++d)
  {
    middleIndex[d] =
      outputImage->GetLargestPossibleRegion().GetIndex()[d] + outputImage->GetLargestPossibleRegion().GetSize()[d] / 2;
  }

  const std::vector<VolumeImageType::IndexType> testIndices = {
    { { 0, 0, 0 } }, { { 1, 1, 1 } }, { { 2, 2, 2 } }, middleIndex
  };

  // test that the reversed image has the same pixel values at the same physical location
  for (const auto & idx : testIndices)
  {
    VolumeImageType::PointType point;
    outputImage->TransformIndexToPhysicalPoint(idx, point);
    auto reverseIdx = reversedOutputImage->TransformPhysicalPointToIndex(point);

    std::cout << "Testing idx: " << idx << " reverseIdx: " << reverseIdx << std::endl;
    ASSERT_TRUE(reversedOutputImage->GetLargestPossibleRegion().IsInside(reverseIdx));
    EXPECT_EQ(outputImage->GetPixel(idx), reversedOutputImage->GetPixel(reverseIdx));
  }
}

TEST_F(ITKGDCMSeriesTestData, CreateAndReadTestSeries)
{
  // Verify that the DICOM files were created
  ASSERT_EQ(m_DicomFiles.size(), 3u);

  for (const auto & filename : m_DicomFiles)
  {
    ASSERT_TRUE(itksys::SystemTools::FileExists(filename));
  }

  // Read the series using GDCMSeriesFileNames
  using NamesGeneratorType = itk::GDCMSeriesFileNames;
  auto namesGenerator = NamesGeneratorType::New();
  namesGenerator->SetDirectory(m_SeriesTempDir);
  namesGenerator->SetUseSeriesDetails(true);

  std::vector<std::string> fileNames = namesGenerator->GetInputFileNames();
  ASSERT_EQ(fileNames.size(), 3u);

  // Read the series
  using ImageType3D = itk::Image<uint16_t, 3>;
  using SeriesReaderType = itk::ImageSeriesReader<ImageType3D>;
  auto seriesReader = SeriesReaderType::New();
  seriesReader->SetFileNames(fileNames);

  auto gdcmIO = itk::GDCMImageIO::New();
  seriesReader->SetImageIO(gdcmIO);

  ASSERT_NO_THROW(seriesReader->UpdateLargestPossibleRegion());

  ImageType3D::Pointer image = seriesReader->GetOutput();

  // Verify image properties
  ImageType3D::SizeType expectedSize = { { 2, 2, 3 } };
  EXPECT_EQ(image->GetLargestPossibleRegion().GetSize(), expectedSize);

  // Verify pixel values (should be 100)
  EXPECT_EQ(image->GetPixel({ 0, 0, 0 }), 100);
  EXPECT_EQ(image->GetPixel({ 1, 1, 1 }), 100);
}

TEST_F(ITKGDCMSeriesTestData, ReadSeriesTopToBottom)
{
  // Read in top-to-bottom order (files ordered by ImagePositionPatient Z coordinate)
  using ImageType3D = itk::Image<uint16_t, 3>;
  using SeriesReaderType = itk::ImageSeriesReader<ImageType3D>;

  // Get file list in top-to-bottom order
  const std::vector<std::string> & filesTopToBottom = m_DicomFiles;

  auto seriesReader = SeriesReaderType::New();
  auto gdcmIO = itk::GDCMImageIO::New();
  seriesReader->SetImageIO(gdcmIO);
  seriesReader->SetFileNames(filesTopToBottom);
  seriesReader->ForceOrthogonalDirectionOn(); // explicitly set default

  ASSERT_NO_THROW(seriesReader->UpdateLargestPossibleRegion());
  ImageType3D::Pointer image1 = seriesReader->GetOutput();

  std::cout << "Top-to-bottom order:" << std::endl;
  std::cout << "  Origin: " << image1->GetOrigin() << std::endl;
  std::cout << "  Direction: " << image1->GetDirection() << std::endl;
  std::cout << "  Spacing: " << image1->GetSpacing() << std::endl;

  // Verify image properties
  ImageType3D::SizeType expectedSize = { { 2, 2, 3 } };
  EXPECT_EQ(image1->GetLargestPossibleRegion().GetSize(), expectedSize);

  // The origin should be at the position of the first slice (top slice)
  ImageType3D::PointType expectedOrigin{ { -216.500, -216.500, 70.000 } }; // Z position of slice 1 (top)

  ITK_EXPECT_VECTOR_NEAR(image1->GetOrigin(), expectedOrigin, 1e-3);

  // Z spacing should be positive
  EXPECT_GT(image1->GetSpacing()[2], 0.0);
  // but the direction should have a negative Z component
  EXPECT_LT(image1->GetDirection()[2][2], 0.0);
}

TEST_F(ITKGDCMSeriesTestData, ReadSeriesBottomToTop)
{
  // Read in bottom-to-top order (files ordered by ImagePositionPatient Z coordinate)
  using ImageType3D = itk::Image<uint16_t, 3>;
  using SeriesReaderType = itk::ImageSeriesReader<ImageType3D>;

  // Get file list in bottom-to-top order
  std::vector<std::string> filesBottomToTop(m_DicomFiles.rbegin(), m_DicomFiles.rend());

  auto seriesReader = SeriesReaderType::New();
  auto gdcmIO = itk::GDCMImageIO::New();
  seriesReader->SetImageIO(gdcmIO);
  seriesReader->SetFileNames(filesBottomToTop);
  seriesReader->ForceOrthogonalDirectionOn(); // explicitly set default

  ASSERT_NO_THROW(seriesReader->UpdateLargestPossibleRegion());
  ImageType3D::Pointer image2 = seriesReader->GetOutput();

  std::cout << "Bottom-to-top order:" << std::endl;
  std::cout << "  Origin: " << image2->GetOrigin() << std::endl;
  std::cout << "  Direction: " << image2->GetDirection() << std::endl;
  std::cout << "  Spacing: " << image2->GetSpacing() << std::endl;

  // Verify image properties
  ImageType3D::SizeType expectedSize = { { 2, 2, 3 } };
  EXPECT_EQ(image2->GetLargestPossibleRegion().GetSize(), expectedSize);

  // The origin should be at the position of the first slice (bottom slice)
  ImageType3D::PointType expectedOrigin{
    { -216.500, -216.500, -445.000 }
  }; // X,Y from slice 1, Z position of slice 3 (bottom)

  ITK_EXPECT_VECTOR_NEAR(image2->GetOrigin(), expectedOrigin, 1e-3);

  // Z spacing should be positive (going from bottom to top)
  EXPECT_GT(image2->GetSpacing()[2], 0.0);
  // and the direction should have a positive Z component
  EXPECT_GT(image2->GetDirection()[2][2], 0.0);
}

// DICOM PS3.5 packs 1-bit Pixel Data contiguously; a pixel count that is not
// a multiple of 8 must not silently drop the trailing partial byte's bits
// (issue #6575, B-gdcm-singlebit). Alternating pattern (not all-one) also
// catches bit-order and stride errors that a uniform fixture would miss.
TEST_F(ITKGDCMImageIO, SingleBitContiguousPackingDecodesNonByteAlignedPixelCount)
{
  constexpr size_t     width = 9;
  constexpr size_t     height = 3;
  std::vector<uint8_t> pixels(width * height);
  for (size_t i = 0; i < pixels.size(); ++i)
  {
    pixels[i] = static_cast<uint8_t>(i % 2);
  }

  const std::string path = WriteSingleBitDicom(m_TempDir, width, height, pixels);
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 2>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer image = reader->GetOutput();
  for (size_t row = 0; row < height; ++row)
  {
    for (size_t col = 0; col < width; ++col)
    {
      const ImageType::IndexType idx{ { static_cast<itk::IndexValueType>(col),
                                        static_cast<itk::IndexValueType>(row) } };
      const size_t               i = (row * width) + col;
      const unsigned char        expected = pixels[i] ? 255 : 0;
      EXPECT_EQ(image->GetPixel(idx), expected) << "row " << row << " col " << col;
    }
  }
}

TEST_F(ITKGDCMImageIO, SingleValuePixelSpacingIsIsotropic)
{
  const std::string path = WriteHardcopyDicomWithPixelSpacing(m_TempDir, "0.5 ");
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 2>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer image = reader->GetOutput();
  EXPECT_DOUBLE_EQ(image->GetSpacing()[0], 0.5);
  EXPECT_DOUBLE_EQ(image->GetSpacing()[1], 0.5);
}

// A single value followed by a stray trailing backslash and no second value
// must still be treated as isotropic, not as a two-value tag with an
// uninitialized second element (issue #6575, B-gdcm-pixelspacing).
TEST_F(ITKGDCMImageIO, TrailingBackslashPixelSpacingIsStillIsotropic)
{
  const std::string path = WriteHardcopyDicomWithPixelSpacing(m_TempDir, "0.5\\");
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 2>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer image = reader->GetOutput();
  EXPECT_DOUBLE_EQ(image->GetSpacing()[0], 0.5);
  EXPECT_DOUBLE_EQ(image->GetSpacing()[1], 0.5);
}

TEST_F(ITKGDCMImageIO, TwoValuePixelSpacingIsRespected)
{
  const std::string path = WriteHardcopyDicomWithPixelSpacing(m_TempDir, "0.5\\0.25 ");
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 2>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer image = reader->GetOutput();
  // The reader swaps the two DICOM (row, column) values to ITK (x, y) order.
  EXPECT_DOUBLE_EQ(image->GetSpacing()[0], 0.25);
  EXPECT_DOUBLE_EQ(image->GetSpacing()[1], 0.5);
}

// A single-value PixelSpacing whose text is not a positive number must be
// rejected, not silently accepted as zero spacing.
TEST_F(ITKGDCMImageIO, MalformedSingleValuePixelSpacingThrows)
{
  const std::string path = WriteHardcopyDicomWithPixelSpacing(m_TempDir, "N/A ");
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 2>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  EXPECT_THROW(reader->Update(), itk::ExceptionObject);
}

TEST_F(ITKGDCMImageIO, TrailingGarbageSingleValuePixelSpacingThrows)
{
  // Stream extraction of "0.5abc" reads 0.5 and leaves "abc" unread; the
  // trailing-content check rejects it instead of accepting a truncated value.
  const std::string path = WriteHardcopyDicomWithPixelSpacing(m_TempDir, "0.5abc ");
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 2>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  EXPECT_THROW(reader->Update(), itk::ExceptionObject);
}

TEST_F(ITKGDCMImageIO, BinarySegmentationStorageForegroundValueIsOptIn)
{
  constexpr size_t width = 9;
  constexpr size_t height = 3;
  for (const size_t frames : { size_t{ 1 }, size_t{ 3 } })
  {
    SCOPED_TRACE(frames);
    std::vector<uint8_t> pixels(width * height * frames, 0);
    for (size_t i = 0; i < pixels.size(); i += 2)
    {
      pixels[i] = 1;
    }
    const auto path =
      WriteSingleBitDicom(m_TempDir, width, height, pixels, frames, gdcm::MediaStorage::SegmentationStorage);
    ASSERT_FALSE(path.empty());

    using ImageType = itk::Image<unsigned char, 3>;
    for (const bool optIn : { false, true })
    {
      SCOPED_TRACE(optIn);
      auto imageIO = itk::GDCMImageIO::New();
      if (optIn)
      {
        imageIO->SetSingleBitForegroundValue(1);
      }
      auto reader = itk::ImageFileReader<ImageType>::New();
      reader->SetImageIO(imageIO);
      reader->SetFileName(path);
      ASSERT_NO_THROW(reader->Update());
      const auto * image = reader->GetOutput();
      const auto & size = image->GetLargestPossibleRegion().GetSize();
      ASSERT_EQ(size[0], width);
      ASSERT_EQ(size[1], height);
      ASSERT_EQ(size[2], frames);
      for (size_t i = 0; i < pixels.size(); ++i)
      {
        const auto expected = pixels[i] * (optIn ? 1 : 255);
        EXPECT_EQ(image->GetBufferPointer()[i], expected) << "pixel " << i;
      }
    }
  }
}

// Reproduces the multi-frame scenario a reviewer cited (12 x 13 x 8, a
// non-byte-aligned per-frame size) to challenge the single-bit decode fix.
// Verified against pydicom.pixels.utils.pack_bits (the function highdicom
// itself calls to encode BitsAllocated=1 SEG frames): it ravels the ENTIRE
// (frames, rows, columns) array in C order and packs it as one continuous
// bitstream, padding only at the very end -- never per-row or per-frame.
// Columns=12 keeps each row byte-misaligned on its own, so this can only
// pass if frames are decoded as part of one contiguous stream rather than
// each restarting byte alignment at its own boundary.
TEST_F(ITKGDCMImageIO, ReadDecodesMultiFrameSingleBitAsOneContiguousBitstream)
{
  constexpr size_t     width = 12;
  constexpr size_t     height = 13;
  constexpr size_t     frames = 8;
  std::vector<uint8_t> pixels(width * height * frames);
  for (size_t i = 0; i < pixels.size(); ++i)
  {
    // A varied, non-uniform pattern so any misalignment (row, frame, or
    // otherwise) shows up as a wrong value rather than being masked by a
    // uniform fixture.
    pixels[i] = static_cast<uint8_t>((i * 7 + 3) % 5 < 2 ? 1 : 0);
  }

  const std::string path = WriteSingleBitDicom(m_TempDir, width, height, pixels, frames);
  ASSERT_FALSE(path.empty());

  using ImageType = itk::Image<unsigned char, 3>;
  auto reader = itk::ImageFileReader<ImageType>::New();
  reader->SetImageIO(itk::GDCMImageIO::New());
  reader->SetFileName(path);
  ASSERT_NO_THROW(reader->Update());

  const ImageType::Pointer    image = reader->GetOutput();
  const ImageType::RegionType region = image->GetLargestPossibleRegion();
  ASSERT_EQ(region.GetSize(0), width);
  ASSERT_EQ(region.GetSize(1), height);
  ASSERT_EQ(region.GetSize(2), frames);

  for (size_t f = 0; f < frames; ++f)
  {
    for (size_t row = 0; row < height; ++row)
    {
      for (size_t col = 0; col < width; ++col)
      {
        const size_t               i = (f * width * height) + (row * width) + col;
        const ImageType::IndexType idx{ { static_cast<itk::IndexValueType>(col),
                                          static_cast<itk::IndexValueType>(row),
                                          static_cast<itk::IndexValueType>(f) } };
        const unsigned char        expected = pixels[i] ? 255 : 0;
        EXPECT_EQ(image->GetPixel(idx), expected) << "frame " << f << " row " << row << " col " << col;
      }
    }
  }
}

TEST_F(ITKGDCMImageIO, ApplyGlobalConfigurationRestoresImageHelperPolicies)
{
  // Construct first so the one-time configuration has run before the globals are cleared.
  const auto gdcmIO = itk::GDCMImageIO::New();

  gdcm::ImageHelper::SetForceRescaleInterceptSlope(false);
#if (!defined(ITK_USE_SYSTEM_GDCM) ||                                                    \
     ((GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION == 0 && GDCM_BUILD_VERSION > 23) || \
      (GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION > 0) || GDCM_MAJOR_VERSION > 3))
  gdcm::ImageHelper::SetSecondaryCaptureImagePlaneModule(false);
#endif

  itk::GDCMImageIO::ApplyGlobalConfiguration();

  EXPECT_TRUE(gdcm::ImageHelper::GetForceRescaleInterceptSlope());
#if (!defined(ITK_USE_SYSTEM_GDCM) ||                                                    \
     ((GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION == 0 && GDCM_BUILD_VERSION > 23) || \
      (GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION > 0) || GDCM_MAJOR_VERSION > 3))
  EXPECT_TRUE(gdcm::ImageHelper::GetSecondaryCaptureImagePlaneModule());
#endif
}

TEST_F(ITKGDCMImageIO, EnhancedMultiFrameRescalesEachFrameWithItsOwnValues)
{
  struct TestCase
  {
    std::vector<FrameRescale> frameRescales;
    itk::IOComponentEnum      componentType;
    size_t                    numberOfWarnings{ 0 };
  };
  const FrameRescale          none{ 0.0, 1.0, false };
  const std::vector<TestCase> testCases{
    { { { -500.0, 0.25 }, { 0.0, 1.5 }, { 10.5, 0.125 } }, itk::IOComponentEnum::DOUBLE },
    { { { 0.0, 1.0 }, { 0.0, 1.0 }, { -4.0, 0.5 } }, itk::IOComponentEnum::DOUBLE },
    { { { 0.0, 1.0 }, { 0.0, 1.0 }, { -4.0, 5.0 } }, itk::IOComponentEnum::DOUBLE },
    { { { -4.0, 2.0 }, { -4.0, 3.0 }, { -4.0, 5.0 } }, itk::IOComponentEnum::INT },
    { { { -4.0, 2.0 }, { -4.0, 2.0 }, { -4.0, 2.0 } }, itk::IOComponentEnum::INT },
    { { { 0.0, 1.0 }, { 0.0, 1.0 }, { 0.0, 1.0 } }, itk::IOComponentEnum::USHORT },
    { { { -500.0, 0.25 }, none, { 10.5, 0.125 } }, itk::IOComponentEnum::DOUBLE, 1 },
    { { none, { 0.0, 1.5 }, { 10.5, 0.125 } }, itk::IOComponentEnum::DOUBLE, 1 },
    { { { -4.0, 2.0 }, { -4.0, 2.0 }, none }, itk::IOComponentEnum::DOUBLE, 1 },
    { { none, none, none }, itk::IOComponentEnum::USHORT },
  };

  constexpr size_t numberOfPixelsPerFrame = 4 * 5;
  constexpr size_t numberOfPixels = 3 * numberOfPixelsPerFrame;
  auto             storedImage = itk::Image<uint16_t, 3>::New();
  storedImage->SetRegions(itk::Size<3>{ { 4, 5, 3 } });
  storedImage->Allocate();
  for (size_t i = 0; i < numberOfPixels; ++i)
  {
    storedImage->GetBufferPointer()[i] = static_cast<uint16_t>(1000 * i + 7);
  }

  for (size_t testCaseIndex = 0; testCaseIndex < testCases.size(); ++testCaseIndex)
  {
    SCOPED_TRACE(testCaseIndex);
    const TestCase &  testCase = testCases[testCaseIndex];
    const std::string path = WriteEnhancedMRDicom(m_TempDir, storedImage, testCase.frameRescales);
    ASSERT_FALSE(path.empty());

    auto imageIO = itk::GDCMImageIO::New();
    auto reader = itk::ImageFileReader<itk::Image<double, 3>>::New();
    reader->SetImageIO(imageIO);
    reader->SetFileName(path);
    const auto warningCounter = WarningCounter::New();
    const auto outputWindow = itk::OutputWindow::GetInstance();
    itk::OutputWindow::SetInstance(warningCounter);
    EXPECT_NO_THROW(reader->Update());
    itk::OutputWindow::SetInstance(outputWindow);
    EXPECT_EQ(warningCounter->m_Count, testCase.numberOfWarnings);
    const auto * image = reader->GetOutput();
    ASSERT_EQ(image->GetBufferedRegion(), storedImage->GetBufferedRegion());
    EXPECT_EQ(imageIO->GetComponentType(), testCase.componentType);

    for (size_t i = 0; i < numberOfPixels; ++i)
    {
      const FrameRescale & rescale = testCase.frameRescales[i / numberOfPixelsPerFrame];
      EXPECT_EQ(image->GetBufferPointer()[i], rescale.slope * storedImage->GetBufferPointer()[i] + rescale.intercept)
        << "pixel " << i;
    }
  }
}
