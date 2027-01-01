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
/*=========================================================================
 *
 *  Portions of this file are subject to the VTK Toolkit Version 3 copyright.
 *
 *  Copyright (c) Ken Martin, Will Schroeder, Bill Lorensen
 *
 *  For complete copyright, license and disclaimer of warranty information
 *  please refer to the NOTICE file at the top of the ITK source tree.
 *
 *=========================================================================*/

#include "itkVersion.h"
#include "itkGDCMImageIO.h"
#include "itkIOCommon.h"
#include "itkArray.h"
#include "itkByteSwapper.h"
#include "vnl/vnl_cross.h"

#include "itkMetaDataObject.h"

#include "itksys/SystemTools.hxx"
#include "itksys/Base64.h"
#include "itkMakeUniqueForOverwrite.h"
#include "itkStringConvert.h"

#include "gdcmImageHelper.h"
#include "gdcmFileExplicitFilter.h"
#include "gdcmImageChangeTransferSyntax.h"
#include "gdcmImageChangePhotometricInterpretation.h"
#include "gdcmDataSetHelper.h"
#include "gdcmStringFilter.h"
#include "gdcmImageApplyLookupTable.h"
#include "gdcmImageChangePlanarConfiguration.h"
#include "gdcmRescaler.h"
#include "gdcmImageReader.h"
#include "gdcmImageWriter.h"
#include "gdcmUIDGenerator.h"
#include "gdcmAttribute.h"
#include "gdcmGlobal.h"
#include "gdcmMediaStorage.h"
#include "gdcmDirectionCosines.h"
#include "gdcmSequenceOfItems.h"

#include <algorithm>
#include <fstream>
#include <itkImageBase.h>
#include <mutex>
#include <sstream>
#include <vector>


#if GDCM_MAJOR_VERSION == 2 && GDCM_MINOR_VERSION == 0 && GDCM_BUILD_VERSION <= 12
#  error "GDCM versions less or equal to 2.0.12 are no longer supported"
#endif

namespace itk
{

namespace
{
// Returns one rescaler per frame if the frames of an enhanced image have different rescale values, otherwise none.
std::vector<gdcm::Rescaler>
GetFrameRescalers(const gdcm::DataSet & ds,
                  const gdcm::Image &   image,
                  const double          intercept,
                  const double          slope,
                  size_t *              numberOfFramesWithoutRescale = nullptr)
{
  const auto frames = ds.GetDataElement(gdcm::Tag(0x5200, 0x9230)).GetValueAsSQ();
  if (!frames || frames->GetNumberOfItems() == 0 || frames->GetNumberOfItems() != image.GetDimension(2) ||
      image.GetPixelFormat().GetSamplesPerPixel() != 1)
  {
    return {};
  }

  // A frame without rescale values keeps its stored values: gdcm::Rescaler has intercept 0 and slope 1 by default.
  std::vector<gdcm::Rescaler> rescalers(frames->GetNumberOfItems());
  size_t                      numberOfMissingRescales = 0;
  for (size_t i = 0; i < rescalers.size(); ++i)
  {
    rescalers[i].SetPixelFormat(image.GetPixelFormat());
    const gdcm::DataSet & frame = frames->GetItem(i + 1).GetNestedDataSet();
    const auto            transformations = frame.GetDataElement(gdcm::Tag(0x0028, 0x9145)).GetValueAsSQ();
    if (!transformations || transformations->GetNumberOfItems() == 0)
    {
      ++numberOfMissingRescales;
      continue;
    }
    const gdcm::DataSet &           transformation = transformations->GetItem(1).GetNestedDataSet();
    gdcm::Attribute<0x0028, 0x1052> rescaleIntercept;
    gdcm::Attribute<0x0028, 0x1053> rescaleSlope;
    if (transformation.GetDataElement(rescaleIntercept.GetTag()).IsEmpty() ||
        transformation.GetDataElement(rescaleSlope.GetTag()).IsEmpty())
    {
      ++numberOfMissingRescales;
      continue;
    }
    rescaleIntercept.SetFromDataSet(transformation);
    rescaleSlope.SetFromDataSet(transformation);
    rescalers[i].SetIntercept(rescaleIntercept.GetValue());
    rescalers[i].SetSlope(rescaleSlope.GetValue());
  }

  const auto hasImageValues = [intercept, slope](const gdcm::Rescaler & rescaler) {
    return rescaler.GetIntercept() == intercept && rescaler.GetSlope() == slope;
  };
  // GDCM takes the values of the first frame, unless it finds values that apply to the whole image.
  if (!hasImageValues(rescalers.front()) || std::all_of(rescalers.begin(), rescalers.end(), hasImageValues))
  {
    return {};
  }
  if (numberOfFramesWithoutRescale)
  {
    *numberOfFramesWithoutRescale = numberOfMissingRescales;
  }
  return rescalers;
}

gdcm::PixelFormat::ScalarType
ComputeCommonPixelType(std::vector<gdcm::Rescaler> & rescalers)
{
  const gdcm::PixelFormat::ScalarType firstType = rescalers.front().ComputeInterceptSlopePixelType();
  const bool isCommon = std::all_of(rescalers.begin(), rescalers.end(), [firstType](gdcm::Rescaler & rescaler) {
    return rescaler.ComputeInterceptSlopePixelType() == firstType;
  });
  return isCommon ? firstType : gdcm::PixelFormat::FLOAT64;
}
} // namespace

GDCMImageIO::GDCMImageIO()
  : m_RescaleSlope(1.0)
  , m_UIDPrefix("1.2.826.0.1.3680043.2.1125.1")
  , m_StudyInstanceUID("")
  , m_SeriesInstanceUID("")
  , m_FrameOfReferenceInstanceUID("")
  , m_ReadYBRtoRGB(true)
  , m_GlobalNumberOfDimensions(2)
  // UIDPrefix is the ITK root id tacked with a ".1"
  // allowing to designate a subspace of the id space for ITK generated DICOM
  , m_InternalComponentType(IOComponentEnum::UNKNOWNCOMPONENTTYPE)
{
  static std::once_flag globalConfigurationOnce;
  std::call_once(globalConfigurationOnce, &GDCMImageIO::ApplyGlobalConfiguration);

  this->SetNumberOfDimensions(3);              // needed for getting the 3 coordinates of
                                               // the origin, even if it is a 2D slice.
  m_ByteOrder = IOByteOrderEnum::LittleEndian; // default
  m_FileType = IOFileEnum::Binary;             // default...always true
                                               // Purely internal use, no user access:
                                               // by default assume that images will be 2D.

  // By default use JPEG2000. For legacy system, one should prefer JPEG since
  // JPEG2000 was only recently added to the DICOM standard
  this->Self::SetCompressor("");

  const char * extensions[] = { ".dcm", ".DCM", ".dicom", ".DICOM" };

  for (auto ext : extensions)
  {
    this->AddSupportedWriteExtension(ext);
    this->AddSupportedReadExtension(ext);
  }
}

GDCMImageIO::~GDCMImageIO() = default;

/**
 * Helper function to test for some dicom like formatting.
 * @param file A stream to test if the file is dicom like
 * @return true if the structure of the file is dicom like
 */
static bool
readNoPreambleDicom(std::ifstream & file) // NOTE: This file is duplicated in itkDCMTKImageIO.cxx
{
  // Adapted from https://stackoverflow.com/questions/2381983/c-how-to-read-parts-of-a-file-dicom
  /* This heuristic tries to determine if the file follows the basic structure of a dicom file organization.
   * Any file that begins with the a byte sequence
   * where groupNo matches below will be then read several SOP Instance sections.
   */

  unsigned short groupNo = 0xFFFF;
  unsigned short tagElementNo = 0xFFFF;
  do
  {
    file.read(reinterpret_cast<char *>(&groupNo), sizeof(unsigned short));
    ByteSwapper<unsigned short>::SwapFromSystemToLittleEndian(&groupNo);
    file.read(reinterpret_cast<char *>(&tagElementNo), sizeof(unsigned short));
    ByteSwapper<unsigned short>::SwapFromSystemToLittleEndian(&tagElementNo);

    if (groupNo != 0x0002 && groupNo != 0x0008) // Only groupNo 2 & 8 are supported without preambles
    {
      return false;
    }

    char vrcode[3] = { '\0', '\0', '\0' };
    file.read(vrcode, 2);

    long              length = std::numeric_limits<long>::max();
    const std::string vr{ vrcode };
    if (vr == "AE" || vr == "AS" || vr == "AT" || vr == "CS" || vr == "DA" || vr == "DS" || vr == "DT" || vr == "FL" ||
        vr == "FD" || vr == "IS" || vr == "LO" || vr == "PN" || vr == "SH" || vr == "SL" || vr == "SS" || vr == "ST" ||
        vr == "TM" || vr == "UI" || vr == "UL" || vr == "US")
    {
      // Explicit VR (value representation stored in the file)
      unsigned short uslength = 0;
      file.read(reinterpret_cast<char *>(&uslength), sizeof(unsigned short));
      ByteSwapper<unsigned short>::SwapFromSystemToLittleEndian(&uslength);
      length = uslength;
    }
    else
    {
      // Implicit VR (value representation not stored in the file)
      char lengthChars[4] = { vrcode[0], vrcode[1], '\0', '\0' };
      file.read(lengthChars + 2, 2);

      auto * uilength = reinterpret_cast<unsigned int *>(lengthChars);
      ByteSwapper<unsigned int>::SwapFromSystemToLittleEndian(uilength);

      length = *uilength;
    }
    if (length <= 0)
    {
      return false;
    }
    file.ignore(length);
    if (file.eof())
    {
      return false;
    }
  } while (groupNo == 2);

  return true;
}

static void
YCbCr_to_RGB(unsigned char * p, const size_t len)
{
  for (size_t x = 0; x < len; x += 3)
  {
    const unsigned char in[] = { p[x], p[x + 1], p[x + 2] };
    gdcm::ImageChangePhotometricInterpretation::YBR2RGB<unsigned char>(&p[x], in);
  }
}

// This method will only test if the header looks like a
// GDCM image file.
bool
GDCMImageIO::CanReadFile(const char * filename)
{
  std::ifstream file;
  try
  {
    this->OpenFileForReading(file, filename);
  }
  catch (const ExceptionObject &)
  {
    return false;
  }

  //
  // sniff for the DICM signature first at 128
  // then at zero, and if either place has it then
  // ask GDCM to try reading it.
  //
  // There isn't a definitive way to check for DICOM files;
  // This was actually cribbed from DICOMParser in VTK
  bool dicomsig(false);
  for (long off = 128; off >= 0; off -= 128)
  {
    file.seekg(off, std::ios_base::beg);
    if (file.fail() || file.eof())
    {
      return false;
    }
    char buf[5];
    file.read(buf, 4);
    if (file.fail())
    {
      return false;
    }
    buf[4] = '\0';
    const std::string sig{ buf };
    if (sig == "DICM")
    {
      dicomsig = true;
    }
  }
// Do not allow CanRead to return true for non-compliant DICOM files
#define GDCMPARSER_IGNORE_MAGIC_NUMBER
#if defined(GDCMPARSER_IGNORE_MAGIC_NUMBER)
  //
  // Try it anyways...
  //
  if (!dicomsig)
  {
    file.seekg(0, std::ios_base::beg);
    dicomsig = readNoPreambleDicom(file);
  }
#endif // GDCMPARSER_IGNORE_MAGIC_NUMBER
  if (dicomsig)
  {
    // Check to see if its a valid dicom file gdcm is able to parse:
    // We are parsing the header one time here:
    gdcm::ImageReader reader;
    reader.SetFileName(filename);
    if (reader.Read())
    {
      return true;
    }
  }
  return false;
}

void
GDCMImageIO::Read(void * pointer)
{
  // ensure file can be opened for reading, before doing any more work
  std::ifstream inputFileStream;
  // let any exceptions propagate
  this->OpenFileForReading(inputFileStream, m_FileName);
  inputFileStream.close();

  // A failure here means other code changed GDCM's globals; see ApplyGlobalConfiguration().
  itkAssertInDebugAndIgnoreInReleaseMacro(gdcm::ImageHelper::GetForceRescaleInterceptSlope());
// Only available in newer versions
#if (!defined(ITK_USE_SYSTEM_GDCM) ||                                                    \
     ((GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION == 0 && GDCM_BUILD_VERSION > 23) || \
      (GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION > 0) || GDCM_MAJOR_VERSION > 3))
  // Secondary capture image orientation patient and image position patient support
  itkAssertInDebugAndIgnoreInReleaseMacro(gdcm::ImageHelper::GetSecondaryCaptureImagePlaneModule());
#endif
  gdcm::ImageReader reader;
  reader.SetFileName(m_FileName.c_str());
  if (!reader.Read())
  {
    itkExceptionStringMacro("Cannot read requested file");
  }

  gdcm::Image & image = reader.GetImage();
#ifndef NDEBUG
  gdcm::PixelFormat pixeltype_debug = image.GetPixelFormat();
  itkAssertInDebugAndIgnoreInReleaseMacro(image.GetNumberOfDimensions() == 2 || image.GetNumberOfDimensions() == 3);
#endif
  SizeValueType len = image.GetBufferLength();

  // Decompress the Pixel Data buffer.
  if (image.GetTransferSyntax().IsEncapsulated())
  {
    gdcm::ImageChangeTransferSyntax icts;
    icts.SetInput(image);
    icts.SetTransferSyntax(gdcm::TransferSyntax::ImplicitVRLittleEndian);
    if (!icts.Change())
    {
      itkExceptionStringMacro("Failed to change to Implicit Transfer Syntax");
    }
    image = icts.GetOutput();
  }

  // I think ITK only allow RGB image by pixel (and not by plane)
  if (image.GetPlanarConfiguration() == 1)
  {
    gdcm::ImageChangePlanarConfiguration icpc;
    icpc.SetInput(image);
    icpc.SetPlanarConfiguration(0);
    if (!icpc.Change())
    {
      itkExceptionStringMacro("Failed to change to Planar Configuration");
    }
    image = icpc.GetOutput();
  }

  const gdcm::PhotometricInterpretation pi = image.GetPhotometricInterpretation();

  if (m_SingleBit)
  {
    const size_t x = m_Dimensions[0] * m_Dimensions[1] * m_Dimensions[2];
    if (x > len * 8)
    {
      itkExceptionMacro("Failed to load SINGLEBIT image, buffer size " << len);
    }
    len = x;
  }
  else if (pi == gdcm::PhotometricInterpretation::PALETTE_COLOR)
  {
    gdcm::ImageApplyLookupTable ialut;
    ialut.SetInput(image);
    ialut.Apply();
    image = ialut.GetOutput();
    len *= 3;
  }
  else if (pi == gdcm::PhotometricInterpretation::MONOCHROME1)
  {
    // ITK does not carry color space associated with an image. It is
    // assumed that scalar image is expressed in MONOCHROME2 (aka min-is-black)
    gdcm::ImageChangePhotometricInterpretation icpi;
    icpi.SetInput(image);
    icpi.SetPhotometricInterpretation(gdcm::PhotometricInterpretation::MONOCHROME2);
    if (!icpi.Change())
    {
      itkExceptionStringMacro("Failed to change to Photometric Interpretation");
    }
    image = icpi.GetOutput();
  }

  if (!image.GetBuffer(static_cast<char *>(pointer)))
  {
    itkExceptionStringMacro("Failed to get the buffer!");
  }

  if (m_SingleBit)
  {
    // DICOM PS3.5 packs 1-bit Pixel Data contiguously (no per-row byte padding):
    // bit i of the pixel stream is bit (i % 8) of byte (i / 8). `len` pixels
    // require ceil(len / 8) source bytes; the final byte may be only partially
    // used when `len` is not a multiple of 8.
    const auto   copy = make_unique_for_overwrite<unsigned char[]>(len);
    const auto * t = reinterpret_cast<const unsigned char *>(pointer);
    const size_t fullBytes = len / 8;
    size_t       j = 0;
    for (size_t i = 0; i < fullBytes; ++i)
    {
      const unsigned char c = t[i];
      copy[j + 0] = (c & 0x01) ? m_SingleBitForegroundValue : 0;
      copy[j + 1] = (c & 0x02) ? m_SingleBitForegroundValue : 0;
      copy[j + 2] = (c & 0x04) ? m_SingleBitForegroundValue : 0;
      copy[j + 3] = (c & 0x08) ? m_SingleBitForegroundValue : 0;
      copy[j + 4] = (c & 0x10) ? m_SingleBitForegroundValue : 0;
      copy[j + 5] = (c & 0x20) ? m_SingleBitForegroundValue : 0;
      copy[j + 6] = (c & 0x40) ? m_SingleBitForegroundValue : 0;
      copy[j + 7] = (c & 0x80) ? m_SingleBitForegroundValue : 0;
      j += 8;
    }
    const size_t remainder = len % 8;
    if (remainder > 0)
    {
      const unsigned char c = t[fullBytes];
      for (size_t bit = 0; bit < remainder; ++bit)
      {
        copy[j + bit] = (c & (1 << bit)) ? m_SingleBitForegroundValue : 0;
      }
    }
    memcpy(static_cast<char *>(pointer), copy.get(), len);
  }
  else
  {
    const gdcm::PixelFormat & pixeltype = image.GetPixelFormat();
#ifndef NDEBUG
    // ImageApplyLookupTable is meant to change the pixel type for PALETTE_COLOR images
    // (from single values to triple values per pixel)
    if (pi != gdcm::PhotometricInterpretation::PALETTE_COLOR)
    {
      itkAssertInDebugAndIgnoreInReleaseMacro(pixeltype_debug == pixeltype);
    }
#endif

    if (auto frameRescalers =
          GetFrameRescalers(reader.GetFile().GetDataSet(), image, m_RescaleIntercept, m_RescaleSlope);
        !frameRescalers.empty())
    {
      const gdcm::PixelFormat outputpt = ComputeCommonPixelType(frameRescalers);
      const SizeValueType     frameLength = len / frameRescalers.size();
      const SizeValueType     outputFrameLength = frameLength * outputpt.GetPixelSize() / pixeltype.GetPixelSize();
      const auto              copy = make_unique_for_overwrite<char[]>(len);
      memcpy(copy.get(), static_cast<char *>(pointer), len);
      for (size_t i = 0; i < frameRescalers.size(); ++i)
      {
        gdcm::Rescaler & r = frameRescalers[i];
        r.SetTargetPixelType(outputpt);
        r.SetUseTargetPixelType(true);
        r.Rescale(static_cast<char *>(pointer) + i * outputFrameLength, copy.get() + i * frameLength, frameLength);
      }
      len = outputFrameLength * frameRescalers.size();
    }
    else if (m_RescaleSlope != 1.0 || m_RescaleIntercept != 0.0)
    {
      gdcm::Rescaler r;
      r.SetIntercept(m_RescaleIntercept);
      r.SetSlope(m_RescaleSlope);
      r.SetPixelFormat(pixeltype);
      const gdcm::PixelFormat outputpt = r.ComputeInterceptSlopePixelType();
      const auto              copy = make_unique_for_overwrite<char[]>(len);
      memcpy(copy.get(), static_cast<char *>(pointer), len);
      r.Rescale(static_cast<char *>(pointer), copy.get(), len);
      // WARNING: sizeof(Real World Value) != sizeof(Stored Pixel)
      len = len * outputpt.GetPixelSize() / pixeltype.GetPixelSize();
    }

    // Y'CbCr to RGB
    // GDCM 3.0.3
    const bool ybr =
      m_NumberOfComponents == 3 &&
      (pi == gdcm::PhotometricInterpretation::YBR_FULL || pi == gdcm::PhotometricInterpretation::YBR_FULL_422) &&
      (pixeltype == gdcm::PixelFormat::UINT8 || pixeltype == gdcm::PixelFormat::INT8);
    if (ybr && m_ReadYBRtoRGB)
    {
      if (len % 3 != 0)
      {
        itkExceptionMacro("Buffer size " << len << " is not valid");
      }
      YCbCr_to_RGB(reinterpret_cast<unsigned char *>(pointer), static_cast<size_t>(len));
    }
  }

#ifndef NDEBUG
  // \postcondition
  // Now that len was updated (after unpacker 12bits -> 16bits, rescale...) ,
  // can now check compat:
  const auto numberOfBytesToBeRead = static_cast<SizeValueType>(this->GetImageSizeInBytes());
  itkAssertInDebugAndIgnoreInReleaseMacro(numberOfBytesToBeRead == len); // programmer error
#endif
}


void
GDCMImageIO::InternalReadImageInformation()
{
  // Reset, a user can re-use IO.
  m_RescaleIntercept = 0.0;
  m_RescaleSlope = 1.0;
  m_SingleBit = false;

  // ensure file can be opened for reading, before doing any more work
  std::ifstream inputFileStream;
  // let any exceptions propagate
  this->OpenFileForReading(inputFileStream, m_FileName);
  inputFileStream.close();

  gdcm::ImageReader reader;
  reader.SetFileName(m_FileName.c_str());
  if (!reader.Read())
  {
    itkExceptionStringMacro("Cannot read requested file");
  }
  const gdcm::Image &   image = reader.GetImage();
  const gdcm::File &    f = reader.GetFile();
  const gdcm::DataSet & ds = f.GetDataSet();
  const unsigned int *  dims = image.GetDimensions();

  const gdcm::PixelFormat & pixeltype = image.GetPixelFormat();
  switch (pixeltype)
  {
    case gdcm::PixelFormat::INT8:
      m_InternalComponentType = IOComponentEnum::CHAR; // Is it signed char ?
      break;
    case gdcm::PixelFormat::UINT8:
      m_InternalComponentType = IOComponentEnum::UCHAR;
      break;
    /* INT12 / UINT12 should not happen anymore in any modern DICOM */
    case gdcm::PixelFormat::INT12:
      m_InternalComponentType = IOComponentEnum::SHORT;
      break;
    case gdcm::PixelFormat::UINT12:
      m_InternalComponentType = IOComponentEnum::USHORT;
      break;
    case gdcm::PixelFormat::INT16:
      m_InternalComponentType = IOComponentEnum::SHORT;
      break;
    case gdcm::PixelFormat::UINT16:
      m_InternalComponentType = IOComponentEnum::USHORT;
      break;
    // RT / SC have 32bits
    case gdcm::PixelFormat::INT32:
      m_InternalComponentType = IOComponentEnum::INT;
      break;
    case gdcm::PixelFormat::UINT32:
      m_InternalComponentType = IOComponentEnum::UINT;
      break;
    // case gdcm::PixelFormat::FLOAT16: // TODO
    case gdcm::PixelFormat::FLOAT32:
      m_InternalComponentType = IOComponentEnum::FLOAT;
      break;
    case gdcm::PixelFormat::FLOAT64:
      m_InternalComponentType = IOComponentEnum::DOUBLE;
      break;
    case gdcm::PixelFormat::SINGLEBIT:
      m_SingleBit = true;
      m_InternalComponentType = IOComponentEnum::UCHAR;
      break;
    default:
      itkExceptionMacro("Unhandled PixelFormat: " << pixeltype);
  }

  gdcm::PixelFormat::ScalarType outputpt = pixeltype.GetScalarType();
  if (!m_SingleBit)
  {
    m_RescaleIntercept = image.GetIntercept();
    m_RescaleSlope = image.GetSlope();
    size_t numberOfFramesWithoutRescale = 0;
    if (auto frameRescalers =
          GetFrameRescalers(ds, image, m_RescaleIntercept, m_RescaleSlope, &numberOfFramesWithoutRescale);
        !frameRescalers.empty())
    {
      if (numberOfFramesWithoutRescale > 0)
      {
        itkWarningMacro("Rescale Slope or Rescale Intercept is missing in "
                        << numberOfFramesWithoutRescale << " of " << frameRescalers.size()
                        << " frames. These frames keep their stored values.");
      }
      outputpt = ComputeCommonPixelType(frameRescalers);
    }
    else if (m_RescaleSlope != 1.0 || m_RescaleIntercept != 0.0)
    {
      gdcm::Rescaler r;
      r.SetIntercept(m_RescaleIntercept);
      r.SetSlope(m_RescaleSlope);
      r.SetPixelFormat(pixeltype);
      outputpt = r.ComputeInterceptSlopePixelType();
    }

    bool ptLarger = false;
    switch (outputpt)
    {
      // Default comparison uses the > operator and the order in ScalarType enum
      // INT types need to be adjusted so signed input is allowed to produce unsigned output
      case gdcm::PixelFormat::UINT8:
        ptLarger = pixeltype > gdcm::PixelFormat::INT8;
        break;
      case gdcm::PixelFormat::UINT12:
        ptLarger = pixeltype > gdcm::PixelFormat::INT12;
        break;
      case gdcm::PixelFormat::UINT16:
        ptLarger = pixeltype > gdcm::PixelFormat::INT16;
        break;
      case gdcm::PixelFormat::UINT32:
        ptLarger = pixeltype > gdcm::PixelFormat::INT32;
        break;
      case gdcm::PixelFormat::UINT64:
        ptLarger = pixeltype > gdcm::PixelFormat::INT64;
        break;
      default:
        ptLarger = pixeltype > outputpt;
        break;
    }

    if (ptLarger)
    {
      itkAssertInDebugOrThrowInReleaseMacro("Pixel type larger than output type")
    }
  }
  else
  {
    outputpt = gdcm::PixelFormat::UINT8;
  }

  m_ComponentType = IOComponentEnum::UNKNOWNCOMPONENTTYPE;
  switch (outputpt)
  {
    case gdcm::PixelFormat::INT8:
      m_ComponentType = IOComponentEnum::CHAR; // Is it signed char ?
      break;
    case gdcm::PixelFormat::UINT8:
      m_ComponentType = IOComponentEnum::UCHAR;
      break;
    /* INT12 / UINT12 should not happen anymore in any modern DICOM */
    case gdcm::PixelFormat::INT12:
      m_ComponentType = IOComponentEnum::SHORT;
      break;
    case gdcm::PixelFormat::UINT12:
      m_ComponentType = IOComponentEnum::USHORT;
      break;
    case gdcm::PixelFormat::INT16:
      m_ComponentType = IOComponentEnum::SHORT;
      break;
    case gdcm::PixelFormat::UINT16:
      m_ComponentType = IOComponentEnum::USHORT;
      break;
    // RT / SC have 32bits
    case gdcm::PixelFormat::INT32:
      m_ComponentType = IOComponentEnum::INT;
      break;
    case gdcm::PixelFormat::UINT32:
      m_ComponentType = IOComponentEnum::UINT;
      break;
    // case gdcm::PixelFormat::FLOAT16: // TODO
    case gdcm::PixelFormat::FLOAT32:
      m_ComponentType = IOComponentEnum::FLOAT;
      break;
    case gdcm::PixelFormat::FLOAT64:
      m_ComponentType = IOComponentEnum::DOUBLE;
      break;
    default:
      itkExceptionMacro("Unhandled PixelFormat: " << outputpt);
  }

  m_NumberOfComponents = pixeltype.GetSamplesPerPixel();

  const gdcm::PhotometricInterpretation & pi = image.GetPhotometricInterpretation();
  if (pi == gdcm::PhotometricInterpretation::PALETTE_COLOR)
  {
    // PALETTE_COLOR is always expanded in RGB image
    itkAssertInDebugAndIgnoreInReleaseMacro(m_NumberOfComponents == 1);
    m_NumberOfComponents = 3;
  }
  if (m_NumberOfComponents == 1)
  {
    this->SetPixelType(IOPixelEnum::SCALAR);
  }
  else if (m_NumberOfComponents == 3)
  {
    // GDCM 3.0.3
    const bool rgb_from_ybr =
      m_ReadYBRtoRGB &&
      (pi == gdcm::PhotometricInterpretation::YBR_FULL || pi == gdcm::PhotometricInterpretation::YBR_FULL_422) &&
      (outputpt == gdcm::PixelFormat::UINT8 || outputpt == gdcm::PixelFormat::INT8);
    const bool ybr_jp2 =
      pi == gdcm::PhotometricInterpretation::YBR_ICT || pi == gdcm::PhotometricInterpretation::YBR_RCT;
    const bool rgb = pi == gdcm::PhotometricInterpretation::RGB ||
                     pi == gdcm::PhotometricInterpretation::PALETTE_COLOR || rgb_from_ybr || ybr_jp2;
    if (rgb)
    {
      this->SetPixelType(IOPixelEnum::RGB);
    }
    else
    {
      this->SetPixelType(IOPixelEnum::VECTOR);
    }
  }
  else
  {
    this->SetPixelType(IOPixelEnum::VECTOR);
  }

  m_Dimensions[0] = dims[0];
  m_Dimensions[1] = dims[1];

  double spacing[3];

  // FIXME
  //
  // This is a WORKAROUND for a bug in GDCM -- in
  // ImageHelper::GetSpacingTagFromMediaStorage it was not
  // handling some MediaStorage types
  // so we have to punt here.
  gdcm::MediaStorage ms;

  ms.SetFromFile(f);
  switch (ms)
  {
    case gdcm::MediaStorage::HardcopyGrayscaleImageStorage:
    case gdcm::MediaStorage::GEPrivate3DModelStorage:
    case gdcm::MediaStorage::Philips3D:
    case gdcm::MediaStorage::VideoEndoscopicImageStorage:
    case gdcm::MediaStorage::UltrasoundMultiFrameImageStorage:
    case gdcm::MediaStorage::UltrasoundImageStorage: // ??
    case gdcm::MediaStorage::UltrasoundImageStorageRetired:
    case gdcm::MediaStorage::UltrasoundMultiFrameImageStorageRetired:
    {
      std::vector<double> sp;
      const gdcm::Tag     spacingTag(0x0028, 0x0030);
      if (const gdcm::DataElement & de = ds.GetDataElement(spacingTag); !de.IsEmpty())
      {
        const gdcm::ByteValue * bv = de.GetByteValue();
        assert(bv);
        const size_t numberOfValues = gdcm::VM::GetNumberOfElementsFromArray(bv->GetPointer(), bv->GetLength());
        if (numberOfValues == 1)
        {
          // Isotropic spacing encoded as a single value rather than the usual two.
          const std::string  singleValue(bv->GetPointer(), bv->GetLength());
          std::istringstream iss(singleValue.substr(0, singleValue.find('\\')));
          double             value = 0.0;
          if (!(iss >> value) || value <= 0.0 || !(iss >> std::ws).eof())
          {
            itkExceptionMacro("PixelSpacing (0028,0030) single value '" << singleValue
                                                                        << "' is not a positive number.");
          }
          spacing[0] = value;
          spacing[1] = value;
        }
        else if (numberOfValues == 2)
        {
          std::stringstream                            m_Ss;
          gdcm::Element<gdcm::VR::DS, gdcm::VM::VM1_n> m_El;
          m_Ss.str(std::string(bv->GetPointer(), bv->GetLength()));
          m_El.SetLength(16);
          m_El.Read(m_Ss);
          for (unsigned long i = 0; i < m_El.GetLength(); ++i)
          {
            sp.push_back(m_El.GetValue(i));
          }
          std::swap(sp[0], sp[1]);
          spacing[0] = sp[0];
          spacing[1] = sp[1];
        }
        else
        {
          // Erroneous file CT-MONO2-8-abdo.dcm has PixelSpacing values like
          // [0.2\0\0.200000] (three, one of them empty): VM is not compatible.
          itkExceptionMacro("PixelSpacing (0028,0030) has " << numberOfValues
                                                            << " values; expected 1 (isotropic) or 2.");
        }
      }
      else
      {
        spacing[0] = 1.0;
        spacing[1] = 1.0;
      }
      spacing[2] = 1.0; // punt?
    }
    break;
    default:
    {
      const double * sp = image.GetSpacing();
      spacing[0] = sp[0];
      spacing[1] = sp[1];
      // A 2D dicom slice may not have an explicit interslice provided per
      // file.  interslice distances can be computed after all slices are read.
      // set to non-zero value here to avoid prematurely throwing an exception
      // before the interslice thickness can be computed.
      const auto abs_spacing_2 = std::abs(sp[2]); // Spacing may be negative at this point, will be fixed below
      spacing[2] = (abs_spacing_2 < itk::DefaultImageCoordinateTolerance) ? 1.0 : sp[2];
    }
    break;
  }

  const double * origin = image.GetOrigin();
  for (unsigned int i = 0; i < 3; ++i)
  {
    m_Spacing[i] = spacing[i];
    m_Origin[i] = origin[i];
  }
  if (image.GetNumberOfDimensions() == 3)
  {
    m_Dimensions[2] = dims[2];
  }
  else
  {
    m_Dimensions[2] = 1;
  }

  const double *     dircos = image.GetDirectionCosines();
  vnl_vector<double> rowDirection(3);
  rowDirection[0] = dircos[0];
  rowDirection[1] = dircos[1];
  rowDirection[2] = dircos[2];

  vnl_vector<double> columnDirection(3);
  columnDirection[0] = dircos[3];
  columnDirection[1] = dircos[4];
  columnDirection[2] = dircos[5];

  vnl_vector<double> sliceDirection = vnl_cross_3d(rowDirection, columnDirection);

  // orthogonalize
  sliceDirection.normalize();
  rowDirection = vnl_cross_3d(columnDirection, sliceDirection).normalize();
  columnDirection = vnl_cross_3d(sliceDirection, rowDirection);

  this->SetDirection(0, rowDirection);
  this->SetDirection(1, columnDirection);
  this->SetDirection(2, sliceDirection);

  // Now copying the gdcm dictionary to the itk dictionary:
  MetaDataDictionary & dico = this->GetMetaDataDictionary();

  // in the case of re-use by ImageSeriesReader, clear the dictionary
  // before populating it.
  dico.Clear();

  gdcm::StringFilter sf;
  sf.SetFile(f);
  auto it = ds.Begin();

  // Copy of the header->content
  for (; it != ds.End(); ++it)
  {
    const gdcm::DataElement & ref = *it;
    const gdcm::Tag &         tag = ref.GetTag();
    // Compute VR from the toplevel file, and the currently processed dataset:
    const gdcm::VR vr = gdcm::DataSetHelper::ComputeVR(f, ds, tag);

    // Process binary field and encode them as mime64: only when we do not know
    // of any better
    // representation. VR::US is binary, but user want ASCII representation.
    if (vr & (gdcm::VR::OB | gdcm::VR::OD | gdcm::VR::OF | gdcm::VR::OL | gdcm::VR::OV | gdcm::VR::OW | gdcm::VR::SQ |
              gdcm::VR::UN))
    {
      // itkAssertInDebugAndIgnoreInReleaseMacro( vr & gdcm::VR::VRBINARY );
      /*
       * Old behavior was to skip SQ, Pixel Data element. I decided that it is not safe to mime64
       * VR::UN element. There used to be a bug in gdcm 1.2.0 and VR:UN element.
       */
      if ((m_LoadPrivateTags || tag.IsPublic()) && vr != gdcm::VR::SQ &&
          tag != gdcm::Tag(0x7fe0, 0x0010) /* && vr != gdcm::VR::UN*/)
      {
        const gdcm::ByteValue * bv = ref.GetByteValue();
        if (bv)
        {
          // base64 streams have to be a multiple of 4 bytes in length
          int encodedLengthEstimate = 2 * bv->GetLength();
          encodedLengthEstimate = ((encodedLengthEstimate / 4) + 1) * 4;

          const auto bin = make_unique_for_overwrite<char[]>(encodedLengthEstimate);
          auto       encodedLengthActual =
            static_cast<unsigned int>(itksysBase64_Encode(reinterpret_cast<const unsigned char *>(bv->GetPointer()),
                                                          static_cast<SizeValueType>(bv->GetLength()),
                                                          reinterpret_cast<unsigned char *>(bin.get()),
                                                          0));
          const std::string encodedValue(bin.get(), encodedLengthActual);
          EncapsulateMetaData<std::string>(dico, tag.PrintAsPipeSeparatedString(), encodedValue);
        }
      }
    }
    else /* if ( vr & gdcm::VR::VRASCII ) */
    {
      // Only copying field from the public DICOM dictionary
      if (m_LoadPrivateTags || tag.IsPublic())
      {
        EncapsulateMetaData<std::string>(dico, tag.PrintAsPipeSeparatedString(), sf.ToString(tag));
      }
    }
  }
}

void
GDCMImageIO::ReadImageInformation()
{
  this->InternalReadImageInformation();
}

bool
GDCMImageIO::CanWriteFile(const char * name)
{
  const std::string filename = name;

  if (filename.empty())
  {
    itkDebugMacro("No filename specified.");
    return false;
  }

  return this->HasSupportedWriteExtension(name, false);
}

void
GDCMImageIO::WriteImageInformation()
{}

void
GDCMImageIO::Write(const void * buffer)
{
  // ensure file can be opened for writing, before doing any more work
  std::ofstream outputFileStream;
  // let any exceptions propagate
  this->OpenFileForWriting(outputFileStream, m_FileName);
  outputFileStream.close();

  // global static:
  gdcm::UIDGenerator::SetRoot(m_UIDPrefix.c_str());

  // echo "ITK" | od -b
  gdcm::FileMetaInformation::AppendImplementationClassUID("111.124.113");
  const std::string project_name = std::string("GDCM/ITK ") + itk::Version::GetITKVersion();
  gdcm::FileMetaInformation::SetSourceApplicationEntityTitle(project_name.c_str());

  gdcm::ImageWriter           writer;
  gdcm::FileMetaInformation & fmi = writer.GetFile().GetHeader();
  gdcm::DataSet &             header = writer.GetFile().GetDataSet();
  gdcm::Global &              g = gdcm::Global::GetInstance();
  const gdcm::Dicts &         dicts = g.GetDicts();
  const gdcm::Dict &          pubdict = dicts.GetPublicDict();

  MetaDataDictionary & dict = this->GetMetaDataDictionary();

  auto       itr = dict.Begin();
  const auto end = dict.End();

  gdcm::StringFilter sf;
  sf.SetFile(writer.GetFile());

  std::vector<std::string> problematicKeys;
  while (itr != end)
  {
    std::string         value;
    const std::string & key = itr->first; // Needed for bcc32
    ExposeMetaData<std::string>(dict, key, value);

    // Convert DICOM name to DICOM (group,element). Corner case
    // currently ignored, same tag appears twice in the dictionary
    // once with comma separator and once with pipe. The last one
    // encountered is the one used to set the tag value.
    gdcm::Tag  tag;
    const bool b = tag.ReadFromPipeSeparatedString(key.c_str()) || tag.ReadFromCommaSeparatedString(key.c_str());

    // Anything that has been changed in the MetaData Dict will be pushed
    // into the DICOM header:
    if (b /*tag != gdcm::Tag(0xffff,0xffff)*/ /*dictEntry*/)
    {
      const gdcm::DictEntry & dictEntry = pubdict.GetDictEntry(tag);
      const gdcm::VR::VRType  vrtype = dictEntry.GetVR();
      if (vrtype == gdcm::VR::INVALID)
      {
        // The (group,element) parsed cleanly but is not in GDCM's public
        // dictionary (private vendor tag, custom tag, or typo).  Calling
        // gdcm::StringFilter::FromString with VR::INVALID falls through
        // to its switch default and hits gdcm_assert(0), terminating the
        // process.  Surface the key via the existing problematicKeys
        // warning channel and skip writing this tag.
        problematicKeys.push_back(key);
      }
      else if (vrtype == gdcm::VR::SQ)
      {
        // How did we reach here ?
      }
      else if (vrtype &
               (gdcm::VR::OB | gdcm::VR::OD | gdcm::VR::OF | gdcm::VR::OL | gdcm::VR::OV | gdcm::VR::OW | gdcm::VR::UN))
      {
        // Custom VR::VRBINARY
        // convert value from Base64
        const auto bin = make_unique_for_overwrite<uint8_t[]>(value.size());
        auto       decodedLengthActual =
          static_cast<unsigned int>(itksysBase64_Decode(reinterpret_cast<const unsigned char *>(value.c_str()),
                                                        static_cast<SizeValueType>(0),
                                                        static_cast<unsigned char *>(bin.get()),
                                                        static_cast<SizeValueType>(value.size())));
        if (/*tag.GetGroup() != 0 ||*/ tag.GetElement() != 0) // ?
        {
          gdcm::DataElement de(tag);
          de.SetByteValue(reinterpret_cast<char *>(bin.get()), decodedLengthActual);
          de.SetVR(dictEntry.GetVR());
          if (tag.GetGroup() == 0x2)
          {
            fmi.Insert(de);
          }
          else
          {
            header.Insert(de);
          }
        }
      }
      else // VRASCII
      {
        // TODO, should we keep:
        // (0028,0106) US/SS 0                                        #2, 1
        // SmallestImagePixelValue
        // (0028,0107) US/SS 4095                                     #2, 1
        // LargestImagePixelValue
        if (!tag.IsGroupLength()) // Get rid of group length, they are not
                                  // useful
        {
          gdcm::DataElement de(tag);
          if (dictEntry.GetVR().IsVRFile())
          {
            de.SetVR(dictEntry.GetVR());
          }
          // Even padding string with space. If string is not even, SetByteValue() will
          // pad it with '\0' which is not what is expected except for VR::UI
          // (see standard section 6.2).
          if (vrtype & (gdcm::VR::UI))
          {
            const std::string si = sf.FromString(tag, value.c_str(), value.size());
            de.SetByteValue(si.c_str(), static_cast<uint32_t>(si.size()));
          }
          else
          {
            const gdcm::String<> si = sf.FromString(tag, value.c_str(), value.size());
            de.SetByteValue(si.c_str(), static_cast<uint32_t>(si.size()));
          }
          if (tag.GetGroup() == 0x2)
          {
            fmi.Insert(de);
          }
          else
          {
            header.Insert(de); // value, tag.GetGroup(), tag.GetElement());
          }
        }
      }
    }
    else
    {
      // This is not a DICOM entry, then check if it is one of the
      // ITK standard ones
      if (key == ITK_NumberOfDimensions)
      {
        unsigned int numberOfDimensions = 0;
        ExposeMetaData<unsigned int>(dict, key, numberOfDimensions);
        m_GlobalNumberOfDimensions = numberOfDimensions;
        m_Origin.resize(m_GlobalNumberOfDimensions);
        m_Spacing.resize(m_GlobalNumberOfDimensions);
        m_Direction.resize(m_GlobalNumberOfDimensions);
        for (unsigned int i = 0; i < m_GlobalNumberOfDimensions; ++i)
        {
          m_Direction[i].resize(m_GlobalNumberOfDimensions);
        }
      }
      else if (key == ITK_Origin)
      {
        using DoubleArrayType = Array<double>;
        DoubleArrayType originArray(3);
        ExposeMetaData<DoubleArrayType>(dict, key, originArray);
        m_Origin.resize(3);
        m_Origin[0] = originArray[0];
        m_Origin[1] = originArray[1];
        m_Origin[2] = originArray[2];
      }
      else if (key == ITK_Spacing)
      {
        using DoubleArrayType = Array<double>;
        DoubleArrayType spacingArray(3);
        ExposeMetaData<DoubleArrayType>(dict, key, spacingArray);
        m_Spacing.resize(3);
        m_Spacing[0] = spacingArray[0];
        m_Spacing[1] = spacingArray[1];
        m_Spacing[2] = spacingArray[2];
      }
      else if (key == ITK_ZDirection)
      {
        using DoubleMatrixType = Matrix<double>;
        DoubleMatrixType directionMatrix;
        ExposeMetaData<DoubleMatrixType>(dict, key, directionMatrix);
        for (int i = 0; i < 3; ++i)
        {
          for (int j = 0; j < 3; ++j)
          {
            m_Direction[i][j] = directionMatrix[i][j];
          }
        }
      }
      else
      {
        problematicKeys.push_back(key);
      }
    }

    ++itr;
  }

  if (!problematicKeys.empty())
  {
    itkWarningMacro("ignoring non-DICOM and non-ITK standard keys = "
                    << problematicKeys[0] +
                         std::accumulate(problematicKeys.begin() + 1, problematicKeys.end(), std::string(", ")));
  }
  const gdcm::SmartPointer<gdcm::Image> simage = new gdcm::Image;
  gdcm::Image &                         image = *simage;
  image.SetNumberOfDimensions(2); // good default
  image.SetDimension(0, static_cast<unsigned int>(m_Dimensions[0]));
  image.SetDimension(1, static_cast<unsigned int>(m_Dimensions[1]));
  // image.SetDimension(2, m_Dimensions[2] );
  image.SetSpacing(0, m_Spacing[0]);
  image.SetSpacing(1, m_Spacing[1]);
  if (m_Spacing.size() > 2)
  {
    image.SetSpacing(2, m_Spacing[2]);
  }
  // Set the origin (image position patient)
  // If the meta dictionary contains the tag "0020 0032", use it
  std::string tempString;
  const bool  hasIPP = ExposeMetaData<std::string>(dict, "0020|0032", tempString);
  if (hasIPP)
  {
    double origin3D[3];
    // save and reset old locale
    const std::locale currentLocale = std::locale::global(std::locale::classic());
    sscanf(tempString.c_str(), "%lf\\%lf\\%lf", &(origin3D[0]), &(origin3D[1]), &(origin3D[2]));
    // reset locale
    std::locale::global(currentLocale);
    image.SetOrigin(0, origin3D[0]);
    image.SetOrigin(1, origin3D[1]);
    image.SetOrigin(2, origin3D[2]);
  }
  else
  {
    image.SetOrigin(0, m_Origin[0]);
    image.SetOrigin(1, m_Origin[1]);
    if (m_Origin.size() == 3)
    {
      image.SetOrigin(2, m_Origin[2]);
    }
    else
    {
      image.SetOrigin(2, 0);
    }
  }
  if (m_NumberOfDimensions > 2 && m_Dimensions[2] != 1)
  {
    // resize num of dim to 3:
    image.SetNumberOfDimensions(3);
    image.SetDimension(2, static_cast<unsigned int>(m_Dimensions[2]));
  }

  // Do the direction now:
  // if the meta dictionary contains the tag "0020 0037", use it
  const bool hasIOP = ExposeMetaData<std::string>(dict, "0020|0037", tempString);
  if (hasIOP)
  {
    double directions[6];
    // save and reset old locale
    const std::locale currentLocale = std::locale::global(std::locale::classic());
    sscanf(tempString.c_str(),
           R"(%lf\%lf\%lf\%lf\%lf\%lf)",
           &(directions[0]),
           &(directions[1]),
           &(directions[2]),
           &(directions[3]),
           &(directions[4]),
           &(directions[5]));
    // reset locale
    std::locale::global(currentLocale);
    image.SetDirectionCosines(0, directions[0]);
    image.SetDirectionCosines(1, directions[1]);
    image.SetDirectionCosines(2, directions[2]);
    image.SetDirectionCosines(3, directions[3]);
    image.SetDirectionCosines(4, directions[4]);
    image.SetDirectionCosines(5, directions[5]);
  }
  else
  {
    image.SetDirectionCosines(0, m_Direction[0][0]);
    image.SetDirectionCosines(1, m_Direction[0][1]);
    if (m_Direction.size() == 3)
    {
      image.SetDirectionCosines(2, m_Direction[0][2]);
    }
    else
    {
      image.SetDirectionCosines(2, 0);
    }
    image.SetDirectionCosines(3, m_Direction[1][0]);
    image.SetDirectionCosines(4, m_Direction[1][1]);
    if (m_Direction.size() == 3)
    {
      image.SetDirectionCosines(5, m_Direction[1][2]);
    }
    else
    {
      image.SetDirectionCosines(5, 0);
    }
  }
  const gdcm::DirectionCosines gdcmDirection(image.GetDirectionCosines());
  if (!gdcmDirection.IsValid())
  {
    itkExceptionStringMacro("Invalid direction cosines, non-orthogonal or unit length.");
  }

  // reset any previous value:
  m_RescaleSlope = 1.0;
  m_RescaleIntercept = 0.0;

  // Get user defined rescale slope/intercept
  std::string rescaleintercept;
  ExposeMetaData<std::string>(dict, "0028|1052", rescaleintercept);
  std::string rescaleslope;
  ExposeMetaData<std::string>(dict, "0028|1053", rescaleslope);
  if (!rescaleintercept.empty() && !rescaleslope.empty())
  {
    std::stringstream sstr1;
    sstr1 << rescaleintercept;
    if (!(sstr1 >> m_RescaleIntercept))
    {
      itkExceptionMacro("Problem reading RescaleIntercept: " << rescaleintercept);
    }
    std::stringstream sstr2;
    sstr2 << rescaleslope;
    if (!(sstr2 >> m_RescaleSlope))
    {
      itkExceptionMacro("Problem reading RescaleSlope: " << rescaleslope);
    }
    // header->InsertValEntry( "US", 0x0028, 0x1054 ); // Rescale Type
  }
  else if (!rescaleintercept.empty() || !rescaleslope.empty()) // xor
  {
    itkExceptionStringMacro("Both RescaleSlope & RescaleIntercept need to be present");
  }

  // Handle the bitDepth:
  std::string bitsAllocated;
  std::string bitsStored;
  std::string highBit;
  std::string pixelRep;
  // Get user defined bit representation:
  ExposeMetaData<std::string>(dict, "0028|0100", bitsAllocated);
  ExposeMetaData<std::string>(dict, "0028|0101", bitsStored);
  ExposeMetaData<std::string>(dict, "0028|0102", highBit);
  ExposeMetaData<std::string>(dict, "0028|0103", pixelRep);

  gdcm::PixelFormat pixeltype = gdcm::PixelFormat::UNKNOWN;
  switch (this->GetComponentType())
  {
    case IOComponentEnum::SCHAR:
      pixeltype = gdcm::PixelFormat::INT8;
      break;
    case IOComponentEnum::UCHAR:
      pixeltype = gdcm::PixelFormat::UINT8;
      break;
    case IOComponentEnum::SHORT:
      pixeltype = gdcm::PixelFormat::INT16;
      break;
    case IOComponentEnum::USHORT:
      pixeltype = gdcm::PixelFormat::UINT16;
      break;
    case IOComponentEnum::INT:
      pixeltype = gdcm::PixelFormat::INT32;
      break;
    case IOComponentEnum::UINT:
      pixeltype = gdcm::PixelFormat::UINT32;
      break;
    case IOComponentEnum::FLOAT:
      pixeltype = gdcm::PixelFormat::FLOAT32;
      break;
    case IOComponentEnum::DOUBLE:
      pixeltype = gdcm::PixelFormat::FLOAT64;
      break;
    default:
      itkExceptionStringMacro("DICOM does not support this component type");
  }
  itkAssertInDebugAndIgnoreInReleaseMacro(pixeltype != gdcm::PixelFormat::UNKNOWN);
  gdcm::PhotometricInterpretation pi;
  if (this->GetNumberOfComponents() == 1)
  {
    pi = gdcm::PhotometricInterpretation::MONOCHROME2;
  }
  else if (this->GetNumberOfComponents() == 3)
  {
    pi = gdcm::PhotometricInterpretation::RGB;
    // (0028,0006) US 0                                        #2, 1
    // PlanarConfiguration
  }
  else
  {
    itkExceptionStringMacro("DICOM does not support this component type");
  }
  pixeltype.SetSamplesPerPixel(static_cast<short unsigned int>(this->GetNumberOfComponents()));

  // Compute the outpixeltype
  gdcm::PixelFormat outpixeltype = gdcm::PixelFormat::UNKNOWN;
  if (pixeltype == gdcm::PixelFormat::FLOAT32 || pixeltype == gdcm::PixelFormat::FLOAT64)
  {
    if (!bitsAllocated.empty() && !bitsStored.empty() && !highBit.empty() && !pixelRep.empty())
    {
      outpixeltype.SetBitsAllocated(
        static_cast<unsigned short>(itk::StringToInt32(bitsAllocated, "DICOM (0028,0100) Bits Allocated")));
      outpixeltype.SetBitsStored(
        static_cast<unsigned short>(itk::StringToInt32(bitsStored, "DICOM (0028,0101) Bits Stored")));
      outpixeltype.SetHighBit(static_cast<unsigned short>(itk::StringToInt32(highBit, "DICOM (0028,0102) High Bit")));
      outpixeltype.SetPixelRepresentation(
        static_cast<unsigned short>(itk::StringToInt32(pixelRep, "DICOM (0028,0103) Pixel Representation")));
      if (this->GetNumberOfComponents() != 1)
      {
        itkExceptionStringMacro("Sorry Dave I can't do that");
      }
      itkAssertInDebugAndIgnoreInReleaseMacro(outpixeltype != gdcm::PixelFormat::UNKNOWN);
    }
    else
    {
      itkExceptionStringMacro("A Floating point buffer was passed but the stored pixel type was not specified.This is "
                              "currently not supported");
    }
  }
  else if (this->GetInternalComponentType() != IOComponentEnum::UNKNOWNCOMPONENTTYPE)
  {
    const IOComponentEnum internalComponentType = this->GetInternalComponentType();
    switch (internalComponentType)
    {
      //
      //  This set of conversions deal with less cases than the conversion from
      //  gdcm::PixelFormat to itk::ImageIOBase, because the INT12 and INT16
      //  types map both to SHORT, and because the FLOAT32 and FLOAT64 have
      //  already been taken care of. The float case use an Integer internal
      //  storage, and specifies the precision desired for it.
      //
      case IOComponentEnum::SCHAR:
        outpixeltype = gdcm::PixelFormat::INT8;
        break;
      case IOComponentEnum::UCHAR:
        outpixeltype = gdcm::PixelFormat::UINT8;
        break;
      case IOComponentEnum::SHORT:
        outpixeltype = gdcm::PixelFormat::INT16;
        break;
      case IOComponentEnum::USHORT:
        outpixeltype = gdcm::PixelFormat::UINT16;
        break;
      case IOComponentEnum::INT:
        outpixeltype = gdcm::PixelFormat::INT32;
        break;
      case IOComponentEnum::UINT:
        outpixeltype = gdcm::PixelFormat::UINT32;
        break;
      default:
        itkExceptionStringMacro("DICOM does not support this component type");
    }
  }

  image.SetPhotometricInterpretation(pi);
  if (outpixeltype != gdcm::PixelFormat::UNKNOWN)
  {
    image.SetPixelFormat(outpixeltype);
  }
  else
  {
    outpixeltype = pixeltype;
    image.SetPixelFormat(pixeltype);
  }
  const SizeValueType len = image.GetBufferLength();

  const size_t numberOfBytes = this->GetImageSizeInBytes();

  gdcm::DataElement pixeldata(gdcm::Tag(0x7fe0, 0x0010));
  // Handle rescaler here:
  // Whenever shift / scale is needed... do it !
  if (m_RescaleIntercept != 0.0 || m_RescaleSlope != 1.0 || outpixeltype != pixeltype)
  {
    double rescaleIntercept = m_RescaleIntercept;
    if (m_RescaleIntercept == 0.0 && outpixeltype != pixeltype)
    {
      // force type conversion when outputpixeltype != pixeltype
      rescaleIntercept = -0.0;
    }
    gdcm::Rescaler ir;
    ir.SetIntercept(rescaleIntercept);
    ir.SetSlope(m_RescaleSlope);
    ir.SetPixelFormat(pixeltype);

    // Workaround because SetUseTargetPixelType does not apply to
    // InverseRescale
    const auto   minValue = static_cast<double>(outpixeltype.GetMin());
    const auto   maxValue = static_cast<double>(outpixeltype.GetMax());
    const double minValueMapped = minValue * m_RescaleSlope + m_RescaleIntercept;
    const double maxValueMapped = maxValue * m_RescaleSlope + m_RescaleIntercept;
    ir.SetMinMaxForPixelType(minValueMapped, maxValueMapped);

    image.SetIntercept(m_RescaleIntercept);
    image.SetSlope(m_RescaleSlope);
    const auto   copyBuffer = make_unique_for_overwrite<char[]>(len);
    const auto * inputBuffer = static_cast<const char *>(buffer);
    ir.InverseRescale(copyBuffer.get(), inputBuffer, numberOfBytes);
    pixeldata.SetByteValue(copyBuffer.get(), static_cast<uint32_t>(len));
  }
  else
  {
    itkAssertInDebugAndIgnoreInReleaseMacro(len == numberOfBytes);
    // only do a straight copy:
    const auto * inputBuffer = static_cast<const char *>(buffer);
    pixeldata.SetByteValue(inputBuffer, static_cast<unsigned int>(numberOfBytes));
  }
  image.SetDataElement(pixeldata);

  // Handle compression here:
  // If user ask to use compression:
  if (m_UseCompression)
  {
    gdcm::ImageChangeTransferSyntax change;
    if (m_CompressionType == CompressionEnum::JPEG)
    {
      change.SetTransferSyntax(gdcm::TransferSyntax::JPEGLosslessProcess14_1);
    }
    else if (m_CompressionType == CompressionEnum::JPEG2000)
    {
      change.SetTransferSyntax(gdcm::TransferSyntax::JPEG2000Lossless);
    }
    else
    {
      itkExceptionStringMacro("Unknown compression type");
    }
    change.SetInput(image);
    const bool b = change.Change();
    if (!b)
    {
      itkExceptionStringMacro("Could not change the Transfer Syntax for Compression");
    }
    writer.SetImage(change.GetOutput());
  }
  else
  {
    writer.SetImage(image);
  }

  if (!m_KeepOriginalUID)
  {
    // UID generation part:
    // We only create *ONE* Study/Series.Frame of Reference Instance UID
    if (m_StudyInstanceUID.empty())
    {
      // As long as user maintain there gdcmIO they will keep the same
      // Study/Series instance UID.
      gdcm::UIDGenerator uid;
      m_StudyInstanceUID = uid.Generate();
      m_SeriesInstanceUID = uid.Generate();
      m_FrameOfReferenceInstanceUID = uid.Generate();
    }
    // std::string uid = uid.Generate();
    const char * studyuid = m_StudyInstanceUID.c_str();
    {
      gdcm::DataElement de(gdcm::Tag(0x0020, 0x000d)); // Study
      de.SetByteValue(studyuid, static_cast<unsigned int>(strlen(studyuid)));
      de.SetVR(gdcm::Attribute<0x0020, 0x000d>::GetVR());
      header.Replace(de);
    }
    const char * seriesuid = m_SeriesInstanceUID.c_str();
    {
      gdcm::DataElement de(gdcm::Tag(0x0020, 0x000e)); // Series
      de.SetByteValue(seriesuid, static_cast<unsigned int>(strlen(seriesuid)));
      de.SetVR(gdcm::Attribute<0x0020, 0x000e>::GetVR());
      header.Replace(de);
    }
    const char * frameofreferenceuid = m_FrameOfReferenceInstanceUID.c_str();
    {
      gdcm::DataElement de(gdcm::Tag(0x0020, 0x0052)); // Frame of Reference
      de.SetByteValue(frameofreferenceuid, static_cast<unsigned int>(strlen(frameofreferenceuid)));
      de.SetVR(gdcm::Attribute<0x0020, 0x0052>::GetVR());
      header.Replace(de);
    }
  }

  if (image.GetTransferSyntax() != gdcm::TransferSyntax::ImplicitVRLittleEndian)
  {
    gdcm::FileExplicitFilter fef;
    // fef.SetChangePrivateTags( true );
    fef.SetFile(writer.GetFile());
    if (!fef.Change())
    {
      itkExceptionStringMacro("Failed to change to Explicit Transfer Syntax");
    }
  }

  writer.SetFileName(m_FileName.c_str());
  if (!writer.Write())
  {
    itkExceptionStringMacro("DICOM does not support this component type");
  }
}

bool
GDCMImageIO::GetValueFromTag(const std::string & tag, std::string & value)
{
  const MetaDataDictionary & dict = this->GetMetaDataDictionary();

  std::string tag_lower = tag;
  std::transform(tag_lower.begin(), tag_lower.end(), tag_lower.begin(), static_cast<int (*)(int)>(::tolower));

  return ExposeMetaData<std::string>(dict, tag_lower, value);
}

void
GDCMImageIO::ApplyGlobalConfiguration()
{
  gdcm::ImageHelper::SetForceRescaleInterceptSlope(true);
// Only available in newer versions
#if (!defined(ITK_USE_SYSTEM_GDCM) ||                                                    \
     ((GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION == 0 && GDCM_BUILD_VERSION > 23) || \
      (GDCM_MAJOR_VERSION == 3 && GDCM_MINOR_VERSION > 0) || GDCM_MAJOR_VERSION > 3))
  // Secondary capture image orientation patient and image position patient support
  gdcm::ImageHelper::SetSecondaryCaptureImagePlaneModule(true);
#endif
}

bool
GDCMImageIO::GetLabelFromTag(const std::string & tag, std::string & labelId)
{
  gdcm::Tag t;
  if (t.ReadFromPipeSeparatedString(tag.c_str()) && t.IsPublic())
  {
    const gdcm::Global &    g = gdcm::Global::GetInstance();
    const gdcm::Dicts &     dicts = g.GetDicts();
    const gdcm::DictEntry & entry = dicts.GetDictEntry(t);
    labelId = entry.GetName();
    return true;
  }
  return false;
}

void
GDCMImageIO::InternalSetCompressor(const std::string & _compressor)
{

  if (_compressor.empty() || _compressor == "JPEG2000")
  {
    m_CompressionType = CompressionEnum::JPEG2000;
  }
  else if (_compressor == "JPEG")
  {
    m_CompressionType = CompressionEnum::JPEG;
  }
  else
  {
    this->Superclass::InternalSetCompressor(_compressor);
  }
}

void
GDCMImageIO::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);

  os << indent << "RescaleSlope: " << m_RescaleSlope << std::endl;
  os << indent << "RescaleIntercept: " << m_RescaleIntercept << std::endl;
  os << indent << "UIDPrefix: " << m_UIDPrefix << std::endl;
  os << indent << "StudyInstanceUID: " << m_StudyInstanceUID << std::endl;
  os << indent << "SeriesInstanceUID: " << m_SeriesInstanceUID << std::endl;
  os << indent << "FrameOfReferenceInstanceUID: " << m_FrameOfReferenceInstanceUID << std::endl;
  itkPrintSelfBooleanMacro(KeepOriginalUID);
  itkPrintSelfBooleanMacro(LoadPrivateTags);
  itkPrintSelfBooleanMacro(ReadYBRtoRGB);

  os << indent << "GlobalNumberOfDimensions: " << m_GlobalNumberOfDimensions << std::endl;
  os << indent << "CompressionType: " << m_CompressionType << std::endl;
  itkPrintSelfBooleanMacro(SingleBit);
  os << indent << "SingleBitForegroundValue: " << static_cast<unsigned int>(m_SingleBitForegroundValue) << std::endl;
  os << indent << "InternalComponentType: " << m_InternalComponentType << std::endl;
}

std::ostream &
operator<<(std::ostream & out, const GDCMImageIOEnums::Compression value)
{
  return out << [value] {
    switch (value)
    {
      case GDCMImageIOEnums::Compression::JPEG:
        return "itk::GDCMImageIOEnums::Compression::JPEG";
      case GDCMImageIOEnums::Compression::JPEG2000:
        return "itk::GDCMImageIOEnums::Compression::JPEG2000";
      case GDCMImageIOEnums::Compression::JPEGLS:
        return "itk::GDCMImageIOEnums::Compression::JPEGLS";
      case GDCMImageIOEnums::Compression::RLE:
        return "itk::GDCMImageIOEnums::Compression::RLE";
      case GDCMImageIOEnums::Compression::HTJ2K:
        return "itk::GDCMImageIOEnums::Compression::HTJ2K";
      default:
        return "INVALID VALUE FOR itk::GDCMImageIOEnums::Compression";
    }
  }();
}
} // end namespace itk
