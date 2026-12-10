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

#include "itkGDCMSeriesFileNames.h"
#include "itksys/SystemTools.hxx"
#include "itkNumberToString.h"
#include "itkPrintHelper.h"
// gdcm::PrivateTag has a user-provided copy assignment but an implicit copy constructor.
#if defined(__clang__) && defined(__has_warning)
#  if __has_warning("-Wdeprecated-copy-with-user-provided-copy")
#    define ITK_GDCM_SUPPRESS ITK_PRAGMA(clang diagnostic ignored "-Wdeprecated-copy-with-user-provided-copy")
#  endif
#elif defined(__GNUC__) && __GNUC__ >= 9
#  define ITK_GDCM_SUPPRESS ITK_PRAGMA(GCC diagnostic ignored "-Wdeprecated-copy")
#endif
#ifndef ITK_GDCM_SUPPRESS
#  define ITK_GDCM_SUPPRESS
#endif
ITK_CLANG_PRAGMA_PUSH
ITK_GCC_PRAGMA_PUSH
ITK_GDCM_SUPPRESS
#include "gdcmDataSetHelper.h"
#include "gdcmDirectory.h"
#include "gdcmElement.h"
#include "gdcmReader.h"
#include "gdcmScanner.h"
#include "gdcmStringFilter.h"
#include "gdcmIPPSorter.h"
#include "gdcmTag.h"
#include "gdcmDirectionCosines.h"
ITK_GCC_PRAGMA_POP
ITK_CLANG_PRAGMA_POP
#undef ITK_GDCM_SUPPRESS
#include <algorithm>
#include <array>
#include <cctype>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <vector>

namespace itk
{

namespace
{
// Default series-detail tags, matching
// gdcm::SerieHelper::CreateDefaultUniqueSeriesIdentifier.
constexpr std::pair<unsigned short, unsigned short> DefaultDetailTags[] = {
  { 0x0020, 0x0011 }, // Series Number
  { 0x0018, 0x0024 }, // Sequence Name
  { 0x0018, 0x0050 }, // Slice Thickness
  { 0x0028, 0x0010 }, // Rows
  { 0x0028, 0x0011 }, // Columns
};

// Largest accepted 1 - cos(angle) between a slice's unit row or column cosine
// and the first slice's: about 0.08 degrees.
constexpr double OrientationTolerance = 1e-6;
// IPPSorter compares unnormalized normals; after OrientationsAgree, this only
// absorbs their length error.
constexpr double UnnormalizedNormalTolerance = 1e-3;

// Keeps '.' and ASCII letters and digits other than 'x'; every other byte becomes "x" plus two hex digits.
std::string
EscapeIdentifierValue(const std::string & value)
{
  constexpr char hexDigits[] = "0123456789abcdef";
  std::string    escaped;
  for (const char c : value)
  {
    const auto byte = static_cast<unsigned char>(c);
    const bool keep =
      c == '.' || (c != 'x' && ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')));
    if (keep)
    {
      escaped += c;
      continue;
    }
    escaped += 'x';
    escaped += hexDigits[byte >> 4];
    escaped += hexDigits[byte & 0xF];
  }
  return escaped;
}

// PS3.5 6.2: trailing spaces are insignificant in every string VR, leading spaces in all but ST, LT, UT, and UC.
std::string
TrimStringValues(const std::string & value, bool keepLeadingSpaces)
{
  std::string            trimmed;
  std::string::size_type start = 0;
  while (true)
  {
    const std::string::size_type end = value.find('\\', start);
    std::string                  part = value.substr(start, end == std::string::npos ? std::string::npos : end - start);
    part.erase(part.find_last_not_of(' ') + 1);
    if (!keepLeadingSpaces)
    {
      part.erase(0, part.find_first_not_of(' '));
    }
    trimmed += part;
    if (end == std::string::npos)
    {
      return trimmed;
    }
    trimmed += '\\';
    start = end + 1;
  }
}

template <long long TVR>
std::string
FloatingPointValues(const gdcm::DataElement & dataElement)
{
  gdcm::Element<TVR, gdcm::VM::VM1_n> element;
  element.Set(dataElement.GetValue());
  std::string values;
  for (unsigned int i = 0; i < element.GetLength(); ++i)
  {
    if (i > 0)
    {
      values += '\\';
    }
    values += ConvertNumberToString(element.GetValue(i));
  }
  return values;
}

// gdcm::StringFilter prints floating-point values with six significant digits; print them exactly instead.
std::string
RestrictionValue(const gdcm::File & file, const gdcm::Tag & tag)
{
  const gdcm::DataSet & dataSet = file.GetDataSet();
  if (!dataSet.FindDataElement(tag))
  {
    return {};
  }
  const gdcm::DataElement & dataElement = dataSet.GetDataElement(tag);
  if (dataElement.IsEmpty() || dataElement.GetByteValue() == nullptr)
  {
    return {};
  }
  gdcm::VR vr = dataElement.GetVR();
  if (vr == gdcm::VR::INVALID || vr == gdcm::VR::UN || vr.IsDual())
  {
    vr = gdcm::DataSetHelper::ComputeVR(file, dataSet, tag);
  }
  switch (vr)
  {
    case gdcm::VR::FL:
      return FloatingPointValues<gdcm::VR::FL>(dataElement);
    case gdcm::VR::FD:
      return FloatingPointValues<gdcm::VR::FD>(dataElement);
    case gdcm::VR::OF:
      return FloatingPointValues<gdcm::VR::OF>(dataElement);
    default:
      break;
  }
  gdcm::StringFilter filter;
  filter.SetFile(file);
  const std::string value = filter.ToString(tag);
  if (!gdcm::VR::IsASCII(vr))
  {
    return value;
  }
  const bool keepLeadingSpaces = vr == gdcm::VR::ST || vr == gdcm::VR::LT || vr == gdcm::VR::UT || vr == gdcm::VR::UC;
  return TrimStringValues(value, keepLeadingSpaces);
}

bool
OrientationsAgree(const std::vector<std::string> & files)
{
  const gdcm::Tag iop(0x0020, 0x0037);
  gdcm::Scanner   scanner;
  scanner.AddTag(iop);
  if (!scanner.Scan(files))
  {
    return false;
  }
  // gdcm::DirectionCosines has a user-declared destructor, so copying it is deprecated.
  std::optional<std::array<double, 6>> reference;
  for (const std::string & fileName : files)
  {
    gdcm::DirectionCosines cosines;
    const char *           value = scanner.GetValue(fileName.c_str(), iop);
    if (value == nullptr || !cosines.SetFromString(value) || !cosines.IsValid())
    {
      return false;
    }
    cosines.Normalize();
    const double * current = cosines;
    if (!reference)
    {
      reference.emplace();
      std::copy_n(current, reference->size(), reference->begin());
      continue;
    }
    const double * first = reference->data();
    if (1.0 - gdcm::DirectionCosines::Dot(current, first) > OrientationTolerance ||
        1.0 - gdcm::DirectionCosines::Dot(current + 3, first + 3) > OrientationTolerance)
    {
      return false;
    }
  }
  return true;
}

bool
SortByPosition(std::vector<std::string> & files, double directionCosinesTolerance)
{
  gdcm::IPPSorter sorter;
  sorter.SetComputeZSpacing(false);
  sorter.SetDirectionCosinesTolerance(directionCosinesTolerance);
  if (!sorter.Sort(files))
  {
    return false;
  }
  files = sorter.GetFilenames();
  return true;
}
} // namespace

GDCMSeriesFileNames::GDCMSeriesFileNames() = default;

GDCMSeriesFileNames::~GDCMSeriesFileNames() = default;


void
GDCMSeriesFileNames::SetInputDirectory(const char * name)
{
  if (!name)
  {
    itkExceptionStringMacro("SetInputDirectory() received a nullptr string");
  }
  const std::string fname = name;
  this->SetInputDirectory(fname);
}

void
GDCMSeriesFileNames::AddSeriesRestriction(const std::string & tag)
{
  // Parse a "group|element" tag (hex) and add it to the series-identifier
  // criteria so it sub-refines a SeriesInstanceUID into multiple series, as
  // documented and as used by the ITK examples (e.g. "0008|0021").
  const std::string::size_type bar = tag.find('|');
  if (bar == std::string::npos)
  {
    itkWarningMacro("Ignoring malformed series restriction tag '" << tag << "' (expected \"group|element\")");
    return;
  }
  try
  {
    const auto group = static_cast<unsigned short>(std::stoul(tag.substr(0, bar), nullptr, 16));
    const auto element = static_cast<unsigned short>(std::stoul(tag.substr(bar + 1), nullptr, 16));
    m_UserRefineTags.emplace_back(group, element);
  }
  catch (const std::exception &)
  {
    itkWarningMacro("Ignoring malformed series restriction tag '" << tag << "' (expected hex \"group|element\")");
    return;
  }
  this->Modified();
}

void
GDCMSeriesFileNames::SetInputDirectory(const std::string & name)
{
  if (name.empty())
  {
    itkWarningMacro("You need to specify a directory where the DICOM files are located");
    return;
  }
  if (m_InputDirectory == name)
  {
    return;
  }
  if (!itksys::SystemTools::FileIsDirectory(name.c_str()))
  {
    itkWarningMacro(<< name << " is not a directory");
    return;
  }
  m_InputDirectory = name;
  this->Modified();
}

void
GDCMSeriesFileNames::BuildSeriesMap()
{
  // Reuse the previous parse unless the object has been modified since.
  if (m_CacheBuildTime.GetMTime() > this->GetMTime())
  {
    return;
  }
  m_SeriesUIDs.clear();
  m_SeriesFiles.clear();
  m_InstanceNumbers.clear();
  m_DidUseAmbiguousOrdering = false;

  if (m_InputDirectory.empty())
  {
    return;
  }

  gdcm::Directory dir;
  dir.Load(m_InputDirectory, m_Recursive);
  const gdcm::Directory::FilenamesType & filenames = dir.GetFilenames();
  if (filenames.empty())
  {
    return;
  }

  std::vector<gdcm::Tag> detailTags;
  std::vector<gdcm::Tag> restrictionTags;
  if (m_UseSeriesDetails)
  {
    for (const auto & [group, element] : DefaultDetailTags)
    {
      detailTags.emplace_back(group, element);
    }
    for (const auto & [group, element] : m_UserRefineTags)
    {
      restrictionTags.emplace_back(group, element);
    }
  }

  const gdcm::Tag seriesUID(0x0020, 0x000e);
  const gdcm::Tag instanceNumber(0x0020, 0x0013);
  const gdcm::Tag rows(0x0028, 0x0010);
  gdcm::Scanner   scanner;
  scanner.AddTag(seriesUID);
  scanner.AddTag(instanceNumber);
  scanner.AddTag(rows);
  for (const gdcm::Tag & tag : detailTags)
  {
    scanner.AddTag(tag);
  }
  // gdcm::Scanner drops private tags and rounds floating-point values, so read restrictions from each file.
  std::set<gdcm::Tag> fileTags;
  for (const gdcm::Tag & tag : restrictionTags)
  {
    fileTags.insert(tag);
    if (tag.IsPrivate() && !tag.IsPrivateCreator())
    {
      // The private creator gives the element's VR in implicit VR files.
      fileTags.insert(tag.GetPrivateCreator());
    }
  }
  if (!scanner.Scan(filenames))
  {
    itkWarningMacro("Failed to scan DICOM tags in " << m_InputDirectory);
    return;
  }

  auto readRestrictionValues = [&fileTags, &restrictionTags](const char * fn) {
    std::vector<std::string> values(restrictionTags.size());
    if (fileTags.empty())
    {
      return values;
    }
    gdcm::Reader reader;
    reader.SetFileName(fn);
    if (!reader.ReadSelectedTags(fileTags))
    {
      return values;
    }
    for (size_t i = 0; i < restrictionTags.size(); ++i)
    {
      values[i] = EscapeIdentifierValue(RestrictionValue(reader.GetFile(), restrictionTags[i]));
    }
    return values;
  };

  // Build the unique series identifier per file, replicating
  // gdcm::SerieHelper::CreateUniqueSeriesIdentifier.
  auto makeIdentifier = [&](const char * fn) -> std::string {
    const char *      uidValue = scanner.GetValue(fn, seriesUID);
    std::string       id = (uidValue != nullptr) ? uidValue : "";
    const std::string uid = id;
    auto              append = [&id, &uid](const std::string & s) {
      if (id == uid && !s.empty())
      {
        id += '.';
      }
      id += s;
    };
    for (const gdcm::Tag & tag : detailTags)
    {
      const char * value = scanner.GetValue(fn, tag);
      append(value != nullptr ? value : "");
    }
    for (const std::string & value : readRestrictionValues(fn))
    {
      append(value);
    }
    // Eliminate all non-alphanumeric characters (keep '.').
    id.erase(std::remove_if(id.begin(), id.end(), [](unsigned char c) { return c != '.' && std::isalnum(c) == 0; }),
             id.end());
    return id;
  };

  for (const std::string & fn : filenames)
  {
    if (!scanner.IsKey(fn.c_str()))
    {
      continue; // not a DICOM file the scanner could read
    }
    if (scanner.GetValue(fn.c_str(), rows) == nullptr)
    {
      continue; // no Rows: not an image object (SR, RTSTRUCT, DICOMDIR, ...)
    }
    const std::string id = makeIdentifier(fn.c_str());
    SeriesEntry &     entry = m_SeriesFiles[id];
    if (entry.Files.empty())
    {
      m_SeriesUIDs.push_back(id);
    }
    entry.Files.push_back(fn);
    if (const char * number = scanner.GetValue(fn.c_str(), instanceNumber))
    {
      m_InstanceNumbers[fn] = number;
    }
  }

  m_CacheBuildTime.Modified();
}

void
GDCMSeriesFileNames::OrderSeries(SeriesEntry & entry)
{
  if (entry.Ordered || entry.Files.size() < 2)
  {
    entry.Ordered = true;
    return;
  }
  // Geometric ordering: ImagePositionPatient projected on the slice normal.
  // gdcm::IPPSorter is strict: it FAILS on duplicate IPP and gantry-tilt
  // acquisitions (see issue #6468).
  // Exact IOP match first; if the strings differ only by rounding, sort again.
  const bool wasSortingAchieved =
    SortByPosition(entry.Files, 0.0) ||
    (OrientationsAgree(entry.Files) && SortByPosition(entry.Files, UnnormalizedNormalTolerance));

  // Stays set until the directory is parsed again, so an ambiguous series is not hidden by a later one.
  m_DidUseAmbiguousOrdering = m_DidUseAmbiguousOrdering || !wasSortingAchieved;

  if (wasSortingAchieved)
  {
    entry.Ordered = true;
    return;
  }
  if (m_FailOnAmbiguousOrdering)
  {
    itkExceptionMacro("Series cannot be ordered geometrically (duplicate ImagePositionPatient or inconsistent "
                      "orientation, see issue #6468). Set FailOnAmbiguousOrdering to false to accept the legacy "
                      "non-standard ordering heuristics.");
  }

  // Legacy SerieHelper heuristics (Instance Number, then lexicographic),
  // kept only for determinism and backward compatibility: an untrustworthy,
  // non-standard hack whose output should not be trusted.
  std::map<long, std::string> byInstanceNumber;
  bool                        instanceNumbersUsable = true;
  for (const std::string & fn : entry.Files)
  {
    const auto found = m_InstanceNumbers.find(fn);
    try
    {
      const long number = std::stol(found != m_InstanceNumbers.end() ? found->second : std::string());
      instanceNumbersUsable = byInstanceNumber.emplace(number, fn).second;
    }
    catch (const std::exception &)
    {
      instanceNumbersUsable = false;
    }
    if (!instanceNumbersUsable)
    {
      break;
    }
  }
  if (instanceNumbersUsable)
  {
    entry.Files.clear();
    for (const auto & [number, fn] : byInstanceNumber)
    {
      entry.Files.push_back(fn);
    }
  }
  else
  {
    std::sort(entry.Files.begin(), entry.Files.end());
  }
  entry.Ordered = true;
}

const GDCMSeriesFileNames::SeriesUIDContainerType &
GDCMSeriesFileNames::GetSeriesUIDs()
{
  this->BuildSeriesMap();
  if (m_SeriesUIDs.empty())
  {
    itkWarningMacro("No Series were found");
  }
  return m_SeriesUIDs;
}

const GDCMSeriesFileNames::FileNamesContainerType &
GDCMSeriesFileNames::GetFileNames(const std::string serie)
{
  this->BuildSeriesMap();
  m_InputFileNames.clear();
  if (serie.empty())
  {
    // Return the first series encountered (single-series assumption).
    if (!m_SeriesUIDs.empty())
    {
      SeriesEntry & entry = m_SeriesFiles[m_SeriesUIDs.front()];
      this->OrderSeries(entry);
      m_InputFileNames = entry.Files;
    }
    else
    {
      itkWarningMacro("No Series can be found, make sure your restrictions are not too strong");
    }
    return m_InputFileNames;
  }
  const auto it = m_SeriesFiles.find(serie);
  if (it == m_SeriesFiles.end())
  {
    itkWarningMacro("No Series were found");
    return m_InputFileNames;
  }
  this->OrderSeries(it->second);
  m_InputFileNames = it->second.Files;
  return m_InputFileNames;
}

const GDCMSeriesFileNames::FileNamesContainerType &
GDCMSeriesFileNames::GetInputFileNames()
{
  // Do not specify any UID
  return this->GetFileNames("");
}

const GDCMSeriesFileNames::FileNamesContainerType &
GDCMSeriesFileNames::GetOutputFileNames()
{
  // We are trying to extract the original filename and compose it with a path:

  // There are two different approaches if directory does not exist:
  // 1. Exit
  // 2. Mkdir
  // bool SystemTools::FileExists(const char* filename)
  // bool SystemTools::FileIsDirectory(const char* name)
  m_OutputFileNames.clear();

  if (m_OutputDirectory.empty())
  {
    itkDebugMacro("No output directory was specified");
    return m_OutputFileNames;
  }

  itksys::SystemTools::ConvertToUnixSlashes(m_OutputDirectory);
  if (m_OutputDirectory.back() != '/')
  {
    m_OutputDirectory += '/';
  }

  if (!m_InputFileNames.empty())
  {
    bool hasExtension = false;
    for (const auto & inputFileName : m_InputFileNames)
    {
      // look for extension ".dcm" and ".DCM"
      std::string::size_type dcmPos = inputFileName.rfind(".dcm");
      if ((dcmPos != std::string::npos) && (dcmPos == inputFileName.length() - 4))
      {
        hasExtension = true;
      }
      else
      {
        dcmPos = inputFileName.rfind(".DCM");
        if ((dcmPos != std::string::npos) && (dcmPos == inputFileName.length() - 4))
        {
          hasExtension = true;
        }
      }

      // look for extension ".dicom" and ".DICOM"
      std::string::size_type dicomPos = inputFileName.rfind(".dicom");
      if ((dicomPos != std::string::npos) && (dicomPos == inputFileName.length() - 6))
      {
        hasExtension = true;
      }
      else
      {
        dicomPos = inputFileName.rfind(".DICOM");
        if ((dicomPos != std::string::npos) && (dicomPos == inputFileName.length() - 6))
        {
          hasExtension = true;
        }
      }

      // construct a filename, adding an extension if necessary
      std::string filename = m_OutputDirectory + itksys::SystemTools::GetFilenameName(inputFileName);
      if (!hasExtension)
      {
        // input filename has no extension, add a ".dcm"
        filename += ".dcm";
      }

      // Add the file name to the output list
      m_OutputFileNames.push_back(filename);
    }
  }
  else
  {
    itkDebugMacro("No files were found.");
  }

  return m_OutputFileNames;
}

void
GDCMSeriesFileNames::PrintSelf(std::ostream & os, Indent indent) const
{
  using namespace print_helper;

  Superclass::PrintSelf(os, indent);

  os << indent << "InputDirectory: " << m_InputDirectory << std::endl;
  os << indent << "OutputDirectory: " << m_OutputDirectory << std::endl;

  os << indent << "InputFileNames: " << m_InputFileNames << std::endl;
  os << indent << "OutputFileNames: " << m_OutputFileNames << std::endl;

  os << indent << "SeriesUIDs: " << m_SeriesUIDs << std::endl;

  itkPrintSelfBooleanMacro(UseSeriesDetails);
  itkPrintSelfBooleanMacro(FailOnAmbiguousOrdering);
  itkPrintSelfBooleanMacro(DidUseAmbiguousOrdering);
  itkPrintSelfBooleanMacro(Recursive);
  itkPrintSelfBooleanMacro(LoadSequences);
  itkPrintSelfBooleanMacro(LoadPrivateTags);
}

void
GDCMSeriesFileNames::SetUseSeriesDetails(bool useSeriesDetails)
{
  if (m_UseSeriesDetails != useSeriesDetails)
  {
    m_UseSeriesDetails = useSeriesDetails;
    this->Modified();
  }
}
} // namespace itk
