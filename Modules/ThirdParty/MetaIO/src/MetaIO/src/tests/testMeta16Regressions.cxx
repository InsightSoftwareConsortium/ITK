// Regression tests for UTF-8 field values, '%' in directory names, and
// malformed headers.

#include <cstring>
#include <fstream>
#include <iostream>
#include <string>

#if defined(_WIN32)
#  include <direct.h>
#else
#  include <sys/stat.h>
#endif

#include <metaImage.h>
#include <metaTransform.h>

namespace
{

int failures = 0;

void
Check(bool condition, const std::string & what)
{
  std::cout << what << ": " << (condition ? "PASSED" : "FAILED") << '\n';
  if (!condition)
  {
    ++failures;
  }
}

void
MakeDirectory(const char * name)
{
#if defined(_WIN32)
  _mkdir(name);
#else
  mkdir(name, 0777);
#endif
}

MetaImage *
NewRampImage()
{
  const int    dims[3] = { 4, 3, 2 };
  const double spacing[3] = { 1, 1, 1 };
  auto *       image = new MetaImage(3, dims, spacing, MET_UCHAR);
  for (int i = 0; i < 24; ++i)
  {
    image->ElementData(i, i);
  }
  return image;
}

bool
IsRamp(MetaImage & image)
{
  if (image.Quantity() != 24)
  {
    return false;
  }
  for (int i = 0; i < 24; ++i)
  {
    if (image.ElementData(i) != i)
    {
      return false;
    }
  }
  return true;
}

void
TestUtf8FieldValues()
{
  // Split literals keep hex escapes from absorbing the following letters.
  const char * const values[] = {
    "des caract\xC3\xA8" "res sp\xC3\xA9" "ciaux",
    "des caract\xC3\xA8" "res sp\xC3\xA9" "ci\xC3\xB6",
    "\xE6\x97\xA5\xE6\x9C\xAC\xE8\xAA\x9E",
  };
  const char * const names[] = { "Utf8Middle", "Utf8End", "Utf8Only" };
  const char * const fileName = "testMeta16_utf8.mha";

  MetaImage * written = NewRampImage();
  for (int i = 0; i < 3; ++i)
  {
    written->AddUserField(names[i], MET_STRING, static_cast<int>(strlen(values[i])), values[i]);
  }
  const char * const padded = "trailing blanks  \t";
  written->AddUserField("Padded", MET_STRING, static_cast<int>(strlen(padded)), padded);
  Check(written->Write(fileName), "Write UTF-8 user fields");
  delete written;

  // Declared fields are read through the user field path, the rest through
  // the additional field path.
  MetaImage read;
  read.AddUserField(names[0], MET_STRING);
  read.AddUserField("Padded", MET_STRING);
  Check(read.Read(fileName), "Read UTF-8 user fields");

  auto * declared = static_cast<char *>(read.GetUserField(names[0]));
  Check(declared != nullptr && strcmp(declared, values[0]) == 0, "Declared UTF-8 field value");
  delete[] declared;

  auto * trimmed = static_cast<char *>(read.GetUserField("Padded"));
  Check(trimmed != nullptr && strcmp(trimmed, "trailing blanks") == 0, "Trailing ASCII blanks stripped");
  delete[] trimmed;

  for (int i = 1; i < 3; ++i)
  {
    bool found = false;
    for (int f = 0; f < read.GetNumberOfAdditionalReadFields(); ++f)
    {
      if (strcmp(read.GetAdditionalReadFieldName(f), names[i]) == 0)
      {
        found = strcmp(read.GetAdditionalReadFieldValue(f), values[i]) == 0;
      }
    }
    Check(found, std::string("Additional UTF-8 field value ") + names[i]);
  }
}

void
TestPercentInDirectory()
{
  const std::string directory = "testMeta16_2%concentration";
  MakeDirectory(directory.c_str());

  for (const bool compressed : { false, true })
  {
    const std::string suffix = compressed ? " compressed" : "";

    MetaImage * written = NewRampImage();
    written->CompressedData(compressed);
    const std::string single = directory + "/single.mhd";
    Check(written->Write(single.c_str()), "Write into '%' directory" + suffix);
    MetaImage singleRead;
    Check(singleRead.Read(single.c_str()) && IsRamp(singleRead), "Read from '%' directory" + suffix);

    const std::string sliced = directory + "/sliced.mhd";
    const char *      pattern = compressed ? "slice%03d.zraw" : "slice%03d.raw";
    Check(written->Write(sliced.c_str(), pattern), "Write slices into '%' directory" + suffix);
    MetaImage slicedRead;
    Check(slicedRead.Read(sliced.c_str()) && IsRamp(slicedRead), "Read slices from '%' directory" + suffix);
    delete written;
  }
}

void
TestMalformedHeaders()
{
  const std::string prefix = "ObjectType = Image\nNDims = 2\nDimSize = 4 4\nElementType = MET_UCHAR\n";
  const struct
  {
    const char * name;
    std::string  header;
  } cases[] = {
    { "Long word in slice pattern", prefix + "ElementDataFile = %03d" + std::string(200, 'A') + " 1 4 1\n" },
    { "Many words in slice pattern",
      prefix + "ElementDataFile = %03d seg00000000 seg11111111 seg22222222 seg33333333 seg44444444 "
               "seg55555555 seg66666666 seg77777777 seg88888888 1 4 1\n" },
    { "Oversized matrix",
      "ObjectType = Image\nNDims = 4096\nTransformMatrix = 1 0 0 1\nDimSize = 4 4\nElementType = MET_UCHAR\n"
      "ElementDataFile = LOCAL\n" },
    { "Empty LIST lines", prefix + "ElementDataFile = LIST\n\n\n\n" },
    { "Negative CompressedDataSize",
      prefix + "CompressedData = True\nCompressedDataSize = -425\nElementDataFile = LOCAL\n" },
  };

  for (const auto & testCase : cases)
  {
    const char * const fileName = "testMeta16_malformed.mha";
    {
      std::ofstream out(fileName, std::ios::binary);
      out << testCase.header;
    }
    MetaImage image;
    Check(!image.Read(fileName), std::string("Reject malformed header: ") + testCase.name);
  }

  int     nWords = 0;
  char ** words = nullptr;
  const std::string longWord(200, 'B');
  MET_StringToWordArray(("short " + longWord).c_str(), &nWords, &words);
  Check(nWords == 2 && strcmp(words[0], "short") == 0 && strlen(words[1]) == METAIO_MAX_WORD_SIZE - 1,
        "MET_StringToWordArray truncates long words");
  for (int i = 0; i < nWords; ++i)
  {
    delete[] words[i];
  }
  delete[] words;
}

void
TestTransformParameters()
{
  const double  first[3] = { 1, 2, 3 };
  const double  second[2] = { 4, 5 };
  MetaTransform transform(3);
  transform.Parameters(3, first);
  transform.Parameters(2, second);
  Check(transform.NParameters() == 2 && transform.Parameters()[1] == 5, "Replace transform parameters");
}

} // namespace

int
main(int, char *[])
{
  TestUtf8FieldValues();
  TestPercentInDirectory();
  TestMalformedHeaders();
  TestTransformParameters();
  return failures == 0 ? EXIT_SUCCESS : EXIT_FAILURE;
}
