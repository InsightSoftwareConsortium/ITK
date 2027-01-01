/*============================================================================
  MetaIO
  Copyright 2000-2010 Insight Software Consortium

  Distributed under the OSI-approved BSD License (the "License");
  see accompanying file Copyright.txt for details.

  This software is distributed WITHOUT ANY WARRANTY; without even the
  implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
  See the License for more information.
============================================================================*/
#ifdef _MSC_VER
#  pragma warning(disable : 4702)
#  pragma warning(disable : 4996)
namespace
{
inline bool
IsBlank(int c)
{
  return c == '\t' || c == ' ';
}
} // namespace
#else
//# ifdef isblank
#  define IsBlank(c) isblank((c))
//# else
//#  define IsBlank(x) (((x)==32) || ((x)==9))
//# endif
#endif

#include "metaUtils.h"

#include <cassert>
#include <limits>
#include <cmath>

#if defined(_WIN32) && !defined(__CYGWIN__)
#  define NOMINMAX
#  include <winsock2.h>
#else
#endif

#include <algorithm>
#include <cstring>

#if defined(__BORLANDC__) && (__BORLANDC__ >= 0x0580)
#  include <mem.h>
#endif

#if (METAIO_USE_NAMESPACE)
namespace METAIO_NAMESPACE
{
#endif

bool META_DEBUG = false;

static std::streamoff MET_MaxChunkSize = 1024 * 1024 * 1024;

void
MET_SetMaxChunkSize(std::streamoff chunkSize)
{
  // zlib counts are uInt; a larger value truncates to 0 and the codec loops forever.
  const std::streamoff maxRepresentable = static_cast<std::streamoff>(std::numeric_limits<uInt>::max());
  if (chunkSize > 0 && chunkSize <= maxRepresentable)
  {
    MET_MaxChunkSize = chunkSize;
  }
}

std::streamoff
MET_GetMaxChunkSize()
{
  return MET_MaxChunkSize;
}

MET_FieldRecordType *
MET_GetFieldRecord(const char * _fieldName, std::vector<MET_FieldRecordType *> * _fields)
{
  std::vector<MET_FieldRecordType *>::iterator fieldIter;
  for (fieldIter = _fields->begin(); fieldIter != _fields->end(); ++fieldIter)
  {
    if (!strcmp((*fieldIter)->name, _fieldName))
    {
      return *fieldIter;
    }
  }
  return nullptr;
}


int
MET_GetFieldRecordNumber(const char * _fieldName, std::vector<MET_FieldRecordType *> * _fields)
{
  int i;
  for (i = 0; i < static_cast<int>(_fields->size()); i++)
  {
    if (!strcmp((*_fields)[i]->name, _fieldName))
    {
      return i;
    }
  }
  return -1;
}


//
// Sizeof METTYPE
//
bool
MET_SizeOfType(MET_ValueEnumType _vType, int * s)
{
  *s = MET_ValueTypeSize[_vType];
  if (_vType < MET_STRING)
  {
    return true;
  }
  else
  {
    return false;
  }
}


bool
MET_SystemByteOrderMSB()
{
  constexpr int    l = 1;
  const char * u = reinterpret_cast<const char *>(&l);

  if (u[0])
  {
    return false;
  }
  else
  {
    return true;
  }
}


//
// Read the type of the object
//
std::string
MET_ReadForm(std::istream & _fp)
{
  std::streampos                     pos = _fp.tellg();
  std::vector<MET_FieldRecordType *> fields;
  auto *                             mF = new MET_FieldRecordType;
  MET_InitReadField(mF, "FormTypeName", MET_STRING, false);
  mF->required = false;
  mF->terminateRead = true;
  fields.push_back(mF);

  MET_Read(_fp, &fields, '=', true);
  _fp.seekg(pos);

  if (mF->defined)
  {
    std::string value = reinterpret_cast<char *>(mF->value);
    delete mF;
    return value;
  }

  delete mF;
  return std::string();
}

//
// Read the type of the object
//
std::string
MET_ReadType(std::istream & _fp)
{
  std::streampos                     pos = _fp.tellg();
  std::vector<MET_FieldRecordType *> fields;
  auto *                             mF = new MET_FieldRecordType;
  MET_InitReadField(mF, "ObjectType", MET_STRING, false);
  mF->terminateRead = true;
  fields.push_back(mF);

  MET_Read(_fp, &fields, '=', true, false);
  _fp.seekg(pos);

  if (mF->defined)
  {
    std::string value = reinterpret_cast<char *>(mF->value);
    delete mF;
    return value;
  }

  delete mF;
  return std::string();
}

//
// Read the subtype of the object
//
std::string
MET_ReadSubType(std::istream & _fp)
{
  std::streampos                     pos = _fp.tellg();
  std::vector<MET_FieldRecordType *> fields;
  MET_FieldRecordType *              mF;
  mF = new MET_FieldRecordType;
  MET_InitReadField(mF, "ObjectSubType", MET_STRING, false);
  mF->terminateRead = true;
  fields.push_back(mF);

  MET_Read(_fp, &fields, '=', true, false);
  _fp.seekg(pos);

  if (mF->defined)
  {
    std::string value = reinterpret_cast<char *>(mF->value);
    delete mF;
    return value;
  }

  delete mF;
  return std::string();
}


//
// String To Type
//
bool
MET_StringToType(const char * _s, MET_ValueEnumType * _vType)
{
  for (size_t i = 0; i < MET_NUM_VALUE_TYPES; i++)
  {
    if (!strcmp(_s, MET_ValueTypeName[i]))
    {
      *_vType = static_cast<MET_ValueEnumType>(i);
      return true;
    }
  }

  *_vType = MET_OTHER;
  return false;
}

//
// METType To String
//
bool
MET_TypeToString(MET_ValueEnumType _vType, char * _s)
{
  assert(_vType >= 0);
  if (_vType < MET_NUM_VALUE_TYPES)
  {
    strcpy(_s, MET_ValueTypeName[_vType]);
    return true;
  }

  return false;
}


//
// Value to Double
//
bool
MET_ValueToDouble(MET_ValueEnumType _type, const void * _data, std::streamoff _index, double * _value)
{
  switch (_type)
  {
    case MET_ASCII_CHAR:
    case MET_CHAR:
    case MET_CHAR_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_CHAR_TYPE *>(_data))[_index]);
      return true;
    case MET_UCHAR:
    case MET_UCHAR_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_UCHAR_TYPE *>(_data))[_index]);
      return true;
    case MET_SHORT:
    case MET_SHORT_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_SHORT_TYPE *>(_data))[_index]);
      return true;
    case MET_USHORT:
    case MET_USHORT_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_USHORT_TYPE *>(_data))[_index]);
      return true;
    case MET_INT:
    case MET_INT_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_INT_TYPE *>(_data))[_index]);
      return true;
    case MET_LONG:
    case MET_LONG_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_LONG_TYPE *>(_data))[_index]);
      return true;
    case MET_UINT:
    case MET_UINT_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_UINT_TYPE *>(_data))[_index]);
      return true;
    case MET_ULONG:
    case MET_ULONG_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_ULONG_TYPE *>(_data))[_index]);
      return true;
    case MET_LONG_LONG:
    case MET_LONG_LONG_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_LONG_LONG_TYPE *>(_data))[_index]);
      return true;
    case MET_ULONG_LONG:
    case MET_ULONG_LONG_ARRAY:
#if defined(_MSC_VER) || defined(__HP_aCC)
      // NOTE: you cannot use __int64 in an ostream in MSV6 or HPUX
      *_value = (double)((MET_LONG_LONG_TYPE)((((const MET_ULONG_LONG_TYPE *)_data)[_index])));
#else
      *_value = static_cast<double>(((static_cast<const MET_ULONG_LONG_TYPE *>(_data))[_index]));
#endif
      return true;
    case MET_FLOAT:
    case MET_FLOAT_ARRAY:
    case MET_FLOAT_MATRIX:
      *_value = static_cast<double>((static_cast<const MET_FLOAT_TYPE *>(_data))[_index]);
      return true;
    case MET_DOUBLE:
    case MET_DOUBLE_ARRAY:
      *_value = static_cast<double>((static_cast<const MET_DOUBLE_TYPE *>(_data))[_index]);
      return true;
    case MET_STRING:
      *_value = atof(&((static_cast<const MET_ASCII_CHAR_TYPE *>(_data))[_index]));
      return true;
    case MET_NONE:
    case MET_OTHER:
    default:
      *_value = 0;
      return false;
  }
}

bool
MET_DoubleToValueN(double _value, MET_ValueEnumType _type, void * _data, size_t _dataSize, std::streamoff _index)
{
  switch (_type)
  {
    case MET_ASCII_CHAR:
    case MET_CHAR:
    case MET_CHAR_ARRAY:
    {
      auto ptr = static_cast<MET_CHAR_TYPE *>(_data);
      ptr[_index] = static_cast<MET_CHAR_TYPE>(_value);
      return true;
    }
    case MET_UCHAR:
    case MET_UCHAR_ARRAY:
    {
      auto ptr = static_cast<MET_UCHAR_TYPE *>(_data);
      ptr[_index] = static_cast<MET_UCHAR_TYPE>(_value);
      return true;
    }
    case MET_SHORT:
    case MET_SHORT_ARRAY:
    {
      auto ptr = static_cast<MET_SHORT_TYPE *>(_data);
      ptr[_index] = static_cast<MET_SHORT_TYPE>(_value);
      return true;
    }
    case MET_USHORT:
    case MET_USHORT_ARRAY:
    {
      auto ptr = static_cast<MET_USHORT_TYPE *>(_data);
      ptr[_index] = static_cast<MET_USHORT_TYPE>(_value);
      return true;
    }
    case MET_INT:
    case MET_INT_ARRAY:
    {
      auto ptr = static_cast<MET_INT_TYPE *>(_data);
      ptr[_index] = static_cast<MET_INT_TYPE>(_value);
      return true;
    }
    case MET_LONG:
    case MET_LONG_ARRAY:
    {
      auto ptr = static_cast<MET_LONG_TYPE *>(_data);
      ptr[_index] = static_cast<MET_LONG_TYPE>(_value);
      return true;
    }
    case MET_UINT:
    case MET_UINT_ARRAY:
    {
      auto ptr = static_cast<MET_UINT_TYPE *>(_data);
      ptr[_index] = static_cast<MET_UINT_TYPE>(_value);
      return true;
    }
    case MET_ULONG:
    case MET_ULONG_ARRAY:
    {
      auto ptr = static_cast<MET_ULONG_TYPE *>(_data);
      ptr[_index] = static_cast<MET_ULONG_TYPE>(_value);
      return true;
    }
    case MET_LONG_LONG:
    case MET_LONG_LONG_ARRAY:
    {
      auto ptr = static_cast<MET_LONG_LONG_TYPE *>(_data);
      ptr[_index] = static_cast<MET_LONG_LONG_TYPE>(_value);
      return true;
    }
    case MET_ULONG_LONG:
    case MET_ULONG_LONG_ARRAY:
    {
      auto ptr = static_cast<MET_ULONG_LONG_TYPE *>(_data);
      ptr[_index] = static_cast<MET_ULONG_LONG_TYPE>(_value);
      return true;
    }
    case MET_FLOAT:
    case MET_FLOAT_ARRAY:
    case MET_FLOAT_MATRIX:
    {
      auto ptr = static_cast<MET_FLOAT_TYPE *>(_data);
      ptr[_index] = static_cast<MET_FLOAT_TYPE>(_value);
      return true;
    }
    case MET_DOUBLE:
    case MET_DOUBLE_ARRAY:
    {
      auto ptr = static_cast<MET_DOUBLE_TYPE *>(_data);
      ptr[_index] = static_cast<MET_DOUBLE_TYPE>(_value);
      return true;
    }
    case MET_STRING:
    {
      auto ptr = static_cast<MET_ASCII_CHAR_TYPE *>(_data);
      snprintf(&(ptr[_index]), _dataSize - _index, "%f", _value);
      return true;
    }
    case MET_NONE:
    case MET_OTHER:
    default:
      return false;
  }
}

bool
MET_DoubleToValue(double _value, MET_ValueEnumType _type, void * _data, std::streamoff _index)
{
  // We don't know the buffer size, so just use a big number.
  return MET_DoubleToValueN(_value, _type, _data, SIZE_MAX, _index);
}

bool
MET_ValueToValueN(MET_ValueEnumType _fromType,
                 const void *      _fromData,
                 std::streamoff    _index,
                 MET_ValueEnumType _toType,
                 void *            _toData,
                 size_t            _toDataSize,
                 double            _fromMin,
                 double            _fromMax,
                 double            _toMin,
                 double            _toMax)
{
  double tf;
  MET_ValueToDouble(_fromType, _fromData, _index, &tf);
  if (_toMin != _toMax && _fromMin != _fromMax)
  {
    tf = (tf - _fromMin) / (_fromMax - _fromMin) * (_toMax - _toMin) + _toMin;
    if (tf < _toMin)
    {
      tf = _toMin;
    }
    else if (tf > _toMax)
    {
      tf = _toMax;
    }
  }
  switch (_toType)
  {
    case MET_ASCII_CHAR:
    case MET_CHAR:
    case MET_CHAR_ARRAY:
    {
      auto ptr = static_cast<MET_CHAR_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_CHAR_TYPE>(tf);
      return true;
    }
    case MET_UCHAR:
    case MET_UCHAR_ARRAY:
    {
      auto ptr = static_cast<MET_UCHAR_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_UCHAR_TYPE>(tf);
      return true;
    }
    case MET_SHORT:
    case MET_SHORT_ARRAY:
    {
      auto ptr = static_cast<MET_SHORT_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_SHORT_TYPE>(tf);
      return true;
    }
    case MET_USHORT:
    case MET_USHORT_ARRAY:
    {
      auto ptr = static_cast<MET_USHORT_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_USHORT_TYPE>(tf);
      return true;
    }
    case MET_INT:
    case MET_INT_ARRAY:
    {
      auto ptr = static_cast<MET_INT_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_INT_TYPE>(tf);
      return true;
    }
    case MET_LONG:
    case MET_LONG_ARRAY:
    {
      auto ptr = static_cast<MET_LONG_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_LONG_TYPE>(tf);
      return true;
    }
    case MET_UINT:
    case MET_UINT_ARRAY:
    {
      auto ptr = static_cast<MET_UINT_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_UINT_TYPE>(tf);
      return true;
    }
    case MET_ULONG:
    case MET_ULONG_ARRAY:
    {
      auto ptr = static_cast<MET_ULONG_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_ULONG_TYPE>(tf);
      return true;
    }
    case MET_LONG_LONG:
    case MET_LONG_LONG_ARRAY:
    {
      auto ptr = static_cast<MET_LONG_LONG_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_LONG_LONG_TYPE>(tf);
      return true;
    }
    case MET_ULONG_LONG:
    case MET_ULONG_LONG_ARRAY:
    {
      auto ptr = static_cast<MET_ULONG_LONG_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_ULONG_LONG_TYPE>(tf);
      return true;
    }
    case MET_DOUBLE:
    case MET_DOUBLE_ARRAY:
    {
      auto ptr = static_cast<MET_DOUBLE_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_DOUBLE_TYPE>(tf);
      return true;
    }
    case MET_FLOAT:
    case MET_FLOAT_ARRAY:
    case MET_FLOAT_MATRIX:
    {
      auto ptr = static_cast<MET_FLOAT_TYPE *>(_toData);
      ptr[_index] = static_cast<MET_FLOAT_TYPE>(tf);
      return true;
    }
    case MET_STRING:
    {
      auto ptr = static_cast<MET_ASCII_CHAR_TYPE *>(_toData);
      snprintf(&(ptr[_index]), _toDataSize - _index, "%f", tf);
      return true;
    }
    case MET_NONE:
    case MET_OTHER:
    default:
      return false;
  }
}

bool
MET_ValueToValue(MET_ValueEnumType _fromType,
                 const void *      _fromData,
                 std::streamoff    _index,
                 MET_ValueEnumType _toType,
                 void *            _toData,
                 double            _fromMin,
                 double            _fromMax,
                 double            _toMin,
                 double            _toMax)
{
  // We don't know the buffer size, so just use a big number.
  return MET_ValueToValueN(_fromType,
                          _fromData,
                          _index,
                          _toType,
                          _toData,
                          SIZE_MAX,
                          _fromMin,
                          _fromMax,
                          _toMin,
                          _toMax);
}

// Uncompress a stream given an uncompressedSeekPosition
METAIO_EXPORT
std::streamoff
MET_UncompressStream(METAIO_STREAM::ifstream *            stream,
                     std::streamoff             uncompressedSeekPosition,
                     unsigned char *            uncompressedData,
                     std::streamoff             uncompressedDataSize,
                     std::streamoff             compressedDataSize,
                     MET_CompressionTableType * compressionTable)
{
  // Keep the currentpos of the string
  std::streampos currentPos = stream->tellg();
  if (currentPos == std::streampos(-1))
  {
    std::cout << "MET_UncompressStream: ERROR Stream is not valid!" << '\n';
    return -1;
  }

  std::streamoff read = 0;

  // std::cout << "Wanted Seek = " << uncompressedSeekPosition << std::endl;
  // std::cout << "Wanted size = " << uncompressedDataSize << std::endl;

  // Size of the output buffer
  std::streamoff buffersize = 1000;

  // We try to guess the compression rate
  // Note that sometime the size of the input buffer
  // has to be bigger than the output buffer (bad compression)
  // We assume that they are equal
  double compressionRate = 1;

  std::streamoff zseekpos = 0;
  std::streamoff seekpos = 0;
  bool           firstchunk = true;

  // Allocate the stream if necessary
  z_stream * d_stream = compressionTable->compressedStream;
  if (compressionTable->compressedStream == nullptr)
  {
    d_stream = new z_stream;
    d_stream->zalloc = (alloc_func) nullptr;
    d_stream->zfree = (free_func) nullptr;
    d_stream->opaque = (voidpf) nullptr;
    inflateInit2(d_stream, 47); // allow both gzip and zlib compression headers
    compressionTable->compressedStream = d_stream;
    compressionTable->buffer = new char[1001];
    compressionTable->bufferSize = 0;
  }


  // Try to find the current seek position in the compressed
  // and uncompressed stream from the compressionTable
  // The table is stored in order
  if (!compressionTable->offsetList.empty())
  {
    MET_CompressionOffsetListType::const_iterator it = compressionTable->offsetList.end();
    --it;

    if (uncompressedSeekPosition < (*it).uncompressedOffset)
    {
      if ((*it).uncompressedOffset - uncompressedSeekPosition > compressionTable->bufferSize)
      {
        std::cout << "ERROR: Cannot go backward by more than the buffer size (1000)" << '\n';
        return 0;
      }

      char *         buffer = compressionTable->buffer;
      std::streamoff start = uncompressedSeekPosition - ((*it).uncompressedOffset - compressionTable->bufferSize);
      buffer += start;

      std::streamoff readSize = uncompressedDataSize;
      std::streamoff sizeInBuffer = compressionTable->bufferSize - start;
      if (readSize > sizeInBuffer)
      {
        memcpy(uncompressedData, buffer, static_cast<size_t>(sizeInBuffer));
        uncompressedData += sizeInBuffer;
        zseekpos = (*it).compressedOffset;
        seekpos = (*it).uncompressedOffset;
        uncompressedSeekPosition += sizeInBuffer;
        uncompressedDataSize -= sizeInBuffer;
      }
      else // read from buffer and return
      {
        memcpy(uncompressedData, buffer, static_cast<size_t>(readSize));
        return uncompressedDataSize;
      }
    }
    else
    {
      zseekpos = (*it).compressedOffset;
      seekpos = (*it).uncompressedOffset;
    }
  }

  // std::cout << "Using = " << seekpos << " : " << zseekpos << std::endl;

  while (seekpos < uncompressedSeekPosition + uncompressedDataSize)
  {
    // If we are reading the current buffer we read everything
    if (seekpos >= uncompressedSeekPosition)
    {
      buffersize = uncompressedSeekPosition + uncompressedDataSize - seekpos;
      firstchunk = false;
    }

    auto * outdata = new unsigned char[static_cast<size_t>(buffersize)];

    d_stream->avail_out = static_cast<uInt>(buffersize);

    // How many byte from compressed streamed should we read
    auto inputBufferSize = static_cast<std::streamoff>(buffersize / compressionRate);

    if (inputBufferSize == 0)
    {
      inputBufferSize = 1;
    }
    if ((currentPos + zseekpos + inputBufferSize) > compressedDataSize)
    {
      inputBufferSize = compressedDataSize - zseekpos;
    }

    auto * inputBuffer = new unsigned char[static_cast<size_t>(inputBufferSize)];
    stream->seekg(currentPos + zseekpos, std::ios::beg);
    stream->read(reinterpret_cast<char *>(inputBuffer), static_cast<size_t>(inputBufferSize));

    d_stream->next_in = inputBuffer;
    d_stream->avail_in = static_cast<uInt>(stream->gcount());
    d_stream->next_out = outdata;

    int inflate_error = inflate(d_stream, Z_NO_FLUSH);
    const std::streamoff produced = buffersize - d_stream->avail_out;
    const bool           endsEarly =
      inflate_error == Z_STREAM_END && seekpos + produced < uncompressedSeekPosition + uncompressedDataSize;
    if (inflate_error < 0 || endsEarly)
    {
      delete[] outdata;
      delete[] inputBuffer;
      return -1;
    }

    std::streampos previousSeekpos = seekpos;

    seekpos += buffersize - d_stream->avail_out;
    zseekpos += stream->gcount() - d_stream->avail_in;

    // Store the last buffer into memory in case we need it
    // in the near future.
    std::streamoff previousBufferSize = seekpos - previousSeekpos;
    if (previousBufferSize > 1000)
    {
      // WARNING: We probably need to offset outdata at some point...
      previousBufferSize = 1000;
    }

    memcpy(compressionTable->buffer, outdata, static_cast<size_t>(previousBufferSize));
    compressionTable->bufferSize = previousBufferSize;

    // std::cout << "Current pos = " << seekpos << " : " << zseekpos << std::endl;

    // If go further than the uncompressedSeekPosition we start writing the stream
    if (seekpos >= uncompressedSeekPosition)
    {
      if (firstchunk)
      {
        outdata += uncompressedSeekPosition - previousSeekpos;
        std::streamoff writeSize = seekpos - uncompressedSeekPosition;

        if (writeSize > uncompressedDataSize)
        {
          writeSize = uncompressedDataSize;
        }

        memcpy(uncompressedData, outdata, static_cast<size_t>(writeSize));

        // Restore the position of the buffer
        outdata -= uncompressedSeekPosition - previousSeekpos;

        uncompressedData += writeSize;
        read += writeSize;

        firstchunk = false;
      }
      else // read everything
      {
        std::streamoff writeSize = seekpos - previousSeekpos;
        memcpy(uncompressedData, outdata, static_cast<size_t>(writeSize));
        if (writeSize > uncompressedDataSize)
        {
          writeSize = uncompressedDataSize;
        }
        uncompressedData += writeSize;
        read += writeSize;
      }
    }
    delete[] outdata;
    delete[] inputBuffer;
  }

  // Save the state of the compression for later use
  MET_CompressionOffsetType offset;
  offset.compressedOffset = zseekpos;  // compressed
  offset.uncompressedOffset = seekpos; // uncompressed
  compressionTable->offsetList.push_back(offset);

  // Seek to the current position
  stream->seekg(currentPos, std::ios::beg);
  return read;
}


unsigned char *
MET_PerformCompression(const unsigned char * source,
                       std::streamoff        sourceSize,
                       std::streamoff *      compressedDataSize,
                       int                   compressionLevel)
{

  z_stream z;
  z.zalloc = (alloc_func) nullptr;
  z.zfree = (free_func) nullptr;
  z.opaque = (voidpf) nullptr;

  std::streamoff buffer_out_size = sourceSize;
  std::streamoff max_chunk_size = MET_MaxChunkSize;
  std::streamoff chunk_size = std::min(sourceSize, max_chunk_size);
  auto *         input_buffer = const_cast<unsigned char *>(source);
  auto *         output_buffer = new unsigned char[chunk_size];
  auto *         compressed_data = new unsigned char[buffer_out_size];

  /*int ret =*/deflateInit(&z, compressionLevel);
  // assert(ret == Z_OK);

  std::streamoff cur_in_start = 0;
  std::streamoff cur_out_start = 0;
  int            flush;
  do
  {
    z.avail_in = static_cast<uInt>(std::min(sourceSize - cur_in_start, chunk_size));
    z.next_in = input_buffer + cur_in_start;
    bool last_chunk = (cur_in_start + z.avail_in) >= sourceSize;
    flush = last_chunk ? Z_FINISH : Z_NO_FLUSH;
    cur_in_start += z.avail_in;
    do
    {
      z.avail_out = static_cast<uInt>(chunk_size);
      z.next_out = output_buffer;
      /*ret =*/deflate(&z, flush);
      // assert(ret != Z_STREAM_ERROR);
      std::streamoff count_out = chunk_size - z.avail_out;
      if ((cur_out_start + count_out) >= buffer_out_size)
      {
        // if we don't have enough allocation for the output buffer
        // when the output is bigger than the input (true for small images)
        auto * compressed_data_temp = new unsigned char[cur_out_start + count_out + 1];
        memcpy(compressed_data_temp, compressed_data, static_cast<size_t>(buffer_out_size));
        delete[] compressed_data;
        compressed_data = compressed_data_temp;
        buffer_out_size = cur_out_start + count_out + 1;
      }
      memcpy(reinterpret_cast<char *>(compressed_data) + cur_out_start, reinterpret_cast<char *>(output_buffer), static_cast<size_t>(count_out));
      cur_out_start += count_out;
    } while (z.avail_out == 0);
    // assert(z.avail_in == 0);
  } while (flush != Z_FINISH);
  // assert(ret == Z_STREAM_END);
  delete[] output_buffer;
  *compressedDataSize = cur_out_start; // don't use z.total_out, it's limited to 2^32!
  deflateEnd(&z);
  return compressed_data;
}

bool
MET_PerformUncompression(const unsigned char * sourceCompressed,
                         std::streamoff        sourceCompressedSize,
                         unsigned char *       uncompressedData,
                         std::streamoff        uncompressedDataSize)
{
  z_stream d_stream;

  d_stream.zalloc = (alloc_func) nullptr;
  d_stream.zfree = (free_func) nullptr;
  d_stream.opaque = (voidpf) nullptr;

  inflateInit2(&d_stream, 47); // allow both gzip and zlib compression headers

  std::streamoff max_chunk_size = MET_MaxChunkSize;
  std::streamoff source_pos = 0;
  std::streamoff dest_pos = 0;
  int            err;
  do
  {
    d_stream.next_in = const_cast<unsigned char *>(sourceCompressed + source_pos);
    d_stream.avail_in = static_cast<uInt>(std::min(sourceCompressedSize - source_pos, max_chunk_size));
    source_pos += d_stream.avail_in;
    do
    {
      uInt cur_remain_chunk = static_cast<uInt>(std::min(uncompressedDataSize - dest_pos, max_chunk_size));
      d_stream.next_out = uncompressedData + dest_pos;
      d_stream.avail_out = cur_remain_chunk;
      err = inflate(&d_stream, Z_NO_FLUSH);
      // Account for this call's output before any exit, including the final
      // call that reports Z_STREAM_END.
      uInt count_uncompressed = cur_remain_chunk - d_stream.avail_out;
      dest_pos += count_uncompressed;
      if (err == Z_STREAM_END || err < 0)
      {
        if (err != Z_STREAM_END && err != Z_BUF_ERROR) // Z_BUF_ERROR means there is still data to uncompress,
        {                                              // but no space left in buffer; non-fatal
          std::cerr << "Uncompress failed" << '\n';
        }
        break;
      }
    } while (d_stream.avail_out == 0);
  } while (err != Z_STREAM_END && err >= 0);
  // Keep feeding input after the output fills so zlib can reach the CRC and end the stream.
  unsigned char trailerScratch[1];
  while (err == Z_BUF_ERROR && dest_pos == uncompressedDataSize)
  {
    if (d_stream.avail_in == 0)
    {
      if (source_pos >= sourceCompressedSize)
      {
        break;
      }
      d_stream.next_in = const_cast<unsigned char *>(sourceCompressed + source_pos);
      d_stream.avail_in = static_cast<uInt>(std::min(sourceCompressedSize - source_pos, max_chunk_size));
      source_pos += d_stream.avail_in;
    }
    d_stream.next_out = trailerScratch;
    d_stream.avail_out = 1;
    err = inflate(&d_stream, Z_NO_FLUSH);
    if (d_stream.avail_out == 0)
    {
      break;
    }
  }
  inflateEnd(&d_stream);
  if (err != Z_STREAM_END)
  {
    std::cerr << "MET_PerformUncompression: compressed stream did not terminate cleanly (zlib error " << err << ")"
              << '\n';
    return false;
  }
  if (dest_pos != uncompressedDataSize)
  {
    std::cerr << "MET_PerformUncompression: expected " << uncompressedDataSize << " bytes, produced " << dest_pos
              << '\n';
    return false;
  }
  return true;
}

bool
MET_StringToWordArray(const char * s, int * n, char *** val)
{
  std::vector<std::string> words;
  const char *             p = s;
  while (true)
  {
    while (*p == ' ')
    {
      ++p;
    }
    if (*p == '\0')
    {
      break;
    }
    const char * const start = p;
    while (*p != ' ' && *p != '\0')
    {
      ++p;
    }
    const auto length = std::min(static_cast<size_t>(p - start), static_cast<size_t>(METAIO_MAX_WORD_SIZE - 1));
    words.emplace_back(start, length);
  }

  *n = static_cast<int>(words.size());
  *val = new char *[words.size()];
  for (size_t i = 0; i < words.size(); i++)
  {
    // Callers may append to a word up to METAIO_MAX_WORD_SIZE.
    (*val)[i] = new char[METAIO_MAX_WORD_SIZE];
    memcpy((*val)[i], words[i].c_str(), words[i].size() + 1);
  }

  return true;
}

template <typename TValue>
static bool
ReadPointValues(std::istream &        _fp,
                MET_ValueEnumType     _type,
                std::streamoff        _nPoints,
                int                   _valuesPerPoint,
                std::vector<TValue> & _values,
                bool                  _msb)
{
  _values.clear();

  // MET_SizeOfType returns false for the array types, which are stored like their elements.
  int elementSize;
  MET_SizeOfType(_type, &elementSize);
  if (_type == MET_STRING || elementSize <= 0)
  {
    std::cerr << "MET_ReadPointValues: unsupported element type" << '\n';
    return false;
  }
  if (_nPoints < 0 || _valuesPerPoint < 0 ||
      (_valuesPerPoint > 0 &&
       _nPoints > std::numeric_limits<std::streamoff>::max() / _valuesPerPoint / elementSize))
  {
    std::cerr << "MET_ReadPointValues: number of points out of range" << '\n';
    return false;
  }

  constexpr std::streamoff maxChunk = 1 << 18;
  std::streamoff           remaining = _nPoints * _valuesPerPoint;
  std::vector<char>        buffer(static_cast<size_t>(std::min(remaining, maxChunk) * elementSize));
  while (remaining > 0)
  {
    const std::streamoff count = std::min(remaining, maxChunk);
    _fp.read(buffer.data(), count * elementSize);
    if (_fp.gcount() != count * elementSize)
    {
      std::cerr << "MET_ReadPointValues: data not read completely" << '\n';
      return false;
    }
    for (std::streamoff i = 0; i < count; i++)
    {
      if (_msb != MET_SystemByteOrderMSB())
      {
        char * const element = &buffer[static_cast<size_t>(i * elementSize)];
        std::reverse(element, element + elementSize);
      }
      double value;
      MET_ValueToDouble(_type, buffer.data(), i, &value);
      _values.push_back(static_cast<TValue>(value));
    }
    remaining -= count;
  }
  return true;
}

bool
MET_ReadPointValues(std::istream &       _fp,
                    MET_ValueEnumType    _type,
                    std::streamoff       _nPoints,
                    int                  _valuesPerPoint,
                    std::vector<float> & _values,
                    bool                 _msb)
{
  return ReadPointValues(_fp, _type, _nPoints, _valuesPerPoint, _values, _msb);
}

bool
MET_ReadPointValues(std::istream &        _fp,
                    MET_ValueEnumType     _type,
                    std::streamoff        _nPoints,
                    int                   _valuesPerPoint,
                    std::vector<double> & _values,
                    bool                  _msb)
{
  return ReadPointValues(_fp, _type, _nPoints, _valuesPerPoint, _values, _msb);
}

bool
MET_StorePointValue(double            _value,
                    MET_ValueEnumType _type,
                    void *            _data,
                    size_t            _dataSize,
                    std::streamoff    _index,
                    bool              _msb)
{
  if (!MET_DoubleToValueN(_value, _type, _data, _dataSize, _index))
  {
    return false;
  }
  if (_msb != MET_SystemByteOrderMSB())
  {
    int elementSize;
    MET_SizeOfType(_type, &elementSize);
    char * const element = static_cast<char *>(_data) + _index * elementSize;
    std::reverse(element, element + elementSize);
  }
  return true;
}

bool
MET_ReadTextValue(std::istream & _fp, double & _value, MET_ValueEnumType _type)
{
  _value = 0; // operator>> leaves it unchanged at the end of the file
  _fp >> std::ws;
  int  c = _fp.peek();
  bool negative = false;
  if (c == '+' || c == '-')
  {
    negative = c == '-';
    _fp.get();
    c = _fp.peek();
    if (c == EOF || !(isalnum(c) || c == '.'))
    {
      _fp.setstate(std::ios::failbit);
      return false;
    }
  }

  if (c != EOF && isalpha(c))
  {
    // operator>> does not read these, and integers cannot store them.
    const bool isFloat = _type == MET_FLOAT || _type == MET_DOUBLE || _type == MET_FLOAT_ARRAY ||
                         _type == MET_DOUBLE_ARRAY || _type == MET_FLOAT_MATRIX;
    std::string word;
    while (c != EOF && (isalnum(c) || c == '(' || c == ')') && word.size() < 32)
    {
      word += static_cast<char>(tolower(_fp.get()));
      c = _fp.peek();
    }
    if (isFloat && word.compare(0, 3, "nan") == 0)
    {
      _value = std::numeric_limits<double>::quiet_NaN();
    }
    else if (isFloat && (word == "inf" || word == "infinity"))
    {
      _value = std::numeric_limits<double>::infinity();
    }
    else
    {
      _fp.setstate(std::ios::failbit);
      return false;
    }
  }
  else if (!(_fp >> _value))
  {
    // libc++ also fails for values that are too small to be normalized.
    if (_value == 0 || fabs(_value) >= std::numeric_limits<double>::min())
    {
      return false;
    }
    _fp.clear(_fp.rdstate() & ~std::ios::failbit);
  }

  if (negative)
  {
    _value = -_value;
  }
  return true;
}

bool
MET_GetFilePath(const std::string & _fName, std::string & _fPath)
{
  auto const pos = _fName.find_last_of("/\\");
  if (pos == std::string::npos)
  {
    _fPath = "";
    return false;
  }

  _fPath = _fName.substr(0, pos + 1);
  return true;
}

bool
MET_GetFileSuffixPtr(const std::string & _fName, int * i)
{
  *i = static_cast<int>(_fName.length());
  int j = *i - 5;
  if (j < 0)
  {
    j = 0;
  }
  while (*i > j)
  {
    if (_fName[(*i) - 1] == '.')
    {
      return true;
    }
    else
    {
      (*i)--;
    }
  }
  *i = 0;
  return false;
}

bool
MET_SetFileSuffix(std::string & _fName, const std::string & _suf)
{
  int i;
  MET_GetFileSuffixPtr(_fName, &i);
  if (i > 0)
  {
    const char * suffixStart;
    if (_suf[0] == '.')
    {
      suffixStart = &_suf[1];
    }
    else
    {
      suffixStart = _suf.data();
    }
    _fName.resize(static_cast<unsigned long>(i));
    _fName.append(suffixStart);
    return true;
  }
  else
  {
    if (_suf[0] != '.')
    {
      _fName.append(1, '.');
    }
    _fName.append(_suf);
    return true;
  }
}

bool
MET_InitWriteField(MET_FieldRecordType * _mf, const char * _name, MET_ValueEnumType _type, double _v)
{
  strcpy(_mf->name, _name);
  _mf->type = _type;
  _mf->defined = true;
  _mf->length = 1;
  _mf->dependsOn = -1;
  _mf->required = false;
  _mf->terminateRead = false;
  _mf->value[0] = _v;
  return true;
}

bool
MET_InitReadField(MET_FieldRecordType * _mf,
                  const char *          _name,
                  MET_ValueEnumType     _type,
                  bool                  _required,
                  int                   _dependsOn,
                  size_t                _length)
{
  MET_CopyString(_mf->name, _name);
  _mf->type = _type;
  _mf->defined = false;
  _mf->dependsOn = _dependsOn;
  _mf->required = _required;
  _mf->terminateRead = false;
  _mf->length = static_cast<int>(_length);
  _mf->value[0] = 0;
  return true;
}

static bool
MET_SkipToVal(std::istream & fp, char separatorChar)
{
  int c;
  if (fp.eof())
  {
    return false;
  }

  c = fp.get();

  while (!fp.eof() && c != separatorChar && c != ':')
  {
    c = fp.get();
  }

  while (!fp.eof() && (c == separatorChar || c == ':' || IsBlank(c)))
  {
    c = fp.get();
  }

  if (fp.eof())
  {
    std::cerr << "Incomplete file record definition" << '\n';
    return false;
  }

  fp.putback(static_cast<char>(c));

  return true;
}

static bool
MET_IsComplete(std::vector<MET_FieldRecordType *> * fields)
{
  std::vector<MET_FieldRecordType *>::iterator fieldIter;
  for (fieldIter = fields->begin(); fieldIter != fields->end(); ++fieldIter)
  {
    if ((*fieldIter)->required && !(*fieldIter)->defined)
    {
      std::cerr << (*fieldIter)->name << " required and not defined." << '\n';
      return false;
    }
  }
  return true;
}

/*
 * libc++ may set 'fail' bit for value less than min
 */
bool
readFloatValue(std::istream & fp,
               double &       v,
               bool           less_than_min_to_zero = true)
{
  double x;
  fp >> x;
  if (fabs(x) < std::numeric_limits<double>::min())
  {
    if (less_than_min_to_zero)
    {
      x = 0;
    }
    if (fp.fail())
    {
      try
      {
        fp.clear();
      }
      catch (std::istream::failure & e)
      {
        std::cerr << "Error in readFloatValue\n" << e.what() << '\n';
        return false;
      }
    }
  }
  v = x;
  return true;
}

static bool
MET_CheckFieldLength(const MET_FieldRecordType * field, double length, bool isMatrix)
{
  const double count = isMatrix ? length * length : length;
  if (length >= 0 && count <= static_cast<double>(MET_MAX_NUMBER_OF_FIELD_VALUES))
  {
    return true;
  }
  std::cerr << field->name << ": array length out of range" << '\n';
  return false;
}

//
bool
MET_Read(std::istream &                       fp,
         std::vector<MET_FieldRecordType *> * fields,
         char                                 _met_SeperatorChar,
         bool                                 oneLine,
         bool                                 display_warnings,
         std::vector<MET_FieldRecordType *> * newFields)
{

  char   s[1024];
  size_t j;

  std::vector<MET_FieldRecordType *>::iterator fieldIter;

  unsigned int linecount = 0;
  while (!fp.eof())
  {
    int i = 0;
    unsigned char c = static_cast<unsigned char>(fp.get());
    while (!fp.eof() && c != _met_SeperatorChar && c != ':' && isspace(c))
    {
      c = static_cast<unsigned char>(fp.get());
    }
    // save name up to separator or end of line
    while (!fp.eof() && c != _met_SeperatorChar && c != ':' && c != '\r' && c != '\n' && i < 500)
    {
      s[i++] = c;
      c = static_cast<unsigned char>(fp.get());
    }
    if (fp.eof() || i >= 500)
    {
      break;
    }
    fp.putback(c);
    s[i] = '\0';

    // trim white space on name
    i--;
    while (i > 0 && IsBlank(s[i]))
    {
      s[i--] = '\0';
    }

    bool found = false;
    for (fieldIter = fields->begin(); fieldIter != fields->end(); ++fieldIter)
    {
      if (!strcmp((*fieldIter)->name, s))
      {
        if ((*fieldIter)->dependsOn >= 0)
        {
          if (!(*fields)[(*fieldIter)->dependsOn]->defined)
          {
            std::cerr << (*fieldIter)->name << " defined prior to defining ";
            std::cerr << (*fields)[(*fieldIter)->dependsOn]->name << '\n';
            return false;
          }
        }
        switch ((*fieldIter)->type)
        {
          case MET_NONE:
            fp.getline(s, 500);
            break;
          case MET_ASCII_CHAR:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            c = static_cast<unsigned char>(fp.get());
            (*fieldIter)->value[0] = static_cast<double>(c);
            fp.getline(s, 500);
            break;
          }
          default:
          case MET_CHAR:
          case MET_UCHAR:
          case MET_SHORT:
          case MET_USHORT:
          case MET_INT:
          case MET_UINT:
          case MET_LONG:
          case MET_ULONG:
          case MET_LONG_LONG:
          case MET_ULONG_LONG:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            fp >> (*fieldIter)->value[0];
            fp.getline(s, 500);
            break;
          }
          case MET_FLOAT:
          case MET_DOUBLE:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            if (!readFloatValue(fp, (*fieldIter)->value[0]))
            {
              return false;
            }
            fp.getline(s, 500);
            break;
          }
          case MET_STRING:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            auto * str = reinterpret_cast<MET_ASCII_CHAR_TYPE *>((*fieldIter)->value);
            fp.getline(str, 500);
            MET_StringStripEnd(str);
            (*fieldIter)->length = static_cast<int>(strlen(str));
            break;
          }
          case MET_CHAR_ARRAY:
          case MET_UCHAR_ARRAY:
          case MET_SHORT_ARRAY:
          case MET_USHORT_ARRAY:
          case MET_INT_ARRAY:
          case MET_UINT_ARRAY:
          case MET_LONG_ARRAY:
          case MET_ULONG_ARRAY:
          case MET_LONG_LONG_ARRAY:
          case MET_ULONG_LONG_ARRAY:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            if ((*fieldIter)->dependsOn >= 0)
            {
              if (!MET_CheckFieldLength(*fieldIter, (*fields)[(*fieldIter)->dependsOn]->value[0], false))
              {
                return false;
              }
              (*fieldIter)->length = static_cast<int>((*fields)[(*fieldIter)->dependsOn]->value[0]);
              for (j = 0; j < static_cast<size_t>((*fieldIter)->length); j++)
              {
                fp >> (*fieldIter)->value[j];
              }
            }
            else
            {
              if ((*fieldIter)->length <= 0)
              {
                std::cerr << "Arrays must have dependency or pre-specified lengths" << '\n';
                return false;
              }
              if (!MET_CheckFieldLength(*fieldIter, (*fieldIter)->length, false))
              {
                return false;
              }
              for (j = 0; j < static_cast<size_t>((*fieldIter)->length); j++)
              {
                fp >> (*fieldIter)->value[j];
              }
            }
            fp.getline(s, 500);
            break;
          }
          case MET_FLOAT_ARRAY:
          case MET_DOUBLE_ARRAY:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            if ((*fieldIter)->dependsOn >= 0)
            {
              if (!MET_CheckFieldLength(*fieldIter, (*fields)[(*fieldIter)->dependsOn]->value[0], false))
              {
                return false;
              }
              (*fieldIter)->length = static_cast<int>((*fields)[(*fieldIter)->dependsOn]->value[0]);
              for (j = 0; j < static_cast<size_t>((*fieldIter)->length); j++)
              {
                if (!readFloatValue(fp, (*fieldIter)->value[j]))
                {
                  return false;
                }
              }
            }
            else
            {
              if ((*fieldIter)->length <= 0)
              {
                std::cerr << "Arrays must have dependency or pre-specified lengths" << '\n';
                return false;
              }
              if (!MET_CheckFieldLength(*fieldIter, (*fieldIter)->length, false))
              {
                return false;
              }
              for (j = 0; j < static_cast<size_t>((*fieldIter)->length); j++)
              {
                if (!readFloatValue(fp, (*fieldIter)->value[j]))
                {
                  return false;
                }
              }
            }
            fp.getline(s, 500);
            break;
          }
          case MET_FLOAT_MATRIX:
          {
            MET_SkipToVal(fp, _met_SeperatorChar);
            if (fp.eof())
            {
              break;
            }
            if ((*fieldIter)->dependsOn >= 0)
            {
              if (!MET_CheckFieldLength(*fieldIter, (*fields)[(*fieldIter)->dependsOn]->value[0], true))
              {
                return false;
              }
              (*fieldIter)->length = static_cast<int>((*fields)[(*fieldIter)->dependsOn]->value[0]);
              for (j = 0; j < static_cast<size_t>((*fieldIter)->length) * (*fieldIter)->length; j++)
              {
                if (!readFloatValue(fp, (*fieldIter)->value[j]))
                {
                  return false;
                }
              }
            }
            else
            {
              if ((*fieldIter)->length <= 0)
              {
                std::cerr << "Arrays must have dependency or pre-specified lengths" << '\n';
                return false;
              }
              if (!MET_CheckFieldLength(*fieldIter, (*fieldIter)->length, true))
              {
                return false;
              }
              for (j = 0; j < static_cast<size_t>((*fieldIter)->length) * (*fieldIter)->length; j++)
              {
                if (!readFloatValue(fp, (*fieldIter)->value[j]))
                {
                  return false;
                }
              }
            }
            fp.getline(s, 500);
            break;
          }
          case MET_OTHER:
          {
            fp.getline(s, 500);
            break;
          }
        }
        found = true;
        (*fieldIter)->defined = true;
        if ((*fieldIter)->terminateRead)
        {
          return MET_IsComplete(fields);
        }
        break;
      }
    }
    if (!found)
    {
      if (newFields != nullptr)
      {
        MET_SkipToVal(fp, _met_SeperatorChar);
        if (fp.eof())
        {
          break;
        }
        auto * mF = new MET_FieldRecordType;
        MET_InitReadField(mF, s, MET_STRING, false);
        auto * str = reinterpret_cast<MET_ASCII_CHAR_TYPE *>(mF->value);
        fp.getline(str, sizeof(mF->value));
        MET_StringStripEnd(str);
        mF->length = static_cast<int>(strlen(str));
        newFields->push_back(mF);
      }
      else
      {
        if (display_warnings)
        {
          std::cerr << "Skipping unrecognized field " << s << '\n';
        }
        fp.getline(s, 500);
      }
    }
    if (oneLine && ++linecount > 3)
    {
      return MET_IsComplete(fields);
    }
  }

  return MET_IsComplete(fields);
}

// Workaround for ancient compilers.
#if defined(_MSC_VER) || defined(__HP_aCC)
static std::string
convert_ulonglong_to_string(MET_ULONG_LONG_TYPE val)
{
  std::string result;
  while (val > 0)
  {
    result = static_cast<char>((val % 10) + '0') + result;
    val /= 10;
  }
  return result;
}
#endif

//
bool
MET_Write(std::ostream & fp, std::vector<MET_FieldRecordType *> * fields, char _met_SeperatorChar)
{
  int                                          j;
  std::vector<MET_FieldRecordType *>::iterator fieldIter;
  for (fieldIter = fields->begin(); fieldIter != fields->end(); ++fieldIter)
  {
    switch ((*fieldIter)->type)
    {
      case MET_NONE:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " " << '\n';
        break;
      }
      case MET_ASCII_CHAR:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " ";
        fp << static_cast<MET_CHAR_TYPE>((*fieldIter)->value[0]) << '\n';
        break;
      }
      case MET_CHAR:
      case MET_SHORT:
      case MET_LONG:
      case MET_INT:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " ";
        fp << static_cast<MET_LONG_TYPE>((*fieldIter)->value[0]) << '\n';
        break;
      }
      case MET_LONG_LONG:
      {
#if defined(_MSC_VER) || defined(__HP_aCC)
        // NOTE: you cannot use __int64 in an ostream in MSV6 or HPUX
        fp << (double)((MET_LONG_LONG_TYPE)((*fieldIter)->value[0])) << std::endl;
        std::cerr << "Programs compiled using MSV6 or HPUX cannot"
                  << " write 64 bit ints" << std::endl;
        std::cerr << "  Writing as double instead."
                  << "  Loss of precision results." << std::endl;
#else
        fp << static_cast<MET_LONG_LONG_TYPE>((*fieldIter)->value[0]) << '\n';
#endif
        break;
      }
      case MET_UCHAR:
      case MET_USHORT:
      case MET_UINT:
      case MET_ULONG:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " ";
        fp << static_cast<MET_ULONG_TYPE>((*fieldIter)->value[0]) << '\n';
        break;
      }
      case MET_ULONG_LONG:
      { // ToDo: check why name was not printed here previously!
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " ";
#if defined(_MSC_VER) || defined(__HP_aCC)
        // NOTE: you cannot use __int64 in an ostream in MSV6 or HPUX
        fp << convert_ulonglong_to_string((MET_ULONG_LONG_TYPE)((*fieldIter)->value[0])) << std::endl;
#else
        fp << static_cast<MET_ULONG_LONG_TYPE>((*fieldIter)->value[0]) << '\n';
#endif
        break;
      }
      case MET_FLOAT:
      case MET_DOUBLE:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " ";
        fp << static_cast<MET_DOUBLE_TYPE>((*fieldIter)->value[0]) << '\n';
        break;
      }
      case MET_STRING:
      {
        if ((*fieldIter)->length == 0)
        {
          std::cerr << "Warning:";
          std::cerr << "The field " << (*fieldIter)->name << "has zero length. "
                    << "Refusing to write empty string value.";
          std::cerr << '\n';
        }
        fp << (*fieldIter)->name << " " << _met_SeperatorChar << " ";
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning:";
            std::cerr << "length and dependsOn values not equal"
                      << " in write";
            std::cerr << '\n';
          }
        }
        fp.write(reinterpret_cast<char *>((*fieldIter)->value), (*fieldIter)->length);
        fp << '\n';
        break;
      }
      case MET_CHAR_ARRAY:
      case MET_SHORT_ARRAY:
      case MET_INT_ARRAY:
      case MET_LONG_ARRAY:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar;
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning: ";
            std::cerr << "Length and dependsOn values not equal"
                      << " in write";
            std::cerr << '\n';
          }
        }
        for (j = 0; j < (*fieldIter)->length; j++)
        {
          fp << " " << static_cast<MET_LONG_TYPE>((*fieldIter)->value[j]);
        }
        fp << '\n';
        break;
      }
      case MET_LONG_LONG_ARRAY:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar;
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning: ";
            std::cerr << "Length and dependsOn values not equal"
                      << " in write";
            std::cerr << '\n';
          }
        }
        for (j = 0; j < (*fieldIter)->length; j++)
        {
#if defined(_MSC_VER) || defined(__HP_aCC)
          // NOTE: you cannot use __int64 in an ostream in MSV6 or HPUX
          fp << " " << (double)((MET_LONG_LONG_TYPE)((*fieldIter)->value[j]));
          std::cerr << "Programs compiled using MSV6 cannot"
                    << " write 64 bit ints" << std::endl;
          std::cerr << "  Writing as double instead."
                    << " Loss of precision results." << std::endl;
#else
          fp << " " << static_cast<MET_LONG_LONG_TYPE>((*fieldIter)->value[j]);
#endif
        }
        fp << '\n';
        break;
      }

      case MET_UCHAR_ARRAY:
      case MET_USHORT_ARRAY:
      case MET_UINT_ARRAY:
      case MET_ULONG_ARRAY:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar;
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning: ";
            std::cerr << "Length and dependsOn values not equal"
                      << " in write";
            std::cerr << '\n';
          }
        }
        for (j = 0; j < (*fieldIter)->length; j++)
        {
          fp << " " << static_cast<MET_ULONG_TYPE>((*fieldIter)->value[j]);
        }
        fp << '\n';
        break;
      }
      case MET_ULONG_LONG_ARRAY:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar;
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning: ";
            std::cerr << "Length and dependsOn values not equal"
                      << " in write";
            std::cerr << '\n';
          }
        }
        for (j = 0; j < (*fieldIter)->length; j++)
        {
#if defined(_MSC_VER) || defined(__HP_aCC)
          // NOTE: you cannot use __int64 in an ostream in MSV6
          fp << " " << (double)((MET_LONG_LONG_TYPE)((MET_ULONG_LONG_TYPE)((*fieldIter)->value[j])));
          std::cerr << "Programs compiled using MSV6 or HPUX"
                    << " cannot write 64 bit ints" << std::endl;
          std::cerr << " Writing as double instead."
                    << " Loss of precision results." << std::endl;
#else
          fp << " " << static_cast<MET_ULONG_LONG_TYPE>((*fieldIter)->value[j]);
#endif
        }
        fp << '\n';
        break;
      }

      case MET_FLOAT_ARRAY:
      case MET_DOUBLE_ARRAY:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar;
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning: ";
            std::cerr << "length and dependsOn values not equal in write";
            std::cerr << '\n';
          }
        }
        for (j = 0; j < (*fieldIter)->length; j++)
        {
          fp << " " << (*fieldIter)->value[j];
        }
        fp << '\n';
        break;
      }
      case MET_FLOAT_MATRIX:
      {
        fp << (*fieldIter)->name << " " << _met_SeperatorChar;
        if ((*fieldIter)->dependsOn >= 0)
        {
          if ((*fieldIter)->length != (*fields)[(*fieldIter)->dependsOn]->value[0])
          {
            std::cerr << "Warning: ";
            std::cerr << "length and dependsOn values not equal in write";
            std::cerr << '\n';
          }
        }
        for (j = 0; j < (*fieldIter)->length * (*fieldIter)->length; j++)
        {
          fp << " " << (*fieldIter)->value[j];
        }
        fp << '\n';
        break;
      }
      case MET_OTHER:
      {
        break;
      }
    }
  }
  return true;
}

bool
MET_WriteFieldToFile(std::ostream & _fp, const char * _fieldName, MET_ValueEnumType _pType, size_t _n, const void * _v)
{
  size_t              i;
  MET_FieldRecordType f;

  snprintf(f.name, sizeof(f.name), "%s", _fieldName);
  f.defined = false;
  f.dependsOn = -1;
  f.length = static_cast<int>(_n);
  f.required = false;
  f.type = _pType;
  switch (_pType)
  {
    case MET_ASCII_CHAR:
    case MET_CHAR:
    case MET_CHAR_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_CHAR_TYPE *>(_v))[i]);
      }
      break;
    case MET_UCHAR:
    case MET_UCHAR_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_UCHAR_TYPE *>(_v))[i]);
      }
      break;
    case MET_SHORT:
    case MET_SHORT_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_SHORT_TYPE *>(_v))[i]);
      }
      break;
    case MET_USHORT:
    case MET_USHORT_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_USHORT_TYPE *>(_v))[i]);
      }
      break;
    case MET_INT:
    case MET_INT_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_INT_TYPE *>(_v))[i]);
      }
      break;
    case MET_UINT:
    case MET_UINT_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_UINT_TYPE *>(_v))[i]);
      }
      break;
    case MET_LONG:
    case MET_LONG_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_LONG_TYPE *>(_v))[i]);
      }
      break;
    case MET_ULONG:
    case MET_ULONG_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_ULONG_TYPE *>(_v))[i]);
      }
      break;
    case MET_LONG_LONG:
    case MET_LONG_LONG_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_LONG_LONG_TYPE *>(_v))[i]);
      }
      break;
    case MET_ULONG_LONG:
    case MET_ULONG_LONG_ARRAY:
      for (i = 0; i < _n; i++)
      {
#if defined(_MSC_VER) || defined(__HP_aCC)
        // NOTE: you cannot use __int64 in an ostream in MSV6 or HPUX
        f.value[i] = (double)((MET_LONG_LONG_TYPE)(((const MET_ULONG_LONG_TYPE *)_v)[i]));
#else
        f.value[i] = static_cast<double>((static_cast<const MET_ULONG_LONG_TYPE *>(_v))[i]);
#endif
      }
      break;
    case MET_FLOAT:
    case MET_FLOAT_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_FLOAT_TYPE *>(_v))[i]);
      }
      break;
    case MET_DOUBLE:
    case MET_DOUBLE_ARRAY:
      for (i = 0; i < _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_DOUBLE_TYPE *>(_v))[i]);
      }
      break;
    case MET_STRING:
      strcpy(reinterpret_cast<MET_ASCII_CHAR_TYPE *>(f.value), static_cast<const MET_ASCII_CHAR_TYPE *>(_v));
      break;
    case MET_FLOAT_MATRIX:
      for (i = 0; i < _n * _n; i++)
      {
        f.value[i] = static_cast<double>((static_cast<const MET_FLOAT_TYPE *>(_v))[i]);
      }
      break;
    case MET_NONE:
    case MET_OTHER:
    default:
      break;
  }

  std::vector<MET_FieldRecordType *> l;
  l.clear();
  l.push_back(&f);
  MET_Write(_fp, &l);

  return true;
}

bool
MET_WriteFieldToFile(std::ostream & _fp, const char * _fieldName, MET_ValueEnumType _pType, double _v)
{
  MET_FieldRecordType f;

  snprintf(f.name, sizeof(f.name), "%s", _fieldName);
  f.defined = false;
  f.dependsOn = -1;
  f.length = 1;
  f.required = false;
  f.type = _pType;
  f.value[0] = _v;

  std::vector<MET_FieldRecordType *> l;
  l.clear();
  l.push_back(&f);
  MET_Write(_fp, &l);

  return true;
}

bool
MET_StringToInterpolationType(const char * _str, MET_InterpolationEnumType * _type)
{
  for (size_t i = 0; i < MET_NUM_INTERPOLATION_TYPES; i++)
  {
    if (!strcmp(MET_InterpolationTypeName[i], _str))
    {
      *_type = static_cast<MET_InterpolationEnumType>(i);
      return true;
    }
  }

  *_type = MET_NO_INTERPOLATION;

  return false;
}

bool
MET_InterpolationTypeToString(MET_InterpolationEnumType _type, char * _str)
{
  strcpy(_str, MET_InterpolationTypeName[static_cast<int>(_type)]);
  return true;
}

/** Make sure that all the byte are read and written as LSB */
void
MET_SwapByteIfSystemMSB(void * val, MET_ValueEnumType _type)
{
  if (!MET_SystemByteOrderMSB())
  {
    return;
  }

  int eSize;
  MET_SizeOfType(_type, &eSize);
  switch (eSize)
  {
    default:
    case 0:
    case 1:
    {
      break;
    }
    case 2:
    {
      MET_ByteOrderSwap2(val);
      break;
    }
    case 4:
    {
      MET_ByteOrderSwap4(val);
      break;
    }
    case 8:
    {
      MET_ByteOrderSwap8(val);
      break;
    }
  }
}


void MET_PrintFieldRecord(std::ostream & _fp, MET_FieldRecordType * _mf)
{
  if (_mf == nullptr)
  {
    _fp << "NULL Field Record" << '\n';
    return;
  }
  _fp << "Name = " << _mf->name << '\n';
  _fp << "Type = " << MET_ValueTypeName[_mf->type] << '\n';
  _fp << "Defined = " << _mf->defined << '\n';
  _fp << "Length = " << _mf->length << '\n';
  _fp << "DependsOn = " << _mf->dependsOn << '\n';
  _fp << "Required = " << _mf->required << '\n';
  _fp << "TerminateRead = " << _mf->terminateRead << '\n';
  _fp << "Value = ";
  if (!_mf->defined)
  {
    _fp << "Undefined" << '\n';
    return;
  }
  if (_mf->type == MET_STRING)
  {
    _fp << reinterpret_cast<char *>(_mf->value) << '\n';
  }
  else if (_mf->type == MET_ASCII_CHAR || _mf->type == MET_CHAR || _mf->type == MET_UCHAR ||
           _mf->type == MET_SHORT || _mf->type == MET_USHORT || _mf->type == MET_LONG ||
           _mf->type == MET_ULONG || _mf->type == MET_INT || _mf->type == MET_UINT ||
           _mf->type == MET_FLOAT || _mf->type == MET_DOUBLE)
  {
    _fp << _mf->name << " : " << _mf->value[0] << '\n';
  }
  else if (_mf->type == MET_CHAR_ARRAY || _mf->type == MET_UCHAR_ARRAY || _mf->type == MET_SHORT_ARRAY ||
           _mf->type == MET_USHORT_ARRAY || _mf->type == MET_INT_ARRAY || _mf->type == MET_UINT_ARRAY ||
           _mf->type == MET_FLOAT_ARRAY || _mf->type == MET_DOUBLE_ARRAY)
  {
    _fp << _mf->value[0];
    for (int i = 1; i < _mf->length; i++)
    {
      _fp << ", " << _mf->value[i];
    }
    _fp << '\n';
  }
  else if (_mf->type == MET_FLOAT_MATRIX)
  {
    _fp << '\n';
    int count = 0;
    for (int i = 0; i < _mf->length; i++)
    {
      _fp << _mf->value[count++];
      for (int j = 1; j < _mf->length; j++)
      {
        _fp << ", " << _mf->value[count++];
      }
      _fp << '\n';
    }
  }
}


#if (METAIO_USE_NAMESPACE)
};
#endif
