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
#ifndef itkSharedMorphologyUtilities_hxx
#define itkSharedMorphologyUtilities_hxx

#include "itkImageRegionConstIterator.h"
#include <algorithm> // For partition_point.

namespace itk
{
/**
 * \class SharedMorphUtilities
 * \brief functionality in common for anchor and VanHerkGilWerman openings/closings and
 * erosions/dilation
 *
 */

template <typename TRegion, typename TLine>
bool
NeedToDoFace(const TRegion AllImage, const TRegion face, const TLine line)
{
  // can't use the continuous IsInside (even if I could get it to
  // work) because on the edge doesn't count as inside for this test

  // If the component of the vector orthogonal to the face doesn't go
  // inside the image then we can ignore the face

  // find the small dimension of the face - should only be one
  typename TRegion::IndexType ISt = AllImage.GetIndex();

  typename TRegion::SizeType  FSz = face.GetSize();
  typename TRegion::IndexType FSt = face.GetIndex();

  unsigned int smallDim = 0;
  for (unsigned int i = 0; i < AllImage.GetImageDimension(); ++i)
  {
    if (FSz[i] == 1)
    {
      smallDim = i;
      break;
    }
  }
  const IndexValueType startI = ISt[smallDim];
  const IndexValueType facePos = FSt[smallDim] + FSz[smallDim] - 1;
  if (facePos == startI)
  {
    // at the start of dimension - vector must be positive
    if (line[smallDim] > 0.000001)
    {
      return true;
    }
    // some small angle that we consider to be zero - should be more rigorous
  }
  else
  {
    // at the end of dimension - vector must be positive
    if (line[smallDim] < -0.000001)
    {
      return true;
    }
  }
  return false;
}

template <typename TImage, typename TBres, typename TLine>
int
ComputeStartEnd(const typename TImage::IndexType  StartIndex,
                const TLine                       itkNotUsed(line),
                const float                       itkNotUsed(tol),
                const typename TBres::OffsetArray LineOffsets,
                const typename TImage::RegionType AllImage,
                unsigned int &                    start,
                unsigned int &                    end)
{
  // Along a Bresenham line each coordinate only increases or only decreases.
  // So for each dimension, the positions that are inside the image form one
  // range, which a binary search finds exactly. The result is the
  // intersection of these ranges.
  using OffsetType = typename TBres::OffsetArray::value_type;

  auto first = LineOffsets.begin();
  auto last = LineOffsets.end();
  for (unsigned int i = 0; i < TImage::ImageDimension && first != last; ++i)
  {
    const OffsetValueType lowest = AllImage.GetIndex(i) - StartIndex[i];
    const OffsetValueType highest = lowest + static_cast<OffsetValueType>(AllImage.GetSize(i)) - 1;
    if (LineOffsets.front()[i] <= LineOffsets.back()[i])
    {
      first = std::partition_point(first, last, [i, lowest](const OffsetType & offset) { return offset[i] < lowest; });
      last =
        std::partition_point(first, last, [i, highest](const OffsetType & offset) { return offset[i] <= highest; });
    }
    else
    {
      first =
        std::partition_point(first, last, [i, highest](const OffsetType & offset) { return offset[i] > highest; });
      last = std::partition_point(first, last, [i, lowest](const OffsetType & offset) { return offset[i] >= lowest; });
    }
  }
  if (first == last)
  {
    // no intersection
    start = end = 0;
    return 0;
  }
  start = static_cast<unsigned int>(first - LineOffsets.begin());
  end = static_cast<unsigned int>(last - LineOffsets.begin()) - 1;
  return 1;
}

template <typename TImage, typename TBres>
void
CopyLineToImage(const typename TImage::Pointer            output,
                const typename TImage::IndexType          StartIndex,
                const typename TBres::OffsetArray         LineOffsets,
                std::vector<typename TImage::PixelType> & outbuffer,
                const unsigned int                        start,
                const unsigned int                        end)
{
  const unsigned int size = end - start + 1;

  for (unsigned int i = 0; i < size; ++i)
  {
    // itkAssertInDebugAndIgnoreInReleaseMacro(start + i >= 0);
    itkAssertInDebugAndIgnoreInReleaseMacro(start + i < LineOffsets.size());
    output->SetPixel(StartIndex + LineOffsets[start + i], outbuffer[i + 1]); // compat
  }
}

template <typename TInputImage, typename TLine>
typename TInputImage::RegionType
MakeEnlargedFace(const typename TInputImage::ConstPointer itkNotUsed(input),
                 const typename TInputImage::RegionType   AllImage,
                 const TLine                              line)
{
  // figure out the dominant direction of the line
  float        MaxComp = NumericTraits<float>::NonpositiveMin();
  unsigned int DomDir = 0;
  for (unsigned int i = 0; i < TInputImage::RegionType::ImageDimension; ++i)
  {
    const auto abs_line_elmt_tmp = itk::Math::Absolute(line[i]);
    if (abs_line_elmt_tmp > MaxComp)
    {
      MaxComp = abs_line_elmt_tmp;
      DomDir = i;
    }
  }

  // AllImage may have size 1 along dimensions other than DomDir.
  typename TInputImage::RegionType RelevantRegion = AllImage;
  RelevantRegion.SetSize(DomDir, 1);
  bool foundFace = true;
  if (line[DomDir] < -0.000001)
  {
    RelevantRegion.SetIndex(DomDir,
                            AllImage.GetIndex(DomDir) + static_cast<IndexValueType>(AllImage.GetSize(DomDir)) - 1);
  }
  else if (line[DomDir] <= 0.000001)
  {
    foundFace = false;
  }
  if (foundFace)
  {
    // enlarge the region so that sweeping the line across it will
    // cause all pixels to be visited.
    // figure out how much extra each other dimension needs to be extended
    typename TInputImage::SizeType  NewSize = RelevantRegion.GetSize();
    typename TInputImage::IndexType NewStart = RelevantRegion.GetIndex();
    const unsigned int              NonFaceLen = AllImage.GetSize()[DomDir];
    for (unsigned int i = 0; i < TInputImage::RegionType::ImageDimension; ++i)
    {
      if (i != DomDir)
      {
        auto Pad = Math::Ceil<int>(static_cast<float>(NonFaceLen) * line[i] / Math::Absolute(line[DomDir]));
        if (Pad < 0)
        {
          // just increase the size - no need to change the start
          NewSize[i] += itk::Math::Absolute(Pad) + 1;
        }
        else
        {
          // change the size and index
          NewSize[i] += Pad + 1;
          NewStart[i] -= Pad + 1;
        }
      }
    }
    RelevantRegion = { NewStart, NewSize };
  }
  else
  {
    std::cout << "Line " << line << " doesn't correspond to a face" << std::endl;
  }

  return RelevantRegion;
}

template <typename TImage, typename TBres, typename TLine>
int
FillLineBuffer(typename TImage::ConstPointer             input,
               const typename TImage::IndexType          StartIndex,
               const TLine                               line, // unit vector
               const float                               tol,
               const typename TBres::OffsetArray         LineOffsets,
               const typename TImage::RegionType         AllImage,
               std::vector<typename TImage::PixelType> & inbuffer,
               unsigned int &                            start,
               unsigned int &                            end)
{
  const int status = ComputeStartEnd<TImage, TBres, TLine>(StartIndex, line, tol, LineOffsets, AllImage, start, end);
  if (!status)
  {
    return status;
  }
  const unsigned int size = end - start + 1;
  // compat
  for (unsigned int i = 0; i < size; ++i)
  {
    itkAssertInDebugAndIgnoreInReleaseMacro(start + i < LineOffsets.size());
    inbuffer[i + 1] = input->GetPixel(StartIndex + LineOffsets[start + i]);
  }
  return 1;
}

template <typename TLine>
unsigned int
GetLinePixels(const TLine line)
{
  float N = line.GetNorm();
  float correction = 0.0;

  for (unsigned int i = 0; i < TLine::Dimension; ++i)
  {
    const float tt = itk::Math::Absolute(line[i] / N);
    if (tt > correction)
    {
      correction = tt;
    }
  }

  N *= correction;
  return static_cast<int>(N + 0.5);
}
} // namespace itk

#endif
