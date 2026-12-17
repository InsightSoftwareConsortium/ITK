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
#ifndef itkFrameAverageVideoFilter_hxx
#define itkFrameAverageVideoFilter_hxx


#include "itkImageRegionConstIterator.h"
#include "itkImageScanlineIterator.h"
#include "itkImageScanlineConstIterator.h"
#include "itkNumericTraits.h"

namespace itk
{

//
// Constructor
//
template <typename TInputVideoStream, typename TOutputVideoStream>
FrameAverageVideoFilter<TInputVideoStream, TOutputVideoStream>::FrameAverageVideoFilter()
{
  // Default to average over 2 frames
  this->TemporalProcessObject::m_UnitInputNumberOfFrames = 2;

  // Always output a single frame
  this->TemporalProcessObject::m_UnitOutputNumberOfFrames = 1;

  // The output frame gets the number of the first frame in the set
  this->TemporalProcessObject::m_InputStencilCurrentFrameIndex = 0;

  // Move forward one frame of input for every frame of output
  this->TemporalProcessObject::m_FrameSkipPerOutput = 1;
}


//
// PrintSelf
//
template <typename TInputVideoStream, typename TOutputVideoStream>
void
FrameAverageVideoFilter<TInputVideoStream, TOutputVideoStream>::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);
  os << indent << "NumberOfFrames: " << this->TemporalProcessObject::m_UnitInputNumberOfFrames << std::endl;
}


//
// SetNumberOfFrames
//
template <typename TInputVideoStream, typename TOutputVideoStream>
void
FrameAverageVideoFilter<TInputVideoStream, TOutputVideoStream>::SetNumberOfFrames(SizeValueType numFrames)
{
  this->TemporalProcessObject::m_UnitInputNumberOfFrames = numFrames;
  this->Modified();
}


//
// GetNumberOfFrames
//
template <typename TInputVideoStream, typename TOutputVideoStream>
SizeValueType
FrameAverageVideoFilter<TInputVideoStream, TOutputVideoStream>::GetNumberOfFrames()
{
  return this->TemporalProcessObject::m_UnitInputNumberOfFrames;
}


//
// ThreadedGenerateData
//
template <typename TInputVideoStream, typename TOutputVideoStream>
void
FrameAverageVideoFilter<TInputVideoStream, TOutputVideoStream>::ThreadedGenerateData(
  const OutputFrameSpatialRegionType & outputRegionForThread,
  int                                  itkNotUsed(threadId))
{
  // Get the input and output video streams
  const InputVideoStreamType * input = this->GetInput();
  OutputVideoStreamType *      output = this->GetOutput();
  const SizeValueType          numFrames = this->TemporalProcessObject::m_UnitInputNumberOfFrames;

  // Get output frame number
  const typename OutputVideoStreamType::TemporalRegionType outReqTempRegion = output->GetRequestedTemporalRegion();
  const SizeValueType                                      outputFrameNumber = outReqTempRegion.GetFrameStart();

  const typename InputVideoStreamType::TemporalRegionType inReqTempRegion = input->GetRequestedTemporalRegion();
  const SizeValueType                                     inputStart = inReqTempRegion.GetFrameStart();
  const SizeValueType                                     inputDuration = inReqTempRegion.GetFrameDuration();

  // Make sure we've got the right duration
  if (inputDuration != numFrames)
  {
    itkExceptionStringMacro("Incorrect number of input frames");
  }

  // Get iterators for the input frames
  std::vector<ImageScanlineConstIterator<InputFrameType>> inputIters;
  for (SizeValueType i = inputStart; i < inputStart + numFrames; ++i)
  {
    inputIters.emplace_back(input->GetFrame(i), outputRegionForThread);
  }

  // Get the output frame and its iterator
  OutputFrameType *     outFrame = output->GetFrame(outputFrameNumber);
  ImageScanlineIterator outIter(outFrame, outputRegionForThread);

  // Average the input frames at each pixel of the output region
  using OutputPixelRealType = typename NumericTraits<OutputPixelType>::RealType;
  while (!outIter.IsAtEnd())
  {
    while (!outIter.IsAtEndOfLine())
    {
      // Get values for each input frame
      OutputPixelRealType val = 0;
      for (SizeValueType i = 0; i < numFrames; ++i)
      {
        val += (OutputPixelRealType)(inputIters[i].Get()) / (OutputPixelRealType)numFrames;
      }

      // Compute the average and set the output pixel's value
      outIter.Set((OutputPixelType)val);

      // Update the iterators
      ++outIter;
      for (SizeValueType i = 0; i < numFrames; ++i)
      {
        ++inputIters[i];
      }
    }
    outIter.NextLine();
    for (SizeValueType i = 0; i < numFrames; ++i)
    {
      inputIters[i].NextLine();
    }
  }
}

} // end namespace itk

#endif
