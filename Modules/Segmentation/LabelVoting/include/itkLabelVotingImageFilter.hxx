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
#ifndef itkLabelVotingImageFilter_hxx
#define itkLabelVotingImageFilter_hxx


#include "itkImageScanlineIterator.h"
#include "itkImageScanlineConstIterator.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionConstIterator.h"
#include "itkTotalProgressReporter.h"

#include "itkMath.h"
#include "itkPrintHelper.h"

namespace itk
{
template <typename TInputImage, typename TOutputImage>
LabelVotingImageFilter<TInputImage, TOutputImage>::LabelVotingImageFilter()
  : m_LabelForUndecidedPixels(0)
{
  this->ThreaderUpdateProgressOff();
}

template <typename TInputImage, typename TOutputImage>
auto
LabelVotingImageFilter<TInputImage, TOutputImage>::ComputeMaximumInputValue() -> InputPixelType
{
  InputPixelType maxLabel = 0;


  // Record the number of indexed inputs
  const size_t numberOfInputIndexes = this->GetNumberOfIndexedInputs();

  for (size_t i = 0; i < numberOfInputIndexes; ++i)
  {
    const InputImageType *     inputImage = this->GetInput(i);
    ImageScanlineConstIterator it(inputImage, inputImage->GetBufferedRegion());
    for (; !it.IsAtEnd(); it.NextLine())
    {
      for (; !it.IsAtEndOfLine(); ++it)
      {
        maxLabel = std::max(maxLabel, it.Get());
      }
    }
  }

  return maxLabel;
}

template <typename TInputImage, typename TOutputImage>
void
LabelVotingImageFilter<TInputImage, TOutputImage>::BeforeThreadedGenerateData()
{
  Superclass::BeforeThreadedGenerateData();

  // Determine the maximum label in all input images
  this->m_TotalLabelCount = static_cast<size_t>(this->ComputeMaximumInputValue()) + 1;

  if (!this->m_HasLabelForUndecidedPixels)
  {
    if (this->m_TotalLabelCount > itk::NumericTraits<OutputPixelType>::max())
    {
      itkExceptionMacro(
        "No label available for undecided pixels: total label count ("
        << this->m_TotalLabelCount << ") exceeds the output pixel type maximum ("
        << static_cast<typename NumericTraits<OutputPixelType>::PrintType>(NumericTraits<OutputPixelType>::max())
        << "). Call SetLabelForUndecidedPixels() to choose one explicitly.");
    }
    this->m_LabelForUndecidedPixels = static_cast<OutputPixelType>(this->m_TotalLabelCount);
  }

  // Allocate the output image
  const typename TOutputImage::Pointer output = this->GetOutput();
  output->SetBufferedRegion(output->GetRequestedRegion());
  output->Allocate();
}

template <typename TInputImage, typename TOutputImage>
void
LabelVotingImageFilter<TInputImage, TOutputImage>::DynamicThreadedGenerateData(
  const OutputImageRegionType & outputRegionForThread)
{

  const typename TOutputImage::Pointer output = this->GetOutput();

  TotalProgressReporter progress(this, output->GetRequestedRegion().GetNumberOfPixels());

  // Record the number of indexed inputs
  const size_t numberOfInputIndexes = this->GetNumberOfIndexedInputs();

  // Create and initialize all input image iterators
  std::vector<ImageRegionConstIterator<TInputImage>> it(numberOfInputIndexes);
  for (size_t i = 0; i < numberOfInputIndexes; ++i)
  {
    it[i] = ImageRegionConstIterator(this->GetInput(i), outputRegionForThread);
  }

  std::vector<unsigned int> votesByLabel(this->m_TotalLabelCount);

  for (ImageRegionIterator out(output, outputRegionForThread); !out.IsAtEnd(); ++out)
  {
    // Reset number of votes per label for all labels
    std::fill_n(votesByLabel.begin(), this->m_TotalLabelCount, 0);

    // count number of votes for the labels
    for (unsigned int i = 0; i < numberOfInputIndexes; ++i)
    {
      const InputPixelType label = it[i].Get();
      if (NumericTraits<InputPixelType>::IsNonnegative(label))
      {
        ++votesByLabel[label];
      }
      ++(it[i]);
    }

    // Determine the label with the most votes for this pixel
    out.Set(0);
    unsigned int maxVotes = votesByLabel[0];
    for (size_t l = 1; l < this->m_TotalLabelCount; ++l)
    {
      if (votesByLabel[l] > maxVotes)
      {
        maxVotes = votesByLabel[l];
        out.Set(static_cast<OutputPixelType>(l));
      }
      else
      {
        if (votesByLabel[l] == maxVotes)
        {
          out.Set(this->m_LabelForUndecidedPixels);
        }
      }
    }
    progress.CompletedPixel();
  }
}

template <typename TInputImage, typename TOutputImage>
void
LabelVotingImageFilter<TInputImage, TOutputImage>::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);

  print_helper::PrintNumericTrait(os, indent, "LabelForUndecidedPixels", m_HasLabelForUndecidedPixels);
  itkPrintSelfBooleanMacro(HasLabelForUndecidedPixels);
  os << indent << "TotalLabelCount: " << m_TotalLabelCount << std::endl;
}
} // end namespace itk

#endif
