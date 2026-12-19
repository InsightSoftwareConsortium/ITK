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
#ifndef itkBSplineDecompositionImageFilter_hxx
#define itkBSplineDecompositionImageFilter_hxx
#include "itkImageAlgorithm.h"
#include "itkVector.h"
#include "itkPrintHelper.h"

namespace itk
{

template <typename TInputImage, typename TOutputImage>
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::BSplineDecompositionImageFilter()
{
  this->SetSplineOrder(3);
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::PrintSelf(std::ostream & os, Indent indent) const
{
  using namespace print_helper;

  Superclass::PrintSelf(os, indent);

  os << indent << "Data Length: " << m_DataLength << std::endl;
  os << indent << "Spline Order: " << m_SplineOrder << std::endl;
  os << indent << "SplinePoles: " << m_SplinePoles << std::endl;
  os << indent << "Number Of Poles: " << m_NumberOfPoles << std::endl;
  os << indent << "Tolerance: " << m_Tolerance << std::endl;
}

template <typename TInputImage, typename TOutputImage>
bool
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::DataToCoefficients1D(CoefficientsVectorType & scratch) const
{
  // See Unser, 1993, Part II, Equation 2.5,
  // or Unser, 1999, Box 2. for an explanation.

  const SizeValueType dataLength = scratch.size();
  double              c0 = 1.0;

  if (dataLength == 1) // Required by mirror boundaries
  {
    return false;
  }

  // Compute over all gain
  for (unsigned int k = 0; k < m_NumberOfPoles; ++k)
  {
    // Note for cubic splines lambda = 6
    c0 = c0 * (1.0 - m_SplinePoles[k]) * (1.0 - 1.0 / m_SplinePoles[k]);
  }

  // Apply the gain
  for (SizeValueType n = 0; n < dataLength; ++n)
  {
    scratch[n] *= c0;
  }

  // Loop over all poles
  for (unsigned int k = 0; k < m_NumberOfPoles; ++k)
  {
    // Causal initialization
    this->SetInitialCausalCoefficient(scratch, m_SplinePoles[k]);
    // Causal recursion
    for (SizeValueType n = 1; n < dataLength; ++n)
    {
      scratch[n] += m_SplinePoles[k] * scratch[n - 1];
    }

    // anticausal initialization
    this->SetInitialAntiCausalCoefficient(scratch, m_SplinePoles[k]);
    // anticausal recursion
    for (int n = dataLength - 2; 0 <= n; n--)
    {
      scratch[n] = m_SplinePoles[k] * (scratch[n + 1] - scratch[n]);
    }
  }
  return true;
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::SetSplineOrder(unsigned int SplineOrder)
{
  if (SplineOrder == m_SplineOrder)
  {
    return;
  }
  m_SplinePoles.clear();
  m_SplineOrder = SplineOrder;
  this->SetPoles();
  this->Modified();
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::SetPoles()
{
  // See Unser, 1997. Part II, Table I for Pole values.
  // See also, Handbook of Medical Imaging, Processing and Analysis, Ed. Isaac
  // N. Bankman, 2000, pg. 416.
  switch (m_SplineOrder)
  {
    case 3:
      m_NumberOfPoles = 1;
      m_SplinePoles.resize(m_NumberOfPoles);
      m_SplinePoles.at(0) = std::sqrt(3.0) - 2.0;
      break;
    case 0:
      m_NumberOfPoles = 0;
      break;
    case 1:
      m_NumberOfPoles = 0;
      break;
    case 2:
      m_NumberOfPoles = 1;
      m_SplinePoles.resize(m_NumberOfPoles);
      m_SplinePoles.at(0) = std::sqrt(8.0) - 3.0;
      break;
    case 4:
      m_NumberOfPoles = 2;
      m_SplinePoles.resize(m_NumberOfPoles);
      m_SplinePoles.at(0) = std::sqrt(664.0 - std::sqrt(438976.0)) + std::sqrt(304.0) - 19.0;
      m_SplinePoles.at(1) = std::sqrt(664.0 + std::sqrt(438976.0)) - std::sqrt(304.0) - 19.0;
      break;
    case 5:
      m_NumberOfPoles = 2;
      m_SplinePoles.resize(m_NumberOfPoles);
      m_SplinePoles.at(0) = std::sqrt(135.0 / 2.0 - std::sqrt(17745.0 / 4.0)) + std::sqrt(105.0 / 4.0) - 13.0 / 2.0;
      m_SplinePoles.at(1) = std::sqrt(135.0 / 2.0 + std::sqrt(17745.0 / 4.0)) - std::sqrt(105.0 / 4.0) - 13.0 / 2.0;
      break;
    default:
      // SplineOrder not implemented yet.
      itkExceptionStringMacro(
        "SplineOrder must be between 0 and 5. Requested spline order has not been implemented yet.");
      break;
  }
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::SetInitialCausalCoefficient(
  CoefficientsVectorType & scratch,
  double                   z) const
{
  // See Unser, 1999, Box 2 for explanation

  const SizeValueType dataLength = scratch.size();
  double              zn = z;

  if (m_Tolerance > 0.0)
  {
    if (const auto horizon = static_cast<SizeValueType>(std::ceil(std::log(m_Tolerance) / std::log(std::abs(z))));
        horizon < dataLength)
    {
      // Accelerated loop
      CoeffType sum = scratch[0]; // verify this
      for (SizeValueType n = 1; n < horizon; ++n)
      {
        sum += zn * scratch[n];
        zn *= z;
      }
      scratch[0] = sum;

      // Return early.
      return;
    }
  }

  // Full loop
  const double iz = 1.0 / z;
  double       z2n = std::pow(z, static_cast<double>(dataLength - 1));
  CoeffType    sum = scratch[0] + z2n * scratch[dataLength - 1];
  z2n *= z2n * iz;
  for (SizeValueType n = 1; n <= (dataLength - 2); ++n)
  {
    sum += (zn + z2n) * scratch[n];
    zn *= z;
    z2n *= iz;
  }
  scratch[0] = sum / (1.0 - zn * zn);
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::SetInitialAntiCausalCoefficient(
  CoefficientsVectorType & scratch,
  double                   z) const
{
  // This initialization corresponds to mirror boundaries.
  // See Unser, 1999, Box 2 for explanation.
  // Also see erratum at http://bigwww.epfl.ch/publications/unser9902.html
  const SizeValueType dataLength = scratch.size();
  scratch[dataLength - 1] = (z / (z * z - 1.0)) * (z * scratch[dataLength - 2] + scratch[dataLength - 1]);
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::DataToCoefficientsND()
{
  TOutputImage * const output = this->GetOutput();

  // Initialize coefficient array
  this->CopyImageToImage(); // Coefficients are initialized to the input data

  MultiThreaderBase * const multiThreader = this->GetMultiThreader();
  multiThreader->SetNumberOfWorkUnits(this->GetNumberOfWorkUnits());

  // Loop through each dimension
  for (unsigned int n = 0; n < ImageDimension; ++n)
  {
    // The lines along this dimension are independent of each other: each work unit has its own scratch.
    multiThreader->template ParallelizeImageRegionRestrictDirection<ImageDimension>(
      n,
      output->GetBufferedRegion(),
      [this, output, n](const typename TOutputImage::RegionType & region) {
        CoefficientsVectorType scratch(m_DataLength[n]);

        // Initialize iterators
        OutputLinearIterator CIterator(output, region);
        CIterator.SetDirection(n);
        // For each data vector. On abort, a work unit stops without throwing: not every threader rethrows it.
        while (!CIterator.IsAtEnd() && !this->GetAbortGenerateData())
        {
          // Copy coefficients to scratch
          CopyCoefficientsToScratch(CIterator, scratch);

          // Perform 1D BSpline calculations
          this->DataToCoefficients1D(scratch);

          // Copy scratch back to coefficients.
          // Brings us back to the end of the line we were working on.
          CIterator.GoToBeginOfLine();
          CopyScratchToCoefficients(CIterator, scratch);
          CIterator.NextLine();
        }
      },
      nullptr);

    // As ProgressReporter does: an abort asked for by this progress event is seen too.
    this->UpdateProgress(static_cast<float>(n + 1) / ImageDimension);
    if (this->GetAbortGenerateData())
    {
      throw ProcessAborted(__FILE__, __LINE__);
    }
  }
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::CopyImageToImage()
{
  const TInputImage * const inputImage = this->GetInput();
  TOutputImage * const      outputImage = this->GetOutput();
  ImageAlgorithm::Copy(inputImage, outputImage, inputImage->GetBufferedRegion(), outputImage->GetBufferedRegion());
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::CopyScratchToCoefficients(
  OutputLinearIterator &         Iter,
  const CoefficientsVectorType & scratch)
{
  using OutputPixelType = typename TOutputImage::PixelType;
  typename TOutputImage::SizeValueType j = 0;
  while (!Iter.IsAtEndOfLine())
  {
    Iter.Set(static_cast<OutputPixelType>(scratch[j]));
    ++Iter;
    ++j;
  }
}

/**
 */
template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::CopyCoefficientsToScratch(OutputLinearIterator &   Iter,
                                                                                      CoefficientsVectorType & scratch)
{
  typename TOutputImage::SizeValueType j = 0;

  while (!Iter.IsAtEndOfLine())
  {
    scratch[j] = static_cast<CoeffType>(Iter.Get());
    ++Iter;
    ++j;
  }
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::GenerateInputRequestedRegion()
{
  // This filter requires all of the input image to be in the buffer
  const InputImagePointer inputPtr = const_cast<TInputImage *>(this->GetInput());

  if (inputPtr)
  {
    inputPtr->SetRequestedRegionToLargestPossibleRegion();
  }
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::EnlargeOutputRequestedRegion(DataObject * output)
{
  // This filter requires all of the input image to be in the buffer
  auto * imgData = dynamic_cast<TOutputImage *>(output);
  if (imgData)
  {
    imgData->SetRequestedRegionToLargestPossibleRegion();
  }
}

template <typename TInputImage, typename TOutputImage>
void
BSplineDecompositionImageFilter<TInputImage, TOutputImage>::GenerateData()
{
  m_DataLength = this->GetInput()->GetBufferedRegion().GetSize();

  // Allocate memory for output image
  const OutputImagePointer outputPtr = this->GetOutput();
  outputPtr->SetBufferedRegion(outputPtr->GetRequestedRegion());
  outputPtr->Allocate();

  // Calculate actual output
  this->DataToCoefficientsND();
}
} // namespace itk

#endif
