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
#ifndef itkStatisticsImageFilter_hxx
#define itkStatisticsImageFilter_hxx


#include "itkImageScanlineIterator.h"
#include "itkPrintHelper.h"

namespace itk
{
template <typename TInputImage>
StatisticsImageFilter<TInputImage>::StatisticsImageFilter()
{
  this->SetNumberOfRequiredInputs(1);

  Self::SetMinimum(NumericTraits<PixelType>::max());
  Self::SetMaximum(NumericTraits<PixelType>::NonpositiveMin());
  Self::SetMean(NumericTraits<RealType>::max());
  Self::SetSigma(NumericTraits<RealType>::max());
  Self::SetVariance(NumericTraits<RealType>::max());
  Self::SetSum(RealType{});
  Self::SetSumOfSquares(RealType{});
}

template <typename TInputImage>
DataObject::Pointer
StatisticsImageFilter<TInputImage>::MakeOutput(const DataObjectIdentifierType & name)
{
  if (name == "Minimum" || name == "Maximum")
  {
    return PixelObjectType::New();
  }
  if (name == "Mean" || name == "Sigma" || name == "Variance" || name == "Sum" || name == "SumOfSquares")
  {
    return RealObjectType::New();
  }
  return Superclass::MakeOutput(name);
}

template <typename TInputImage>
void
StatisticsImageFilter<TInputImage>::BeforeStreamedGenerateData()
{
  Superclass::BeforeStreamedGenerateData();

  m_Accumulator = Accumulator{};
}

template <typename TInputImage>
void
StatisticsImageFilter<TInputImage>::MergeAccumulator(Accumulator & into, Accumulator & from)
{
  into.m_Sum += from.m_Sum;
  into.m_SumOfSquares += from.m_SumOfSquares;
  into.m_Count += from.m_Count;
  into.m_Minimum = std::min(into.m_Minimum, from.m_Minimum);
  into.m_Maximum = std::max(into.m_Maximum, from.m_Maximum);
}

template <typename TInputImage>
void
StatisticsImageFilter<TInputImage>::AfterStreamedGenerateData()
{
  Superclass::AfterStreamedGenerateData();

  const SizeValueType count = m_Accumulator.m_Count;
  const RealType      sumOfSquares(m_Accumulator.m_SumOfSquares);
  const PixelType     minimum = m_Accumulator.m_Minimum;
  const PixelType     maximum = m_Accumulator.m_Maximum;
  const RealType      sum(m_Accumulator.m_Sum);

  const RealType mean = sum / static_cast<RealType>(count);
  const RealType variance =
    (sumOfSquares - (sum * sum / static_cast<RealType>(count))) / (static_cast<RealType>(count) - 1);
  const RealType sigma = std::sqrt(variance);

  // Set the outputs
  this->SetMinimum(minimum);
  this->SetMaximum(maximum);
  this->SetMean(mean);
  this->SetSigma(sigma);
  this->SetVariance(variance);
  this->SetSum(sum);
  this->SetSumOfSquares(sumOfSquares);
}

template <typename TInputImage>
void
StatisticsImageFilter<TInputImage>::StreamedGenerateData(unsigned int inputRequestedRegionNumber)
{
  Accumulator accumulator = this->ParallelReduceCurrentInputRegion(
    inputRequestedRegionNumber,
    Accumulator{},
    [this](const RegionType & region, Accumulator & partial) { this->AccumulateRegion(region, partial); },
    MergeAccumulator);
  MergeAccumulator(m_Accumulator, accumulator);
}

template <typename TInputImage>
void
StatisticsImageFilter<TInputImage>::AccumulateRegion(const RegionType & regionForThread,
                                                     Accumulator &      accumulator) const
{

  CompensatedSummation<RealType> sum = RealType{};
  CompensatedSummation<RealType> sumOfSquares = RealType{};
  SizeValueType                  count{};
  PixelType                      min = NumericTraits<PixelType>::max();
  PixelType                      max = NumericTraits<PixelType>::NonpositiveMin();

  ImageScanlineConstIterator it(this->GetInput(), regionForThread);

  // do the work
  while (!it.IsAtEnd())
  {
    while (!it.IsAtEndOfLine())
    {
      const PixelType & value = it.Get();
      const auto        realValue = static_cast<RealType>(value);
      min = std::min(min, value);
      max = std::max(max, value);

      sum += realValue;
      sumOfSquares += (realValue * realValue);
      ++count;
      ++it;
    }
    it.NextLine();
  }

  accumulator = Accumulator{ sum, sumOfSquares, count, min, max };
}

template <typename TImage>
void
StatisticsImageFilter<TImage>::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);

  print_helper::PrintNumericTrait(os, indent, "Count", this->m_Accumulator.m_Count);
  print_helper::PrintNumericTrait(os, indent, "Minimum", this->GetMinimum());
  print_helper::PrintNumericTrait(os, indent, "Maximum", this->GetMaximum());
  os << indent << "Sum: " << this->GetSum() << std::endl;
  os << indent << "Mean: " << this->GetMean() << std::endl;
  os << indent << "Sigma: " << this->GetSigma() << std::endl;
  os << indent << "Variance: " << this->GetVariance() << std::endl;
  os << indent << "SumOfSquares: " << this->GetSumOfSquares() << std::endl;
}
} // end namespace itk
#endif
