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
#ifndef itkFrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex_h
#define itkFrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex_h

#include "itkFrequencyShiftedFFTLayoutImageRegionIteratorWithIndex.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex
 * \brief Read-only FrequencyShiftedFFTLayoutImageRegionIteratorWithIndex:
 * FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex<TImage> behaves as
 * FrequencyShiftedFFTLayoutImageRegionIteratorWithIndex<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKImageFrequency
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex
  : public FrequencyShiftedFFTLayoutImageRegionIteratorWithIndex<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex;
  using Superclass = FrequencyShiftedFFTLayoutImageRegionIteratorWithIndex<std::add_const_t<TImage>>;

  using Superclass::Superclass;

  FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex() = default;

  /** Conversion from FrequencyShiftedFFTLayoutImageRegionIteratorWithIndex<const TImage>. */
  FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex(const TImage *, const typename TImage::RegionType &)
  -> FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex<TImage>;

template <typename TImage>
FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex<std::remove_const_t<TImage>>;

template <typename TImage>
FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex(const ImageIteratorWithIndex<TImage> &)
  -> FrequencyShiftedFFTLayoutImageRegionConstIteratorWithIndex<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
