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
#ifndef itkFrequencyFFTLayoutImageRegionConstIteratorWithIndex_h
#define itkFrequencyFFTLayoutImageRegionConstIteratorWithIndex_h

#include "itkFrequencyFFTLayoutImageRegionIteratorWithIndex.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class FrequencyFFTLayoutImageRegionConstIteratorWithIndex
 * \brief Read-only FrequencyFFTLayoutImageRegionIteratorWithIndex:
 * FrequencyFFTLayoutImageRegionConstIteratorWithIndex<TImage> behaves as
 * FrequencyFFTLayoutImageRegionIteratorWithIndex<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKImageFrequency
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT FrequencyFFTLayoutImageRegionConstIteratorWithIndex
  : public FrequencyFFTLayoutImageRegionIteratorWithIndex<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = FrequencyFFTLayoutImageRegionConstIteratorWithIndex;
  using Superclass = FrequencyFFTLayoutImageRegionIteratorWithIndex<std::add_const_t<TImage>>;

  using Superclass::Superclass;

  FrequencyFFTLayoutImageRegionConstIteratorWithIndex() = default;

  /** Conversion from FrequencyFFTLayoutImageRegionIteratorWithIndex<const TImage>. */
  FrequencyFFTLayoutImageRegionConstIteratorWithIndex(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
FrequencyFFTLayoutImageRegionConstIteratorWithIndex(const TImage *, const typename TImage::RegionType &)
  -> FrequencyFFTLayoutImageRegionConstIteratorWithIndex<TImage>;

template <typename TImage>
FrequencyFFTLayoutImageRegionConstIteratorWithIndex(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> FrequencyFFTLayoutImageRegionConstIteratorWithIndex<std::remove_const_t<TImage>>;

template <typename TImage>
FrequencyFFTLayoutImageRegionConstIteratorWithIndex(const ImageIteratorWithIndex<TImage> &)
  -> FrequencyFFTLayoutImageRegionConstIteratorWithIndex<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
