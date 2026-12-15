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
#ifndef itkReflectiveImageRegionConstIterator_h
#define itkReflectiveImageRegionConstIterator_h

#include "itkReflectiveImageRegionIterator.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class ReflectiveImageRegionConstIterator
 * \brief Read-only ReflectiveImageRegionIterator: ReflectiveImageRegionConstIterator<TImage> behaves as
 * ReflectiveImageRegionIterator<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKDistanceMap
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ReflectiveImageRegionConstIterator
  : public ReflectiveImageRegionIterator<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = ReflectiveImageRegionConstIterator;
  using Superclass = ReflectiveImageRegionIterator<std::add_const_t<TImage>>;

  using Superclass::Superclass;

  ReflectiveImageRegionConstIterator() = default;

  /** Conversion from ReflectiveImageRegionIterator<const TImage>. */
  ReflectiveImageRegionConstIterator(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ReflectiveImageRegionConstIterator(const TImage *, const typename TImage::RegionType &)
  -> ReflectiveImageRegionConstIterator<TImage>;

template <typename TImage>
ReflectiveImageRegionConstIterator(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> ReflectiveImageRegionConstIterator<std::remove_const_t<TImage>>;

template <typename TImage>
ReflectiveImageRegionConstIterator(const ImageIteratorWithIndex<TImage> &)
  -> ReflectiveImageRegionConstIterator<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
