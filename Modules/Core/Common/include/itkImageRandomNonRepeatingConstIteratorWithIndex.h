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
#ifndef itkImageRandomNonRepeatingConstIteratorWithIndex_h
#define itkImageRandomNonRepeatingConstIteratorWithIndex_h

#include "itkImageRandomNonRepeatingIteratorWithIndex.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class ImageRandomNonRepeatingConstIteratorWithIndex
 * \brief Read-only ImageRandomNonRepeatingIteratorWithIndex: ImageRandomNonRepeatingConstIteratorWithIndex<TImage>
 * behaves as ImageRandomNonRepeatingIteratorWithIndex<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKCommon
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ImageRandomNonRepeatingConstIteratorWithIndex
  : public ImageRandomNonRepeatingIteratorWithIndex<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = ImageRandomNonRepeatingConstIteratorWithIndex;
  using Superclass = ImageRandomNonRepeatingIteratorWithIndex<std::add_const_t<TImage>>;

  using Superclass::Superclass;

  ImageRandomNonRepeatingConstIteratorWithIndex() = default;

  /** Conversion from ImageRandomNonRepeatingIteratorWithIndex<const TImage>. */
  ImageRandomNonRepeatingConstIteratorWithIndex(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ImageRandomNonRepeatingConstIteratorWithIndex(const TImage *, const typename TImage::RegionType &)
  -> ImageRandomNonRepeatingConstIteratorWithIndex<TImage>;

template <typename TImage>
ImageRandomNonRepeatingConstIteratorWithIndex(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> ImageRandomNonRepeatingConstIteratorWithIndex<std::remove_const_t<TImage>>;

template <typename TImage>
ImageRandomNonRepeatingConstIteratorWithIndex(const ImageIteratorWithIndex<TImage> &)
  -> ImageRandomNonRepeatingConstIteratorWithIndex<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
