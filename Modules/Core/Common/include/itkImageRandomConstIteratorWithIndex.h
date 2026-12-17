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
#ifndef itkImageRandomConstIteratorWithIndex_h
#define itkImageRandomConstIteratorWithIndex_h

#include "itkImageRandomIteratorWithIndex.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class ImageRandomConstIteratorWithIndex
 * \brief Read-only ImageRandomIteratorWithIndex: ImageRandomConstIteratorWithIndex<TImage> behaves as
 * ImageRandomIteratorWithIndex<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKCommon
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ImageRandomConstIteratorWithIndex
  : public ImageRandomIteratorWithIndex<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = ImageRandomConstIteratorWithIndex;
  using Superclass = ImageRandomIteratorWithIndex<std::add_const_t<TImage>>;

  using Superclass::Superclass;

  ImageRandomConstIteratorWithIndex() = default;

  /** Conversion from ImageRandomIteratorWithIndex<const TImage>. */
  ImageRandomConstIteratorWithIndex(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ImageRandomConstIteratorWithIndex(const TImage *,
                                  const typename TImage::RegionType &,
                                  Statistics::MersenneTwisterRandomVariateGenerator::Pointer = {})
  -> ImageRandomConstIteratorWithIndex<TImage>;

template <typename TImage>
ImageRandomConstIteratorWithIndex(SmartPointer<TImage>,
                                  const typename TImage::RegionType &,
                                  Statistics::MersenneTwisterRandomVariateGenerator::Pointer = {})
  -> ImageRandomConstIteratorWithIndex<std::remove_const_t<TImage>>;

template <typename TImage>
ImageRandomConstIteratorWithIndex(const ImageIteratorWithIndex<TImage> &)
  -> ImageRandomConstIteratorWithIndex<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
