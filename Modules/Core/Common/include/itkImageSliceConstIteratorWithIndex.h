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
#ifndef itkImageSliceConstIteratorWithIndex_h
#define itkImageSliceConstIteratorWithIndex_h

#include "itkImageSliceIteratorWithIndex.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class ImageSliceConstIteratorWithIndex
 * \brief Read-only ImageSliceIteratorWithIndex: ImageSliceConstIteratorWithIndex<TImage> behaves as
 * ImageSliceIteratorWithIndex<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKCommon
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ImageSliceConstIteratorWithIndex
  : public ImageSliceIteratorWithIndex<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = ImageSliceConstIteratorWithIndex;
  using Superclass = ImageSliceIteratorWithIndex<std::add_const_t<TImage>>;

  using Superclass::Superclass;

  ImageSliceConstIteratorWithIndex() = default;

  /** Conversion from ImageSliceIteratorWithIndex<const TImage>. */
  ImageSliceConstIteratorWithIndex(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ImageSliceConstIteratorWithIndex(const TImage *, const typename TImage::RegionType &)
  -> ImageSliceConstIteratorWithIndex<TImage>;

template <typename TImage>
ImageSliceConstIteratorWithIndex(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> ImageSliceConstIteratorWithIndex<std::remove_const_t<TImage>>;

template <typename TImage>
ImageSliceConstIteratorWithIndex(const ImageIteratorWithIndex<TImage> &)
  -> ImageSliceConstIteratorWithIndex<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
