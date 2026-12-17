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
#ifndef itkImageReverseConstIterator_h
#define itkImageReverseConstIterator_h

#include "itkImageReverseIterator.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class ImageReverseConstIterator
 * \brief Read-only ImageReverseIterator: ImageReverseConstIterator<TImage> behaves as
 * ImageReverseIterator<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKCommon
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ImageReverseConstIterator : public ImageReverseIterator<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = ImageReverseConstIterator;
  using Superclass = ImageReverseIterator<std::add_const_t<TImage>>;

  /** \see LightObject::GetNameOfClass() */
  itkOverrideGetNameOfClassMacro(ImageReverseConstIterator);

  using Superclass::Superclass;

  ImageReverseConstIterator() = default;

  /** Conversion from ImageReverseIterator<const TImage>. */
  ImageReverseConstIterator(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ImageReverseConstIterator(const TImage *, const typename TImage::RegionType &) -> ImageReverseConstIterator<TImage>;

template <typename TImage>
ImageReverseConstIterator(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> ImageReverseConstIterator<std::remove_const_t<TImage>>;

template <typename TImage>
ImageReverseConstIterator(const ImageIterator<TImage> &) -> ImageReverseConstIterator<std::remove_const_t<TImage>>;

template <typename TImage>
ImageReverseConstIterator(const ImageReverseIterator<TImage> &)
  -> ImageReverseConstIterator<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
