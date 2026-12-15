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
#ifndef itkImageRegionReverseConstIterator_h
#define itkImageRegionReverseConstIterator_h

#include "itkImageRegionReverseIterator.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class ImageRegionReverseConstIterator
 * \brief Read-only ImageRegionReverseIterator: ImageRegionReverseConstIterator<TImage> behaves as
 * ImageRegionReverseIterator<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKCommon
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ImageRegionReverseConstIterator : public ImageRegionReverseIterator<std::add_const_t<TImage>>
{
public:
  /** Standard class type alias. */
  using Self = ImageRegionReverseConstIterator;
  using Superclass = ImageRegionReverseIterator<std::add_const_t<TImage>>;

  /** \see LightObject::GetNameOfClass() */
  itkOverrideGetNameOfClassMacro(ImageRegionReverseConstIterator);

  using Superclass::Superclass;

  ImageRegionReverseConstIterator() = default;

  /** Conversion from ImageRegionReverseIterator<const TImage>. */
  ImageRegionReverseConstIterator(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ImageRegionReverseConstIterator(const TImage *, const typename TImage::RegionType &)
  -> ImageRegionReverseConstIterator<TImage>;

template <typename TImage>
ImageRegionReverseConstIterator(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> ImageRegionReverseConstIterator<std::remove_const_t<TImage>>;

template <typename TImage>
ImageRegionReverseConstIterator(const ImageIterator<TImage> &)
  -> ImageRegionReverseConstIterator<std::remove_const_t<TImage>>;

template <typename TImage>
ImageRegionReverseConstIterator(const ImageReverseIterator<TImage> &)
  -> ImageRegionReverseConstIterator<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
