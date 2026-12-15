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
#ifndef itkImageConstIterator_h
#define itkImageConstIterator_h

#include "itkImageIterator.h"

namespace itk
{
/** \class ImageConstIterator
 * \brief Read-only ImageIterator: ImageConstIterator<TImage> behaves as ImageIterator<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKCommon
 */
template <typename TImage>
class ITK_TEMPLATE_EXPORT ImageConstIterator : public ImageIterator<std::add_const_t<TImage>>
{
public:
  using Self = ImageConstIterator;
  using Superclass = ImageIterator<std::add_const_t<TImage>>;

  itkOverrideGetNameOfClassMacro(ImageConstIterator);

  using Superclass::Superclass;

  ImageConstIterator() = default;

  /** Conversion from ImageIterator<const TImage>. */
  ImageConstIterator(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage>
ImageConstIterator(const TImage *, const typename TImage::RegionType &) -> ImageConstIterator<TImage>;

template <typename TImage>
ImageConstIterator(SmartPointer<TImage>, const typename TImage::RegionType &)
  -> ImageConstIterator<std::remove_const_t<TImage>>;

template <typename TImage>
ImageConstIterator(const ImageIterator<TImage> &) -> ImageConstIterator<std::remove_const_t<TImage>>;

} // end namespace itk

#endif
