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
#ifndef itkPathConstIterator_h
#define itkPathConstIterator_h

#include "itkPathIterator.h"
#include <type_traits> // For add_const_t and remove_const_t.

namespace itk
{
/** \class PathConstIterator
 * \brief Read-only PathIterator: PathConstIterator<TImage> behaves as PathIterator<const TImage>.
 *
 * It is a derived class rather than an alias template so that it supports class template argument deduction.
 *
 * \ingroup ImageIterators
 * \ingroup ITKPath
 */
template <typename TImage, typename TPath>
class ITK_TEMPLATE_EXPORT PathConstIterator : public PathIterator<std::add_const_t<TImage>, TPath>
{
public:
  /** Standard class type alias. */
  using Self = PathConstIterator;
  using Superclass = PathIterator<std::add_const_t<TImage>, TPath>;

  /** \see LightObject::GetNameOfClass() */
  itkOverrideGetNameOfClassMacro(PathConstIterator);

  using Superclass::Superclass;

  /** Conversion from PathIterator<const TImage>. */
  PathConstIterator(const Superclass & it)
    : Superclass(it)
  {}
};

// Deduction guides for class template argument deduction (CTAD).
template <typename TImage, typename TPath>
PathConstIterator(const TImage *, const TPath *) -> PathConstIterator<TImage, TPath>;

template <typename TImage, typename TPath>
PathConstIterator(SmartPointer<TImage>, const TPath *) -> PathConstIterator<std::remove_const_t<TImage>, TPath>;

template <typename TImage, typename TPath>
PathConstIterator(const PathIterator<TImage, TPath> &) -> PathConstIterator<std::remove_const_t<TImage>, TPath>;

} // end namespace itk

#endif
