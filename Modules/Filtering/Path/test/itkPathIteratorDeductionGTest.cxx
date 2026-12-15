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

// With ITK_FUTURE_LEGACY_REMOVE ON, this checks that the writable header alone supplies the deduction guide.
#include "itkPathIterator.h"
#include "itkImage.h"
#include "itkPolyLineParametricPath.h"
#include "itkGTest.h"
#include <type_traits>

TEST(PathIteratorDeduction, DeduceImageTypeFromSmartPointer)
{
  using ImageType = itk::Image<int, 2>;
  using PathType = itk::PolyLineParametricPath<2>;
  const ImageType::Pointer image{};
  const PathType * const   path = nullptr;
  static_assert(std::is_same_v<decltype(itk::PathIterator(image, path)), itk::PathIterator<ImageType, PathType>>);
}
