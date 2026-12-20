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

// First include the header file to be tested:
#include "itkArray.h"
#include "itkNumericTraits.h"
#include "itkOptimizerParameters.h"
#include <gtest/gtest.h>
#include <iostream>
#include <type_traits>
#include <utility>
#include <vector>

#if defined(__has_feature)
#  if __has_feature(address_sanitizer)
#    include <sanitizer/lsan_interface.h>
#    define ITK_ARRAY_GTEST_HAS_ASAN 1
#  endif
#endif
#ifndef ITK_ARRAY_GTEST_HAS_ASAN
#  define ITK_ARRAY_GTEST_HAS_ASAN 0
#endif

namespace
{
// Checks that `itk::Array` supports class template argument deduction (CTAD).
template <typename TValue>
constexpr bool
CheckClassTemplateArgumentDeduction()
{
  using ExpectedType = itk::Array<TValue>;

  const TValue constValue{};
  static_assert(std::is_same_v<decltype(itk::Array(&constValue, 1)), ExpectedType>,
                "The `Array(const ValueType *, ...)` constructor should support CTAD!");

  TValue nonConstValue{};
  static_assert(std::is_same_v<decltype(itk::Array(&nonConstValue, 1)), ExpectedType>,
                "The `Array(ValueType *, ...)` constructor should support CTAD!");
  return true;
}
} // namespace


static_assert(CheckClassTemplateArgumentDeduction<int>() && CheckClassTemplateArgumentDeduction<float>());


TEST(Array, MemoryManagement)
{
  using FloatArrayType = itk::Array<float>;
  using DoubleArrayType = itk::Array<double>;

  const FloatArrayType  fa(10);
  const DoubleArrayType da(10);

  // Create an itk::Array which manages its own memory
  FloatArrayType myOwnBoss;
  myOwnBoss.SetSize(5);
  myOwnBoss.Fill(2.0 + 1.0f / 3.0f);
  myOwnBoss[0] = 2.0f / 3.0f;
  myOwnBoss[1] = itk::NumericTraits<float>::max();
  myOwnBoss[2] = itk::NumericTraits<float>::min();
  myOwnBoss[3] = 1.0f;

  // Create an itk::Array which does not manage its own memory
  constexpr unsigned int n{ 7 };
  float                  buffer[n];
  FloatArrayType         notMyOwnBoss;
  notMyOwnBoss.SetSize(n);
  notMyOwnBoss.SetData(buffer, n, false);
  notMyOwnBoss.Fill(4.0);

  FloatArrayType notMyOwnBossToo;
  notMyOwnBossToo.SetSize(n);
  notMyOwnBossToo.SetData(buffer, n, false);

  // Copy an itk::Array which manages its own memory
  const FloatArrayType test1 = myOwnBoss;
  std::cout << test1 << std::endl;
  EXPECT_EQ(test1.GetSize(), myOwnBoss.GetSize());

  // Copy an itk::Array which does not manage its own memory
  FloatArrayType test2 = notMyOwnBoss;
  std::cout << test2 << std::endl;
  EXPECT_EQ(test2.GetSize(), notMyOwnBoss.GetSize());

  // itk::Array not managing its memory copying one that does
  notMyOwnBoss = myOwnBoss;
  std::cout << notMyOwnBoss << std::endl;
  EXPECT_EQ(notMyOwnBoss.GetSize(), myOwnBoss.GetSize());

  // Calling SetSize with same size
  notMyOwnBossToo.SetSize(notMyOwnBossToo.GetSize());

  // Calling SetSize with different size
  notMyOwnBossToo.SetSize(notMyOwnBossToo.GetSize() + 1);
  notMyOwnBossToo.Fill(6.0);
  std::cout << notMyOwnBossToo << std::endl;

  // Exercise operator=( VnlVectorType& )
  test2 = test1;
  EXPECT_EQ(test2.GetSize(), test1.GetSize());

  // Construct array pointing to user-allocated buffer (user manages deletion)
  constexpr size_t testSizeForArraySetDataSameSize{ 10 };
  FloatArrayType   objectToCopy(testSizeForArraySetDataSameSize);
  auto *           data = new float[testSizeForArraySetDataSameSize];
  objectToCopy.SetDataSameSize(data);

  // Copy of array not managing its own memory
  const FloatArrayType copy(objectToCopy);
  EXPECT_EQ(copy.GetSize(), objectToCopy.GetSize());

  // Double array managing its own memory
  DoubleArrayType myOwnDouble;
  myOwnDouble.SetSize(5);
  myOwnDouble.Fill(2.0 + 1.0 / 3.0);
  myOwnDouble[0] = 2.0 / 3.0;
  myOwnDouble[1] = itk::NumericTraits<double>::max();
  myOwnDouble[2] = itk::NumericTraits<double>::min();
  myOwnDouble[3] = 1.0;
  std::cout << myOwnDouble << std::endl;

  delete[] data;
}


// Test 1: Regression for the SetSize-on-non-owning-Array path. The vnl_vector
// allocation macro asserts that vnl's m_LetArrayManageMemory flag is true
// before allocating; if Array::SetSize hands a stale `false` to vnl via
// protected_set_data, this aborts in debug builds and silently leaks in
// release. Exercises the path on a non-owning Array and on a freshly
// default-constructed (size-zero) Array.
TEST(Array, SetSizeOnNonOwningArrayDoesNotAssertOrLeak)
{
  using FloatArrayType = itk::Array<float>;

  constexpr unsigned int n{ 7 };
  float                  buffer[n]{};

  FloatArrayType external;
  external.SetData(buffer, n, /*LetArrayManageMemory=*/false);

  external.SetSize(n + 1);
  external.Fill(3.0f);
  EXPECT_EQ(external.GetSize(), n + 1u);

  FloatArrayType empty;
  empty.SetSize(5);
  empty.Fill(2.0f);
  EXPECT_EQ(empty.GetSize(), 5u);
}


// Test 2: Cycle through every ownership transition that protected_set_data
// gates. Each step exercises a different combination of (old ITK flag, new
// caller intent). Under AddressSanitizer + LeakSanitizer the dtor chain
// reports any double-free or leak left behind by a wrong third argument.
TEST(Array, OwnershipTransitionsRoundTripCleanly)
{
  using FloatArrayType = itk::Array<float>;

  constexpr unsigned int n{ 5 };

  // Externally-owned buffers used across the transitions.
  float external_a[n]{};
  float external_b[n]{};

  // Heap buffer the Array will be told to manage and free on destruction.
  auto * heap_owned = new float[n]{};

  // Path: owning -> external (false). Old ITK flag was true, so SetData
  // calls vnl::destroy() before re-pointing.
  FloatArrayType a(n);
  a.Fill(1.0f);
  a.SetData(external_a, n, /*LetArrayManageMemory=*/false);
  EXPECT_EQ(a.GetSize(), n);

  // Path: external (false) -> external (false). No allocation either side.
  a.SetData(external_b, n, /*LetArrayManageMemory=*/false);

  // Path: external (false) -> heap-owned (true). Caller hands ownership
  // of `heap_owned` to the Array; Array dtor must free it via vnl.
  a.SetData(heap_owned, n, /*LetArrayManageMemory=*/true);

  // SetDataSameSize path with the SAME flag transitions.
  FloatArrayType b(n);
  b.Fill(1.0f);
  b.SetDataSameSize(external_a, /*LetArrayManageMemory=*/false);
  b.SetDataSameSize(external_b, /*LetArrayManageMemory=*/false);

  // Constructor with externally-owned + non-owning destruction.
  {
    FloatArrayType ext_ctor(external_a, n, /*LetArrayManageMemory=*/false);
    EXPECT_EQ(ext_ctor.GetSize(), n);
  } // dtor runs; external_a must NOT be freed.

  // Constructor with heap buffer + owning destruction.
  {
    auto *         heap2 = new float[n]{};
    FloatArrayType heap_ctor(heap2, n, /*LetArrayManageMemory=*/true);
    EXPECT_EQ(heap_ctor.GetSize(), n);
  } // dtor must free heap2 via vnl_c_vector::deallocate.

  // `a` still owns `heap_owned`; let its dtor free it here.
  // (No explicit delete[] — that would double-free under the fix.)
}


// Test 3: Heap-buffer ownership reaches a real free. Without a numeric T
// that can hook ITK's allocator, leak detection comes from ASan/LSan; in a
// non-sanitizer build the test still exercises the path and verifies that
// the operations complete without crashing or asserting. The
// __lsan_do_recoverable_leak_check call (only compiled in under ASan)
// reports any leftover allocations from this scope as a test failure.
TEST(Array, HeapBufferOwnedByArrayIsFreed)
{
  using FloatArrayType = itk::Array<float>;

  constexpr unsigned int n{ 11 };

  // Constructor path.
  {
    auto *         heap = new float[n]{};
    FloatArrayType owner(heap, n, /*LetArrayManageMemory=*/true);
    owner.Fill(7.0f);
    EXPECT_EQ(owner.GetSize(), n);
  }

  // SetData(true) path on a previously-owning Array.
  {
    FloatArrayType owner(n);
    owner.Fill(2.0f);
    auto * heap = new float[n]{};
    owner.SetData(heap, n, /*LetArrayManageMemory=*/true);
    EXPECT_EQ(owner.GetSize(), n);
  }

  // SetDataSameSize(true) path on a previously-owning Array.
  {
    FloatArrayType owner(n);
    owner.Fill(3.0f);
    auto * heap = new float[n]{};
    owner.SetDataSameSize(heap, /*LetArrayManageMemory=*/true);
    EXPECT_EQ(owner.GetSize(), n);
  }

  // SetSize-on-external path: the Array must take ownership of the
  // freshly-allocated buffer that vnl_vector::set_size produces.
  {
    float          buf[n]{};
    FloatArrayType external;
    external.SetSize(n);
    external.SetData(buf, n, /*LetArrayManageMemory=*/false);
    external.SetSize(n + 3); // allocates a new buffer; Array now owns it.
    external.Fill(4.0f);
    EXPECT_EQ(external.GetSize(), n + 3u);
  }

#if ITK_ARRAY_GTEST_HAS_ASAN
  __lsan_do_recoverable_leak_check();
#endif
}


// vnl_vector::set_data is public, so ownership given through it must be honored like SetData's.
TEST(Array, HeapBufferGivenThroughInheritedSetDataIsFreed)
{
  constexpr unsigned int n{ 11 };
  float                  buffer[n]{};
  {
    itk::Array<float> array(buffer, n, /*LetArrayManageMemory=*/false);
    auto *            heap = new float[n]{};
    array.set_data(heap, n, /*LetArrayManageMemory=*/true);
    EXPECT_EQ(array.data_block(), heap);
    EXPECT_TRUE(array.manages_own_memory());
  }
#if ITK_ARRAY_GTEST_HAS_ASAN
  __lsan_do_recoverable_leak_check();
#endif
}


// A view made with the inherited set_data must resize like one made with SetData.
TEST(Array, ResizeOfViewMadeByInheritedSetDataOwnsNewBuffer)
{
  constexpr unsigned int n{ 4 };
  float                  storage[n]{};
  {
    itk::Array<float> view(2, 0.0f);
    view.set_data(storage, n, /*LetArrayManageMemory=*/false);
    EXPECT_FALSE(view.manages_own_memory());

    const itk::Array<float> source(n + 2, 6.0f);
    view = source;

    EXPECT_TRUE(view.manages_own_memory());
    EXPECT_NE(view.data_block(), storage);
    EXPECT_EQ(view.GetSize(), n + 2);
    EXPECT_EQ(view[n + 1], 6.0f);
    EXPECT_EQ(storage[0], 0.0f);
  }
#if ITK_ARRAY_GTEST_HAS_ASAN
  __lsan_do_recoverable_leak_check();
#endif
}


TEST(Array, MoveConstructFromOwningArrayStealsBuffer)
{
  itk::Array<float>   source(5, 1.5f);
  const float * const sourceData = source.data_block();

  const itk::Array<float> target(std::move(source));

  EXPECT_EQ(target.data_block(), sourceData);
  EXPECT_EQ(target.GetSize(), 5u);
  EXPECT_EQ(target[4], 1.5f);
  EXPECT_EQ(source.GetSize(), 0u); // NOLINT(bugprone-use-after-move)
}


TEST(Array, MoveAssignBetweenOwningArraysStealsBuffer)
{
  itk::Array<float>   source(5, 2.5f);
  const float * const sourceData = source.data_block();
  itk::Array<float>   target(3, 0.0f);

  target = std::move(source);

  EXPECT_EQ(target.data_block(), sourceData);
  EXPECT_EQ(target.GetSize(), 5u);
  EXPECT_EQ(target[4], 2.5f);
  EXPECT_EQ(source.GetSize(), 0u); // NOLINT(bugprone-use-after-move)
}


// The constructor does not allocate, so a moved view remains a view of the same buffer.
TEST(Array, MoveConstructFromViewStaysView)
{
  constexpr unsigned int n{ 4 };
  float                  buffer[n]{ 1.0f, 2.0f, 3.0f, 4.0f };
  {
    itk::Array<float> view(buffer, n, /*LetArrayManageMemory=*/false);

    itk::Array<float> constructed(std::move(view));

    EXPECT_EQ(constructed.data_block(), buffer);
    EXPECT_EQ(constructed.GetSize(), n);
    EXPECT_EQ(view.GetSize(), 0u); // NOLINT(bugprone-use-after-move)
    constructed[0] = 9.0f;
  }
  EXPECT_EQ(buffer[0], 9.0f);
  EXPECT_EQ(buffer[n - 1], 4.0f);
}


// Move assignment never takes over a buffer that its source does not own.
TEST(Array, MoveAssignFromViewCopies)
{
  constexpr unsigned int n{ 4 };
  float                  buffer[n]{ 1.0f, 2.0f, 3.0f, 4.0f };
  itk::Array<float>      view(buffer, n, /*LetArrayManageMemory=*/false);
  itk::Array<float>      assigned(2, 0.0f);

  assigned = std::move(view);

  EXPECT_NE(assigned.data_block(), buffer);
  EXPECT_EQ(assigned.GetSize(), n);
  EXPECT_EQ(assigned[n - 1], 4.0f);
  EXPECT_EQ(view.data_block(), buffer); // NOLINT(bugprone-use-after-move)
  EXPECT_EQ(view.GetSize(), n);
  assigned[0] = 9.0f;
  EXPECT_EQ(buffer[0], 1.0f);
}


// Move assignment into a non-owning Array behaves as copy assignment does.
TEST(Array, MoveAssignIntoNonOwningArrayMatchesCopyAssignment)
{
  constexpr unsigned int n{ 4 };

  float             sameSizeBuffer[n]{};
  itk::Array<float> sameSizeView(sameSizeBuffer, n, /*LetArrayManageMemory=*/false);
  itk::Array<float> sameSizeSource(n, 7.0f);
  sameSizeView = std::move(sameSizeSource);
  EXPECT_EQ(sameSizeView.data_block(), sameSizeBuffer);
  EXPECT_EQ(sameSizeBuffer[n - 1], 7.0f);
  EXPECT_EQ(sameSizeSource.GetSize(), n); // NOLINT(bugprone-use-after-move)

  float             otherSizeBuffer[n]{};
  itk::Array<float> otherSizeView(otherSizeBuffer, n, /*LetArrayManageMemory=*/false);
  itk::Array<float> otherSizeSource(n + 2, 8.0f);
  otherSizeView = std::move(otherSizeSource);
  EXPECT_NE(otherSizeView.data_block(), otherSizeBuffer);
  EXPECT_EQ(otherSizeView.GetSize(), n + 2u);
  EXPECT_EQ(otherSizeView[n + 1], 8.0f);
  EXPECT_EQ(otherSizeBuffer[0], 0.0f);
}


// A move into a view made with the inherited set_data must not write past the view's size.
TEST(Array, MoveAssignIntoViewMadeByInheritedSetDataStaysInBounds)
{
  constexpr unsigned int viewSize{ 4 };
  constexpr unsigned int storageSize{ 8 };

  float             sameSizeStorage[storageSize]{};
  itk::Array<float> sameSizeView(2, 0.0f);
  sameSizeView.set_data(sameSizeStorage, viewSize, /*LetArrayManageMemory=*/false);
  itk::Array<float> sameSizeSource(viewSize, 9.0f);
  sameSizeView = std::move(sameSizeSource);
  EXPECT_EQ(sameSizeView.data_block(), sameSizeStorage);
  EXPECT_EQ(sameSizeStorage[viewSize - 1], 9.0f);
  EXPECT_EQ(sameSizeStorage[viewSize], 0.0f);

  float             largerStorage[storageSize]{};
  itk::Array<float> largerView(2, 0.0f);
  largerView.set_data(largerStorage, viewSize, /*LetArrayManageMemory=*/false);
  itk::Array<float> largerSource(storageSize, 9.0f);
  largerView = std::move(largerSource);
  EXPECT_NE(largerView.data_block(), largerStorage);
  EXPECT_EQ(largerView.GetSize(), storageSize);
  for (const float value : largerStorage)
  {
    EXPECT_EQ(value, 0.0f);
  }
}


TEST(Array, MoveFromEmptyArrayLeavesBothEmpty)
{
  itk::Array<double>       source;
  const itk::Array<double> constructed(std::move(source));
  EXPECT_EQ(constructed.GetSize(), 0u);
  EXPECT_EQ(constructed.data_block(), nullptr);

  itk::Array<double> emptySource;
  itk::Array<double> target(3, 1.0);
  target = std::move(emptySource);
  EXPECT_EQ(target.GetSize(), 0u);
  EXPECT_EQ(target.data_block(), nullptr);
  EXPECT_EQ(emptySource.GetSize(), 0u); // NOLINT(bugprone-use-after-move)
}


TEST(Array, SelfMoveAssignmentKeepsContents)
{
  itk::Array<float>   array(4, 6.0f);
  const float * const data = array.data_block();
  itk::Array<float> & alias = array;

  array = std::move(alias);

  EXPECT_EQ(array.data_block(), data);
  EXPECT_EQ(array.GetSize(), 4u);
  EXPECT_EQ(array[3], 6.0f);
}


TEST(Array, MovedFromArrayCanBeReused)
{
  itk::Array<float> source(5, 1.0f);
  itk::Array<float> target(std::move(source));

  source.SetSize(3); // NOLINT(bugprone-use-after-move)
  source.Fill(2.0f);
  EXPECT_EQ(source.GetSize(), 3u);
  EXPECT_EQ(source[2], 2.0f);
  EXPECT_NE(source.data_block(), target.data_block());

  source = target;
  EXPECT_EQ(source.GetSize(), 5u);
  EXPECT_EQ(source[4], 1.0f);
  EXPECT_EQ(target[4], 1.0f);
}


TEST(Array, StdSwapOfOwningArraysExchangesBuffers)
{
  itk::Array<float>   first(2, 1.0f);
  itk::Array<float>   second(6, 2.0f);
  const float * const firstData = first.data_block();
  const float * const secondData = second.data_block();

  std::swap(first, second);

  EXPECT_EQ(first.data_block(), secondData);
  EXPECT_EQ(first.GetSize(), 6u);
  EXPECT_EQ(second.data_block(), firstData);
  EXPECT_EQ(second.GetSize(), 2u);
}


// std::vector moves its elements on reallocation only when the move constructor is noexcept.
TEST(Array, StdVectorGrowthMovesElements)
{
  static_assert(std::is_nothrow_move_constructible_v<itk::Array<float>>);

  constexpr unsigned int         count{ 20 };
  std::vector<itk::Array<float>> arrays;
  std::vector<const float *>     buffers;
  for (unsigned int i = 0; i < count; ++i)
  {
    itk::Array<float> element(i + 1, static_cast<float>(i));
    buffers.push_back(element.data_block());
    arrays.push_back(std::move(element));
  }
  for (unsigned int i = 0; i < count; ++i)
  {
    EXPECT_EQ(arrays[i].data_block(), buffers[i]);
    ASSERT_EQ(arrays[i].GetSize(), i + 1);
    EXPECT_EQ(arrays[i][i], static_cast<float>(i));
  }
}


TEST(Array, MoveAssignViewIntoViewMatchesCopyAssignment)
{
  constexpr unsigned int n{ 4 };
  float                  sourceBuffer[n + 2]{ 1.0f, 2.0f, 3.0f, 4.0f, 5.0f, 6.0f };

  float             sameSizeBuffer[n]{};
  itk::Array<float> sameSizeTarget(sameSizeBuffer, n, /*LetArrayManageMemory=*/false);
  itk::Array<float> sameSizeSource(sourceBuffer, n, /*LetArrayManageMemory=*/false);
  sameSizeTarget = std::move(sameSizeSource);
  EXPECT_EQ(sameSizeTarget.data_block(), sameSizeBuffer);
  EXPECT_EQ(sameSizeBuffer[n - 1], 4.0f);
  EXPECT_EQ(sameSizeSource.data_block(), sourceBuffer); // NOLINT(bugprone-use-after-move)

  float             otherSizeBuffer[n]{};
  itk::Array<float> otherSizeTarget(otherSizeBuffer, n, /*LetArrayManageMemory=*/false);
  itk::Array<float> otherSizeSource(sourceBuffer, n + 2, /*LetArrayManageMemory=*/false);
  otherSizeTarget = std::move(otherSizeSource);
  EXPECT_TRUE(otherSizeTarget.manages_own_memory());
  EXPECT_NE(otherSizeTarget.data_block(), sourceBuffer);
  EXPECT_EQ(otherSizeTarget.GetSize(), n + 2);
  EXPECT_EQ(otherSizeTarget[n + 1], 6.0f);
  EXPECT_EQ(otherSizeBuffer[0], 0.0f);
}


TEST(Array, MoveAssignBetweenOwningArraysOfEqualSizeStealsBuffer)
{
  itk::Array<float>   source(4, 2.5f);
  const float * const sourceData = source.data_block();
  itk::Array<float>   target(4, 0.0f);

  target = std::move(source);

  EXPECT_EQ(target.data_block(), sourceData);
  EXPECT_EQ(target[3], 2.5f);
  EXPECT_EQ(source.GetSize(), 0u); // NOLINT(bugprone-use-after-move)
}


TEST(Array, MoveAssignFromViewOfEqualSizeCopiesIntoOwnBuffer)
{
  constexpr unsigned int n{ 4 };
  float                  buffer[n]{ 1.0f, 2.0f, 3.0f, 4.0f };
  itk::Array<float>      view(buffer, n, /*LetArrayManageMemory=*/false);
  itk::Array<float>      assigned(n, 0.0f);
  const float * const    assignedData = assigned.data_block();

  assigned = std::move(view);

  EXPECT_EQ(assigned.data_block(), assignedData);
  EXPECT_TRUE(assigned.manages_own_memory());
  EXPECT_EQ(assigned[n - 1], 4.0f);
  EXPECT_EQ(view.data_block(), buffer); // NOLINT(bugprone-use-after-move)
}


// OptimizerParameters has no move operations of its own, so a move into an Array takes its Array part.
TEST(Array, MoveConstructFromOptimizerParametersStealsBuffer)
{
  itk::OptimizerParameters<double> parameters(4);
  parameters.Fill(3.0);
  const double * const parametersData = parameters.data_block();

  const itk::Array<double> moved = std::move(parameters);

  EXPECT_EQ(moved.data_block(), parametersData);
  EXPECT_EQ(moved.GetSize(), 4u);
  EXPECT_EQ(moved[3], 3.0);
  EXPECT_EQ(parameters.GetSize(), 0u); // NOLINT(bugprone-use-after-move)

  parameters.SetSize(2);
  parameters.Fill(1.0);
  EXPECT_EQ(parameters[1], 1.0);

  itk::OptimizerParameters<double> copied = std::move(parameters);
  EXPECT_NE(copied.data_block(), parameters.data_block()); // NOLINT(bugprone-use-after-move)
  EXPECT_EQ(parameters.GetSize(), 2u);
}
