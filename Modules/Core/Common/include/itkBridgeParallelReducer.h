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
#ifndef itkBridgeParallelReducer_h
#define itkBridgeParallelReducer_h

#include "itkImageRegion.h"
#include "itkIndex.h"
#include "itkIntTypes.h"
#include "itkMacro.h"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#if defined(ITK_ALPHA_FEATURE_CXX20)
#  include <concepts>
#endif
#include <exception>
#include <mutex>
#include <utility>
#include <vector>

namespace itk::bridge
{

/** Key that orders image regions in raster order of their start index. */
template <unsigned int VDimension>
using ImageRegionReduceKey = std::array<IndexValueType, VDimension>;

/** Make the key of a work unit from the first index it visits; the
 * slowest-varying dimension compares first. */
template <unsigned int VDimension>
ImageRegionReduceKey<VDimension>
MakeReduceKey(const Index<VDimension> & index)
{
  ImageRegionReduceKey<VDimension> key;
  for (unsigned int d = 0; d < VDimension; ++d)
  {
    key[d] = index[VDimension - 1 - d];
  }
  return key;
}

/** Make the key of a region from its start index. */
template <unsigned int VDimension>
ImageRegionReduceKey<VDimension>
MakeReduceKey(const ImageRegion<VDimension> & region)
{
  return MakeReduceKey(region.GetIndex());
}

/** Merge by `into += from`; a std::pair merges both members that way. */
struct ReduceByAddAssign
{
  template <typename T>
  void
  operator()(T & into, T & from) const
  {
    into += from;
  }

  template <typename T1, typename T2>
  void
  operator()(std::pair<T1, T2> & into, std::pair<T1, T2> & from) const
  {
    into.first += from.first;
    into.second += from.second;
  }
};

/** Merge by keeping the larger value. */
struct ReduceByMaximum
{
  template <typename T>
  void
  operator()(T & into, T & from) const
  {
    into = std::max(into, from);
  }
};

/** \class ReduceOrder
 * \brief When ParallelReducer merges the deposited partial results.
 * \ingroup ITKCommon
 */
enum class ReduceOrder : uint8_t
{
  /** Keep every deposit; ReduceInto() merges them in ascending key order. */
  ByKey,
  /** Merge each deposit as it arrives; for merges that are exact in any order. */
  AsDeposited
};

/** \class ParallelReducer
 * \brief Combine the partial results of concurrent work units into one result.
 *
 * An unsupported API helper, intended as internal ITK infrastructure: its
 * name, features, implementation, and semantics may change without a
 * deprecation cycle.
 *
 * Each work unit accumulates into a local TPartial and deposits it once, so
 * no work unit writes to shared storage while it iterates. MakeLocal() gives
 * a work unit its partial result and deposits it when the work unit ends.
 *
 * With ReduceOrder::ByKey (the default) the deposits are kept, and ReduceInto()
 * merges them in ascending key order on the calling thread. A result that
 * depends on merge order, such as a floating-point sum, then does not depend
 * on which work unit finishes first. It still depends on how the domain was
 * split: the same threader and number of work units reproduce it, and a
 * threader that splits dynamically may not.
 *
 * With ReduceOrder::AsDeposited, Deposit() merges at once, outside the lock, and keeps at
 * most one partial result. Use it when the merge is exact in any order
 * (integer counts, histograms, minimum and maximum) and a partial result is
 * large.
 *
 * TMerge is called as merge(into, from) and may move from `from`. If it
 * throws inside Deposit(), the next ReduceInto() throws and merges nothing.
 *
 * A work unit that never deposits is not detected: ReduceInto() merges what
 * arrived.
 *
 * \ingroup ITKCommon
 */
// The C++20 form states the contract and gives clearer errors; it accepts the same types and generates the same code.
#if defined(ITK_ALPHA_FEATURE_CXX20)
template <std::movable TPartial, std::copy_constructible TKey = SizeValueType, typename TMerge = ReduceByAddAssign>
  requires std::invocable<TMerge &, TPartial &, TPartial &> && requires(const TKey & a, const TKey & b) {
    { a < b } -> std::convertible_to<bool>;
  }
#else
template <typename TPartial, typename TKey = SizeValueType, typename TMerge = ReduceByAddAssign>
#endif
class ParallelReducer
{
public:
  using PartialType = TPartial;
  using KeyType = TKey;
  using MergeType = TMerge;

  /** \class LocalPartial
   * \brief The partial result of one work unit, deposited on destruction.
   *
   * Nothing is deposited when the work unit ends by an exception.
   * \ingroup ITKCommon
   */
  class LocalPartial
  {
  public:
    LocalPartial(ParallelReducer & reducer, const TKey & key, TPartial && initial)
      : m_Reducer(reducer)
      , m_Key(key)
      , m_Partial(std::move(initial))
    {}
    LocalPartial(const LocalPartial &) = delete;
    LocalPartial &
    operator=(const LocalPartial &) = delete;

    ~LocalPartial() noexcept(false)
    {
      if (std::uncaught_exceptions() == m_UncaughtExceptions)
      {
        m_Reducer.Deposit(m_Key, std::move(m_Partial));
      }
    }

    TPartial &
    operator*()
    {
      return m_Partial;
    }
    TPartial *
    operator->()
    {
      return &m_Partial;
    }

  private:
    ParallelReducer & m_Reducer;
    TKey              m_Key;
    TPartial          m_Partial;
    int               m_UncaughtExceptions{ std::uncaught_exceptions() };
  };

  explicit ParallelReducer(const ReduceOrder order = ReduceOrder::ByKey)
    : m_Order(order)
  {}

  explicit ParallelReducer(TMerge merge, const ReduceOrder order = ReduceOrder::ByKey)
    : m_Merge(std::move(merge))
    , m_Order(order)
  {}

  [[nodiscard]] ReduceOrder
  GetOrder() const
  {
    return m_Order;
  }

  /** Start the partial result of one work unit. Thread-safe. */
  [[nodiscard]] LocalPartial
  MakeLocal(const TKey & key = TKey{}, TPartial initial = TPartial{})
  {
    return LocalPartial(*this, key, std::move(initial));
  }

  /** Hand over the partial result of one work unit. Thread-safe. */
  void
  Deposit(const TKey & key, TPartial && partial)
  {
    if (m_Order == ReduceOrder::ByKey)
    {
      const std::lock_guard<std::mutex> lockGuard(m_Mutex);
      m_Pending.emplace_back(key, std::move(partial));
      return;
    }
    while (true)
    {
      std::vector<std::pair<TKey, TPartial>> held;
      {
        const std::lock_guard<std::mutex> lockGuard(m_Mutex);
        if (m_Pending.empty())
        {
          m_Pending.emplace_back(key, std::move(partial));
          return;
        }
        held.swap(m_Pending);
      }
      try
      {
        for (auto & keyAndPartial : held)
        {
          m_Merge(partial, keyAndPartial.second);
        }
      }
      catch (...)
      {
        const std::lock_guard<std::mutex> lockGuard(m_Mutex);
        m_MergeFailed = true;
        throw;
      }
    }
  }

  /** Hand over a partial result that needs no key (ReduceOrder::AsDeposited). Thread-safe. */
  void
  Deposit(TPartial && partial)
  {
    if (m_Order == ReduceOrder::ByKey)
    {
      itkGenericExceptionMacro("ParallelReducer with ReduceOrder::ByKey needs a key for each deposit.");
    }
    this->Deposit(TKey{}, std::move(partial));
  }

  /** Merge every deposit into `accumulator` and forget the deposits.
   * Call it after the work units have finished. Calling it once per
   * streamed piece bounds the number of partial results held. */
  void
  ReduceInto(TPartial & accumulator)
  {
    std::vector<std::pair<TKey, TPartial>> pending;
    {
      const std::lock_guard<std::mutex> lockGuard(m_Mutex);
      if (m_MergeFailed)
      {
        m_MergeFailed = false;
        m_Pending.clear();
        itkGenericExceptionMacro("ParallelReducer lost partial results when a merge threw.");
      }
      pending.swap(m_Pending);
    }
    const auto keyLess = [](const auto & a, const auto & b) { return a.first < b.first; };
    std::sort(pending.begin(), pending.end(), keyLess);
    const auto sameKey = [](const auto & a, const auto & b) { return !(a.first < b.first) && !(b.first < a.first); };
    const bool hasDuplicateKey = std::adjacent_find(pending.begin(), pending.end(), sameKey) != pending.end();
    if (hasDuplicateKey)
    {
      itkGenericExceptionMacro("ParallelReducer received two deposits with the same key.");
    }
    for (auto & keyAndPartial : pending)
    {
      m_Merge(accumulator, keyAndPartial.second);
    }
  }

  /** Number of partial results waiting for ReduceInto(). */
  [[nodiscard]] size_t
  GetNumberOfPendingPartials() const
  {
    const std::lock_guard<std::mutex> lockGuard(m_Mutex);
    return m_Pending.size();
  }

  void
  Clear()
  {
    const std::lock_guard<std::mutex> lockGuard(m_Mutex);
    m_Pending.clear();
    m_MergeFailed = false;
  }

private:
  TMerge                                 m_Merge{};
  ReduceOrder                            m_Order{ ReduceOrder::ByKey };
  mutable std::mutex                     m_Mutex{};
  std::vector<std::pair<TKey, TPartial>> m_Pending{};
  bool                                   m_MergeFailed{ false };
};

} // namespace itk::bridge

#endif
