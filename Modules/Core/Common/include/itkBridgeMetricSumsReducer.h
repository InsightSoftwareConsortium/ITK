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
#ifndef itkBridgeMetricSumsReducer_h
#define itkBridgeMetricSumsReducer_h

#include "itkBridgeParallelReducer.h"

#include <cmath>
#include <limits>

namespace itk::bridge
{

/** \class WorkUnitReduceKey
 * \brief The key of one work unit, taken from the first index it visits.
 *
 * An unsupported API helper, like ParallelReducer.
 * \ingroup ITKCommon
 */
template <unsigned int VDimension>
class WorkUnitReduceKey
{
public:
  /** Take the key from `index`, unless a key was taken before. */
  void
  SetFromFirstIndex(const Index<VDimension> & index)
  {
    if (!m_IsSet)
    {
      m_Key = MakeReduceKey(index);
      m_IsSet = true;
    }
  }

  [[nodiscard]] bool
  IsSet() const
  {
    return m_IsSet;
  }

  [[nodiscard]] const ImageRegionReduceKey<VDimension> &
  Get() const
  {
    return m_Key;
  }

private:
  bool                             m_IsSet{ false };
  ImageRegionReduceKey<VDimension> m_Key{};
};

/** \class MetricSumsReducer
 * \brief Merge the metric sums of the work units of a finite-difference registration function.
 *
 * Sums deposited with a key are merged in key order. Sums deposited with a
 * key that was never set are merged in the order they arrive, so a
 * ComputeUpdate() override that sets no key still has its sums counted.
 *
 * An unsupported API helper, like ParallelReducer.
 * \ingroup ITKCommon
 */
template <unsigned int VDimension>
class MetricSumsReducer
{
public:
  /** Hand over the sums of one work unit. Thread-safe. */
  void
  Deposit(const WorkUnitReduceKey<VDimension> & key,
          const double                          sumOfMetricValues,
          const SizeValueType                   numberOfPixelsProcessed,
          const double                          sumOfSquaredChange)
  {
    Sums sums{ sumOfMetricValues, numberOfPixelsProcessed, sumOfSquaredChange };
    if (key.IsSet())
    {
      m_Keyed.Deposit(key.Get(), std::move(sums));
    }
    else
    {
      m_Unkeyed.Deposit(std::move(sums));
    }
  }

  /** The sums of one work unit, or of all of them. */
  struct Sums
  {
    double        m_SumOfMetricValues{};
    SizeValueType m_NumberOfPixelsProcessed{};
    double        m_SumOfSquaredChange{};

    Sums &
    operator+=(const Sums & other)
    {
      m_SumOfMetricValues += other.m_SumOfMetricValues;
      m_NumberOfPixelsProcessed += other.m_NumberOfPixelsProcessed;
      m_SumOfSquaredChange += other.m_SumOfSquaredChange;
      return *this;
    }
  };

  /** The sums of an iteration with its mean metric and RMS change, which keep their last value until a pixel is
   * processed. */
  struct Totals : Sums
  {
    double m_Metric{ std::numeric_limits<double>::max() };
    double m_RMSChange{ std::numeric_limits<double>::max() };
  };

  /** Merge the deposited sums and return the totals of the iteration. The merge is thread-safe. */
  [[nodiscard]] const Totals &
  GetTotals()
  {
    const std::lock_guard<std::mutex> lockGuard(m_TotalsMutex);
    this->MergeDeposits();
    return m_Totals;
  }

  /** Merge the deposited sums, so that the metric of the iteration that ended is kept, and zero the sums.
   * Thread-safe. */
  void
  StartIteration()
  {
    const std::lock_guard<std::mutex> lockGuard(m_TotalsMutex);
    this->MergeDeposits();
    static_cast<Sums &>(m_Totals) = Sums{};
  }

private:
  void
  MergeDeposits()
  {
    Sums &     sums = m_Totals;
    const Sums before = sums;
    m_Keyed.ReduceInto(sums);
    m_Unkeyed.ReduceInto(sums);
    const bool changed = sums.m_SumOfMetricValues != before.m_SumOfMetricValues ||
                         sums.m_NumberOfPixelsProcessed != before.m_NumberOfPixelsProcessed ||
                         sums.m_SumOfSquaredChange != before.m_SumOfSquaredChange;
    // Written only when the sums changed, so readers of a finished iteration never race with a write.
    if (changed && sums.m_NumberOfPixelsProcessed)
    {
      const auto count = static_cast<double>(sums.m_NumberOfPixelsProcessed);
      m_Totals.m_Metric = sums.m_SumOfMetricValues / count;
      m_Totals.m_RMSChange = std::sqrt(sums.m_SumOfSquaredChange / count);
    }
  }

  std::mutex                                              m_TotalsMutex{};
  Totals                                                  m_Totals{};
  ParallelReducer<Sums, ImageRegionReduceKey<VDimension>> m_Keyed{};
  ParallelReducer<Sums, ImageRegionReduceKey<VDimension>> m_Unkeyed{ ReduceOrder::AsDeposited };
};

} // namespace itk::bridge

#endif
