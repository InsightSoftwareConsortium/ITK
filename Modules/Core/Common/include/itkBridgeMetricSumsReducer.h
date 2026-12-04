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

  /** Add the deposited sums to the three totals, forget the deposits, and
   * update the mean metric and the RMS change. Thread-safe. */
  void
  ReduceInto(double &        sumOfMetricValues,
             SizeValueType & numberOfPixelsProcessed,
             double &        sumOfSquaredChange,
             double &        metric,
             double &        rmsChange)
  {
    const std::lock_guard<std::mutex> lockGuard(m_TotalsMutex);
    Sums                              sums{ sumOfMetricValues, numberOfPixelsProcessed, sumOfSquaredChange };
    m_Keyed.ReduceInto(sums);
    m_Unkeyed.ReduceInto(sums);
    sumOfMetricValues = sums.m_SumOfMetricValues;
    numberOfPixelsProcessed = sums.m_NumberOfPixelsProcessed;
    sumOfSquaredChange = sums.m_SumOfSquaredChange;
    if (numberOfPixelsProcessed)
    {
      metric = sumOfMetricValues / static_cast<double>(numberOfPixelsProcessed);
      rmsChange = std::sqrt(sumOfSquaredChange / static_cast<double>(numberOfPixelsProcessed));
    }
  }

  void
  Clear()
  {
    m_Keyed.Clear();
    m_Unkeyed.Clear();
  }

private:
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

  std::mutex                                              m_TotalsMutex{};
  ParallelReducer<Sums, ImageRegionReduceKey<VDimension>> m_Keyed{};
  ParallelReducer<Sums, ImageRegionReduceKey<VDimension>> m_Unkeyed{ ReduceOrder::AsDeposited };
};

} // namespace itk::bridge

#endif
