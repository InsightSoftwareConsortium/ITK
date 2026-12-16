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
#include "itkDomainThreader.h"
#include "itkThreadedIndexedContainerPartitioner.h"
#include "itkGTest.h"

#include <cstdint>
#include <limits>
#include <string>
#include <vector>
#include <iostream>

namespace
{

class DomainThreaderAssociate
{
public:
  using Self = DomainThreaderAssociate;

  class TestDomainThreader : public itk::DomainThreader<itk::ThreadedIndexedContainerPartitioner, Self>
  {
  public:
    ITK_DISALLOW_COPY_AND_MOVE(TestDomainThreader);

    using Self = TestDomainThreader;
    using Superclass = itk::DomainThreader<itk::ThreadedIndexedContainerPartitioner, Self>;
    using Pointer = itk::SmartPointer<Self>;
    using ConstPointer = itk::SmartPointer<const Self>;

    using DomainPartitionerType = Superclass::DomainPartitionerType;
    using DomainType = Superclass::DomainType;

    itkNewMacro(Self);

    const std::vector<DomainType> &
    GetDomainInThreadedExecution() const
    {
      return m_DomainInThreadedExecution;
    }

  protected:
    TestDomainThreader() = default;

  private:
    void
    BeforeThreadedExecution() override
    {
      this->m_DomainInThreadedExecution.resize(this->GetNumberOfWorkUnitsUsed());
      auto unsetDomain = itk::MakeFilled<DomainType>(-1);
      for (auto & i : m_DomainInThreadedExecution)
      {
        i = unsetDomain;
      }
    }

    void
    ThreadedExecution(const DomainType & subdomain, const itk::ThreadIdType threadId) override
    {
      if (threadId == 0)
      {
        std::cout << "This is the : " << this->m_Associate->m_ClassDescriptor << std::endl;
      }
      this->m_DomainInThreadedExecution[threadId] = subdomain;
    }

    void
    AfterThreadedExecution() override
    {
      std::cout << "\nDomain partition per thread:" << std::endl;
      for (itk::ThreadIdType i = 0; i < m_DomainInThreadedExecution.size(); ++i)
      {
        std::cout << "ThreadId: " << i << '\t' << m_DomainInThreadedExecution[i] << std::endl;
      }
      std::cout << std::endl;
    }

    std::vector<DomainType> m_DomainInThreadedExecution;
  }; // end TestDomainThreader class

  DomainThreaderAssociate()
    : m_ClassDescriptor("enclosing class")
  {
    m_TestDomainThreader = TestDomainThreader::New();
  }

  TestDomainThreader *
  GetDomainThreader()
  {
    return m_TestDomainThreader.GetPointer();
  }

  void
  Execute(const TestDomainThreader::DomainType & completeDomain)
  {
    m_TestDomainThreader->Execute(this, completeDomain);
  }

private:
  TestDomainThreader::Pointer m_TestDomainThreader;

  std::string m_ClassDescriptor;
};


void
ThreadedIndexedContainerPartitionerRunTest(DomainThreaderAssociate & enclosingClass,
                                           itk::ThreadIdType         numberOfThreads,
                                           const DomainThreaderAssociate::TestDomainThreader::DomainType & fullRange)
{
  std::cout << "Testing with " << numberOfThreads << " threads and complete domain " << fullRange << " ..."
            << std::endl;

  const DomainThreaderAssociate::TestDomainThreader::Pointer domainThreader = enclosingClass.GetDomainThreader();

  // Exercise GetMultiThreader().
  domainThreader->GetMultiThreader();
  domainThreader->SetMaximumNumberOfThreads(numberOfThreads);
  // Possible if numberOfThreads > GlobalMaximumNumberOfThreads
  EXPECT_GE(domainThreader->GetMaximumNumberOfThreads(), numberOfThreads);

  domainThreader->SetNumberOfWorkUnits(numberOfThreads);
  // Possible if numberOfThreads > GlobalMaximumNumberOfThreads
  EXPECT_EQ(domainThreader->GetNumberOfWorkUnits(), numberOfThreads);

  enclosingClass.Execute(fullRange);

  /* Did we use as many threads as requested? */
  std::cout << "Requested numberOfThreads: " << numberOfThreads << std::endl
            << "actual: threader->GetNumberOfWorkUnitsUsed(): " << domainThreader->GetNumberOfWorkUnitsUsed() << "\n\n"
            << std::endl;

  /* Check the results. */
  using DomainType = DomainThreaderAssociate::TestDomainThreader::DomainType;
  DomainType::IndexValueType    previousEndIndex = -1;
  const std::vector<DomainType> domainInThreadedExecution = domainThreader->GetDomainInThreadedExecution();
  for (itk::ThreadIdType i = 0; i < domainThreader->GetNumberOfWorkUnitsUsed(); ++i)
  {
    DomainType subRange = domainInThreadedExecution[i];
    /* Check that the sub range was assigned something at all */
    EXPECT_NE(subRange[0], -1) << "subRange " << i << " is was not set: " << subRange[i];
    EXPECT_NE(subRange[1], -1) << "subRange " << i << " is was not set: " << subRange[i];
    /* Check that we got the begin of the range */
    if (i == 0)
    {
      EXPECT_EQ(subRange[0], fullRange[0]) << "subRange[0][0] should be " << fullRange[0];
    }
    /* Check that we got the end of the range */
    if (i == static_cast<itk::ThreadIdType>(numberOfThreads - 1))
    {
      EXPECT_EQ(subRange[1], fullRange[1]) << "subRange[N-1][1] should be " << fullRange[1];
    }
    /* Check that the sub-range endings and beginnings are continuous */
    if (i > 0)
    {
      EXPECT_EQ(previousEndIndex + 1, subRange[0]) << "subRange " << i << " is not continuous with previous subRange";
    }
    previousEndIndex = subRange[1];
  }
}

} // namespace


TEST(ThreadedIndexedContainerPartitioner, ConvertedLegacyTest)
{
  DomainThreaderAssociate                                         enclosingClass;
  const DomainThreaderAssociate::TestDomainThreader::ConstPointer domainThreader = enclosingClass.GetDomainThreader();

  /* Check # of threads */
  std::cout << "GetGlobalMaximumNumberOfThreads: "
            << domainThreader->GetMultiThreader()->GetGlobalMaximumNumberOfThreads() << std::endl;
  std::cout << "GetGlobalDefaultNumberOfThreads: "
            << domainThreader->GetMultiThreader()->GetGlobalDefaultNumberOfThreads() << std::endl;
  std::cout << "domainThreader->GetMultiThreader()->NumberOfWorkUnits(): "
            << domainThreader->GetMultiThreader()->GetNumberOfWorkUnits() << std::endl;

  using DomainType = DomainThreaderAssociate::TestDomainThreader::DomainType;
  DomainType fullRange;

  /* Test with single thread */
  fullRange[0] = 0;
  fullRange[1] = 103; // set total range to prime to test uneven division
  itk::ThreadIdType numberOfThreads = 1;
  ThreadedIndexedContainerPartitionerRunTest(enclosingClass, numberOfThreads, fullRange);

  /* Test with range that doesn't start at 0 */
  fullRange[0] = 2;
  fullRange[1] = 105; // set total range to prime to test uneven division
  numberOfThreads = 1;
  ThreadedIndexedContainerPartitionerRunTest(enclosingClass, numberOfThreads, fullRange);

  /* Test with multiple threads */
  if (domainThreader->GetMultiThreader()->GetGlobalMaximumNumberOfThreads() > 1)
  {
    /* Test with default number of threads. */
    fullRange[0] = 6;
    fullRange[1] = 109; // set total range to prime to test uneven division
    numberOfThreads = domainThreader->GetMultiThreader()->GetGlobalDefaultNumberOfThreads();
    ThreadedIndexedContainerPartitionerRunTest(enclosingClass, numberOfThreads, fullRange);

    /* Test with max number of threads and check that we only used as
     * many as is reasonable. */
    const itk::ThreadIdType maxNumberOfThreads = domainThreader->GetMultiThreader()->GetGlobalMaximumNumberOfThreads();
    fullRange[0] = 6;
    fullRange[1] = fullRange[0] + maxNumberOfThreads - 2;
    ThreadedIndexedContainerPartitionerRunTest(enclosingClass, maxNumberOfThreads, fullRange);
    EXPECT_EQ(domainThreader->GetNumberOfWorkUnitsUsed(), maxNumberOfThreads - 1);
  }
  else
  {
    std::cout << "No multi-threading available. " << std::endl;
  }
}

TEST(ThreadedIndexedContainerPartitioner, PlatformThreaderReportsAcceptedWorkUnits)
{
  const auto previousThreader = itk::MultiThreaderBase::GetGlobalDefaultThreader();
  itk::MultiThreaderBase::SetGlobalDefaultThreader(itk::MultiThreaderBaseEnums::Threader::Platform);

  DomainThreaderAssociate                                         enclosingClass;
  const DomainThreaderAssociate::TestDomainThreader::ConstPointer domainThreader = enclosingClass.GetDomainThreader();
  itk::MultiThreaderBase::SetGlobalDefaultThreader(previousThreader);

  using DomainType = DomainThreaderAssociate::TestDomainThreader::DomainType;
  const itk::ThreadIdType globalMaximum = itk::MultiThreaderBase::GetGlobalMaximumNumberOfThreads();
  const itk::ThreadIdType requested = globalMaximum + 1;
  enclosingClass.GetDomainThreader()->SetNumberOfWorkUnits(requested);
  EXPECT_EQ(domainThreader->GetNumberOfWorkUnits(), globalMaximum);

  DomainType fullRange;
  fullRange[0] = 0;
  fullRange[1] = static_cast<DomainType::IndexValueType>(requested - 1);
  enclosingClass.Execute(fullRange);

  EXPECT_GE(domainThreader->GetNumberOfWorkUnitsUsed(), 1u);
  EXPECT_LE(domainThreader->GetNumberOfWorkUnitsUsed(), globalMaximum);
  const std::vector<DomainType> & domains = domainThreader->GetDomainInThreadedExecution();
  ASSERT_EQ(domains.size(), domainThreader->GetNumberOfWorkUnitsUsed());
  for (const auto & subRange : domains)
  {
    EXPECT_NE(subRange[0], -1);
    EXPECT_NE(subRange[1], -1);
  }
  EXPECT_EQ(domains.back()[1], fullRange[1]);
}

TEST(ThreadedIndexedContainerPartitioner, SplitsRangesBeyond32BitsWithoutOverlap)
{
  if constexpr (std::numeric_limits<itk::IndexValueType>::digits <= std::numeric_limits<unsigned int>::digits)
  {
    GTEST_SKIP() << "Needs an IndexValueType wider than unsigned int.";
  }
  else
  {
    using DomainType = itk::ThreadedIndexedContainerPartitioner::DomainType;
    const auto partitioner = itk::ThreadedIndexedContainerPartitioner::New();

    const auto                  count = static_cast<itk::IndexValueType>(std::int64_t{ 6'000'000'000 });
    constexpr itk::ThreadIdType total = 4;
    DomainType                  complete;
    complete[0] = 0;
    complete[1] = count - 1;

    itk::IndexValueType expectedStart = 0;
    for (itk::ThreadIdType threadId = 0; threadId < total; ++threadId)
    {
      DomainType sub;
      ASSERT_EQ(partitioner->PartitionDomain(threadId, total, complete, sub), total);
      EXPECT_EQ(sub[0], expectedStart);
      expectedStart = sub[1] + 1;
    }
    EXPECT_EQ(expectedStart, count);

    // One work unit takes a chunk larger than unsigned int holds.
    DomainType whole;
    EXPECT_EQ(partitioner->PartitionDomain(0, 1, complete, whole), 1U);
    EXPECT_EQ(whole, complete);
  }
}

TEST(ThreadedIndexedContainerPartitioner, RepeatedExecutionPreservesWorkUnits)
{
  DomainThreaderAssociate                                    enclosingClass;
  const DomainThreaderAssociate::TestDomainThreader::Pointer domainThreader = enclosingClass.GetDomainThreader();

  using DomainType = DomainThreaderAssociate::TestDomainThreader::DomainType;

  domainThreader->SetNumberOfWorkUnits(4);
  const itk::ThreadIdType configured = domainThreader->GetNumberOfWorkUnits();

  // A one-element domain yields a single partition; it must not lower the configured count.
  DomainType singleElement;
  singleElement[0] = 0;
  singleElement[1] = 0;
  enclosingClass.Execute(singleElement);
  EXPECT_EQ(domainThreader->GetNumberOfWorkUnitsUsed(), 1u);
  EXPECT_EQ(domainThreader->GetNumberOfWorkUnits(), configured);

  // Without resetting the count, a larger domain should again use the configured work units.
  DomainType largeRange;
  largeRange[0] = 0;
  largeRange[1] = 99;
  enclosingClass.Execute(largeRange);
  EXPECT_EQ(domainThreader->GetNumberOfWorkUnits(), configured);
  EXPECT_EQ(domainThreader->GetNumberOfWorkUnitsUsed(), configured);
  const std::vector<DomainType> & domains = domainThreader->GetDomainInThreadedExecution();
  ASSERT_EQ(domains.size(), configured);
  EXPECT_EQ(domains.back()[1], largeRange[1]);
}
