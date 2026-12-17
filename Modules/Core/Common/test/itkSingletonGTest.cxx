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

#include "itkSingleton.h"
#include "itkSingletonMacro.h"

#include "itkCastImageFilter.h"
#include "itkDataObject.h"
#include "itkImage.h"

#include <gtest/gtest.h>

#include <atomic>
#include <chrono>
#include <string>
#include <thread>
#include <vector>

namespace
{
constexpr unsigned int numberOfTestThreads{ 8 };

// Calls `function(i)` from `numberOfTestThreads` threads that start at the same time.
template <typename TFunction>
void
CallFromThreadsAtOnce(const TFunction & function)
{
  std::atomic<unsigned int> numberOfStartedThreads{ 0 };
  std::vector<std::thread>  threads;
  for (unsigned int i = 0; i < numberOfTestThreads; ++i)
  {
    threads.emplace_back([&function, &numberOfStartedThreads, i] {
      ++numberOfStartedThreads;
      while (numberOfStartedThreads < numberOfTestThreads)
      {
        std::this_thread::yield();
      }
      function(i);
    });
  }
  for (auto & thread : threads)
  {
    thread.join();
  }
}


// The delays give all threads time to find a global that is missing, or that has no value yet.
struct SlowGlobal
{
  SlowGlobal()
  {
    ++numberOfConstructions;
    std::this_thread::sleep_for(std::chrono::milliseconds(50));
  }

  SlowGlobal &
  operator=(const int value)
  {
    std::this_thread::sleep_for(std::chrono::milliseconds(50));
    m_Value = value;
    return *this;
  }

  std::atomic<int>                        m_Value{ 0 };
  static inline std::atomic<unsigned int> numberOfConstructions{ 0 };
};


// The macro uses these names unqualified.
using itk::Singleton;
using itk::SingletonIndex;

class ClassWithGlobalValue
{
public:
  itkGetGlobalDeclarationMacro(SlowGlobal, TestValue);

private:
  static inline SlowGlobal * m_TestValue{};
};

itkGetGlobalValueMacro(ClassWithGlobalValue, SlowGlobal, TestValue, 42);
} // namespace


TEST(Singleton, FirstUseFromSeveralThreadsCreatesOneInstance)
{
  std::vector<SlowGlobal *> instances(numberOfTestThreads);
  SlowGlobal::numberOfConstructions = 0;

  CallFromThreadsAtOnce([&instances](const unsigned int i) {
    instances[i] = itk::Singleton<SlowGlobal>("itkSingletonGTestInstance", [] {});
  });

  EXPECT_EQ(SlowGlobal::numberOfConstructions, 1u);
  EXPECT_EQ(instances, std::vector<SlowGlobal *>(numberOfTestThreads, instances.front()));
}


TEST(Singleton, FirstUseFromSeveralThreadsReturnsInitializedGlobalValue)
{
  std::vector<int> values(numberOfTestThreads);
  SlowGlobal::numberOfConstructions = 0;

  CallFromThreadsAtOnce(
    [&values](const unsigned int i) { values[i] = ClassWithGlobalValue::GetTestValuePointer()->m_Value; });

  EXPECT_EQ(SlowGlobal::numberOfConstructions, 1u);
  EXPECT_EQ(values, std::vector<int>(numberOfTestThreads, 42));
}


TEST(Singleton, SeveralThreadsCanEachCreateOtherGlobals)
{
  constexpr unsigned int numberOfGlobals{ 200 * numberOfTestThreads };
  std::vector<int *>     instances(numberOfGlobals);
  const auto             getName = [](const unsigned int i) { return "itkSingletonGTest" + std::to_string(i); };

  CallFromThreadsAtOnce([&instances, &getName](const unsigned int threadIndex) {
    for (unsigned int i = threadIndex; i < instances.size(); i += numberOfTestThreads)
    {
      instances[i] = itk::Singleton<int>(getName(i).c_str(), [] {});
    }
  });

  for (unsigned int i = 0; i < numberOfGlobals; ++i)
  {
    EXPECT_EQ(itk::SingletonIndex::GetInstance()->GetGlobalInstance<int>(getName(i).c_str()), instances[i]);
  }
}


// Example from https://github.com/InsightSoftwareConsortium/ITK/issues/5493
TEST(Singleton, FirstShouldIReleaseDataCallsFromSeveralThreads)
{
  CallFromThreadsAtOnce([](unsigned int) { EXPECT_FALSE(itk::DataObject::New()->ShouldIReleaseData()); });
}


TEST(Singleton, FirstFilterUpdatesFromSeveralThreads)
{
  CallFromThreadsAtOnce([](unsigned int) {
    using InputImageType = itk::Image<float, 2>;
    const auto image = InputImageType::New();
    image->SetRegions(itk::Size<2>{ { 16, 16 } });
    image->AllocateInitialized();

    const auto filter = itk::CastImageFilter<InputImageType, itk::Image<double, 2>>::New();
    filter->SetInput(image);
    EXPECT_NO_THROW(filter->Update());
  });
}
