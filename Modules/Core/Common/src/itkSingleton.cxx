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

#include <mutex>

namespace
{
std::once_flag globalSingletonOnceFlag;

// This ensures that m_GlobalSingletonIndex has been initialized once the library
// has been loaded. In some cases, this call will perform the initialization.
// In other cases, static initializers like the IO factory initialization code
// will have done the initialization.
[[maybe_unused]] itk::SingletonIndex * volatile initializedGlobalSingletonIndex = itk::SingletonIndex::GetInstance();

/** \class GlobalSingletonIndexInitializer
 *
 * \brief Initialize a GlobalSingletonIndex and delete it on program
 * completion.
 * */
class GlobalSingletonIndexInitializer
{
public:
  using Self = GlobalSingletonIndexInitializer;
  using SingletonIndex = itk::SingletonIndex;

  GlobalSingletonIndexInitializer() = default;

  /** Delete the time stamp if it was created. */
  ~GlobalSingletonIndexInitializer()
  {
    delete m_GlobalSingletonIndex;
    m_GlobalSingletonIndex = nullptr;
  }

  /** Create the GlobalSingletonIndex if needed and return it. */
  static SingletonIndex *
  GetGlobalSingletonIndex()
  {
    std::call_once(globalSingletonOnceFlag, []() { m_GlobalSingletonIndex = new SingletonIndex; });

    return m_GlobalSingletonIndex;
  }

private:
  static SingletonIndex * m_GlobalSingletonIndex;
};

// Takes care of cleaning up the GlobalSingletonIndex
static GlobalSingletonIndexInitializer GlobalSingletonIndexInitializerInstance;
// Initialized by the compiler to zero
GlobalSingletonIndexInitializer::SingletonIndex * GlobalSingletonIndexInitializer::m_GlobalSingletonIndex;

} // end anonymous namespace


// may return NULL if string is not registered already
//
// access something like a std::map<std::string, void *> or
// registered globals, it may be possible to restrict the held
// classes to be derived from itk::LightObject, so dynamic cast can
// work, and could use some type of Holder<T> class for intrinsic types
namespace itk
{
void *
SingletonIndex::GetGlobalInstancePrivate(const char * globalName)
{
  const std::lock_guard<std::mutex> lockGuard(m_Mutex);
  const auto                        it = m_GlobalObjects.find(globalName);
  if (it == m_GlobalObjects.end())
  {
    return nullptr;
  }
  return it->second.Instance;
}

// If globalName is already registered, set its global as specified,
// otherwise global is added to the singleton index under globalName
void
SingletonIndex::SetGlobalInstancePrivate(const char * globalName, GlobalObject globalObject)
{
  const std::lock_guard<std::mutex> lockGuard(m_Mutex);
  m_GlobalObjects.insert_or_assign(globalName, std::move(globalObject));
}

std::unique_lock<std::recursive_mutex>
SingletonIndex::LockCreation(const char * globalName)
{
  std::unique_lock<std::mutex> lock(m_Mutex);
  std::recursive_mutex &       creationMutex = m_CreationMutexes[globalName];
  lock.unlock();
  return std::unique_lock<std::recursive_mutex>(creationMutex);
}

SingletonIndex *
SingletonIndex::GetInstance()
{
  if (m_Instance == nullptr)
  {
    m_Instance = GlobalSingletonIndexInitializer::GetGlobalSingletonIndex();
  }
  return m_Instance;
}

void
SingletonIndex::SetInstance(Self * instance)
{
  m_Instance = instance;
}


SingletonIndex::~SingletonIndex()
{
  for (auto & pair : m_GlobalObjects)
  {
    pair.second.DeleteFunc();
  }
}

SingletonIndex::Self * SingletonIndex::m_Instance;


} // end namespace itk
