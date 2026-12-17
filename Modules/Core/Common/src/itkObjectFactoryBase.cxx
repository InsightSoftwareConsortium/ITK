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
/*=========================================================================
 *
 *  Portions of this file are subject to the VTK Toolkit Version 3 copyright.
 *
 *  Copyright (c) Ken Martin, Will Schroeder, Bill Lorensen
 *
 *  For complete copyright, license and disclaimer of warranty information
 *  please refer to the NOTICE file at the top of the ITK source tree.
 *
 *=========================================================================*/

#include "itkConfigure.h"
#ifdef ITK_DYNAMIC_LOADING
#  include "itkDynamicLoader.h"
#endif
#include "itkDirectory.h"
#include "itkLightObject.h"
#include "itkSingleton.h"
#include "itkVersion.h"
#include "itksys/SystemTools.hxx"
#include <cstring>
#include <algorithm>
#include <atomic>
#include <string_view>

namespace
{
/** \class OverrideInformation
 * \brief Internal implementation class for ObjectFactorBase.
 * \ingroup ITKCommon
 */
struct OverrideInformation
{
  std::string                            m_Description;
  std::string                            m_OverrideWithName;
  bool                                   m_EnabledFlag;
  itk::CreateObjectFunctionBase::Pointer m_CreateObject;
};


using FactoryListType = std::list<itk::ObjectFactoryBase *>;

// Convenience function to synchronize lists and register the new factory,
// either with `RegisterFactoryInternal()` or with `RegisterFactory()`. Avoid
// duplicating factories that have already been registered and only add
// factories that were not already in the list.
void
SynchronizeList(FactoryListType & output, FactoryListType & input, bool internal)
{
  for (auto & factory : input)
  {
    int pos = -1;
    int curr = 0;
    for (auto & i : output)
    {
      if (typeid(*i) == typeid(*factory))
      {
        pos = curr;
        break; // factory already in internal factories.
      }
      ++curr;
    }
    if (pos == -1)
    {
      if (internal)
      {
        itk::ObjectFactoryBase::RegisterFactoryInternal(factory);
      }
      else
      {
        itk::ObjectFactoryBase::RegisterFactory(factory);
      }
    }
  }
}

// itksys::SystemTools::SplitString() drops a character after each
// separator it finds, so consecutive separators swallow the next entry
// (KWSys issue: split-string-start-edge only fixed the leading case).
std::list<std::string>
SplitPathList(const std::string & paths, char separator)
{
  std::list<std::string> result;
  std::string::size_type begin = 0;
  while (begin <= paths.size())
  {
    const std::string::size_type end = paths.find(separator, begin);
    std::string                  entry = paths.substr(begin, end - begin);
    if (!entry.empty())
    {
      result.push_back(std::move(entry));
    }
    if (end == std::string::npos)
    {
      break;
    }
    begin = end + 1;
  }
  return result;
}

std::list<std::string>
GetAutoloadPathsFromEnvironment()
{
  std::string path;
  if (!itksys::SystemTools::GetEnv("ITK_AUTOLOAD_PATH", path))
  {
    return {};
  }
#ifdef _WIN32
  constexpr char PathSeparator = ';';
#else
  constexpr char PathSeparator = ':';
#endif
  return SplitPathList(path, PathSeparator);
}
} // end of anonymous namespace

namespace itk
{

/**
 * static list of factories.
 *
 * IMPORTANT: The initialization to zero has been purposely removed here.
 * We now rely on the initialization of the translation unit calling Initialize().
 * Therefore, here we do not do any further initialization, since it may
 * override the one that is already done in Initialize().
 *
 * By default the compiler will initialize this variable to Zero at the proper
 * time.
 *
 */

class ObjectFactoryBase::ObjectFactoryBasePrivate : public LightObject
{
public:
  ~ObjectFactoryBasePrivate() override
  {
    itk::ObjectFactoryBase::UnRegisterAllFactories();
    for (auto & internalFactory : m_InternalFactories)
    {
      internalFactory->UnRegister();
    }
  }

  ObjectFactoryBasePrivate() = default;

  FactoryListType        m_RegisteredFactories{};
  FactoryListType        m_InternalFactories{};
  std::atomic<bool>      m_Initialized{ false };
  bool                   m_StrictVersionChecking{ false };
  std::list<std::string> m_AutoloadPaths{ GetAutoloadPathsFromEnvironment() };
};

auto
ObjectFactoryBase::GetPimplGlobalsPointer() -> ObjectFactoryBasePrivate *
{
  const auto deleteLambda = []() { m_PimplGlobals->UnRegister(); };
  auto *     globalInstance = Singleton<ObjectFactoryBasePrivate>("ObjectFactoryBase", deleteLambda);
  {
    // Not a static mutex: the index may call this function at exit, after the destruction of static variables.
    const auto lock = SingletonIndex::GetInstance()->LockCreation("ObjectFactoryBase");
    if (m_PimplGlobals == nullptr)
    {
      m_PimplGlobals = globalInstance;
    }
    if (globalInstance == m_PimplGlobals)
    {
      return m_PimplGlobals;
    }
  }
  // Not locked: it registers factories, which calls this function again.
  SynchronizeObjectFactoryBase(globalInstance);
  return m_PimplGlobals;
}

/** \class OverrideMap
 * \brief Internal implementation class for ObjectFactorBase.
 *
 * Create a sub class to shrink the size of the symbols
 * Also, so a forward reference can be put in ObjectFactoryBase.h
 * and a pointer member can be used.  This avoids other
 * classes including <map> and getting long symbol warnings.
 */
class ObjectFactoryBase::OverrideMap : public std::multimap<std::string, OverrideInformation>
{};

/**
 * Make possible for application developers to demand an exact match
 * between the application's ITK version and the dynamic libraries'
 * ITK version.
 */

void
ObjectFactoryBase::SetStrictVersionChecking(bool value)
{
  itkInitGlobalsMacro(PimplGlobals);
  m_PimplGlobals->m_StrictVersionChecking = value;
}

void
ObjectFactoryBase::StrictVersionCheckingOn()
{
  itkInitGlobalsMacro(PimplGlobals);
  m_PimplGlobals->m_StrictVersionChecking = true;
}

void
ObjectFactoryBase::StrictVersionCheckingOff()
{
  itkInitGlobalsMacro(PimplGlobals);
  m_PimplGlobals->m_StrictVersionChecking = false;
}

bool
ObjectFactoryBase::GetStrictVersionChecking()
{
  itkInitGlobalsMacro(PimplGlobals);
  return m_PimplGlobals->m_StrictVersionChecking;
}

void
ObjectFactoryBase::SetAutoloadPaths(const std::list<std::string> & paths)
{
  itkInitGlobalsMacro(PimplGlobals);
  m_PimplGlobals->m_AutoloadPaths = paths;
}

std::list<std::string>
ObjectFactoryBase::GetAutoloadPaths()
{
  itkInitGlobalsMacro(PimplGlobals);
  return m_PimplGlobals->m_AutoloadPaths;
}

/**
 * Create an instance of a named ITK object using the loaded
 * factories
 */
LightObject::Pointer
ObjectFactoryBase::CreateInstance(const char * itkclassname)
{
  ObjectFactoryBase::Initialize();

  for (auto & registeredFactory : m_PimplGlobals->m_RegisteredFactories)
  {
    LightObject::Pointer newobject = registeredFactory->CreateObject(itkclassname);
    if (newobject)
    {
      newobject->Register();
      return newobject;
    }
  }
  return nullptr;
}

std::list<LightObject::Pointer>
ObjectFactoryBase::CreateAllInstance(const char * itkclassname)
{
  ObjectFactoryBase::Initialize();

  std::list<LightObject::Pointer> created;
  for (auto & registeredFactory : m_PimplGlobals->m_RegisteredFactories)
  {
    std::list<LightObject::Pointer> moreObjects = registeredFactory->CreateAllObject(itkclassname);
    created.splice(created.end(), moreObjects);
  }
  return created;
}

/**
 * A one time initialization method.
 */
void
ObjectFactoryBase::Initialize()
{
  itkInitGlobalsMacro(PimplGlobals);

  // Atomically set m_Initialized to true. If it was false before, enter the if.
  if (!m_PimplGlobals->m_Initialized.exchange(true))
  {
    // Guarantee that no internal factories have already been registered.
    itkAssertInDebugAndIgnoreInReleaseMacro(m_PimplGlobals->m_RegisteredFactories.empty());

    // Register all factories registered by the "RegisterFactoryInternal" method
    m_PimplGlobals->m_RegisteredFactories = m_PimplGlobals->m_InternalFactories;

#ifdef ITK_USE_AUTOLOAD_PATH
    ObjectFactoryBase::LoadDynamicFactories();
#endif
  }
}

/**
 * Load all libraries in the autoload paths (see SetAutoloadPaths())
 */
void
ObjectFactoryBase::LoadDynamicFactories()
{
#ifdef ITK_DYNAMIC_LOADING
  itkInitGlobalsMacro(PimplGlobals);
  for (const std::string & path : m_PimplGlobals->m_AutoloadPaths)
  {
    ObjectFactoryBase::LoadLibrariesInPath(path.c_str());
  }
#else // ITK_DYNAMIC_LOADING
  itkGenericExceptionMacro("ITK was not built with support for dynamic loading.");
#endif
}

#ifdef ITK_DYNAMIC_LOADING
/**
 * A file scope helper function to concat path and file into
 * a full path
 */
static std::string
CreateFullPath(const char * path, const char * file)
{
  std::string ret = path;

#  ifdef _WIN32
  const char sep = '\\';
#  else
  constexpr char sep{ '/' };
#  endif
  /**
   * make sure the end of path is a separator
   */
  if (!ret.empty() && ret.back() != sep)
  {
    ret += sep;
  }
  ret += file;
  return ret;
}
#endif // ITK_DYNAMIC_LOADING

/**
 * A file scope type alias to make the cast code to the load
 * function cleaner to read.
 */
using AutoloadFunctionType = ObjectFactoryBase * (*)();

/**
 *
 */
void
ObjectFactoryBase::LoadLibrariesInPath(const char * path)
{
  auto dir = Directory::New();

  if (!dir->Load(path))
  {
    return;
  }
#ifdef ITK_DYNAMIC_LOADING

  // Equivalent to C++20 `std::string_view::ends_with` (while remaining compatible with C++17).
  static constexpr auto endsWith = [](const std::string_view fileName, const std::string_view extension) {
    return fileName.size() >= extension.size() && fileName.substr(fileName.size() - extension.size()) == extension;
  };

  // Determines if a file has the shared library extension in its name.
  constexpr auto hasSharedLibraryFileNameExtension = [](const std::string_view fileName) {
    if (endsWith(fileName, itksys::DynamicLoader::LibExtension()))
    {
      return true;
    }
#  ifdef __APPLE__
    // Need to also check libraries with a .dylib extension.
    if (endsWith(fileName, ".dylib"))
    {
      return true;
    }
#  endif
    return false;
  };

  /**
   * Attempt to load each file in the directory as a shared library
   */
  for (unsigned int i = 0; i < dir->GetNumberOfFiles(); ++i)
  {
    const char * file = dir->GetFile(i);
    /**
     * try to make sure the file has at least the extension
     * for a shared library in it.
     */
    if (hasSharedLibraryFileNameExtension(file))
    {
      const std::string fullpath = CreateFullPath(path, file);
      LibHandle         lib = DynamicLoader::OpenLibrary(fullpath.c_str());
      if (lib)
      {
        /**
         * Look for the autoload symbol in the library
         */
        auto loadfunction =
          (AutoloadFunctionType)DynamicLoader::GetSymbolAddress(lib, ITK_STRINGIFY(ITK_LOAD_FUNCTION_NAME));
        /**
         * if the symbol is found call it to create the factory
         * from the library
         */
        if (loadfunction)
        {
          ObjectFactoryBase * newfactory = (*loadfunction)();

          /**
           * initialize class members if load worked
           */
          newfactory->m_LibraryHandle = static_cast<void *>(lib);
          newfactory->m_LibraryPath = fullpath;
          newfactory->m_LibraryDate = 0; // unused for now...

          // ObjectFactoryBase::RegisterFactory may raise an exception if
          // a user enables StrictVersionChecking and a library in "path"
          // is a conflicting version; this exception should be propagated
          // to the user and not caught by ITK
          //
          // Do not edit the next comment line! It is intended to be parsed
          // by the Coverity analyzer.
          // coverity[fun_call_w_exception]
          if (!ObjectFactoryBase::RegisterFactory(newfactory))
          {
            DynamicLoader::CloseLibrary(lib);
          }
        }
        else
        {
          // In the past, some platforms crashed on the call
          // DynamicLoader::CloseLibrary(lib) if the lib has symbols
          // that the current executable is using.
          DynamicLoader::CloseLibrary(lib);
        }
      }
    }
  }
#else // ITK_DYNAMIC_LOADING
  itkGenericExceptionMacro("ITK was not built with support for dynamic loading.");
#endif
}

/**
 * Recheck the autoload path for new libraries
 */
void
ObjectFactoryBase::ReHash()
{
  ObjectFactoryBase::UnRegisterAllFactories();
  ObjectFactoryBase::Initialize();
}

/**
 * initialize class members
 */
ObjectFactoryBase::ObjectFactoryBase()
  : m_OverrideMap{ std::make_unique<OverrideMap>() }
{}

/**
 * Unload the library and free the path string
 */
ObjectFactoryBase::~ObjectFactoryBase() = default;

/**
 * Add a factory to the registered list.
 * Intended to be used only by default built-in factories,
 * not to be used by loadable factories.
 */
void
ObjectFactoryBase::RegisterFactoryInternal(ObjectFactoryBase * factory)
{
  itkInitGlobalsMacro(PimplGlobals);

  if (factory->m_LibraryHandle != nullptr)
  {
    itkGenericExceptionMacro("A dynamic factory tried to be loaded internally!");
  }

  // Do not call general ::Initialize() method as that may invoke additional
  // libraries to be loaded and this method is called during static
  // initialization.
  m_PimplGlobals->m_InternalFactories.push_back(factory);
  factory->Register();
  // if the internal factories have already been register add this one too
  if (m_PimplGlobals->m_Initialized)
  {
    m_PimplGlobals->m_RegisteredFactories.push_back(factory);
  }
}

/**
 * Add a factory to the registered list
 */
bool
ObjectFactoryBase::RegisterFactory(ObjectFactoryBase * factory, InsertionPositionEnum where, size_t position)
{
  itkInitGlobalsMacro(PimplGlobals);

  if (factory->m_LibraryHandle == nullptr)
  {
    constexpr char nonDynamicName[]{ "Non-Dynamicaly loaded factory" };
    factory->m_LibraryPath = nonDynamicName;
  }
  else
  {
    // Factories must only be loaded once
    for (auto & registeredFactory : m_PimplGlobals->m_RegisteredFactories)
    {
      if (registeredFactory->m_LibraryPath == factory->m_LibraryPath)
      {
        itkGenericOutputMacro(<< factory->m_LibraryPath << " is already loaded");
        return false;
      }
    }
  }
  if (strcmp(factory->GetITKSourceVersion(), Version::GetITKSourceVersion()) != 0)
  {
    if (m_PimplGlobals->m_StrictVersionChecking)
    {
      itkGenericExceptionMacro("Incompatible factory version load attempt:"
                               << "\nRunning itk version :\n"
                               << Version::GetITKSourceVersion() << "\nAttempted loading factory version:\n"
                               << factory->GetITKSourceVersion() << "\nAttempted factory:\n"
                               << factory->m_LibraryPath << '\n');
    }
    else
    {
      itkGenericOutputMacro("Possible incompatible factory load:"
                            << "\nRunning itk version :\n"
                            << Version::GetITKSourceVersion() << "\nLoaded factory version:\n"
                            << factory->GetITKSourceVersion() << "\nLoading factory:\n"
                            << factory->m_LibraryPath << '\n');
    }
  }
  ObjectFactoryBase::Initialize();

  //
  //  Register the factory in the internal list at the requested location.
  //
  switch (where)
  {
    case InsertionPositionEnum::INSERT_AT_BACK:
    {
      if (position)
      {
        itkGenericExceptionMacro(
          << "position argument must not be used with InsertionPositionEnum::INSERT_AT_BACK option");
      }
      m_PimplGlobals->m_RegisteredFactories.push_back(factory);
      break;
    }
    case InsertionPositionEnum::INSERT_AT_FRONT:
    {
      if (position)
      {
        itkGenericExceptionMacro(
          << "position argument must not be used with InsertionPositionEnum::INSERT_AT_FRONT option");
      }
      m_PimplGlobals->m_RegisteredFactories.push_front(factory);
      break;
    }
    case InsertionPositionEnum::INSERT_AT_POSITION:
    {
      const size_t numberOfFactories = m_PimplGlobals->m_RegisteredFactories.size();
      if (position < numberOfFactories)
      {
        auto fitr = m_PimplGlobals->m_RegisteredFactories.begin();
        while (position--)
        {
          ++fitr;
        }

        m_PimplGlobals->m_RegisteredFactories.insert(fitr, factory);
        break;
      }

      itkGenericExceptionMacro("Position" << position << " is outside range. \
          Only " << numberOfFactories << " factories are registered");
    }
  }
  factory->Register();
  return true;
}

/**
 *
 */
void
ObjectFactoryBase::PrintSelf(std::ostream & os, Indent indent) const
{
  Superclass::PrintSelf(os, indent);

  os << indent << "Factory DLL path: " << m_LibraryPath << '\n';
  os << indent << "Factory description: " << this->GetDescription() << std::endl;

  auto num = static_cast<int>(m_OverrideMap->size());
  os << indent << "Factory overrides " << num << " classes:" << std::endl;

  indent = indent.GetNextIndent();
  for (auto & i : *m_OverrideMap)
  {
    os << indent << "Class : " << i.first << '\n';
    os << indent << "Overridden with: " << i.second.m_OverrideWithName << std::endl;
    os << indent << "Enable flag: " << i.second.m_EnabledFlag << std::endl;
    os << indent << "Create object: " << i.second.m_CreateObject << std::endl;
    os << std::endl;
  }
}

/**
 *
 */
void
ObjectFactoryBase::DeleteNonInternalFactory(ObjectFactoryBase * factory)
{
  itkInitGlobalsMacro(PimplGlobals);

  // if factory is not internal then delete
  if (std::find(m_PimplGlobals->m_InternalFactories.begin(), m_PimplGlobals->m_InternalFactories.end(), factory) ==
      m_PimplGlobals->m_InternalFactories.end())
  {
    factory->UnRegister();
  }
}

/**
 *
 */
void
ObjectFactoryBase::UnRegisterFactory(ObjectFactoryBase * factory)
{
  itkInitGlobalsMacro(PimplGlobals);

  for (auto i = m_PimplGlobals->m_RegisteredFactories.begin(); i != m_PimplGlobals->m_RegisteredFactories.end(); ++i)
  {
    if (factory == *i)
    {
      DeleteNonInternalFactory(factory);
      m_PimplGlobals->m_RegisteredFactories.remove(factory);
      return;
    }
  }
}

/**
 * unregister all factories and delete the m_RegisteredFactories list
 */
void
ObjectFactoryBase::UnRegisterAllFactories()
{
  itkInitGlobalsMacro(PimplGlobals);

  // Collect up all the library handles so they can be closed
  // AFTER the factory has been deleted.
  std::list<void *> libs;
  for (auto & registeredFactory : m_PimplGlobals->m_RegisteredFactories)
  {
    libs.push_back(registeredFactory->m_LibraryHandle);
  }
  // Unregister each factory
  for (auto & registeredFactory : m_PimplGlobals->m_RegisteredFactories)
  {
    DeleteNonInternalFactory(registeredFactory);
  }
#ifdef ITK_DYNAMIC_LOADING
  // And delete the library handles all at once
  for (auto & lib : libs)
  {
    if (lib)
    {
      DynamicLoader::CloseLibrary(static_cast<LibHandle>(lib));
    }
  }
#endif
  m_PimplGlobals->m_RegisteredFactories.clear();
  m_PimplGlobals->m_Initialized = false;
}

/**
 *
 */
void
ObjectFactoryBase::RegisterOverride(const char *               classOverride,
                                    const char *               subclass,
                                    const char *               description,
                                    bool                       enableFlag,
                                    CreateObjectFunctionBase * createFunction)
{
  OverrideInformation info;

  info.m_Description = description;
  info.m_OverrideWithName = subclass;
  info.m_EnabledFlag = enableFlag;
  info.m_CreateObject = createFunction;

  m_OverrideMap->insert(OverrideMap::value_type(classOverride, info));
}

LightObject::Pointer
ObjectFactoryBase::CreateObject(const char * itkclassname)
{
  auto start = m_OverrideMap->lower_bound(itkclassname);
  auto end = m_OverrideMap->upper_bound(itkclassname);

  for (auto i = start; i != end; ++i)
  {
    if (i != m_OverrideMap->end() && i->second.m_EnabledFlag)
    {
      return i->second.m_CreateObject->CreateObject();
    }
  }
  return nullptr;
}

std::list<LightObject::Pointer>
ObjectFactoryBase::CreateAllObject(const char * itkclassname)
{
  auto start = m_OverrideMap->lower_bound(itkclassname);
  auto end = m_OverrideMap->upper_bound(itkclassname);

  std::list<LightObject::Pointer> created;

  for (auto i = start; i != end; ++i)
  {
    if (i != m_OverrideMap->end() && i->second.m_EnabledFlag)
    {
      created.push_back(i->second.m_CreateObject->CreateObject());
    }
  }
  return created;
}

/**
 *
 */
void
ObjectFactoryBase::SetEnableFlag(bool flag, const char * className, const char * subclassName)
{
  auto start = m_OverrideMap->lower_bound(className);
  auto end = m_OverrideMap->upper_bound(className);

  for (auto i = start; i != end; ++i)
  {
    if (i->second.m_OverrideWithName == subclassName)
    {
      i->second.m_EnabledFlag = flag;
    }
  }
}

/**
 *
 */
bool
ObjectFactoryBase::GetEnableFlag(const char * className, const char * subclassName)
{
  auto start = m_OverrideMap->lower_bound(className);
  auto end = m_OverrideMap->upper_bound(className);

  for (auto i = start; i != end; ++i)
  {
    if (i->second.m_OverrideWithName == subclassName)
    {
      return i->second.m_EnabledFlag;
    }
  }
  return false;
}

/**
 *
 */
void
ObjectFactoryBase::Disable(const char * className)
{
  auto start = m_OverrideMap->lower_bound(className);
  auto end = m_OverrideMap->upper_bound(className);

  for (auto i = start; i != end; ++i)
  {
    i->second.m_EnabledFlag = false;
  }
}

/**
 *
 */
void
ObjectFactoryBase::SynchronizeObjectFactoryBase(void * objectFactoryBasePrivate)
{
  // We need to register the previously registered factories with the new pointer.
  // We keep track of the previously registered factory in `previousObjectFactoryBasePrivate`
  // but assign the new pointer to `m_PimplGlobals` so factories can be
  // registered directly with the new pointer.
  ObjectFactoryBasePrivate * previousObjectFactoryBasePrivate = m_PimplGlobals;
  m_PimplGlobals = static_cast<ObjectFactoryBasePrivate *>(objectFactoryBasePrivate);

  if (m_PimplGlobals && previousObjectFactoryBasePrivate)
  {
    SynchronizeList(m_PimplGlobals->m_InternalFactories, previousObjectFactoryBasePrivate->m_InternalFactories, true);
    SynchronizeList(
      m_PimplGlobals->m_RegisteredFactories, previousObjectFactoryBasePrivate->m_RegisteredFactories, false);
  }

  if (m_PimplGlobals && previousObjectFactoryBasePrivate && previousObjectFactoryBasePrivate != m_PimplGlobals)
  {
    m_PimplGlobals->Register();
    previousObjectFactoryBasePrivate->UnRegister();
  }
}

/**
 *
 */
std::list<ObjectFactoryBase *>
ObjectFactoryBase::GetRegisteredFactories()
{
  //  [[maybe_unused]] static SingletonIndex * singletonIndex = SingletonIndex::GetInstance();
  ObjectFactoryBase::Initialize();
  return m_PimplGlobals->m_RegisteredFactories;
}

/**
 * Return a list of classes that this factory overrides.
 */
std::list<std::string>
ObjectFactoryBase::GetClassOverrideNames()
{
  std::list<std::string> ret;
  for (auto & i : *m_OverrideMap)
  {
    ret.push_back(i.first);
  }
  return ret;
}

/**
 * Return a list of the names of classes that override classes.
 */
std::list<std::string>
ObjectFactoryBase::GetClassOverrideWithNames()
{
  std::list<std::string> ret;
  for (auto & i : *m_OverrideMap)
  {
    ret.push_back(i.second.m_OverrideWithName);
  }
  return ret;
}

/**
 * Return a list of descriptions for class overrides
 */
std::list<std::string>
ObjectFactoryBase::GetClassOverrideDescriptions()
{
  std::list<std::string> ret;
  for (auto & i : *m_OverrideMap)
  {
    ret.push_back(i.second.m_Description);
  }
  return ret;
}

/**
 * Return a list of enable flags
 */
std::list<bool>
ObjectFactoryBase::GetEnableFlags()
{
  std::list<bool> ret;
  for (auto & i : *m_OverrideMap)
  {
    ret.push_back(i.second.m_EnabledFlag);
  }
  return ret;
}

/**
 * Return the path to a dynamically loaded factory. */
const char *
ObjectFactoryBase::GetLibraryPath()
{
  return m_LibraryPath.c_str();
}

ObjectFactoryBase::ObjectFactoryBasePrivate * ObjectFactoryBase::m_PimplGlobals;
} // end namespace itk
