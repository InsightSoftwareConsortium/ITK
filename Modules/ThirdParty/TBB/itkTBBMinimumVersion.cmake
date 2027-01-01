set(_itk_tbb_target_processors "${CMAKE_SYSTEM_PROCESSOR}")
if(APPLE AND CMAKE_OSX_ARCHITECTURES)
  set(_itk_tbb_target_processors "${CMAKE_OSX_ARCHITECTURES}")
elseif(MSVC)
  # CMAKE_SYSTEM_PROCESSOR is the host when cross-compiling with -A ARM64
  set(_itk_tbb_target_processors "${CMAKE_CXX_COMPILER_ARCHITECTURE_ID}")
endif()

if(_itk_tbb_target_processors MATCHES "[Aa][Rr][Mm]|[Aa][Aa][Rr][Cc][Hh]64")
  # Older schedulers can lose a wakeup and hang on ARM: https://github.com/uxlfoundation/oneTBB/pull/2136
  set(ITKTBB_MINIMUM_VERSION 2023.3.0)
else()
  set(ITKTBB_MINIMUM_VERSION 2021.3.0)
endif()
unset(_itk_tbb_target_processors)
