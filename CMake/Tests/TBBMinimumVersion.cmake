cmake_minimum_required(VERSION 3.28.3)

function(check_target apple processor architectures expected)
  set(APPLE ${apple})
  set(CMAKE_SYSTEM_PROCESSOR "${processor}")
  set(CMAKE_OSX_ARCHITECTURES "${architectures}")
  include(
    "${CMAKE_CURRENT_LIST_DIR}/../../Modules/ThirdParty/TBB/itkTBBMinimumVersion.cmake"
  )
  if(NOT "${ITKTBB_MINIMUM_VERSION}" STREQUAL "${expected}")
    message(
      FATAL_ERROR
      "TBB minimum is ${ITKTBB_MINIMUM_VERSION}, expected ${expected}: ${processor}->${architectures}"
    )
  endif()
endfunction()

check_target(FALSE x86_64 "" 2021.3.0)
check_target(FALSE AMD64 "" 2021.3.0)
check_target(FALSE aarch64 "" 2023.3.0)
check_target(FALSE AARCH64 "" 2023.3.0)
check_target(FALSE armv7l "" 2023.3.0)
check_target(FALSE ARM64 "" 2023.3.0)
check_target(TRUE arm64 "" 2023.3.0)
check_target(TRUE arm64 x86_64 2021.3.0)
check_target(TRUE x86_64 arm64 2023.3.0)
check_target(TRUE x86_64 "x86_64;arm64" 2023.3.0)

set(MSVC TRUE)
set(CMAKE_CXX_COMPILER_ARCHITECTURE_ID ARM64)
check_target(FALSE AMD64 "" 2023.3.0)
set(CMAKE_CXX_COMPILER_ARCHITECTURE_ID x64)
check_target(FALSE AMD64 "" 2021.3.0)
check_target(FALSE ARM64 "" 2021.3.0)
