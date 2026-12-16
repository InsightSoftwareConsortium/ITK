# This file contains CMake functions used when testing ITK modules.

#-----------------------------------------------------------------------------
# Create source code, compile and link a test driver
# Two variables must be defined before including this file.
#   KIT should define a unique name for the test driver.
#   KitTests should contain a list of test file names.
# Arguments - Input
#   KIT - the name of the test directory
#   KIT_LIBS - a list of libraries needed to link the test driver
#   KitTests - a list of tests to be included in the test driver
#   ADDITIONAL_SRC (optional) - additional source files, which don't contain tests

include(ITKWindowsUtf8)

#-----------------------------------------------------------------------------
# Apply the ITK_UNITY_BUILD_TESTING / ITK_UNITY_BATCH_SIZE settings to a test
# driver target.  Arguments after the target are sources that must stay out of
# the unity batches.  Additional (non-test) sources of a driver are kept out
# because they may rely on being compiled separately from the tests.
function(itk_target_unity_build_testing target)
  if(NOT ITK_UNITY_BUILD_TESTING)
    return()
  endif()
  # External modules do not inherit ITK_UNITY_BATCH_SIZE; an empty value would
  # merge every source of the target into one unit.
  if(NOT ITK_UNITY_BATCH_SIZE MATCHES "^[0-9]+$")
    set(ITK_UNITY_BATCH_SIZE 8)
  endif()
  set_target_properties(
    ${target}
    PROPERTIES
      UNITY_BUILD
        ON
      UNITY_BUILD_BATCH_SIZE
        "${ITK_UNITY_BATCH_SIZE}"
  )
  if(ARGN)
    set_source_files_properties(
      ${ARGN}
      PROPERTIES
        SKIP_UNITY_BUILD_INCLUSION
          ON
    )
  endif()
endfunction()

function(CreateTestDriver KIT KIT_LIBS KitTests)
  set(ADDITIONAL_SRC ${ARGN})
  if(EMSCRIPTEN)
    set(
      emscripten_before
      "
EM_ASM(
  var cmake_source_dir = '${CMAKE_SOURCE_DIR}'.split('/');
  // This is intentionally global so it can be unmounted at the end.
  source_mount_dir = null;
  if(cmake_source_dir[1] === 'home') {
    source_mount_dir = cmake_source_dir.slice(0, 3).join('/');
    }
  else {
    source_mount_dir = cmake_source_dir.slice(0, 2).join('/');
    }
  FS.mkdir(source_mount_dir);
  FS.mount(NODEFS, { root: source_mount_dir }, source_mount_dir);

  var cmake_binary_dir = '${CMAKE_BINARY_DIR}'.split('/');
  // This is intentionally global so it can be unmounted at the end.
  binary_mount_dir = null;
  if(cmake_binary_dir[1] === 'home') {
    binary_mount_dir = cmake_binary_dir.slice(0, 3).join('/');
    }
  else {
    binary_mount_dir = cmake_binary_dir.slice(0, 2).join('/');
    }
  if(source_mount_dir != binary_mount_dir) {
    FS.mkdir(binary_mount_dir);
    FS.mount(NODEFS, { root: binary_mount_dir }, binary_mount_dir);
    }
  );
"
    )
    set(
      emscripten_after
      "
EM_ASM(
  FS.unmount(source_mount_dir);
  if(source_mount_dir != binary_mount_dir) {
    FS.unmount(binary_mount_dir);
    }
  );
"
    )
  endif()
  set(
    CMAKE_TESTDRIVER_BEFORE_TESTMAIN
    "${emscripten_before}#include \"itkTestDriverBeforeTest.inc\""
  )
  set(
    CMAKE_TESTDRIVER_AFTER_TESTMAIN
    "#include \"itkTestDriverAfterTest.inc\"${emscripten_after}"
  )
  create_test_sourcelist(
    Tests
    ${KIT}TestDriver.cxx
    ${KitTests}
    EXTRA_INCLUDE itkTestDriverIncludeRequiredFactories.h
    FUNCTION ProcessArgumentsAndRegisterRequiredFactories
  )
  add_executable(
    ${KIT}TestDriver
    ${KIT}TestDriver.cxx
    ${Tests}
    ${ADDITIONAL_SRC}
  )
  target_link_libraries(
    ${KIT}TestDriver
    PUBLIC
      ${KIT_LIBS}
      ${ITKTestKernel_LIBRARIES}
  )
  # UseITK's register manager references every IO factory the ITK enables.
  if(NOT ITK_SOURCE_DIR)
    target_link_libraries(${KIT}TestDriver PRIVATE ${ITK_LIBRARIES})
  endif()
  target_link_options(
    ${KIT}TestDriver
    PRIVATE
      "$<$<AND:$<C_COMPILER_ID:AppleClang>,$<VERSION_GREATER_EQUAL:$<C_COMPILER_VERSION>,15.0>>:LINKER:-no_warn_duplicate_libraries>"
  )
  itk_target_unity_build_testing(
    ${KIT}TestDriver
    ${CMAKE_CURRENT_BINARY_DIR}/${KIT}TestDriver.cxx
    ${ADDITIONAL_SRC}
  )
  itk_target_attach_windows_utf8_manifest(${KIT}TestDriver)
  itk_module_target_label(${KIT}TestDriver)
endfunction()

#-----------------------------------------------------------------------------
# ITK wrapper for add_test that automatically sets the test's LABELS property
# to the value of its containing module.
#
function(itk_add_test)
  # Optional ITK_REMOVE_TEMPORARY_TEST_FILES <file>... lists the transient
  # outputs to remove after the test.  It is the only parsed keyword, so it
  # must appear LAST: every argument following it is consumed as a file to
  # remove.  Arguments preceding it form the add_test specification.
  cmake_parse_arguments(_iat "" "" "ITK_REMOVE_TEMPORARY_TEST_FILES" ${ARGN})
  set(_iat_args ${_iat_UNPARSED_ARGUMENTS})

  # Add tests with data in the ITKData group.
  ExternalData_Add_Test(
    ITKData
    ${_iat_args}
  )

  list(GET _iat_args 0 _iat_arg0)
  if("NAME" STREQUAL "${_iat_arg0}")
    list(GET _iat_args 1 _iat_testname)
  else()
    set(_iat_testname ${_iat_arg0})
  endif()

  # Duplicate names share the Cleanup_<name> fixture and race under ctest -j.
  # Remote modules live in separate repositories, so a collision they cause
  # cannot be fixed in this tree; warn instead of failing the configure.
  get_property(_iat_dup GLOBAL PROPERTY "ITK_TEST_NAME_${_iat_testname}")
  if(_iat_dup)
    if("${CMAKE_CURRENT_LIST_FILE}" MATCHES "/Modules/Remote/")
      message(
        AUTHOR_WARNING
        "Duplicate test name '${_iat_testname}' (already added in ${_iat_dup}); rename it in the remote module."
      )
    else()
      message(
        FATAL_ERROR
        "Duplicate test name '${_iat_testname}' (already added in ${_iat_dup})."
      )
    endif()
  endif()
  set_property(
    GLOBAL
    PROPERTY
      "ITK_TEST_NAME_${_iat_testname}"
        "${CMAKE_CURRENT_LIST_FILE}"
  )

  if(itk-module)
    set(_label ${itk-module})
    if(TARGET ${itk-module}-all AND "${_iat_args}" MATCHES "DATA{")
      add_dependencies(${itk-module}-all ITKData)
    endif()
  else()
    set(_label ${main_project_name})
  endif()

  set_property(
    TEST
      ${_iat_testname}
    PROPERTY
      LABELS
        ${_label}
  )

  if(_iat_ITK_REMOVE_TEMPORARY_TEST_FILES)
    itk_add_file_test_cleanup(
      ${_iat_testname}
      ${_iat_ITK_REMOVE_TEMPORARY_TEST_FILES}
    )
  endif()
endfunction()

#-----------------------------------------------------------------------------
# ITK wrapper for add_test that runs the given Python script with a Python
# executable exposed to ITK's build tree Python wrapping
#
# Usage:
#
#  itk_python_add_test(NAME testName
#    TEST_DRIVER_ARGS --compare testOutput.mha testBaseline.mha
#    SCRIPT testPythonScript.py argv1 argv2 argv3
#    )
#
# where the named arguments are:
#
# NAME             - test name
# TEST_DRIVER_ARGS - additional arguments to the itkTestDriver executable
# COMMAND          - Python test script and its arguments
#
function(itk_python_add_test)
  # No-op if wrapping is not available
  if(NOT ITK_WRAP_PYTHON)
    if(DEFINED ITK_SOURCE_DIR)
      message(
        FATAL_ERROR
        "`itk_python_add_test` should never be called if `ITK_WRAP_PYTHON` if OFF"
      )
    else()
      return()
    endif()
  endif()

  set(options)
  set(oneValueArgs NAME)
  set(
    multiValueArgs
    TEST_DRIVER_ARGS
    COMMAND
  )
  cmake_parse_arguments(
    PYTHON_ADD_TEST
    "${options}"
    "${oneValueArgs}"
    "${multiValueArgs}"
    ${ARGN}
  )

  set(command "${Python3_EXECUTABLE}")
  # add extra command which may be needed on some systems
  if(CMAKE_OSX_ARCHITECTURES)
    list(GET CMAKE_OSX_ARCHITECTURES 0 test_arch)
    set(
      command
      arch
      -${test_arch}
      ${command}
    )
  endif()

  if(ITK_DIR)
    set(itk_wrap_python_binary_dir "${ITK_DIR}/Wrapping/Generators/Python")
  else()
    set(
      itk_wrap_python_binary_dir
      "${ITK_BINARY_DIR}/Wrapping/Generators/Python"
    )
  endif()

  itk_add_test(
    NAME ${PYTHON_ADD_TEST_NAME}
    COMMAND
      itkTestDriver
      --add-before-env
      PYTHONPATH
      "${itk_wrap_python_binary_dir}" # parent directory of the itk package
      --add-before-env
      PYTHONPATH
      "${ITK_PYTHON_PACKAGE_DIR}" # package directory and shared libraries + swig artifacts
      --add-before-libpath
      "${ITK_PYTHON_PACKAGE_DIR}" # itk non-wrapping shared libs
      ${PYTHON_ADD_TEST_TEST_DRIVER_ARGS}
      ${command}
      ${PYTHON_ADD_TEST_COMMAND}
    WORKING_DIRECTORY "${CMAKE_CURRENT_LIST_DIR}"
  )
  set_property(
    TEST
      ${PYTHON_ADD_TEST_NAME}
    APPEND
    PROPERTY
      LABELS
        Python
  )
endfunction()

#-----------------------------------------------------------------------------
# ITK wrapper for add_test that runs the given Python expression to test the
# instantiation of a wrapped ITK Python class
#
# Usage:
#
#  itk_python_expression_add_test(NAME testName
#    EXPRESSION "image = itk.Image.New()"
#    )
#
# where the named arguments are:
#
# NAME       - test name
# EXPRESSION - expression to instantiate the object
#
function(itk_python_expression_add_test)
  # No-op if wrapping is not available
  if(NOT ITK_WRAP_PYTHON)
    if(DEFINED ITK_SOURCE_DIR)
      message(
        FATAL_ERROR
        "`itk_python_expression_add_test` should never be called if `ITK_WRAP_PYTHON` if OFF"
      )
    else()
      return()
    endif()
  endif()

  set(options)
  set(
    oneValueArgs
    NAME
    EXPRESSION
  )
  set(multiValueArgs)
  cmake_parse_arguments(
    PYTHON_EXPRESSION_ADD_TEST
    "${options}"
    "${oneValueArgs}"
    "${multiValueArgs}"
    ${ARGN}
  )

  itk_python_add_test(
    NAME ${PYTHON_EXPRESSION_ADD_TEST_NAME}
    COMMAND
      -c
      "import itk$<SEMICOLON> itk.auto_progress(2)$<SEMICOLON> ${PYTHON_EXPRESSION_ADD_TEST_EXPRESSION}"
  )
endfunction()

function(CreateGoogleTestDriver KIT KIT_LIBS KitTests)
  # KIT names the driver, not necessarily the module, so key the check on itk-module.
  if(NOT "ITKGoogleTest" IN_LIST ITK_MODULE_${itk-module}-Test_DEPENDS)
    message(
      FATAL_ERROR
      "${itk-module} builds a GoogleTest driver: add ITKGoogleTest to its TEST_DEPENDS"
    )
  endif()
  set(exe "${KIT}GTestDriver")
  add_executable(${exe} ${KitTests})
  target_link_libraries(
    ${exe}
    PRIVATE
      ${KIT_LIBS}
      GTest::gtest
      GTest::gtest_main
  )
  target_link_options(
    ${exe}
    PRIVATE
      "$<$<AND:$<C_COMPILER_ID:AppleClang>,$<VERSION_GREATER_EQUAL:$<C_COMPILER_VERSION>,15.0>>:LINKER:-no_warn_duplicate_libraries>"
  )
  itk_target_unity_build_testing(${exe})
  itk_target_attach_windows_utf8_manifest(${exe})
  itk_module_target_label(${exe})

  include(GoogleTest)

  if(NOT CMAKE_CROSSCOMPILING)
    gtest_discover_tests(
      ${exe}
      DISCOVERY_TIMEOUT 120
      PROPERTIES
        LABELS
          "${_label}"
    )
  else()
    set(_skip_dependency)
    if(ITK_SKIP_GTEST_DEPENDANCY_AUTO_CHECK)
      # This advanced behavior is only available through the
      # command line.  It is intended to be used only when writing GoogleTests,
      # to require the developer to explicitly ask for introspection of
      # gtest instrumented files by the time-consumeing re-running of cmake
      # for the entire project
      #
      # use "cmake -DITK_SKIP_GTEST_DEPENDANCY_AUTO_CHECK:BOOL=ON ."  to
      #           Disable the slow introspection (i.e. while writing gtests)
      # use "cmake -DITK_SKIP_GTEST_DEPENDANCY_AUTO_CHECK:BOOL=OFF ." to
      #           enable the slow introspection (during all other development)
      set(_skip_dependency "SKIP_DEPENDENCY")
    endif()
    gtest_add_tests(TARGET ${exe} ${_skip_dependency})
  endif()
  # TODO need to label the produced ctests
endfunction()

#-----------------------------------------------------------------------------
# ITK function to ignore a test
#
function(itk_tests_ignore)
  set_property(
    GLOBAL
    APPEND
    PROPERTY
      CTEST_CUSTOM_TESTS_IGNORE
        ${ARGN}
  )
endfunction()

#-----------------------------------------------------------------------------
# ITK function to ignore a test during MemCheck
#
function(itk_memcheck_ignore)
  set_property(
    GLOBAL
    APPEND
    PROPERTY
      CTEST_CUSTOM_MEMCHECK_IGNORE
        ${ARGN}
  )
endfunction()

#-----------------------------------------------------------------------------
# Removing transient test outputs is the default behavior: each wired test
# gets a companion cleanup test that deletes its ${ITK_TEST_OUTPUT_DIR}
# outputs, which otherwise accumulate (BigIO write-read tests alone produce
# multi-gigabyte files that exhaust disk on CI runners and local builds).
# Cleanup runs unconditionally after the test (pass, fail, or skip); a
# developer who needs to inspect outputs must opt out by configuring with
# -DITK_REMOVE_TEMPORARY_TEST_FILES=OFF, which retains all test outputs.
option(
  ITK_REMOVE_TEMPORARY_TEST_FILES
  "Remove transient test outputs after each test (default ON; removed even on failure). Set OFF to retain all outputs for debugging."
  ON
)
mark_as_advanced(ITK_REMOVE_TEMPORARY_TEST_FILES)

#-----------------------------------------------------------------------------
# itk_add_file_test_cleanup(<test_name> <output_file> [<output_file2> ...])
#
# Adds a cleanup test that removes the given output files after <test_name>
# completes.  Uses CTest fixtures: the main test is declared FIXTURES_SETUP
# and the companion <test_name>_cleanup test is declared FIXTURES_CLEANUP.
#
# NOTE: Per CMake documentation, FIXTURES_CLEANUP tests execute
# unconditionally after their fixture — they run regardless of whether the
# SETUP test passed, failed, or was skipped.  To retain output files for
# debugging after a failure, set ITK_REMOVE_TEMPORARY_TEST_FILES=OFF.
#
# NOTE: In a full unfiltered run all tests (including *_cleanup variants)
# are in the active set and fixture ordering is respected.  When rerunning
# a single test with a strict filter (e.g. ctest -R "^<test_name>$"),
# the *_cleanup test does not match; omit the anchors (ctest -R <test_name>)
# so both the main test and its cleanup are selected.
#
# When ITK_REMOVE_TEMPORARY_TEST_FILES is OFF, no cleanup test is added
# and the output files are retained for manual inspection.
#
function(itk_add_file_test_cleanup TEST_NAME)
  if(NOT ITK_REMOVE_TEMPORARY_TEST_FILES)
    return()
  endif()

  set(FIXTURE_NAME "Cleanup_${TEST_NAME}")

  # Make the main test the SETUP of this fixture
  set_tests_properties(
    ${TEST_NAME}
    PROPERTIES
      FIXTURES_SETUP
        ${FIXTURE_NAME}
  )

  # The developer supplies the exact files and glob patterns to remove.  Each
  # entry is forwarded verbatim; itkRemoveTestFiles.cmake expands patterns at
  # test time and removes only the matching files (never directories).
  set(RM_ARGS ${ARGN})

  if(RM_ARGS)
    add_test(
      NAME ${TEST_NAME}_cleanup
      COMMAND
        ${CMAKE_COMMAND} -P ${ITK_CMAKE_DIR}/itkRemoveTestFiles.cmake ${RM_ARGS}
    )
    set_tests_properties(
      ${TEST_NAME}_cleanup
      PROPERTIES
        FIXTURES_CLEANUP
          ${FIXTURE_NAME}
        LABELS
          "CLEANUP"
    )
  endif()
endfunction()
