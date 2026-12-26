itk_module_test()
set(
  ITKCommon1Tests
  itkColorTableTest.cxx
  itkDataObjectTest.cxx
  itkDirectoryTest.cxx
  itkExceptionObjectTest.cxx
  itkFixedArrayTest2.cxx
  itkFloatingPointExceptionsTest.cxx
  itkGaussianSpatialFunctionTest.cxx
  itkImageComputeOffsetAndIndexTest.cxx
  itkImageDuplicatorTest.cxx
  itkImageDuplicatorTest2.cxx
  itkImageIteratorsForwardBackwardTest.cxx
  itkImageIteratorTest.cxx
  itkImageIteratorWithIndexTest.cxx
  itkImageLinearIteratorTest.cxx
  itkImageRandomIteratorTest.cxx
  itkImageRandomIteratorTest2.cxx
  itkImageRegionExplicitTest.cxx
  itkImageRegionIteratorTest.cxx
  itkImageRegionTest.cxx
  itkImageReverseIteratorTest.cxx
  itkImageScanlineIteratorTest1.cxx
  itkImageSliceIteratorTest.cxx
  itkImageTest.cxx
  itkIteratorTests.cxx
  itkLightObjectTest.cxx
  itkLineIteratorTest.cxx
  itkLoggerTest.cxx
  itkMapContainerTest.cxx
  itkMultipleLogOutputTest.cxx
  itkNeighborhoodAlgorithmTest.cxx
  itkNeighborhoodOperatorTest.cxx
  itkNumberToStringTest.cxx
  itkNumericTraitsTest.cxx
  itkObjectFactoryTest.cxx
  itkObjectStoreTest.cxx
  itkPhasedArray3DSpecialCoordinatesImageTest.cxx
  itkPointGeometryTest.cxx
  itkPointSetTest.cxx
  itkPointSetToImageFilterTest1.cxx
  itkPointSetToImageFilterTest2.cxx
  itkRGBPixelTest.cxx
  itkSobelOperatorImageConvolutionTest.cxx
  itkSobelOperatorImageFilterTest.cxx
  itkStreamingImageFilterTest.cxx
  itkStreamingImageFilterTest2.cxx
  itkStreamingImageFilterTest3.cxx
  itkSymmetricEigenAnalysisTest.cxx
  itkSymmetricSecondRankTensorImageReadTest.cxx
  itkSymmetricSecondRankTensorImageWriteReadTest.cxx
  itkTimeProbeTest.cxx
  itkTimeProbeTest2.cxx
  itkVectorContainerTest.cxx
  itkVectorTest.cxx
)
set(
  ITKCommon2Tests
  itkSTLThreadTest.cxx
  itkThreadLoggerTest.cxx
  itkLoggerThreadWrapperTest.cxx
  itkThreadDefsTest.cxx
  itkMultiThreaderBaseTest.cxx
  itkMultiThreaderTypeFromEnvironmentTest.cxx
  itkMultiThreadingEnvironmentTest.cxx
  itkMultiThreaderParallelizeArrayTest.cxx
  itkMultithreadingTest.cxx
  itkMultiThreaderExceptionsTest.cxx
  itkMetaProgrammingLibraryTest.cxx
  itkPromoteType.cxx
  itkMetaDataDictionaryTest.cxx
  itkStdStreamLogOutputTest.cxx
  itkOctreeTest.cxx
  itkTimeProbesTest.cxx
  itkVariableLengthVectorTest.cxx
  itkPeriodicBoundaryConditionTest.cxx
  itkSmartPointerTest.cxx
  itkConstNeighborhoodIteratorTest.cxx
  itkShapedNeighborhoodIteratorTest.cxx
  itkMatrixTest.cxx
  itkNeighborhoodIteratorTest.cxx
  itkLoggerManagerTest.cxx
  itkSymmetricSecondRankTensorTest.cxx
  itkConstShapedNeighborhoodIteratorTest.cxx
  itkConstShapedNeighborhoodIteratorTest2.cxx
  itkLoggerOutputTest.cxx
  itkNeighborhoodTest.cxx
  itkObjectFactoryTest2.cxx
  itkObjectFactoryTest3.cxx
  itkObjectFactoryOnlyNewTest.cxx
  itkSliceIteratorTest.cxx
  itkImageRegionExclusionIteratorWithIndexTest.cxx
  itkImageFillBufferTest.cxx
  itkMemoryLeakTest.cxx
  itkVectorGeometryTest.cxx
  itkVNLRoundProfileTest1.cxx
  itkMemoryProbesCollecterBaseTest.cxx
  itkImageAlgorithmCopyTest.cxx
  itkConstantBoundaryConditionTest.cxx
  itkDataObjectAndProcessObjectTest.cxx
  itkOptimizerParametersTest.cxx
  itkImageRegionConstIteratorWithOnlyIndexTest.cxx
  itkImageRandomConstIteratorWithOnlyIndexTest.cxx
  itkConstNeighborhoodIteratorWithOnlyIndexTest.cxx
  itkImageToImageToleranceTest.cxx
  itkImageRegionSplitterSlowDimensionTest.cxx
  itkImageRegionSplitterDirectionTest.cxx
  itkImageRegionSplitterMultidimensionalTest.cxx
  itkMetaDataObjectTest.cxx
  # itkVectorMultiplyTest.cxx
  itkXMLFileOutputWindowTest.cxx
  itkXMLFilterWatcherTest.cxx
)

if(ITK_BUILD_SHARED_LIBS AND ITK_DYNAMIC_LOADING)
  list(APPEND ITKCommon2Tests itkDownCastTest.cxx)
endif()

# Note: Tests are arbitrarily split into two drivers to avoid memory issues.
createtestdriver(
  ITKCommon1
  "${ITKCommon-Test_LIBRARIES}"
  "${ITKCommon1Tests}"
  itkFloatingPointExceptionsExtern.cxx
)
createtestdriver(
  ITKCommon2
  "${ITKCommon-Test_LIBRARIES}"
  "${ITKCommon2Tests}"
  itkFloatingPointExceptionsExtern.cxx
)
# File-scope names in these sources collide in a unity translation unit.
set_source_files_properties(
  itkConstShapedNeighborhoodIteratorTest2.cxx
  itkConstantBoundaryConditionTest.cxx
  itkImageRegionExplicitTest.cxx
  itkImageRegionIteratorTest.cxx
  itkImageReverseIteratorTest.cxx
  itkImageScanlineIteratorTest1.cxx
  itkLoggerThreadWrapperTest.cxx
  itkObjectFactoryOnlyNewTest.cxx
  itkVectorContainerTest.cxx
  PROPERTIES
    SKIP_UNITY_BUILD_INCLUSION
      ON
)

set(BASELINE "${ITK_DATA_ROOT}/Baseline/Common")
set(TEMP ${ITK_TEST_OUTPUT_DIR})

add_executable(itkSystemInformation itkSystemInformation.cxx)
target_link_options(
  itkSystemInformation
  PRIVATE
    "$<$<AND:$<C_COMPILER_ID:AppleClang>,$<VERSION_GREATER_EQUAL:$<C_COMPILER_VERSION>,15.0>>:LINKER:-no_warn_duplicate_libraries>"
)
itk_module_target_label(itkSystemInformation)
target_link_libraries(itkSystemInformation PUBLIC ${ITKCommon-Test_LIBRARIES})
itk_add_test(NAME SystemInformation COMMAND itkSystemInformation)

if(ITK_BUILD_SHARED_LIBS AND ITK_USE_AUTOLOAD_PATH)
  ## Create a library to test ITK loadable factories
  set(FactoryTest_Source itkFactoryTestLib.cxx)
  add_library(FactoryTestLib MODULE ${FactoryTest_Source})
  itk_module_target_label(FactoryTestLib)
  target_link_libraries(FactoryTestLib PUBLIC ${ITKCommon-Test_LIBRARIES})
  set_property(
    TARGET
      FactoryTestLib
    PROPERTY
      LIBRARY_OUTPUT_DIRECTORY
        ${ITK_TEST_OUTPUT_DIR}
  )
  add_dependencies(ITKCommon2TestDriver FactoryTestLib)

  # Standalone tests: the autoload path must be configurable before the
  # factories are dynamically loaded, either by environment or by API.
  add_executable(
    itkObjectFactoryAutoloadPathTest
    itkObjectFactoryAutoloadPathTest.cxx
  )
  itk_module_target_label(itkObjectFactoryAutoloadPathTest)
  target_link_libraries(
    itkObjectFactoryAutoloadPathTest
    PUBLIC
      ${ITKCommon_LIBRARIES}
  )
  add_dependencies(itkObjectFactoryAutoloadPathTest FactoryTestLib)
  itk_add_test(
    NAME itkObjectFactoryAutoloadPathEnvTest
    COMMAND
      itkObjectFactoryAutoloadPathTest
      env
      $<TARGET_FILE_DIR:FactoryTestLib>
  )
  set_tests_properties(
    itkObjectFactoryAutoloadPathEnvTest
    PROPERTIES
      ENVIRONMENT
        "ITK_AUTOLOAD_PATH=$<TARGET_FILE_DIR:FactoryTestLib>"
  )
  itk_add_test(
    NAME itkObjectFactoryAutoloadPathApiTest
    COMMAND
      itkObjectFactoryAutoloadPathTest
      api
      $<TARGET_FILE_DIR:FactoryTestLib>
  )

  if(WIN32)
    # Escaped so the ENVIRONMENT property list does not split on it.
    set(ITKObjectFactoryAutoloadPathSeparator "\\;")
  else()
    set(ITKObjectFactoryAutoloadPathSeparator ":")
  endif()
  itk_add_test(
    NAME itkObjectFactoryAutoloadPathConsecutiveSeparatorTest
    COMMAND
      itkObjectFactoryAutoloadPathTest
      envdup
      $<TARGET_FILE_DIR:FactoryTestLib>
  )
  set_tests_properties(
    itkObjectFactoryAutoloadPathConsecutiveSeparatorTest
    PROPERTIES
      ENVIRONMENT
        "ITK_AUTOLOAD_PATH=bogus${ITKObjectFactoryAutoloadPathSeparator}${ITKObjectFactoryAutoloadPathSeparator}$<TARGET_FILE_DIR:FactoryTestLib>"
  )
endif()

itk_add_test(
  NAME itkColorTableTest1
  COMMAND
    ITKCommon1TestDriver
    --redirectOutput
    ${TEMP}/itkColorTableTest1.txt
    itkColorTableTest
    8
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/itkColorTableTest1.txt
)
set_tests_properties(
  itkColorTableTest1
  PROPERTIES
    ATTACHED_FILES_ON_FAIL
      ${TEMP}/itkColorTableTest1.txt
)
itk_add_test(
  NAME itkColorTableTest2
  COMMAND
    ITKCommon1TestDriver
    --redirectOutput
    ${TEMP}/itkColorTableTest2.txt
    itkColorTableTest
    16
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/itkColorTableTest2.txt
)
set_tests_properties(
  itkColorTableTest2
  PROPERTIES
    ATTACHED_FILES_ON_FAIL
      ${TEMP}/itkColorTableTest2.txt
)

itk_add_test(
  NAME itkDirectoryTest
  COMMAND
    ITKCommon1TestDriver
    itkDirectoryTest
    ${TEMP}
)
itk_add_test(
  NAME itkMultipleLogOutputTest
  COMMAND
    ITKCommon1TestDriver
    itkMultipleLogOutputTest
    ${TEMP}/test_multi.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/test_multi.txt
)
itk_add_test(
  NAME itkFixedArrayTest2
  COMMAND
    ITKCommon1TestDriver
    itkFixedArrayTest2
)
itk_add_test(
  NAME itkObjectStoreTest
  COMMAND
    ITKCommon1TestDriver
    itkObjectStoreTest
)
itk_add_test(
  NAME itkImageComputeOffsetAndIndexTest
  COMMAND
    ITKCommon1TestDriver
    itkImageComputeOffsetAndIndexTest
)
itk_add_test(
  NAME itkImageRegionExplicitTest
  COMMAND
    ITKCommon1TestDriver
    itkImageRegionExplicitTest
)
itk_add_test(
  NAME itkMetaProgrammingLibraryTest
  COMMAND
    ITKCommon2TestDriver
    itkMetaProgrammingLibraryTest
)
itk_add_test(
  NAME itkPromoteType
  COMMAND
    ITKCommon2TestDriver
    itkPromoteType
)
itk_add_test(
  NAME itkSobelOperatorImageConvolutionHorizTest
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkSobelOperatorImageConvolutionHorizTest.tiff}
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionHorizTest.tiff
    itkSobelOperatorImageConvolutionTest
    DATA{${ITK_DATA_ROOT}/Input/sf4.png}
    0
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionHorizTest.tiff
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionHorizTest.tiff
)
itk_add_test(
  NAME itkSobelOperatorImageFilterHorizTest
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkSobelOperatorImageFilterHorizTest.tiff}
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageFilterHorizTest.tiff
    itkSobelOperatorImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/sf4.png}
    0
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageFilterHorizTest.tiff
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageFilterHorizTest.tiff
)
itk_add_test(
  NAME itkSobelOperatorImageConvolutionVertTest
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkSobelOperatorImageConvolutionVertTest.tiff}
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionVertTest.tiff
    itkSobelOperatorImageConvolutionTest
    DATA{${ITK_DATA_ROOT}/Input/sf4.png}
    1
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionVertTest.tiff
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionVertTest.tiff
)

# A simplified data test for debugging sobel operator failures
itk_add_test(
  NAME itkSobelOperatorImageConvolutionVertCircleTest
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkSobelOperatorImageConvolutionVertCircleTest.tiff}
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionVertCircleTest.tiff
    itkSobelOperatorImageConvolutionTest
    DATA{${ITK_DATA_ROOT}/Input/circle.png}
    1
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionVertCircleTest.tiff
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageConvolutionVertCircleTest.tiff
)

itk_add_test(
  NAME itkSobelOperatorImageFilterVertTest
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkSobelOperatorImageVertTest.tiff}
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageFilterVertTest.tiff
    itkSobelOperatorImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/sf4.png}
    1
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageFilterVertTest.tiff
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkSobelOperatorImageFilterVertTest.tiff
)

itk_add_test(
  NAME itkConstNeighborhoodIteratorTest
  COMMAND
    ITKCommon2TestDriver
    --redirectOutput
    ${TEMP}/itkConstNeighborhoodIteratorTest.txt
    itkConstNeighborhoodIteratorTest
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/itkConstNeighborhoodIteratorTest.txt
)
set_tests_properties(
  itkConstNeighborhoodIteratorTest
  PROPERTIES
    ATTACHED_FILES_ON_FAIL
      ${ITK_TEST_OUTPUT_DIR}/itkConstNeighborhoodIteratorTest.txt
)

itk_add_test(
  NAME itkShapedNeighborhoodIteratorTest
  COMMAND
    ITKCommon2TestDriver
    --redirectOutput
    ${TEMP}/itkShapedNeighborhoodIteratorTest.txt
    itkShapedNeighborhoodIteratorTest
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/itkShapedNeighborhoodIteratorTest.txt
)
set_tests_properties(
  itkShapedNeighborhoodIteratorTest
  PROPERTIES
    ATTACHED_FILES_ON_FAIL
      ${ITK_TEST_OUTPUT_DIR}/itkShapedNeighborhoodIteratorTest.txt
)

itk_add_test(
  NAME itkConstShapedNeighborhoodIteratorTest
  COMMAND
    ITKCommon2TestDriver
    itkConstShapedNeighborhoodIteratorTest
)
itk_add_test(
  NAME itkConstShapedNeighborhoodIteratorTest2
  COMMAND
    ITKCommon2TestDriver
    itkConstShapedNeighborhoodIteratorTest2
)
itk_add_test(
  NAME itkExceptionObjectTest
  COMMAND
    ITKCommon1TestDriver
    itkExceptionObjectTest
)
itk_add_test(
  NAME itkGaussianSpatialFunctionTest1
  COMMAND
    ITKCommon1TestDriver
    itkGaussianSpatialFunctionTest
    1.0
    0
)
itk_add_test(
  NAME itkGaussianSpatialFunctionTest2
  COMMAND
    ITKCommon1TestDriver
    itkGaussianSpatialFunctionTest
    19.0
    1
)
itk_add_test(
  NAME itkImageIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageIteratorTest
)
itk_add_test(
  NAME itkImageIteratorWithIndexTest
  COMMAND
    ITKCommon1TestDriver
    itkImageIteratorWithIndexTest
)
itk_add_test(
  NAME itkImageRegionIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageRegionIteratorTest
)
itk_add_test(
  NAME itkImageScanlineIteratorTest1
  COMMAND
    ITKCommon1TestDriver
    itkImageScanlineIteratorTest1
)
itk_add_test(
  NAME itkImageRegionTest
  COMMAND
    ITKCommon1TestDriver
    itkImageRegionTest
)
itk_add_test(
  NAME itkImageRegionExclusionIteratorWithIndexTest
  COMMAND
    ITKCommon2TestDriver
    itkImageRegionExclusionIteratorWithIndexTest
)
itk_add_test(
  NAME itkImageReverseIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageReverseIteratorTest
)
itk_add_test(
  NAME itkImageDuplicatorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageDuplicatorTest
)
itk_add_test(
  NAME itkImageDuplicatorTest2
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/vol-raw-big-dup2.nrrd}
    ${ITK_TEST_OUTPUT_DIR}/vol-raw-big-dup2.nrrd
    itkImageDuplicatorTest2
    DATA{${ITK_DATA_ROOT}/Input/vol-raw-big.nrrd}
    ${ITK_TEST_OUTPUT_DIR}/vol-raw-big-dup2.nrrd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/vol-raw-big-dup2.nrrd
)
itk_add_test(
  NAME itkImageIteratorsForwardBackwardTest
  COMMAND
    ITKCommon1TestDriver
    itkImageIteratorsForwardBackwardTest
)
itk_add_test(
  NAME itkImageLinearIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageLinearIteratorTest
)
itk_add_test(
  NAME itkImageRandomIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageRandomIteratorTest
)
itk_add_test(
  NAME itkImageRandomIteratorTest2
  COMMAND
    ITKCommon1TestDriver
    itkImageRandomIteratorTest2
    ${ITK_TEST_OUTPUT_DIR}/itkImageRandomIteratorTest2Output.mha
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkImageRandomIteratorTest2Output.mha
)
itk_add_test(
  NAME itkImageSliceIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkImageSliceIteratorTest
)
itk_add_test(
  NAME itkImageTest
  COMMAND
    ITKCommon1TestDriver
    itkImageTest
)
itk_add_test(
  NAME itkLightObjectTest
  COMMAND
    ITKCommon1TestDriver
    itkLightObjectTest
)
itk_add_test(
  NAME itkLineIteratorTest
  COMMAND
    ITKCommon1TestDriver
    itkLineIteratorTest
    DATA{${BASELINE}/itkLineIteratorTest.txt}
)
itk_add_test(
  NAME itkLoggerTest
  COMMAND
    ITKCommon1TestDriver
    itkLoggerTest
    ${TEMP}/test_logger.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/test_logger.txt
)
itk_add_test(
  NAME itkLoggerOutputTest
  COMMAND
    ITKCommon2TestDriver
    itkLoggerOutputTest
    ${TEMP}/test_loggerOutput.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/test_loggerOutput.txt
)
itk_add_test(
  NAME itkLoggerManagerTest
  COMMAND
    ITKCommon2TestDriver
    itkLoggerManagerTest
    ${TEMP}/test_LoggerManager.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/test_LoggerManager.txt
)
itk_add_test(
  NAME itkLoggerThreadWrapperTest
  COMMAND
    ITKCommon2TestDriver
    itkLoggerThreadWrapperTest
    ${TEMP}/test_LoggerThreadWrapper.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/test_LoggerThreadWrapper.txt
)
itk_add_test(
  NAME itkMatrixTest
  COMMAND
    ITKCommon2TestDriver
    itkMatrixTest
)
itk_add_test(
  NAME itkMapContainerTest
  COMMAND
    ITKCommon1TestDriver
    itkMapContainerTest
)
itk_add_test(
  NAME itkVectorContainerTest
  COMMAND
    ITKCommon1TestDriver
    itkVectorContainerTest
)
itk_add_test(
  NAME itkIteratorTests
  COMMAND
    ITKCommon1TestDriver
    itkIteratorTests
)
itk_add_test(
  NAME itkObjectFactoryTest
  COMMAND
    ITKCommon1TestDriver
    itkObjectFactoryTest
)
itk_add_test(
  NAME itkVectorTest
  COMMAND
    ITKCommon1TestDriver
    itkVectorTest
)
itk_add_test(
  NAME itkPointSetTest
  COMMAND
    ITKCommon1TestDriver
    itkPointSetTest
)
itk_add_test(
  NAME itkPointSetToImageFilterTest1
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkPointSetToImageFilterTest1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkPointSetToImageFilterTest1.png
    itkPointSetToImageFilterTest1
    ${ITK_TEST_OUTPUT_DIR}/itkPointSetToImageFilterTest1.png
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkPointSetToImageFilterTest1.png
)
itk_add_test(
  NAME itkPointSetToImageFilterTest2
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{Baseline/itkPointSetToImageFilterTest2.mha}
    ${ITK_TEST_OUTPUT_DIR}/itkPointSetToImageFilterTest2.mha
    itkPointSetToImageFilterTest2
    DATA{${ITK_DATA_ROOT}/Input/VascularTreePointSet.txt}
    ${ITK_TEST_OUTPUT_DIR}/itkPointSetToImageFilterTest2.mha
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkPointSetToImageFilterTest2.mha
)
itk_add_test(
  NAME itkDataObjectTest
  COMMAND
    ITKCommon1TestDriver
    itkDataObjectTest
)
itk_add_test(
  NAME itkPointGeometryTest
  COMMAND
    ITKCommon1TestDriver
    itkPointGeometryTest
)

#
# This test should be enabled if you suspect that the memory leak detector
# is not working
if(0)
  itk_add_test(
    NAME itkMemoryLeakTest
    COMMAND
      ITKCommon2TestDriver
      itkMemoryLeakTest
  )
endif()

itk_add_test(
  NAME itkMetaDataDictionaryTest
  COMMAND
    ITKCommon2TestDriver
    itkMetaDataDictionaryTest
)

itk_add_test(
  NAME itkMultiThreaderBaseTestPlatform
  COMMAND
    ITKCommon2TestDriver
    --remove-env
    "ITK_GLOBAL_DEFAULT_WORK_UNIT_PER_THREAD_RATIO"
    itkMultiThreaderBaseTest
)
set_tests_properties(
  itkMultiThreaderBaseTestPlatform
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=Platform"
)
itk_add_test(
  NAME itkMultiThreaderBaseTestPool
  COMMAND
    ITKCommon2TestDriver
    --remove-env
    "ITK_GLOBAL_DEFAULT_WORK_UNIT_PER_THREAD_RATIO"
    itkMultiThreaderBaseTest
)
set_tests_properties(
  itkMultiThreaderBaseTestPool
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=Pool"
)
itk_add_test(
  NAME itkMultiThreaderBaseTestSingle
  COMMAND
    ITKCommon2TestDriver
    --remove-env
    "ITK_GLOBAL_DEFAULT_WORK_UNIT_PER_THREAD_RATIO"
    itkMultiThreaderBaseTest
)
set_tests_properties(
  itkMultiThreaderBaseTestSingle
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=Single"
)
itk_add_test(
  NAME itkMultiThreaderBaseTest3
  COMMAND
    ITKCommon2TestDriver
    --remove-env
    "ITK_GLOBAL_DEFAULT_WORK_UNIT_PER_THREAD_RATIO"
    itkMultiThreaderBaseTest
    3
) # test with 3 threads

itk_add_test(
  NAME itkMultiThreaderTypeFromEnvironmentTestPlatform
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderTypeFromEnvironmentTest
    PlatFORM
)
set_tests_properties(
  itkMultiThreaderTypeFromEnvironmentTestPlatform
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=plaTform"
)

itk_add_test(
  NAME itkMultiThreaderTypeFromEnvironmentTestPool
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderTypeFromEnvironmentTest
    PooL
)
set_tests_properties(
  itkMultiThreaderTypeFromEnvironmentTestPool
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=pOoL"
) # tests letter case too

itk_add_test(
  NAME itkMultiThreaderTypeFromEnvironmentTestSingle
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderTypeFromEnvironmentTest
    SiNgLe
)
set_tests_properties(
  itkMultiThreaderTypeFromEnvironmentTestSingle
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=sInGlE"
) # tests letter case too

if(Module_ITKTBB) # ITK_USE_TBB is not yet defined here
  itk_add_test(
    NAME itkMultiThreaderBaseTestTBB
    COMMAND
      ITKCommon2TestDriver
      --remove-env
      "ITK_GLOBAL_DEFAULT_WORK_UNIT_PER_THREAD_RATIO"
      itkMultiThreaderBaseTest
  )
  set_tests_properties(
    itkMultiThreaderBaseTestTBB
    PROPERTIES
      ENVIRONMENT
        "ITK_GLOBAL_DEFAULT_THREADER=TBB"
  )

  itk_add_test(
    NAME itkMultiThreaderTypeFromEnvironmentTestTBB
    COMMAND
      ITKCommon2TestDriver
      itkMultiThreaderTypeFromEnvironmentTest
      TBB
  )
  set_tests_properties(
    itkMultiThreaderTypeFromEnvironmentTestTBB
    PROPERTIES
      ENVIRONMENT
        "ITK_GLOBAL_DEFAULT_THREADER=tbb"
  ) # tests letter case too

  itk_add_test(
    NAME itkMultiThreaderParallelizeArrayTestTBB
    COMMAND
      ITKCommon2TestDriver
      itkMultiThreaderParallelizeArrayTest
  )
  set_tests_properties(
    itkMultiThreaderParallelizeArrayTestTBB
    PROPERTIES
      ENVIRONMENT
        "ITK_GLOBAL_DEFAULT_THREADER=TBB"
  )
endif()

itk_add_test(
  NAME itkMultiThreaderParallelizeArrayTestPlatform
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderParallelizeArrayTest
)
set_tests_properties(
  itkMultiThreaderParallelizeArrayTestPlatform
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=Platform"
)
itk_add_test(
  NAME itkMultiThreaderParallelizeArrayTestPool
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderParallelizeArrayTest
)
set_tests_properties(
  itkMultiThreaderParallelizeArrayTestPool
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=Pool"
)
itk_add_test(
  NAME itkMultiThreaderParallelizeArrayTestSingle
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderParallelizeArrayTest
)
set_tests_properties(
  itkMultiThreaderParallelizeArrayTestSingle
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_THREADER=Single"
)
itk_add_test(
  NAME itkMultiThreaderParallelizeArrayTest3
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderParallelizeArrayTest
    3
) # test with 3 threads

#test deprecated ITK_USE_THREADPOOL environment variable
itk_add_test(
  NAME itkMultiThreaderTypeFromEnvironmentTestOldPool
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderTypeFromEnvironmentTest
    Pool
)
set_tests_properties(
  itkMultiThreaderTypeFromEnvironmentTestOldPool
  PROPERTIES
    ENVIRONMENT
      "ITK_USE_THREADPOOL=pOoL"
)

itk_add_test(
  NAME itkMultiThreaderTypeFromEnvironmentTestOldPool2
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderTypeFromEnvironmentTest
    Pool
)
set_tests_properties(
  itkMultiThreaderTypeFromEnvironmentTestOldPool2
  PROPERTIES
    ENVIRONMENT
      "ITK_USE_THREADPOOL=ON"
)

itk_add_test(
  NAME itkMultiThreaderTypeFromEnvironmentTestOldPlatform
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderTypeFromEnvironmentTest
    Platform
)
set_tests_properties(
  itkMultiThreaderTypeFromEnvironmentTestOldPlatform
  PROPERTIES
    ENVIRONMENT
      "ITK_USE_THREADPOOL=OFF"
)

itk_add_test(
  NAME itkMultiThreadingEnvTest88
  COMMAND
    ITKCommon2TestDriver
    --remove-env
    "ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS"
    itkMultiThreadingEnvironmentTest
    88
)
set_tests_properties(
  itkMultiThreadingEnvTest88
  PROPERTIES
    ENVIRONMENT
      "NSLOTS=88"
)

itk_add_test(
  NAME itkMultiThreadingEnvTest43
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreadingEnvironmentTest
    43
)
set_tests_properties(
  itkMultiThreadingEnvTest43
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS=43"
)

itk_add_test(
  NAME itkMultiThreadingEnvTest123
  COMMAND
    ITKCommon2TestDriver
    --remove-env
    "ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS"
    itkMultiThreadingEnvironmentTest
    123
)
set_tests_properties(
  itkMultiThreadingEnvTest123
  PROPERTIES
    ENVIRONMENT
      "NSLOTS=9;FIRST_IGNORED=13;LAST_RESPECTED=123;ITK_NUMBER_OF_THREADS_ENV_LIST=FIRST_IGNORED:LAST_RESPECTED"
)

itk_add_test(
  NAME itkMultiThreadingEnvWorkUnitRatio7
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreadingEnvironmentTest
    43
    7
)
set_tests_properties(
  itkMultiThreadingEnvWorkUnitRatio7
  PROPERTIES
    ENVIRONMENT
      "ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS=43;ITK_GLOBAL_DEFAULT_WORK_UNIT_PER_THREAD_RATIO=7"
)

itk_add_test(
  NAME itkNeighborhoodAlgorithmTest
  COMMAND
    ITKCommon1TestDriver
    itkNeighborhoodAlgorithmTest
)
itk_add_test(
  NAME itkNeighborhoodTest
  COMMAND
    ITKCommon2TestDriver
    itkNeighborhoodTest
)
itk_add_test(
  NAME itkNeighborhoodIteratorTest
  COMMAND
    ITKCommon2TestDriver
    itkNeighborhoodIteratorTest
)
itk_add_test(
  NAME itkNeighborhoodOperatorTest
  COMMAND
    ITKCommon1TestDriver
    itkNeighborhoodOperatorTest
)
itk_add_test(
  NAME itkNumericTraitsTest
  COMMAND
    ITKCommon1TestDriver
    --full-output
    itkNumericTraitsTest
)
itk_add_test(
  NAME itkOctreeTest
  COMMAND
    ITKCommon2TestDriver
    itkOctreeTest
)
itk_add_test(
  NAME itkNumberToStringTest
  COMMAND
    ITKCommon1TestDriver
    itkNumberToStringTest
)

if(ITK_BUILD_SHARED_LIBS AND ITK_USE_AUTOLOAD_PATH)
  itk_add_test(
    NAME itkObjectFactoryTest2
    COMMAND
      ITKCommon2TestDriver
      itkObjectFactoryTest2
      ${ITK_TEST_OUTPUT_DIR}
      ${ITK_TEST_OUTPUT_DIR}
  )

  set_tests_properties(
    itkObjectFactoryTest2
    PROPERTIES
      RUN_SERIAL
        1
  )
endif()

itk_add_test(
  NAME itkObjectFactoryTest3
  COMMAND
    ITKCommon2TestDriver
    itkObjectFactoryTest3
)
itk_add_test(
  NAME itkObjectFactoryOnlyNewTest
  COMMAND
    ITKCommon2TestDriver
    itkObjectFactoryOnlyNewTest
)
itk_add_test(
  NAME itkPeriodicBoundaryConditionTest
  COMMAND
    ITKCommon2TestDriver
    itkPeriodicBoundaryConditionTest
)
itk_add_test(
  NAME itkPhasedArray3DSpecialCoordinatesImageTest
  COMMAND
    ITKCommon1TestDriver
    itkPhasedArray3DSpecialCoordinatesImageTest
)
itk_add_test(
  NAME itkTimeProbeTest
  COMMAND
    ITKCommon1TestDriver
    itkTimeProbeTest
)
itk_add_test(
  NAME itkTimeProbeCommonTest2
  COMMAND
    ITKCommon1TestDriver
    itkTimeProbeTest2
)
itk_add_test(
  NAME itkRGBPixelTest
  COMMAND
    ITKCommon1TestDriver
    itkRGBPixelTest
)
itk_add_test(
  NAME itkSliceIteratorTest
  COMMAND
    ITKCommon2TestDriver
    --redirectOutput
    ${TEMP}/itkSliceIteratorTest.txt
    itkSliceIteratorTest
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/itkSliceIteratorTest.txt
)
set_tests_properties(
  itkSliceIteratorTest
  PROPERTIES
    ATTACHED_FILES_ON_FAIL
      ${TEMP}/itkSliceIteratorTest.txt
)
itk_add_test(
  NAME itkSmartPointerTest
  COMMAND
    ITKCommon2TestDriver
    itkSmartPointerTest
)
itk_add_test(
  NAME itkStdStreamLogOutputTest
  COMMAND
    ITKCommon2TestDriver
    itkStdStreamLogOutputTest
    ${TEMP}/testStreamLogOutput.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/testStreamLogOutput.txt
)
itk_add_test(
  NAME itkThreadLoggerTest
  COMMAND
    ITKCommon2TestDriver
    itkThreadLoggerTest
    ${TEMP}/test_threadLogger.txt
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${TEMP}/test_threadLogger.txt
)
itk_add_test(
  NAME itkThreadDefsTest
  COMMAND
    ITKCommon2TestDriver
    itkThreadDefsTest
)
itk_add_test(
  NAME itkTimeProbesTest
  COMMAND
    ITKCommon2TestDriver
    itkTimeProbesTest
)
itk_add_test(
  NAME itkSymmetricSecondRankTensorImageReadTest
  COMMAND
    ITKCommon1TestDriver
    itkSymmetricSecondRankTensorImageReadTest
    ${ITK_TEST_OUTPUT_DIR}/testSymmetricTensor.nrrd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/testSymmetricTensor.nrrd
)
itk_add_test(
  NAME itkSymmetricSecondRankTensorImageWriteReadTest
  COMMAND
    ITKCommon1TestDriver
    itkSymmetricSecondRankTensorImageWriteReadTest
    ${ITK_TEST_OUTPUT_DIR}/testSymmetricTensorWriteRead.mha
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/testSymmetricTensorWriteRead.mha
)
itk_add_test(
  NAME itkSymmetricSecondRankTensorTest
  COMMAND
    ITKCommon2TestDriver
    itkSymmetricSecondRankTensorTest
)
itk_add_test(
  NAME itkSymmetricEigenAnalysisTest
  COMMAND
    ITKCommon1TestDriver
    itkSymmetricEigenAnalysisTest
)
itk_add_test(
  NAME itkSTLThreadTest
  COMMAND
    ITKCommon2TestDriver
    itkSTLThreadTest
)
itk_add_test(
  NAME itkStreamingImageFilterTest
  COMMAND
    ITKCommon1TestDriver
    itkStreamingImageFilterTest
)
itk_add_test(
  NAME itkStreamingImageFilterTest2
  COMMAND
    ITKCommon1TestDriver
    itkStreamingImageFilterTest2
)
itk_add_test(
  NAME itkStreamingImageFilterTest3_1
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Input/CellsFluorescence1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkStreamingImageFilterTest3_1.png
    itkStreamingImageFilterTest3
    DATA{${ITK_DATA_ROOT}/Input/CellsFluorescence1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkStreamingImageFilterTest3_1.png
    10
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkStreamingImageFilterTest3_1.png
)
itk_add_test(
  NAME itkStreamingImageFilterTest3_2
  COMMAND
    ITKCommon1TestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Input/CellsFluorescence1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkStreamingImageFilterTest3_2.png
    itkStreamingImageFilterTest3
    DATA{${ITK_DATA_ROOT}/Input/CellsFluorescence1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkStreamingImageFilterTest3_2.png
    1000
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkStreamingImageFilterTest3_2.png
)
itk_add_test(
  NAME itkVariableLengthVectorTest
  COMMAND
    ITKCommon2TestDriver
    itkVariableLengthVectorTest
)
#itk_add_test(NAME itkQuaternionOrientationAdapterTest COMMAND ITKCommon2TestDriver itkQuaternionOrientationAdapterTest)
itk_add_test(
  NAME itkVectorGeometryTest
  COMMAND
    ITKCommon2TestDriver
    itkVectorGeometryTest
)
itk_add_test(
  NAME itkConstantBoundaryConditionTest
  COMMAND
    ITKCommon2TestDriver
    itkConstantBoundaryConditionTest
)
itk_add_test(
  NAME itkVNLRoundProfileTest1
  COMMAND
    ITKCommon2TestDriver
    itkVNLRoundProfileTest1
)
itk_add_test(
  NAME itkMemoryProbesCollecterBaseTest
  COMMAND
    ITKCommon2TestDriver
    itkMemoryProbesCollecterBaseTest
)
if("${ITK_COMPUTER_MEMORY_SIZE}" GREATER 4)
  itk_add_test(
    NAME itkImageFillBufferTest4.1
    COMMAND
      ITKCommon2TestDriver
      itkImageFillBufferTest
      4.1
  )
  set_property(
    TEST
      itkImageFillBufferTest4.1
    APPEND
    PROPERTY
      LABELS
        RUNS_LONG
  )
  set_tests_properties(
    itkImageFillBufferTest4.1
    PROPERTIES
      RESOURCE_LOCK
        MEMORY_SIZE
  )
endif()

itk_add_test(
  NAME itkImageAlgorithmCopyTest
  COMMAND
    ITKCommon2TestDriver
    itkImageAlgorithmCopyTest
)
itk_add_test(
  NAME itkOptimizerParametersTest
  COMMAND
    ITKCommon2TestDriver
    itkOptimizerParametersTest
)

#
# this test depends on being able to raise C++ exceptions from
# the signal handler. This is apparently not something that
# works properly
if("${CMAKE_SYSTEM_NAME}" MATCHES "Darwin|Linux")
  itk_add_test(
    NAME itkFloatingPointExceptionsTest1
    COMMAND
      ITKCommon1TestDriver
      itkFloatingPointExceptionsTest
      DivByZero
  )
  itk_add_test(
    NAME itkFloatingPointExceptionsTest2
    COMMAND
      ITKCommon1TestDriver
      itkFloatingPointExceptionsTest
      ZeroDivByZero
  )
  itk_add_test(
    NAME itkFloatingPointExceptionsTest3
    COMMAND
      ITKCommon1TestDriver
      itkFloatingPointExceptionsTest
      FPOverflow
  )
  itk_add_test(
    NAME itkFloatingPointExceptionsTest4
    COMMAND
      ITKCommon1TestDriver
      itkFloatingPointExceptionsTest
      FPUnderflow
  )

  set_tests_properties(
    itkFloatingPointExceptionsTest1
    itkFloatingPointExceptionsTest2
    itkFloatingPointExceptionsTest3
    itkFloatingPointExceptionsTest4
    PROPERTIES
      WILL_FAIL
        TRUE
  )
endif()

# A client on a newer C++ standard must compile against the definitions ITK was built with.
set(_itk_newer_client_standard "")
foreach(_itk_client_standard 20 23 26)
  if(
    NOT
      _itk_newer_client_standard
    AND
      _itk_client_standard
        GREATER
        CMAKE_CXX_STANDARD
    AND
      "cxx_std_${_itk_client_standard}"
        IN_LIST
        CMAKE_CXX_COMPILE_FEATURES
  )
    set(_itk_newer_client_standard ${_itk_client_standard})
  endif()
endforeach()
if(_itk_newer_client_standard)
  add_executable(itkNewerStandardClientTest itkNewerStandardClientTest.cxx)
  set_target_properties(
    itkNewerStandardClientTest
    PROPERTIES
      CXX_STANDARD
        ${_itk_newer_client_standard}
      CXX_STANDARD_REQUIRED
        ON
      CXX_SCAN_FOR_MODULES
        OFF
  )
  target_link_libraries(
    itkNewerStandardClientTest
    PUBLIC
      ${ITKCommon-Test_LIBRARIES}
  )
  itk_module_target_label(itkNewerStandardClientTest)
  itk_add_test(
    NAME itkNewerStandardClientTest
    COMMAND
      itkNewerStandardClientTest
  )
endif()
unset(_itk_newer_client_standard)
unset(_itk_client_standard)

add_executable(itkCMakeConfigurationTest itkCMakeConfigurationTest.cxx)
target_link_libraries(itkCMakeConfigurationTest ${ITKCommon-Test_LIBRARIES})
itk_module_target_label(itkCMakeConfigurationTest)
itk_add_test(
  NAME itkCMakeConfigurationTest
  COMMAND
    itkCMakeConfigurationTest
    ${CMAKE_BINARY_DIR}
)
itk_add_test(
  NAME itkDataObjectAndProcessObjectTest
  COMMAND
    ITKCommon2TestDriver
    itkDataObjectAndProcessObjectTest
)
itk_add_test(
  NAME itkImageRegionConstIteratorWithOnlyIndexTest
  COMMAND
    ITKCommon2TestDriver
    itkImageRegionConstIteratorWithOnlyIndexTest
)
itk_add_test(
  NAME itkImageRandomConstIteratorWithOnlyIndexTest
  COMMAND
    ITKCommon2TestDriver
    itkImageRandomConstIteratorWithOnlyIndexTest
)
itk_add_test(
  NAME itkConstNeighborhoodIteratorWithOnlyIndexTest
  COMMAND
    ITKCommon2TestDriver
    itkConstNeighborhoodIteratorWithOnlyIndexTest
)

itk_add_test(
  NAME itkImageToImageToleranceTest
  COMMAND
    ITKCommon2TestDriver
    itkImageTOImageToleranceTest
)

itk_add_test(
  NAME itkRegionSplitterSlowDimensionTest
  COMMAND
    ITKCommon2TestDriver
    itkImageRegionSplitterSlowDimensionTest
)
itk_add_test(
  NAME itkRegionSplitterDirectionTest
  COMMAND
    ITKCommon2TestDriver
    itkImageRegionSplitterDirectionTest
)
itk_add_test(
  NAME itkRegionSplitterMultidimensionalTest
  COMMAND
    ITKCommon2TestDriver
    itkImageRegionSplitterMultidimensionalTest
)

itk_add_test(
  NAME itkMetaDataObjectTest
  COMMAND
    ITKCommon2TestDriver
    itkMetaDataObjectTest
)

itk_add_test(
  NAME itkMultithreadingTest
  COMMAND
    ITKCommon2TestDriver
    itkMultithreadingTest
    100
)

itk_add_test(
  NAME itkMultiThreaderExceptionsTest
  COMMAND
    ITKCommon2TestDriver
    itkMultiThreaderExceptionsTest
)

itk_add_test(
  NAME itkXMLFileOutputWindowTestFilename
  COMMAND
    ITKCommon2TestDriver
    itkXMLFileOutputWindowTest
    ${ITK_TEST_OUTPUT_DIR}/itkXMLFileOutputWindowTest.xml
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkXMLFileOutputWindowTest.xml
)

itk_add_test(
  NAME itkXMLFilterWatcherTest
  COMMAND
    ITKCommon2TestDriver
    --redirectOutput
    ${ITK_TEST_OUTPUT_DIR}/itkXMLFilterWatcherTest.txt
    itkXMLFilterWatcherTest
    DATA{${ITK_DATA_ROOT}/Input/cthead1.png}
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkXMLFilterWatcherTest.txt
)

if(ITK_BUILD_SHARED_LIBS AND ITK_DYNAMIC_LOADING)
  macro(BuildClientTestLibrary _name _type)
    add_library(
      ClientTestLibrary${_name}
      ${_type}
      ClientTestLibrary${_name}.cxx
    )
    itk_module_target_label(ClientTestLibrary${_name})
    target_link_libraries(
      ClientTestLibrary${_name}
      PUBLIC
        ${ITKCommon-Test_LIBRARIES}
    )
    set_property(
      TARGET
        ClientTestLibrary${_name}
      PROPERTY
        LIBRARY_OUTPUT_DIRECTORY
          ${ITK_TEST_OUTPUT_DIR}
    )
    generate_export_header(
      ClientTestLibrary${_name}
      EXPORT_FILE_NAME ${ITKCommon_BINARY_DIR}/ClientTestLibrary${_name}Export.h
      EXPORT_MACRO_NAME ClientTestLibrary${_name}_EXPORT
      NO_EXPORT_MACRO_NAME ClientTestLibrary${_name}_HIDDEN
    )
    set_target_properties(
      ClientTestLibrary${_name}
      PROPERTIES
        CXX_VISIBILITY_PRESET
          hidden
    )
    set_target_properties(
      ClientTestLibrary${_name}
      PROPERTIES
        C_VISIBILITY_PRESET
          hidden
    )
    set_target_properties(
      ClientTestLibrary${_name}
      PROPERTIES
        VISIBILITY_INLINES_HIDDEN
          1
    )
  endmacro()
  buildclienttestlibrary(A SHARED)
  buildclienttestlibrary(B MODULE)
  buildclienttestlibrary(C SHARED)
  target_link_libraries(ITKCommon2TestDriver PUBLIC ClientTestLibraryA)
  target_link_libraries(ITKCommon2TestDriver PUBLIC ClientTestLibraryC)
  itk_add_test(
    NAME itkDownCastTest
    COMMAND
      ITKCommon2TestDriver
      itkDownCastTest
      $<TARGET_FILE:ClientTestLibraryB>
  )
endif()

set(
  ITKCommonGTests
  itkAbortProcessObjectGTest.cxx
  itkAdaptorComparisonGTest.cxx
  itkAggregateTypesGTest.cxx
  itkAnatomicalOrientationGTest.cxx
  itkAnnulusOperatorGTest.cxx
  itkArray2DGTest.cxx
  itkArrayGTest.cxx
  itkAutoPointerGTest.cxx
  itkBitCastGTest.cxx
  itkBooleanStdVectorGTest.cxx
  itkBoundaryConditionGTest.cxx
  itkBoundingBoxGTest.cxx
  itkBresenhamLineGTest.cxx
  itkBSplineInterpolationWeightFunctionGTest.cxx
  itkBSplineKernelFunctionGTest.cxx
  itkBuildInformationGTest.cxx
  itkByteSwapGTest.cxx
  itkBridgeCholeskySolveGTest.cxx
  itkCgroupCpuLimitGTest.cxx
  itkCommandObserverObjectGTest.cxx
  itkCommonExceptionsGTest.cxx
  itkCommonTypeTraitsGTest.cxx
  itkCompensatedSummationGTest.cxx
  itkConceptCheckingGTest.cxx
  itkConicShellInteriorExteriorSpatialFunctionGTest.cxx
  itkConnectedImageNeighborhoodShapeGTest.cxx
  itkConstantBoundaryImageNeighborhoodPixelAccessPolicyGTest.cxx
  itkCopyGTest.cxx
  itkCovariantVectorGTest.cxx
  itkCrossHelperGTest.cxx
  itkDataTypeGTest.cxx
  itkDecoratorGTest.cxx
  itkDerefGTest.cxx
  itkDerivativeOperatorGTest.cxx
  itkDiffusionTensor3DGTest.cxx
  itkDirectionAlgorithmGTest.cxx
  itkEllipsoidInteriorExteriorSpatialFunctionGTest.cxx
  itkEventObjectGTest.cxx
  itkExceptionObjectGTest.cxx
  itkExtractImage3Dto2DGTest.cxx
  itkExtractImageGTest.cxx
  itkFileOutputWindowGTest.cxx
  itkFilterDispatchGTest.cxx
  itkFiniteCylinderSpatialFunctionGTest.cxx
  itkFixedArrayGTest.cxx
  itkFloodFilledSpatialFunctionGTest.cxx
  itkFloodFillIteratorGTest.cxx
  itkFrustumSpatialFunctionGTest.cxx
  itkGaussianDerivativeOperatorGTest.cxx
  itkHashTableGTest.cxx
  itkHeavisideStepFunctionGTest.cxx
  itkImageAdaptorPipeLineGTest.cxx
  itkImageAlgorithmCopyGTest2.cxx
  itkImageBaseGTest.cxx
  itkImageBufferRangeGTest.cxx
  itkImageGTest.cxx
  itkImageIORegionGTest.cxx
  itkImageIteratorsGTest.cxx
  itkImageNeighborhoodOffsetsGTest.cxx
  itkImageRandomConstIteratorWithIndexGTest.cxx
  itkImageRandomNonRepeatingIteratorWithIndexGTest.cxx
  itkImageRegionGTest.cxx
  itkImageRegionRangeGTest.cxx
  itkImageTransformGTest.cxx
  itkImageVectorOptimizerParametersHelperGTest.cxx
  itkImportContainerGTest.cxx
  itkImportImageGTest.cxx
  itkIndexGTest.cxx
  itkIndexRangeGTest.cxx
  itkIntTypesGTest.cxx
  itkLightObjectGTest.cxx
  itkLineIteratorDeductionGTest.cxx
  itkMakeGraftGTest.cxx
  itkMakeUniqueForOverwriteGTest.cxx
  itkMathCastWithRangeCheckGTest.cxx
  itkMathGTest.cxx
  itkMathRoundGTest.cxx
  itkMathVnlParityGTest.cxx
  itkBridgeMathSVDGTest.cxx
  itkBridgeMathLDLTGTest.cxx
  itkBridgeMathReductionsGTest.cxx
  itkVnlCholeskyEngineGTest.cxx
  itkVnlMatlabReadGTest.cxx
  itkBridgeMathDeterminantGTest.cxx
  itkVnlSVDEngineGTest.cxx
  itkMatrixExponentialGTest.cxx
  itkMatrixGTest.cxx
  itkMersenneTwisterRandomVariateGeneratorGTest.cxx
  itkMetaDataDictionaryGTest.cxx
  itkMinimumMaximumImageCalculatorGTest.cxx
  itkModifiedTimeGTest.cxx
  itkNeighborhoodAllocatorGTest.cxx
  itkNeighborhoodIteratorsGTest.cxx
  itkNumberToStringGTest.cxx
  itkNumericsGTest.cxx
  itkObjectFactoryBaseGTest.cxx
  itkOffsetGTest.cxx
  itkOptimizerParametersGTest.cxx
  itkPixelAccessGTest.cxx
  itkPointGTest.cxx
  itkPointSetGTest.cxx
  itkPrintHelperGTest.cxx
  itkPriorityQueueGTest.cxx
  itkBridgeGeneralizedEigenDecompositionGTest.cxx
  itkBridgeQRDecompositionGTest.cxx
  itkBridgeRealEigenDecompositionGTest.cxx
  itkBridgeSymmetricEigenDecompositionGTest.cxx
  itkRealTimeClockGTest.cxx
  itkRealTimeIntervalGTest.cxx
  itkRealTimeStampGTest.cxx
  itkRGBAPixelGTest.cxx
  itkRGBPixelGTest.cxx
  itkShapedImageNeighborhoodRangeGTest.cxx
  itkSimpleFilterWatcherGTest.cxx
  itkSizeGTest.cxx
  itkSmartPointerGTest.cxx
  itkSobelOperatorGTest.cxx
  itkSparseFieldLayerGTest.cxx
  itkSparseImageGTest.cxx
  itkSpatialFunctionGTest.cxx
  itkSpatialOrientationAdaptorGTest.cxx
  itkSpatialOrientationGTest.cxx
  itkSpecialFunctionsGTest.cxx
  itkStdStreamStateSaveGTest.cxx
  itkSTLContainerAdaptorGTest.cxx
  itkStringConvertGTest.cxx
  itkSymmetricEllipsoidInteriorExteriorSpatialFunctionGTest.cxx
  itkSymmetricSecondRankTensorGTest.cxx
  itkPoolMultiThreaderGTest.cxx
  itkTBBMultiThreaderGTest.cxx
  itkThreadPoolGTest.cxx
  itkThreadedImageRegionPartitionerGTest.cxx
  itkThreadedIndexedContainerPartitionerGTest.cxx
  itkThreadedIteratorRangePartitionerGTest.cxx
  itkThreadedIteratorRangePartitionerGTest2.cxx
  itkThreadedIteratorRangePartitionerGTest3.cxx
  itkTimeStampGTest.cxx
  itkTorusInteriorExteriorSpatialFunctionGTest.cxx
  itkVariableLengthVectorGTest.cxx
  itkVariableSizeMatrixGTest.cxx
  itkVectorContainerGTest.cxx
  itkVectorGTest.cxx
  itkVersionGTest.cxx
  itkVersorGTest.cxx
  itkWeakPointerGTest.cxx
  itkZeroFluxBoundaryConditionGTest.cxx
  VNLSparseLUSolverTraitsGTest.cxx
  SparseLUSolverTraitsGTest.cxx
  VnlEigenSparseLUEquivalenceGTest.cxx
)
# The deprecated forwarders and vnl_detail exist only in ITK's bundled VNL.
if(NOT ITK_USE_SYSTEM_VXL)
  list(APPEND ITKCommonGTests itkVnlReductionDeprecationGTest.cxx)
endif()
creategoogletestdriver(ITKCommon "${ITKCommon-Test_LIBRARIES}" "${ITKCommonGTests}")
target_compile_definitions(
  ITKCommonGTestDriver
  PRIVATE
    "-DITK_TEST_OUTPUT_DIR=${ITK_TEST_OUTPUT_DIR}"
)
# File-scope names in these sources collide in a unity translation unit.
set_source_files_properties(
  itkImageBufferRangeGTest.cxx
  itkImageIteratorsGTest.cxx
  itkImageRegionGTest.cxx
  itkImageRegionRangeGTest.cxx
  itkImageVectorOptimizerParametersHelperGTest.cxx
  itkNeighborhoodIteratorsGTest.cxx
  itkRealTimeStampGTest.cxx
  itkShapedImageNeighborhoodRangeGTest.cxx
  itkThreadedIteratorRangePartitionerGTest2.cxx
  itkThreadedIteratorRangePartitionerGTest3.cxx
  itkVnlCholeskyEngineGTest.cxx
  itkZeroFluxBoundaryConditionGTest.cxx
  PROPERTIES
    SKIP_UNITY_BUILD_INCLUSION
      ON
)
# If `-static` was passed to CMAKE_EXE_LINKER_FLAGS, compilation fails. No need to
# test this case.
if(
  NOT
    ITK_BUILD_SHARED_LIBS
  AND
    NOT
      CMAKE_EXE_LINKER_FLAGS
        MATCHES
        ".*-static.*"
)
  macro(BuildSharedTestLibrary _name _type)
    add_library(
      SharedTestLibrary${_name}
      ${_type}
      SharedTestLibrary${_name}.cxx
    )
    target_link_options(
      SharedTestLibrary${_name}
      PRIVATE
        "$<$<AND:$<C_COMPILER_ID:AppleClang>,$<VERSION_GREATER_EQUAL:$<C_COMPILER_VERSION>,15.0>>:LINKER:-no_warn_duplicate_libraries>"
    )
    itk_module_target_label(SharedTestLibrary${_name})
    target_link_libraries(
      SharedTestLibrary${_name}
      PUBLIC
        ${ITKCommon-Test_LIBRARIES}
    )
    set_property(
      TARGET
        SharedTestLibrary${_name}
      PROPERTY
        LIBRARY_OUTPUT_DIRECTORY
          ${ITK_TEST_OUTPUT_DIR}
    )
    generate_export_header(
      SharedTestLibrary${_name}
      EXPORT_FILE_NAME ${ITKCommon_BINARY_DIR}/SharedTestLibrary${_name}Export.h
      EXPORT_MACRO_NAME SharedTestLibrary${_name}_EXPORT
      NO_EXPORT_MACRO_NAME SharedTestLibrary${_name}_HIDDEN
    )
  endmacro()

  # Linking static ITK libraries twice, into two different binaries for the same process, is not recommended or supported.
  buildsharedtestlibrary(A SHARED)
  buildsharedtestlibrary(B SHARED)
  add_executable(
    itkObjectFactoryBasePrivateDestructor
    itkObjectFactoryBasePrivateDestructor.cxx
  )
  target_link_options(
    itkObjectFactoryBasePrivateDestructor
    PRIVATE
      "$<$<AND:$<C_COMPILER_ID:AppleClang>,$<VERSION_GREATER_EQUAL:$<C_COMPILER_VERSION>,15.0>>:LINKER:-no_warn_duplicate_libraries>"
  )
  itk_module_target_label(itkObjectFactoryBasePrivateDestructor)
  target_link_libraries(
    itkObjectFactoryBasePrivateDestructor
    PUBLIC
      SharedTestLibraryA
      SharedTestLibraryB
  )
  itk_add_test(
    NAME itkObjectFactoryBasePrivateDestructor
    COMMAND
      itkObjectFactoryBasePrivateDestructor
  )
endif()
