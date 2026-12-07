itk_module_test()
set(
  ITKImageStatisticsTests
  itkAccumulateImageFilterTest.cxx
  itkAdaptiveHistogramEqualizationImageFilterTest.cxx
  itkBinaryProjectionImageFilterTest.cxx
  itkGetAverageSliceImageFilterTest.cxx
  itkHistogramToEntropyImageFilterTest1.cxx
  itkHistogramToEntropyImageFilterTest2.cxx
  itkHistogramToIntensityImageFilterTest1.cxx
  itkHistogramToIntensityImageFilterTest2.cxx
  itkHistogramToLogProbabilityImageFilterTest1.cxx
  itkHistogramToLogProbabilityImageFilterTest2.cxx
  itkHistogramToProbabilityImageFilterTest1.cxx
  itkHistogramToProbabilityImageFilterTest2.cxx
  itkImageMomentsTest.cxx
  itkImagePCADecompositionCalculatorTest.cxx
  itkImagePCAShapeModelEstimatorTest.cxx
  itkLabelOverlapMeasuresImageFilterTest.cxx
  itkLabelStatisticsImageFilterTest.cxx
  itkMaximumProjectionImageFilterTest.cxx
  itkMaximumProjectionImageFilterTest2.cxx
  itkMaximumProjectionImageFilterTest3.cxx
  itkMaximumProjectionImageFilterTest4.cxx
  itkMeanProjectionImageFilterTest.cxx
  itkMedianProjectionImageFilterTest.cxx
  itkMinimumMaximumImageFilterTest.cxx
  itkMinimumProjectionImageFilterTest.cxx
  itkProjectionImageFilterTest.cxx
  itkStandardDeviationProjectionImageFilterTest.cxx
  itkStatisticsImageFilterTest.cxx
  itkSumProjectionImageFilterTest.cxx
)

createtestdriver(ITKImageStatistics "${ITKImageStatistics-Test_LIBRARIES}" "${ITKImageStatisticsTests}")

itk_add_test(
  NAME itkStatisticsImageFilterTest_1
  COMMAND
    ITKImageStatisticsTestDriver
    itkStatisticsImageFilterTest
)
itk_add_test(
  NAME itkStatisticsImageFilterTest_2
  COMMAND
    ITKImageStatisticsTestDriver
    itkStatisticsImageFilterTest
    1
)
itk_add_test(
  NAME itkStatisticsImageFilterTest_3
  COMMAND
    ITKImageStatisticsTestDriver
    itkStatisticsImageFilterTest
    63
)
itk_add_test(
  NAME itkLabelStatisticsImageFilterTest_1
  COMMAND
    ITKImageStatisticsTestDriver
    itkLabelStatisticsImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/peppers.png}
    DATA{${ITK_DATA_ROOT}/Baseline/Algorithms/OtsuMultipleThresholdsImageFilterTest.png}
    1
)
itk_add_test(
  NAME itkLabelStatisticsImageFilterTest_2
  COMMAND
    ITKImageStatisticsTestDriver
    itkLabelStatisticsImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/peppers.png}
    DATA{${ITK_DATA_ROOT}/Baseline/Algorithms/OtsuMultipleThresholdsImageFilterTest.png}
    1
    10
)
itk_add_test(
  NAME itkLabelStatisticsImageFilterTest_3
  COMMAND
    ITKImageStatisticsTestDriver
    itkLabelStatisticsImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/peppers.png}
    DATA{${ITK_DATA_ROOT}/Baseline/Algorithms/OtsuMultipleThresholdsImageFilterTest.png}
    1
    20
)
itk_add_test(
  NAME itkSumProjectionImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeSumProjection.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeSumProjection.tif
    itkSumProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeSumProjection.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeSumProjection.tif
)
itk_add_test(
  NAME itkStandardDeviationProjectionImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeStandardDeviationProjection.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeStandardDeviationProjection.tif
    itkStandardDeviationProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeStandardDeviationProjection.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeStandardDeviationProjection.tif
)
itk_add_test(
  NAME itkImageMomentsNoMaskTest
  COMMAND
    ITKImageStatisticsTestDriver
    itkImageMomentsTest
    nomask
)
itk_add_test(
  NAME itkImageMomentsWithMaskTest
  COMMAND
    ITKImageStatisticsTestDriver
    itkImageMomentsTest
    mask
)
itk_add_test(
  NAME itkMinimumMaximumImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    itkMinimumMaximumImageFilterTest
    1
)
itk_add_test(
  NAME itkImagePCAShapeModelEstimatorTest
  COMMAND
    ITKImageStatisticsTestDriver
    itkImagePCAShapeModelEstimatorTest
)
itk_add_test(
  NAME itkMaximumProjectionImageFilterTest2_1
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMaximumProjection0.mha}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection0.mha
    itkMaximumProjectionImageFilterTest2
    0
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolumeWithDirection.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection0.mha
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection0.mha
)
itk_add_test(
  NAME itkMaximumProjectionImageFilterTest2_2
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMaximumProjection1.mha}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection1.mha
    itkMaximumProjectionImageFilterTest2
    1
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolumeWithDirection.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection1.mha
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection1.mha
)
itk_add_test(
  NAME itkMaximumProjectionImageFilterTest3_1
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMaximumProjection2D0.mha}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection2D0.mha
    itkMaximumProjectionImageFilterTest3
    0
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolumeWithDirection.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection2D0.mha
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection2D0.mha
)
itk_add_test(
  NAME itkMaximumProjectionImageFilterTest3_2
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMaximumProjection2D1.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection2D1.tif
    itkMaximumProjectionImageFilterTest3
    1
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolumeWithDirection.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection2D1.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection2D1.tif
)
itk_add_test(
  NAME itkMaximumProjectionImageFilterTest4_1
  COMMAND
    ITKImageStatisticsTestDriver
    --compare-MD5
    ${ITK_TEST_OUTPUT_DIR}/VHFColorMaximumProjection2D1.tif
    c0674d2b9a01cb2d6fae981c32c95877
    itkMaximumProjectionImageFilterTest4
    2
    DATA{${ITK_DATA_ROOT}/Input/VHFColor.mhd,VHFColor.mhd.raw}
    ${ITK_TEST_OUTPUT_DIR}/VHFColorMaximumProjection2D1.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/VHFColorMaximumProjection2D1.tif
)

itk_add_test(
  NAME itkMinimumProjectionImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMinimumProjection.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMinimumProjection.tif
    itkMinimumProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMinimumProjection.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMinimumProjection.tif
)
itk_add_test(
  NAME itkMeanProjectionImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMeanProjection.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMeanProjection.tif
    itkMeanProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMeanProjection.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMeanProjection.tif
)
itk_add_test(
  NAME itkImagePCADecompositionCalculatorTest
  COMMAND
    ITKImageStatisticsTestDriver
    itkImagePCADecompositionCalculatorTest
)
itk_add_test(
  NAME itkMaximumProjectionImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMaximumProjection.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection.tif
    itkMaximumProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMaximumProjection.tif
)
itk_add_test(
  NAME itkMedianProjectionImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeMedianProjection.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMedianProjection.tif
    itkMedianProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMedianProjection.tif
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeMedianProjection.tif
)
itk_add_test(
  NAME itkHistogramToEntropyImageFilterTest1
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToEntropyImageFilterTest1
    DATA{${ITK_DATA_ROOT}/Input/cthead1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToEntropyImageFilterTest1.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToEntropyImageFilterTest1.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToEntropyImageFilterTest2
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToEntropyImageFilterTest2
    ${ITK_EXAMPLE_DATA_ROOT}/BrainProtonDensitySlice.png
    ${ITK_EXAMPLE_DATA_ROOT}/BrainT1Slice.png
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToEntropyImageFilterTest2.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToEntropyImageFilterTest2.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToIntensityImageFilterTest1
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToIntensityImageFilterTest1
    DATA{${ITK_DATA_ROOT}/Input/cthead1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToIntensityImageFilterTest1.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToIntensityImageFilterTest1.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToIntensityImageFilterTest2
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToIntensityImageFilterTest2
    ${ITK_EXAMPLE_DATA_ROOT}/BrainProtonDensitySlice.png
    ${ITK_EXAMPLE_DATA_ROOT}/BrainT1Slice.png
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToIntensityImageFilterTest2.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToIntensityImageFilterTest2.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToLogProbabilityImageFilterTest1
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToLogProbabilityImageFilterTest1
    DATA{${ITK_DATA_ROOT}/Input/cthead1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToLogProbabilityImageFilterTest1.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToLogProbabilityImageFilterTest1.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToLogProbabilityImageFilterTest2
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToLogProbabilityImageFilterTest2
    ${ITK_EXAMPLE_DATA_ROOT}/BrainProtonDensitySlice.png
    ${ITK_EXAMPLE_DATA_ROOT}/BrainT1Slice.png
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToLogProbabilityImageFilterTest2.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToLogProbabilityImageFilterTest2.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToProbabilityImageFilterTest1
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToProbabilityImageFilterTest1
    DATA{${ITK_DATA_ROOT}/Input/cthead1.png}
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToProbabilityImageFilterTest1.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToProbabilityImageFilterTest1.{mhd,raw}
)
itk_add_test(
  NAME itkHistogramToProbabilityImageFilterTest2
  COMMAND
    ITKImageStatisticsTestDriver
    itkHistogramToProbabilityImageFilterTest2
    ${ITK_EXAMPLE_DATA_ROOT}/BrainProtonDensitySlice.png
    ${ITK_EXAMPLE_DATA_ROOT}/BrainT1Slice.png
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToProbabilityImageFilterTest2.mhd
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/itkHistogramToProbabilityImageFilterTest2.{mhd,raw}
)

itk_add_test(
  NAME itkAccumulateImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/AccumulateImageFilterTest.png}
    ${ITK_TEST_OUTPUT_DIR}/AccumulateImageFilterTest.png
    itkAccumulateImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/DicomSeries/,REGEX:Image[0-9]+.dcm}
    ${ITK_TEST_OUTPUT_DIR}/AccumulateImageFilterTest.png
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/AccumulateImageFilterTest.png
)
itk_add_test(
  NAME itkAdaptiveHistogramEqualizationImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/AdaptiveHistogramEqualizationImageFilterTest.png}
    ${ITK_TEST_OUTPUT_DIR}/AdaptiveHistogramEqualizationImageFilterTest.png
    itkAdaptiveHistogramEqualizationImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/sf4.png}
    ${ITK_TEST_OUTPUT_DIR}/AdaptiveHistogramEqualizationImageFilterTest.png
    10
    0.5
    0.5
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/AdaptiveHistogramEqualizationImageFilterTest.png
)
itk_add_test(
  NAME itkAdaptiveHistogramEqualizationImageFilterTest2
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/AdaptiveHistogramEqualizationImageFilterTest2.png}
    ${ITK_TEST_OUTPUT_DIR}/AdaptiveHistogramEqualizationImageFilterTest2.png
    itkAdaptiveHistogramEqualizationImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/sf4.png}
    ${ITK_TEST_OUTPUT_DIR}/AdaptiveHistogramEqualizationImageFilterTest2.png
    10
    1.0
    0.25
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/AdaptiveHistogramEqualizationImageFilterTest2.png
)
itk_add_test(
  NAME itkGetAverageSliceImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/AccumulateImageFilterTest.png}
    ${ITK_TEST_OUTPUT_DIR}/GetAverageSliceImageFilterTest.png
    itkGetAverageSliceImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/DicomSeries/,REGEX:Image[0-9]+.dcm}
    ${ITK_TEST_OUTPUT_DIR}/GetAverageSliceImageFilterTest.png
    2
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/GetAverageSliceImageFilterTest.png
)
itk_add_test(
  NAME itkBinaryProjectionImageFilterTest1
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeBinaryProjection100.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeBinaryProjection100.tif
    itkBinaryProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeBinaryProjection100.tif
    100
    0
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeBinaryProjection100.tif
)
itk_add_test(
  NAME itkBinaryProjectionImageFilterTest2
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeBinaryProjection200.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeBinaryProjection200.tif
    itkBinaryProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeBinaryProjection200.tif
    200
    0
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeBinaryProjection200.tif
)
itk_add_test(
  NAME itkProjectionImageFilterTest1
  COMMAND
    ITKImageStatisticsTestDriver
    --compare
    DATA{${ITK_DATA_ROOT}/Baseline/BasicFilters/HeadMRVolumeBinaryProjection100.tif}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeProjection100.tif
    itkProjectionImageFilterTest
    DATA{${ITK_DATA_ROOT}/Input/HeadMRVolume.mhd,HeadMRVolume.raw}
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeProjection100.tif
    100
    0
  ITK_REMOVE_TEMPORARY_TEST_FILES
    ${ITK_TEST_OUTPUT_DIR}/HeadMRVolumeProjection100.tif
)

itk_add_test(
  NAME itkLabelOverlapMeasuresImageFilterTest
  COMMAND
    ITKImageStatisticsTestDriver
    itkLabelOverlapMeasuresImageFilterTest
    2
    DATA{Input/sourceImage.nii.gz}
    DATA{Input/targetImage.nii.gz}
)

set(
  ITKImageStatisticsGTests
  itkAdaptiveHistogramEqualizationImageFilterGTest.cxx
  itkLabelOverlapMeasuresImageFilterGTest.cxx
  itkLabelStatisticsImageFilterGTest.cxx
  itkMinimumMaximumImageFilterGTest.cxx
  itkProjectionImageFilterGTest.cxx
)

creategoogletestdriver(ITKImageStatistics "${ITKImageStatistics-Test_LIBRARIES}" "${ITKImageStatisticsGTests}")
