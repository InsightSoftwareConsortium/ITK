# TODO: drop -E option once all filters/spatial objects/cost functions are actually wrapped
itk_python_add_test(
  NAME NonBlockingPythonFilterCoverage
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/wrappingCoverage.py
    -E
    -b
    Filter
    -e
    ${CMAKE_CURRENT_SOURCE_DIR}/exclude-filters.txt
    ${ITK_INCLUDE_DIRS}
)
itk_python_add_test(
  NAME NonBlockingPythonSpatialObjectCoverage
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/wrappingCoverage.py
    -E
    -b
    SpatialObject
    ${ITK_INCLUDE_DIRS}
)
if(ITK_BUILD_DEFAULT_MODULES)
  itk_python_add_test(
    NAME NonBlockingPythonCostFunctionCoverage
    COMMAND
      ${CMAKE_CURRENT_SOURCE_DIR}/wrappingCoverage.py
      -E
      -b
      CostFunction
      ${ITK_INCLUDE_DIRS}
  )
  itk_python_add_test(
    NAME PythonOptimizerCoverage
    COMMAND
      ${CMAKE_CURRENT_SOURCE_DIR}/wrappingCoverage.py
      -b
      Optimizer
      ${ITK_INCLUDE_DIRS}
  )
endif()

itk_python_add_test(
  NAME PythonImageIOCoverage
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/wrappingCoverage.py
    -b
    ImageIO
    -e
    ${CMAKE_CURRENT_SOURCE_DIR}/exclude-imageio.txt
    ${ITK_INCLUDE_DIRS}
)
itk_python_add_test(
  NAME PythonTransformCoverage
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/wrappingCoverage.py
    -b
    Transform
    -e
    ${CMAKE_CURRENT_SOURCE_DIR}/exclude-transform.txt
    ${ITK_INCLUDE_DIRS}
)

itk_python_add_test(
  NAME PythonFindEmptyClasses
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/findEmptyClasses.py
)
itk_python_add_test(
  NAME PythonGetNameOfClass
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/getNameOfClass.py
)
itk_python_add_test(
  NAME PythonTiming
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/timing.py
)
itk_python_add_test(
  NAME PythonBuildOptions
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/build_options.py
)
itk_python_add_test(
  NAME PythonVerifyGetOutputAPIConsistency
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/verifyGetOutputAPIConsistency.py
)
itk_python_add_test(
  NAME PythonVerifyTTypeAPIConsistency
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/verifyTTypeAPIConsistency.py
)
itk_python_add_test(
  NAME PythonTypeTest
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/PythonTypeTest.py
)
itk_python_add_test(
  NAME PythonComplex
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/complex.py
)
itk_python_add_test(
  NAME PythonHelperFunctions
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/helpers.py
)
itk_python_add_test(
  NAME PythonLazyModule
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/lazy.py
)
itk_python_add_test(
  NAME PythonLazyImportTime
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/lazy_importtime.py
)
itk_python_add_test(
  NAME PythonIPythonCompleter
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/test_ipython_completer.py
)
itk_python_add_test(
  NAME PythonNoDefaultFactories
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/nodefaultfactories.py
)
itk_python_add_test(
  NAME PythonDICOMSeries
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/dicomSeries.py
    DATA{${ITK_DATA_ROOT}/Input/DicomSeries/Image0075.dcm}
    DATA{${ITK_DATA_ROOT}/Input/DicomSeries/Image0076.dcm}
    DATA{${ITK_DATA_ROOT}/Input/DicomSeries/Image0077.dcm}
)
itk_python_add_test(
  NAME PyImageFilterTest
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/PyImageFilterTest.py
)
itk_python_add_test(
  NAME PythonConvertMetaData
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/test_metadata.py
    DATA{${WrapITK_SOURCE_DIR}/images/r16slice.nii.gz}
    DATA{${WrapITK_SOURCE_DIR}/images/sourceImage.nii.gz}
    DATA{${WrapITK_SOURCE_DIR}/images/warp2D.nii.gz}
    DATA{${WrapITK_SOURCE_DIR}/images/warp3D.nii.gz}
)

# some tests will fail if dim=2 and unsigned short are not wrapped
intersection(WRAP_2 2 "${ITK_WRAP_IMAGE_DIMS}")
intersection(WRAP_3 3 "${ITK_WRAP_IMAGE_DIMS}")
if(ITK_WRAP_unsigned_char AND WRAP_2)
  if(ITK_BUILD_DEFAULT_MODULES)
    itk_python_add_test(
      NAME PythonTypemapsTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/PythonTypemapsTest.py
    )
    itk_python_add_test(
      NAME PythonVarLenSeqTypemapTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/PythonVarLenSeqTypemapTest.py
    )
    itk_python_add_test(
      NAME PythonTemplateTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/PythonTemplateTest.py
    )
    itk_python_add_test(
      NAME PythonModifiedTimeTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/ModifiedTime.py
    )
    itk_python_add_test(
      NAME PythonTemplatedPipelineTest
      TEST_DRIVER_ARGS
        --compare
        ${ITK_TEST_OUTPUT_DIR}/templated_pipeline.png
        DATA{${WrapITK_SOURCE_DIR}/images/templated_pipeline.png}
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/templated_pipeline.py
        DATA{${WrapITK_SOURCE_DIR}/images/2th_cthead1.png}
        ${ITK_TEST_OUTPUT_DIR}/templated_pipeline.png
        10
    )
    itk_python_add_test(
      NAME PythonModuleToModuleTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/module2module.py
        DATA{${WrapITK_SOURCE_DIR}/images/cthead1.png}
        5
    )
    # geometry_protocol.py builds itk.Image[itk.F, 3]
    if(ITK_WRAP_float AND WRAP_3)
      itk_python_add_test(
        NAME PythonGeometryProtocolTest
        COMMAND
          ${CMAKE_CURRENT_SOURCE_DIR}/geometry_protocol.py
      )
      itk_python_add_test(
        NAME PythonSimpleITKProtocolTest
        COMMAND
          ${CMAKE_CURRENT_SOURCE_DIR}/simpleitk_protocol.py
      )
    endif()
    itk_python_add_test(
      NAME PythonExtrasTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/extras.py
        DATA{${WrapITK_SOURCE_DIR}/images/cthead1.png}
        DATA{../../../../Testing/Data/Input/mushroom.vtk}
        DATA{../../../../Testing/Data/Input/LinearTransform.h5}
        ${ITK_TEST_OUTPUT_DIR}/out.png
        ${ITK_TEST_OUTPUT_DIR}/extras-mushroom.vtk
        ${ITK_TEST_OUTPUT_DIR}
        ${ITK_TEST_OUTPUT_DIR}/LinearTransformWritten.h5
        ${ExternalData_BINARY_ROOT}/Testing/Data/Input/DicomSeries
    )
    set_tests_properties(
      PythonExtrasTest
      PROPERTIES
        DEPENDS
          PythonDICOMSeries
    )
    itk_python_add_test(
      NAME PythonXarrayTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/test_xarray.py
        DATA{${WrapITK_SOURCE_DIR}/images/cthead1.png}
    )
    set_tests_properties(
      PythonXarrayTest
      PROPERTIES
        SKIP_REGULAR_EXPRESSION
          "xarray not imported"
    )
    itk_python_add_test(
      NAME PythonOptionalImportFailureTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/test_optional_import_failure.py
    )
    itk_python_add_test(
      NAME PythonImreadSingleFileListTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/test_imread_single_file_list.py
    )
    # test_imread_unknown_component_type.py builds itk.Image[itk.F, 2]
    if(ITK_WRAP_float)
      itk_python_add_test(
        NAME PythonImreadUnknownComponentTypeTest
        COMMAND
          ${CMAKE_CURRENT_SOURCE_DIR}/test_imread_unknown_component_type.py
      )
    endif()
    itk_python_add_test(
      NAME PythonTemplateTypeErrorTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/test_template_type_error.py
    )
  endif()
endif()

unique(types "${WRAP_ITK_SCALAR};UC")
# signed char can't be used to store an image with values up to 255
list(REMOVE_ITEM types SC)
foreach(d ${ITK_WRAP_IMAGE_DIMS})
  foreach(t ${types})
    itk_python_add_test(
      NAME PythonSimplePipeline${t}${d}
      TEST_DRIVER_ARGS
        --compare
        ${ITK_TEST_OUTPUT_DIR}/simple_pipeline${t}${d}.nrrd
        DATA{${WrapITK_SOURCE_DIR}/images/cthead1.png}
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/simple_pipeline.py
        ${t}
        ${d}
        DATA{${WrapITK_SOURCE_DIR}/images/cthead1.png}
        ${ITK_TEST_OUTPUT_DIR}/simple_pipeline${t}${d}.nrrd
    )
  endforeach()
endforeach()

# Test the lazyloading in a multiprocessing environment
itk_python_add_test(
  NAME PythonMultiprocessLazyLoad
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/multiprocess_lazy_loading.py
    DATA{${WrapITK_SOURCE_DIR}/images/cthead1.png}
    DATA{${WrapITK_SOURCE_DIR}/images/templated_pipeline.png}
    DATA{${WrapITK_SOURCE_DIR}/images/2th_cthead1.png}
)

# Test proper reading and writing of VariableLengthVector
itk_python_add_test(
  NAME PythonVLVReadWriteTest
  TEST_DRIVER_ARGS
    --compare
    ${ITK_TEST_OUTPUT_DIR}/TestVLV.seg.nrrd
    DATA{${WrapITK_SOURCE_DIR}/images/TestVLV.seg.nrrd}
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/readWriteVLV.py
    DATA{${WrapITK_SOURCE_DIR}/images/TestVLV.seg.nrrd}
    ${ITK_TEST_OUTPUT_DIR}/TestVLV.seg.nrrd
    59
    85
    58
    5
)

if(ITK_WRAP_float)
  if(ITK_PYTHON_RELEASE_GIL)
    itk_python_add_test(
      NAME PythonGILReleaseTest
      COMMAND
        ${CMAKE_CURRENT_SOURCE_DIR}/test_gil_release.py
    )
  endif()

  itk_python_add_test(
    NAME PythonGILReleaseSafetyTest
    COMMAND
      ${CMAKE_CURRENT_SOURCE_DIR}/test_gil_release_safety.py
  )

  itk_python_add_test(
    NAME PythonUsingDeclarationMembersTest
    COMMAND
      ${CMAKE_CURRENT_SOURCE_DIR}/test_using_declaration_members.py
  )
endif()

itk_python_add_test(
  NAME CTypeTest
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/test_ctype.py
)

itk_python_add_test(
  NAME PythonConfigureModuleDependsTest
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/configure_module_depends_test.py
    ${CMAKE_CURRENT_SOURCE_DIR}/../configure_module_depends.py
)

# module_depends_factories.py builds itk.Image[itk.F, 2]
if(ITK_WRAP_float AND WRAP_2)
  itk_python_add_test(
    NAME PythonModuleDependsFactoriesTest
    COMMAND
      ${CMAKE_CURRENT_SOURCE_DIR}/module_depends_factories.py
  )
endif()

itk_python_add_test(
  NAME PythonPyiGeneratorMergeTest
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/pyi_generator_merge_test.py
    ${CMAKE_CURRENT_SOURCE_DIR}/../itk/pyi_generator.py
)

itk_python_add_test(
  NAME PythonDoxy2SwigCitationTest
  COMMAND
    ${CMAKE_CURRENT_SOURCE_DIR}/doxy2swig_citation_test.py
    ${CMAKE_CURRENT_SOURCE_DIR}/../../Doc
)
