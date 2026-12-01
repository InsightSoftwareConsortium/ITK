itk_module_test()

# CPU users will probably want double precision.
add_definitions(-DWITH_DOUBLE)
set(
  ${itk-module}TestSRC
  itkCPURecursiveYvvGaussianImageFilterTest.cxx
  itkYvvBenchmark.cxx
  itkYvvWhiteImageTest.cxx
)

#set(ITK_TEST_DRIVER itkTestDriver)

createtestdriver(${itk-module} "${${itk-module}-Test_LIBRARIES}" "${${itk-module}TestSRC}")

itk_add_test(
  NAME itkCPURecursiveYvvGaussianImageFilterTest2D
  COMMAND
    ${itk-module}TestDriver
    itkCPURecursiveYvvGaussianImageFilterTest
    DATA{Input/512ex.jpg}
    2
    12.0
    4
)

itk_add_test(
  NAME itkYvvBenchmark2D
  COMMAND
    ${itk-module}TestDriver
    itkYvvBenchmark
    DATA{Input/512ex.jpg}
    2
    12.0
    4
)

itk_add_test(
  NAME itkYvvBenchmark3D
  COMMAND
    ${itk-module}TestDriver
    itkYvvBenchmark
    DATA{Input/256x256x64.tif}
    3
    12.0
    2
)

itk_add_test(
  NAME itkYvvWhiteImageTest2D
  COMMAND
    ${itk-module}TestDriver
    itkYvvWhiteImageTest
    2
    12.0
    6
    512
    512
)

itk_add_test(
  NAME itkYvvWhiteImageTest3D
  COMMAND
    ${itk-module}TestDriver
    itkYvvWhiteImageTest
    3
    12.0
    2
    256
    256
    16
)
