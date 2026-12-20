set(
  DOCUMENTATION
  "This module contains filter/functions for converting
grayscale images to colormapped RGB images."
)

itk_module(
  ITKColormap
  ENABLE_SHARED
  DEPENDS
    ITKCommon
  TEST_DEPENDS
    ITKTestKernel
    ITKGoogleTest
  DESCRIPTION "${DOCUMENTATION}"
)
