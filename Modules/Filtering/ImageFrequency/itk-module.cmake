set(
  DOCUMENTATION
  "This module contains classes to iterate over images in the frequency domain,
and filters to apply band pass filters based on frequency.

A more detailed description can be found in the Insight Journal article
@cite Hernandez_Cerdan_2016.
"
)

itk_module(
  ITKImageFrequency
  DEPENDS
    ITKCommon
  TEST_DEPENDS
    ITKGoogleTest
    ITKTestKernel
    ITKImageIntensity
    ITKFFT
  DESCRIPTION "${DOCUMENTATION}"
)
