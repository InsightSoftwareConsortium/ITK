set(
  DOCUMENTATION
  "This module contains classes to simulate and
evaluate noise. These classes were originally contributed via the
Insight Journal @cite Lehmann_2010_a."
)

itk_module(
  ITKImageNoise
  COMPILE_DEPENDS
    ITKStatistics
  TEST_DEPENDS
    ITKTestKernel
  DESCRIPTION "${DOCUMENTATION}"
)
