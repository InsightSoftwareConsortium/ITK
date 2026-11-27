/*=========================================================================
 *
 *  Copyright NumFOCUS
 *
 *  Licensed under the Apache License, Version 2.0 (the "License");
 *  you may not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *
 *         https://www.apache.org/licenses/LICENSE-2.0.txt
 *
 *  Unless required by applicable law or agreed to in writing, software
 *  distributed under the License is distributed on an "AS IS" BASIS,
 *  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 *  See the License for the specific language governing permissions and
 *  limitations under the License.
 *
 *=========================================================================*/
#ifndef itkImageRandomIteratorWithIndex_hxx
#define itkImageRandomIteratorWithIndex_hxx


namespace itk
{

template <typename TImage>
ImageRandomIteratorWithIndex<TImage>::ImageRandomIteratorWithIndex(TImage *           ptr,
                                                                   const RegionType & region,
                                                                   GeneratorPointer   generator)
  : ImageIteratorWithIndex<TImage>(ptr, region)
  , m_Generator(generator ? std::move(generator) : Statistics::MersenneTwisterRandomVariateGenerator::New())
  , m_NumberOfPixelsInRegion{ region.GetNumberOfPixels() }
{}

template <typename TImage>
void
ImageRandomIteratorWithIndex<TImage>::ReinitializeSeed()
{
  m_Generator->SetSeed();
}

template <typename TImage>
void
ImageRandomIteratorWithIndex<TImage>::ReinitializeSeed(int seed)
{
  m_Generator->SetSeed(seed);
  // vnl_sample_reseed(seed);
}

template <typename TImage>
void
ImageRandomIteratorWithIndex<TImage>::RandomJump()
{
  this->m_PositionIndex = detail::RandomIndexInRegion(*m_Generator, this->m_Region);
  this->m_Position = this->m_Image->GetBufferPointer() + this->m_Image->ComputeOffset(this->m_PositionIndex);
}
} // end namespace itk

#endif
