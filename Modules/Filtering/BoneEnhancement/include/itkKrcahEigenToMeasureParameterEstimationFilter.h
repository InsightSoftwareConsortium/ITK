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

#ifndef itkKrcahEigenToMeasureParameterEstimationFilter_h
#define itkKrcahEigenToMeasureParameterEstimationFilter_h

#include "itkMath.h"
#include "itkEigenToMeasureParameterEstimationFilter.h"
#include "itkBridgeParallelReducer.h"
#include "itkCompensatedSummation.h"

namespace itk
{
/** \class KrcahEigenToMeasureParameterEstimationFilter
 * \brief Automatic parameter estimation as defined by Krcah et al.
 *
 * This class takes an image of eigenvalues and estimates the parameters for the Krcah
 * bone enhanced filter. According to the original paper,
 *    \f{eqnarray*}{
 *      \alpha &=& 0.5 \\
 *      \beta &=& 0.5 \\
 *      \gamma &=& 0.25
 *    \f}
 *
 * However, this does not include scaling \f$ R_noise \f$ by the trace of the matrix.
 * The trace of the matrix can be computed directly from the eigenvalues as the sum
 * of the eigenvalues.
 *
 * In this implementation, the average of the trace is moved into the constant
 * \f$ \gamma \f$. This is done to seperate parameter estimation from the unary
 * functor. The modification is very simple. If the average of the trace is
 * denoted \f$ T \f$ the new parameter becomes:
 *  \f{eqnarray*}{
 *      \gamma &=& 0.25 \cdot T
 *  \f}
 *
 * However, the code was implemented different than described in the original
 * paper. In the implementation, \f$ R_noise \f$ is scaled by the sum
 * of the absolute value of the eigenvalues NOT the sum of the eigenvalues.
 * Furthermore, all parameters were scaled by a factor of 2 in the implementation
 * and \f$ \gamma \f$ was set to 0.5 of the average sum of absolute value of the
 * eigenvalues. To account for these discrepancies, the flag KrcahImplementationEnum
 * can be set which enables the implementation parameters:
 *    \f{eqnarray*}{
 *      \alpha &=& \sqrt{2} \cdot 0.5 \\
 *      \beta &=& \sqrt{2} \cdot 0.5 \\
 *      \gamma &=& \sqrt{2} \cdot 0.5 \cdot T
 *    \f}
 * Default is to use parameters from the implementation, not the paper.
 *
 * The parameters are estimated over the whole volume unless a mask is given.
 * If a mask is given, parameters are evaluated only where IsInside returns
 * true.
 *
 * \sa KrcahEigenToMeasureImageFilter
 * \sa EigenToMeasureParameterEstimationFilter
 * \sa MultiScaleHessianEnhancementImageFilter
 *
 * \author: Bryce Besler
 * \ingroup BoneEnhancement
 */
template <typename TInputImage, typename TOutputImage = TInputImage>
class KrcahEigenToMeasureParameterEstimationFilter
  : public EigenToMeasureParameterEstimationFilter<TInputImage, TOutputImage>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(KrcahEigenToMeasureParameterEstimationFilter);

  /** Standard Self typedef */
  using Self = KrcahEigenToMeasureParameterEstimationFilter;
  using Superclass = EigenToMeasureParameterEstimationFilter<TInputImage, TOutputImage>;
  using Pointer = SmartPointer<Self>;
  using ConstPointer = SmartPointer<const Self>;

  /** Input typedefs */
  using InputImageType = typename Superclass::InputImageType;
  using InputImagePointer = typename Superclass::InputImagePointer;
  using InputImageConstPointer = typename Superclass::InputImageConstPointer;
  using InputImageRegionType = typename Superclass::InputImageRegionType;
  using InputImagePixelType = typename Superclass::InputImagePixelType;
  using PixelValueType = typename Superclass::PixelValueType;

  /** Output typedefs */
  using OutputImageType = typename Superclass::OutputImageType;
  using OutputImageRegionType = typename Superclass::OutputImageRegionType;
  using OutputImagePixelType = typename Superclass::OutputImagePixelType;

  /** Input Mask typedefs. */
  using MaskSpatialObjectType = typename Superclass::MaskSpatialObjectType;
  using MaskSpatialObjectTypeConstPointer = typename Superclass::MaskSpatialObjectTypeConstPointer;

  /** Parameter typedefs */
  using RealType = typename Superclass::RealType;
  using ParameterArrayType = typename Superclass::ParameterArrayType;
  using ParameterDecoratedType = typename Superclass::ParameterDecoratedType;

  /** Method for creation through the object factory. */
  itkNewMacro(Self);

  /** Runtime information support. */
  itkOverrideGetNameOfClassMacro(KrcahEigenToMeasureParameterEstimationFilter);

  /***\class KrcahImplementationEnum
   * Krcah implementation type
   * \ingroup BoneEnhancement
   */
  enum class KrcahImplementationEnum : uint8_t
  {
    UseImplementationParameters = 1,
    UseJournalParameters
  };

  /**Exposes enums values for backwards compatibility*/
#if !defined(ITK_LEGACY_REMOVE)
  static constexpr KrcahImplementationEnum UseImplementationParameters =
    KrcahImplementationEnum::UseImplementationParameters;
  static constexpr KrcahImplementationEnum UseJournalParameters = KrcahImplementationEnum::UseJournalParameters;
#endif

  itkSetEnumMacro(ParameterSet, KrcahImplementationEnum);
  itkGetEnumMacro(ParameterSet, KrcahImplementationEnum);

  /* Set parameter set */
  void
  SetParameterSetToImplementation()
  {
    this->SetParameterSet(KrcahImplementationEnum::UseImplementationParameters);
  }

  void
  SetParameterSetToJournalArticle()
  {
    this->SetParameterSet(KrcahImplementationEnum::UseJournalParameters);
  }

  static_assert(TInputImage::ImageDimension == 3u);
  static_assert(TInputImage::PixelType::Dimension == 3u);

protected:
  KrcahEigenToMeasureParameterEstimationFilter();
  ~KrcahEigenToMeasureParameterEstimationFilter() override = default;

  /** Initialize some accumulators before the threads run. */
  void
  BeforeThreadedGenerateData() override;

  /** Do final mean and variance computation from data accumulated in threads. */
  void
  AfterThreadedGenerateData() override;

  /** Multi-thread version GenerateData. */
  void
  DynamicThreadedGenerateData(const OutputImageRegionType & outputRegionForThread) override;

  /** Calculation of \f$ T \f$ changes depending on the implementation */
  inline RealType
  CalculateTraceAccordingToImplementation(InputImagePixelType pixel);
  inline RealType
  CalculateTraceAccordingToJournalArticle(InputImagePixelType pixel);

  void
  PrintSelf(std::ostream & os, Indent indent) const override;

private:
  /* Member variables */
  KrcahImplementationEnum        m_ParameterSet;
  CompensatedSummation<RealType> m_ThreadCount;
  CompensatedSummation<RealType> m_ThreadAccumulatedTrace;

  struct Sums
  {
    CompensatedSummation<RealType> m_Count{};
    CompensatedSummation<RealType> m_AccumulatedTrace{};

    Sums &
    operator+=(const Sums & other)
    {
      m_Count += other.m_Count;
      m_AccumulatedTrace += other.m_AccumulatedTrace;
      return *this;
    }
  };
  bridge::ParallelReducer<Sums, bridge::ImageRegionReduceKey<TInputImage::ImageDimension>> m_Reducer{};
}; // end class
} // namespace itk

#ifndef ITK_MANUAL_INSTANTIATION
#  include "itkKrcahEigenToMeasureParameterEstimationFilter.hxx"
#endif

#endif /* itkKrcahEigenToMeasureParameterEstimationFilter_h */
