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
#ifndef itkLabelOverlapMeasuresImageFilter_h
#define itkLabelOverlapMeasuresImageFilter_h

#include "itkImageSink.h"
#include "itkNumericTraits.h"
#include "itkLabelOverlapLabelSetMeasures.h"
#include "itkBridgeParallelReducer.h"
#include <unordered_map>

namespace itk
{
/** \class LabelOverlapMeasuresImageFilter
 * \brief Computes overlap measures between the same set of labels of
 * pixels of two images. Background is assumed to be 0.
 *
 * This code was contributed in the Insight Journal paper
 * \cite Tustison_2009_d.
 *
 * \author Nicholas J. Tustison
 * \sa LabelOverlapMeasuresImageFilter
 *
 * \ingroup ITKImageStatistics
 * \ingroup MultiThreaded
 */
template <typename TLabelImage>
class ITK_TEMPLATE_EXPORT LabelOverlapMeasuresImageFilter : public ImageSink<TLabelImage>
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(LabelOverlapMeasuresImageFilter);

  /** Standard Self type alias */
  using Self = LabelOverlapMeasuresImageFilter;
  using Superclass = ImageSink<TLabelImage>;
  using Pointer = SmartPointer<Self>;
  using ConstPointer = SmartPointer<const Self>;

  /** Method for creation through the object factory. */
  itkNewMacro(Self);

  /** \see LightObject::GetNameOfClass() */
  itkOverrideGetNameOfClassMacro(LabelOverlapMeasuresImageFilter);

  /** Image related type alias. */
  using LabelImageType = TLabelImage;
  using LabelImagePointer = typename TLabelImage::Pointer;
  using LabelImageConstPointer = typename TLabelImage::ConstPointer;

  using RegionType = typename TLabelImage::RegionType;
  using SizeType = typename TLabelImage::SizeType;
  using IndexType = typename TLabelImage::IndexType;

  using LabelType = typename TLabelImage::PixelType;

  /** Type to use for computations. */
  using RealType = typename NumericTraits<LabelType>::RealType;

#ifndef ITK_FUTURE_LEGACY_REMOVE
  /** Deprecated backward-compatibility alias.  Use LabelOverlapLabelSetMeasures directly. */
  using LabelSetMeasures = LabelOverlapLabelSetMeasures;
#endif // !ITK_FUTURE_LEGACY_REMOVE

  /** Type of the map used to store data per label */
  using MapType = std::unordered_map<LabelType, LabelOverlapLabelSetMeasures>;
  using MapIterator = typename MapType::iterator;
  using MapConstIterator = typename MapType::const_iterator;

  /** Image related type alias. */
  static constexpr unsigned int ImageDimension = TLabelImage::ImageDimension;

  /** Set the label image */
  /** @ITKStartGrouping */
  itkSetInputMacro(TargetImage, LabelImageType);
  itkGetInputMacro(TargetImage, LabelImageType);
  itkSetInputMacro(SourceImage, LabelImageType);
  itkGetInputMacro(SourceImage, LabelImageType);
  /** @ITKEndGrouping */

  /** Get the label set measures. */
  MapType
  GetLabelSetMeasures()
  {
    return this->m_LabelSetMeasures;
  }

  /** Get the labels for which set measures have been computed.
   *
   * Provided for Python ergonomics: SWIG cannot wrap
   * `std::unordered_map<LabelType, LabelOverlapLabelSetMeasures>` as a
   * Python dict across submodule boundaries (the value type is `%import`-ed
   * rather than `%include`-d, so `%template` is silently dropped).  Pair
   * this accessor with `GetMeasureForLabel()` to iterate labels and look up
   * their measures from Python:
   *
   * \code{.py}
   *   for label in filter.GetLabels():
   *       m = filter.GetMeasureForLabel(label)
   * \endcode
   */
  std::vector<LabelType>
  GetLabels() const
  {
    std::vector<LabelType> labels;
    labels.reserve(this->m_LabelSetMeasures.size());
    for (const auto & kv : this->m_LabelSetMeasures)
    {
      labels.push_back(kv.first);
    }
    return labels;
  }

  /** Get the per-label measures struct for a single label.  Throws
   *  itk::ExceptionObject if the label is not present in the map.
   *  See GetLabels() for the Python iteration idiom.
   */
  LabelOverlapLabelSetMeasures
  GetMeasureForLabel(LabelType label) const
  {
    const auto it = this->m_LabelSetMeasures.find(label);
    if (it == this->m_LabelSetMeasures.end())
    {
      itkExceptionMacro("Label " << static_cast<typename NumericTraits<LabelType>::PrintType>(label)
                                 << " is not present in the label set measures map.");
    }
    return it->second;
  }

  // Overlap agreement metrics

  /** Get the total overlap over all labels. */
  RealType
  GetTotalOverlap() const;

  /** Get the target overlap for the specified individual label. */
  RealType GetTargetOverlap(LabelType) const;

  /** Get the union overlap (Jaccard coefficient) over all labels. */
  /** @ITKStartGrouping */
  RealType
  GetUnionOverlap() const;
  RealType
  GetJaccardCoefficient() const
  {
    return this->GetUnionOverlap();
  }
  /** @ITKEndGrouping */
  /** Get the union overlap (Jaccard coefficient) for the specified individual
   * label. */
  /** @ITKStartGrouping */
  RealType GetUnionOverlap(LabelType) const;
  RealType
  GetJaccardCoefficient(LabelType label) const
  {
    return this->GetUnionOverlap(label);
  }
  /** @ITKEndGrouping */
  /** Get the mean overlap (Dice coefficient) over all labels. */
  /** @ITKStartGrouping */
  RealType
  GetMeanOverlap() const;
  RealType
  GetDiceCoefficient() const
  {
    return this->GetMeanOverlap();
  }
  /** @ITKEndGrouping */
  /** Get the mean overlap (Dice coefficient) for the specified individual
   * label. */
  /** @ITKStartGrouping */
  RealType GetMeanOverlap(LabelType) const;
  RealType
  GetDiceCoefficient(LabelType label) const
  {
    return this->GetMeanOverlap(label);
  }
  /** @ITKEndGrouping */
  /** Get the volume similarity over all labels. */
  RealType
  GetVolumeSimilarity() const;

  /** Get the volume similarity for the specified individual label. */
  RealType GetVolumeSimilarity(LabelType) const;

  // Overlap error metrics

  /** Get the false negative error over all labels. */
  RealType
  GetFalseNegativeError() const;

  /** Get the false negative error for the specified individual label. */
  RealType GetFalseNegativeError(LabelType) const;

  /** Get the false positive error over all labels. */
  RealType
  GetFalsePositiveError() const;

  /** Get the false positive error for the specified individual label. */
  RealType GetFalsePositiveError(LabelType) const;

  /** Get the false discovery rate over all labels. */
  RealType
  GetFalseDiscoveryRate() const;

  /** Get the false discovery rate for the specified individual label. */
  RealType GetFalseDiscoveryRate(LabelType) const;

  itkConceptMacro(Input1HasNumericTraitsCheck, (Concept::HasNumericTraits<LabelType>));

protected:
  LabelOverlapMeasuresImageFilter();
  ~LabelOverlapMeasuresImageFilter() override = default;

  /** Type to use for printing label values (e.g. in warnings). */
  using PrintType = typename NumericTraits<LabelType>::PrintType;

  void
  PrintSelf(std::ostream & os, Indent indent) const override;

  void
  BeforeStreamedGenerateData() override;

  void
  AfterStreamedGenerateData() override;

  void
  ThreadedStreamedGenerateData(const RegionType &) override;

  void
  MergeMap(MapType & m1, MapType & m2) const;

private:
  MapType m_LabelSetMeasures{};

  // The counts are integers, so the merge order cannot change the result.
  struct MergeMaps
  {
    const Self * m_Filter;
    void
    operator()(MapType & into, MapType & from) const
    {
      m_Filter->MergeMap(into, from);
    }
  };
  bridge::ParallelReducer<MapType, SizeValueType, MergeMaps> m_Reducer{ MergeMaps{ this },
                                                                        bridge::ReduceOrder::AsDeposited };
}; // end of class

} // end namespace itk

#ifndef ITK_MANUAL_INSTANTIATION
#  include "itkLabelOverlapMeasuresImageFilter.hxx"
#endif

#endif
