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

#include "itkAnchorErodeDilateLine.h"
#include "itkAnchorOpenCloseLine.h"
#include "itkGTest.h"

#include <algorithm>
#include <functional>
#include <limits>
#include <random>
#include <vector>

namespace
{
using LineType = std::vector<int>;

// The extreme of the window of `size` pixels around each pixel, cut off at `margin` pixels from the ends of the line.
template <typename TCompare>
LineType
Extremes(const LineType & line, unsigned int size, unsigned int margin, TCompare compare)
{
  LineType result = line;
  for (size_t i = margin; i < line.size() - margin; ++i)
  {
    const size_t first = std::max<size_t>(i, size / 2 + margin) - size / 2;
    const size_t last = std::min(i + size / 2 + 1, line.size() - margin);
    result[i] = *std::min_element(line.cbegin() + first, line.cbegin() + last, compare);
  }
  return result;
}

// Calls `function(size, line)` for random lines that start and end with `border`, as the anchor image filters pass
// them.
template <typename TFunction>
void
ForEachLine(int border, TFunction function)
{
  std::mt19937 generator(1);
  for (const unsigned int size : { 1, 3, 5, 9, 15 })
  {
    for (size_t length = 3; length <= 2 * size + 3; ++length)
    {
      for (unsigned int repetition = 0; repetition < 20; ++repetition)
      {
        SCOPED_TRACE(testing::Message() << "size " << size << " length " << length << " repetition " << repetition);
        LineType line(length, border);
        std::generate(line.begin() + 1, line.end() - 1, [&generator] { return static_cast<int>(generator() % 9); });
        function(size, line);
      }
    }
  }
}

template <typename TCompare>
void
ExpectExactErodeDilate(int border)
{
  ForEachLine(border, [](unsigned int size, const LineType & line) {
    LineType input = line;
    LineType output(line.size());

    itk::AnchorErodeDilateLine<int, TCompare> anchorLine;
    anchorLine.SetSize(size);
    anchorLine.DoLine(output, input, static_cast<unsigned int>(line.size()));
    EXPECT_EQ(output, Extremes(line, size, 0, TCompare()));
  });
}

template <typename TCompare, typename TReverseCompare>
void
ExpectExactOpenClose(int border)
{
  ForEachLine(border, [](unsigned int size, const LineType & line) {
    LineType buffer = line;

    itk::AnchorOpenCloseLine<int, TCompare> anchorLine;
    anchorLine.SetSize(size);
    anchorLine.DoLine(buffer, static_cast<unsigned int>(line.size()));

    const LineType expected = Extremes(Extremes(line, size, 0, TCompare()), size, 1, TReverseCompare());
    EXPECT_TRUE(std::equal(buffer.cbegin() + 1, buffer.cend() - 1, expected.cbegin() + 1));
  });
}
} // namespace

TEST(AnchorLine, ErodeIsExact) { ExpectExactErodeDilate<std::less<int>>(std::numeric_limits<int>::max()); }

TEST(AnchorLine, DilateIsExact) { ExpectExactErodeDilate<std::greater<int>>(std::numeric_limits<int>::lowest()); }

TEST(AnchorLine, OpenIsExact)
{
  ExpectExactOpenClose<std::less<int>, std::greater<int>>(std::numeric_limits<int>::max());
}

TEST(AnchorLine, CloseIsExact)
{
  ExpectExactOpenClose<std::greater<int>, std::less<int>>(std::numeric_limits<int>::lowest());
}
