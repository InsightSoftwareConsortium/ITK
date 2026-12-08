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
#ifndef itkBridgeMathSVD_h
#define itkBridgeMathSVD_h

#include "itkMacro.h"
#include "itkBridgeEigenDecompositionSignConvention.h"
#include "vnl/vnl_matrix.h"
#include "vnl/vnl_matrix_fixed.h"
#include "vnl/vnl_vector.h"
#include "vnl/vnl_vector_fixed.h"

#include "itk_eigen.h"
#include ITK_EIGEN(Dense)

#include <complex>
#include <limits>
#include <type_traits>

namespace itk
{
// Forward-declared to break the itkMatrix.h <-> itkBridgeMathSVD.h include
// cycle; the itk::Matrix SVD overload needs the complete type only at
// instantiation, where the caller has already included itkMatrix.h.
template <typename T, unsigned int VRows, unsigned int VColumns>
class Matrix;
} // namespace itk

namespace itk::bridge
{
namespace Math
{

namespace detail
{
// rcond < 0 selects an automatic relative threshold of n * epsilon.
template <typename TReal>
TReal
ResolveRcond(TReal rcond, unsigned int n)
{
  return rcond < TReal{ 0 } ? static_cast<TReal>(n) * std::numeric_limits<TReal>::epsilon() : rcond;
}

// Moore-Penrose pseudo-inverse V diag(1/w) U^T, with singular values at or below
// rcond*max(w) treated as zero. U and V may be distinct types (rectangular fixed).
template <typename TMatrixU, typename TVector, typename TMatrixV, typename TReal>
auto
PseudoInverse(const TMatrixU & U, const TVector & W, const TMatrixV & V, TReal rcond)
{
  const unsigned int k = W.size();
  // W is sorted descending (Eigen guarantee), so W[0] is the max without an O(k) scan.
  const TReal tol = ResolveRcond(rcond, k) * W[0];
  TMatrixV    scaledV = V;
  for (unsigned int col = 0; col < k; ++col)
  {
    const TReal s = (W[col] > tol) ? TReal{ 1 } / W[col] : TReal{ 0 };
    for (unsigned int i = 0; i < scaledV.rows(); ++i)
    {
      scaledV(i, col) *= s;
    }
  }
  return scaledV * U.transpose();
}

// Least-squares / minimum-norm solution x = V diag(1/w) U^T b of A x = b.
template <typename TMatrixU, typename TVector, typename TMatrixV, typename TVectorB, typename TReal>
auto
SolveLinear(const TMatrixU & U, const TVector & W, const TMatrixV & V, const TVectorB & b, TReal rcond)
{
  const unsigned int n = W.size();
  const TReal        tol = ResolveRcond(rcond, n) * W[0]; // W sorted descending; W[0] == max
  auto               utb = U.transpose() * b;
  for (unsigned int k = 0; k < n; ++k)
  {
    utb[k] = (W[k] > tol) ? utb[k] / W[k] : TReal{ 0 };
  }
  return V * utb;
}

template <typename TVector, typename TReal>
unsigned int
NumericalRank(const TVector & W, TReal rcond)
{
  const unsigned int n = W.size();
  const TReal        tol = ResolveRcond(rcond, n) * W[0]; // W sorted descending; W[0] == max
  unsigned int       count = 0;
  for (unsigned int k = 0; k < n; ++k)
  {
    if (W[k] > tol)
    {
      ++count;
    }
  }
  return count;
}

// Reconstruct U diag(w) V^T, treating singular values at or below rcond*max(w) as
// zero (a truncated, rank-reduced reconstruction of A).
template <typename TMatrixU, typename TVector, typename TMatrixV, typename TReal>
auto
Recompose(const TMatrixU & U, const TVector & W, const TMatrixV & V, TReal rcond)
{
  const unsigned int k = W.size();
  const TReal        tol = ResolveRcond(rcond, k) * W[0]; // W sorted descending; W[0] == max
  TMatrixU           scaledU = U;
  for (unsigned int col = 0; col < k; ++col)
  {
    const TReal s = (W[col] > tol) ? W[col] : TReal{ 0 };
    for (unsigned int i = 0; i < scaledU.rows(); ++i)
    {
      scaledU(i, col) *= s;
    }
  }
  return scaledU * V.transpose();
}

// Reconstruct U diag(w') V^T with caller-supplied singular values (no truncation);
// serves the modify-W-then-recompose idiom (value clamping/inversion/zeroing).
template <typename TMatrixU, typename TVector, typename TMatrixV>
auto
RecomposeWith(const TMatrixU & U, const TVector & modifiedW, const TMatrixV & V)
{
  TMatrixU scaledU = U;
  for (unsigned int col = 0; col < modifiedW.size(); ++col)
  {
    for (unsigned int i = 0; i < scaledU.rows(); ++i)
    {
      scaledU(i, col) *= modifiedW[col];
    }
  }
  return scaledU * V.transpose();
}

// Reciprocal condition number sigma_min/sigma_max; 0 when the matrix is singular.
template <typename TVector>
auto
WellCondition(const TVector & W) -> std::decay_t<decltype(W[0])>
{
  const unsigned int k = W.size();
  if (k == 0 || W[0] == 0)
  {
    return 0;
  }
  return W[k - 1] / W[0]; // W sorted descending
}

// Product of the singular values (|det A| for a square A).
template <typename TVector>
auto
DeterminantMagnitude(const TVector & W) -> std::decay_t<decltype(W[0])>
{
  std::decay_t<decltype(W[0])> product{ 1 };
  for (unsigned int k = 0; k < W.size(); ++k)
  {
    product *= W[k];
  }
  return product;
}
} // namespace detail

/** Result of a fixed-size square SVD: A == U * diag(W) * V^T, W descending.
 * For all solver methods, \a rcond < 0 auto-selects a VDim*epsilon threshold. */
template <typename TReal, unsigned int VDim>
struct FixedSquareSVDResult
{
  vnl_matrix_fixed<TReal, VDim, VDim> U{};
  vnl_vector_fixed<TReal, VDim>       W{};
  vnl_matrix_fixed<TReal, VDim, VDim> V{};

  /** Moore-Penrose pseudo-inverse A^+. */
  vnl_matrix_fixed<TReal, VDim, VDim>
  PseudoInverse(TReal rcond = TReal{ -1 }) const
  {
    return detail::PseudoInverse(U, W, V, rcond);
  }

  /** Least-squares / minimum-norm solution of A x = b. */
  vnl_vector_fixed<TReal, VDim>
  Solve(const vnl_vector_fixed<TReal, VDim> & b, TReal rcond = TReal{ -1 }) const
  {
    return detail::SolveLinear(U, W, V, b, rcond);
  }

  /** Numerical rank (count of singular values above rcond*max(w)). */
  unsigned int
  Rank(TReal rcond = TReal{ -1 }) const
  {
    return detail::NumericalRank(W, rcond);
  }

  /** Reconstruct A with singular values at or below rcond*max(w) zeroed. */
  vnl_matrix_fixed<TReal, VDim, VDim>
  Recompose(TReal rcond = TReal{ -1 }) const
  {
    return detail::Recompose(U, W, V, rcond);
  }

  /** Reconstruct U diag(modifiedW) V^T with caller-supplied singular values. */
  vnl_matrix_fixed<TReal, VDim, VDim>
  RecomposeWith(const vnl_vector_fixed<TReal, VDim> & modifiedW) const
  {
    return detail::RecomposeWith(U, modifiedW, V);
  }

  /** Singular vector for the smallest singular value (last column of V); spans
   * the nullspace when A is rank-deficient. */
  vnl_vector_fixed<TReal, VDim>
  NullVector() const
  {
    return V.get_column(VDim - 1);
  }

  /** Reciprocal condition number sigma_min/sigma_max (0 = singular, 1 = perfect). */
  TReal
  WellCondition() const
  {
    return detail::WellCondition(W);
  }

  /** Product of the singular values (magnitude of the determinant for a square A). */
  TReal
  DeterminantMagnitude() const
  {
    return detail::DeterminantMagnitude(W);
  }
};

/** Result of a runtime-sized SVD (square or rectangular): A == U diag(W) V^T,
 * W descending. For an m x n input, U is m x k, V is n x k and W has length
 * k = min(m, n) (thin factors). \a rcond < 0 auto-selects a k*epsilon threshold. */
template <typename TReal>
struct SVDResult
{
  vnl_matrix<TReal> U{};
  vnl_vector<TReal> W{};
  vnl_matrix<TReal> V{};

  /** Moore-Penrose pseudo-inverse A^+. */
  vnl_matrix<TReal>
  PseudoInverse(TReal rcond = TReal{ -1 }) const
  {
    return detail::PseudoInverse(U, W, V, rcond);
  }

  /** Least-squares / minimum-norm solution of A x = b. */
  vnl_vector<TReal>
  Solve(const vnl_vector<TReal> & b, TReal rcond = TReal{ -1 }) const
  {
    return detail::SolveLinear(U, W, V, b, rcond);
  }

  /** Numerical rank (count of singular values above rcond*max(w)). */
  unsigned int
  Rank(TReal rcond = TReal{ -1 }) const
  {
    return detail::NumericalRank(W, rcond);
  }

  /** Reconstruct A with singular values at or below rcond*max(w) zeroed. */
  vnl_matrix<TReal>
  Recompose(TReal rcond = TReal{ -1 }) const
  {
    return detail::Recompose(U, W, V, rcond);
  }

  /** Reconstruct U diag(modifiedW) V^T with caller-supplied singular values. */
  vnl_matrix<TReal>
  RecomposeWith(const vnl_vector<TReal> & modifiedW) const
  {
    return detail::RecomposeWith(U, modifiedW, V);
  }

  /** Singular vector for the smallest singular value (last column of V); spans
   * the nullspace when A is rank-deficient. Defined only for rows >= cols: an
   * underdetermined input's thin V (cols x min(rows,cols)) cannot span the
   * nullspace, so this throws rather than return a misleading direction. */
  vnl_vector<TReal>
  NullVector() const
  {
    if (U.rows() < V.rows())
    {
      itkGenericExceptionMacro(
        "NullVector() requires rows >= cols; the thin V of an underdetermined input does not span the nullspace.");
    }
    return V.get_column(V.cols() - 1);
  }

  /** Reciprocal condition number sigma_min/sigma_max (0 = singular, 1 = perfect). */
  TReal
  WellCondition() const
  {
    return detail::WellCondition(W);
  }

  /** Product of the singular values (magnitude of the determinant for a square A). */
  TReal
  DeterminantMagnitude() const
  {
    return detail::DeterminantMagnitude(W);
  }
};

/** Result of a fixed-size rectangular SVD with thin factors: A (VRows x VCols)
 * == U diag(W) V^T, where U is VRows x K, V is VCols x K and K = min(VRows,
 * VCols); W is descending. \a rcond < 0 auto-selects a K*epsilon threshold. */
template <typename TReal, unsigned int VRows, unsigned int VCols>
struct FixedRectangularSVDResult
{
  static constexpr unsigned int K = (VRows < VCols) ? VRows : VCols;

  vnl_matrix_fixed<TReal, VRows, K> U{};
  vnl_vector_fixed<TReal, K>        W{};
  vnl_matrix_fixed<TReal, VCols, K> V{};

  /** Moore-Penrose pseudo-inverse A^+ (VCols x VRows). */
  vnl_matrix_fixed<TReal, VCols, VRows>
  PseudoInverse(TReal rcond = TReal{ -1 }) const
  {
    return detail::PseudoInverse(U, W, V, rcond);
  }

  /** Least-squares / minimum-norm solution of A x = b. */
  vnl_vector_fixed<TReal, VCols>
  Solve(const vnl_vector_fixed<TReal, VRows> & b, TReal rcond = TReal{ -1 }) const
  {
    return detail::SolveLinear(U, W, V, b, rcond);
  }

  /** Numerical rank (count of singular values above rcond*max(w)). */
  unsigned int
  Rank(TReal rcond = TReal{ -1 }) const
  {
    return detail::NumericalRank(W, rcond);
  }

  /** Reconstruct A with singular values at or below rcond*max(w) zeroed. */
  vnl_matrix_fixed<TReal, VRows, VCols>
  Recompose(TReal rcond = TReal{ -1 }) const
  {
    return detail::Recompose(U, W, V, rcond);
  }

  /** Reconstruct U diag(modifiedW) V^T with caller-supplied singular values. */
  vnl_matrix_fixed<TReal, VRows, VCols>
  RecomposeWith(const vnl_vector_fixed<TReal, K> & modifiedW) const
  {
    return detail::RecomposeWith(U, modifiedW, V);
  }

  /** Singular vector for the smallest singular value (last column of V); spans
   * the nullspace when A is rank-deficient. Overdetermined shapes only: the thin
   * V of an underdetermined input does not span the nullspace. */
  vnl_vector_fixed<TReal, VCols>
  NullVector() const
  {
    static_assert(VRows >= VCols, "NullVector() requires VRows >= VCols (thin V cannot span the nullspace).");
    return V.get_column(K - 1);
  }

  /** Reciprocal condition number sigma_min/sigma_max (0 = singular, 1 = perfect). */
  TReal
  WellCondition() const
  {
    return detail::WellCondition(W);
  }

  /** Product of the singular values (magnitude of the determinant for a square A). */
  TReal
  DeterminantMagnitude() const
  {
    return detail::DeterminantMagnitude(W);
  }
};

namespace detail
{
// Above this compile-time size the fixed overload delegates to the runtime path
// (keeps a large VDim off Eigen's stack-allocation limit).
constexpr unsigned int kFixedSVDMaxDim = 16;

// JacobiSVD+NoQRPreconditioner is fastest for small square inputs; BDCSVD is
// faster and more accurate for larger n.
constexpr unsigned int kJacobiMaxDim = 6;

// Eigen 3.4 takes the U/V computation flags at construction time.
template <typename TMatrix, typename TInput>
auto
ComputeFullJacobiSVD(const TInput & input)
{
  constexpr int full = Eigen::ComputeFullU | Eigen::ComputeFullV;
#if EIGEN_VERSION_AT_LEAST(5, 0, 0)
  constexpr int options = full | Eigen::NoQRPreconditioner;
  return Eigen::JacobiSVD<TMatrix, options>(input);
#else
  return Eigen::JacobiSVD<TMatrix, Eigen::NoQRPreconditioner>(input, full);
#endif
}

template <typename TMatrix, int VOptions, typename TInput>
auto
ComputeBDCSVD(const TInput & input)
{
#if EIGEN_VERSION_AT_LEAST(5, 0, 0)
  return Eigen::BDCSVD<TMatrix, VOptions>(input);
#else
  return Eigen::BDCSVD<TMatrix>(input, VOptions);
#endif
}

// Runtime-sized square SVD: JacobiSVD + NoQRPreconditioner for small n, BDCSVD for
// larger n where Jacobi sweeps scale poorly. Throws on a failed decomposition.
template <typename TReal>
void
DynamicSquareSVDEigen(const TReal * inData, unsigned int n, TReal * uData, TReal * wData, TReal * vData)
{
  using RowMajor = Eigen::Matrix<TReal, Eigen::Dynamic, Eigen::Dynamic, Eigen::RowMajor>;
  using ColMajor = Eigen::Matrix<TReal, Eigen::Dynamic, Eigen::Dynamic>;
  constexpr int full = Eigen::ComputeFullU | Eigen::ComputeFullV;

  const Eigen::Map<const RowMajor> inMap(inData, n, n);
  Eigen::Map<RowMajor>             uMap(uData, n, n);
  Eigen::Map<RowMajor>             vMap(vData, n, n);

  const auto extract = [&](const auto & svd) {
    if (svd.info() != Eigen::Success)
    {
      itkGenericExceptionMacro("itk::bridge::Math::SVD failed; input is likely non-finite (NaN/Inf).");
    }
    uMap = svd.matrixU();
    vMap = svd.matrixV();
    for (unsigned int i = 0; i < n; ++i)
    {
      wData[i] = svd.singularValues()[i];
    }
  };

  if (n <= kJacobiMaxDim)
  {
    extract(ComputeFullJacobiSVD<ColMajor>(inMap));
  }
  else
  {
    extract(ComputeBDCSVD<ColMajor, full>(inMap));
  }
}

// NoQRPreconditioner skips the column-pivot QR (wasted for a square input); large
// VDim falls back to the runtime path. Throws on a failed/non-finite decomposition.
template <unsigned int VDim, typename TReal>
void
SquareSVDEigen(const TReal * inData, TReal * uData, TReal * wData, TReal * vData)
{
  if constexpr (VDim > kFixedSVDMaxDim)
  {
    DynamicSquareSVDEigen<TReal>(inData, VDim, uData, wData, vData);
  }
  else
  {
    // Compile-time sizes ≤ kFixedSVDMaxDim always take JacobiSVD: it stack-allocates,
    // fully unrolls, and beats BDCSVD's dynamic setup at these sizes (kJacobiMaxDim
    // gates only the runtime path, where BDCSVD's allocation pays off for larger n).
    using RowMajor = Eigen::Matrix<TReal, VDim, VDim, Eigen::RowMajor>;
    using ColMajor = Eigen::Matrix<TReal, VDim, VDim>;

    const Eigen::Map<const RowMajor> inMap(inData);
    const auto                       svd = ComputeFullJacobiSVD<ColMajor>(inMap);
    if (svd.info() != Eigen::Success)
    {
      itkGenericExceptionMacro("itk::bridge::Math::SVD failed; input is likely non-finite (NaN/Inf).");
    }

    Eigen::Map<RowMajor> uMap(uData);
    Eigen::Map<RowMajor> vMap(vData);
    uMap = svd.matrixU();
    vMap = svd.matrixV();
    for (unsigned int i = 0; i < VDim; ++i)
    {
      wData[i] = svd.singularValues()[i];
    }
  }
}

// Rectangular SVD via BDCSVD with thin U/V (Eigen's general engine for non-square
// inputs). For an m x n input: U is m x k, V is n x k, W has length k = min(m, n).
// Throws on a failed decomposition.
template <typename TReal>
void
RectangularSVDEigen(const TReal * inData,
                    unsigned int  rows,
                    unsigned int  cols,
                    TReal *       uData,
                    TReal *       wData,
                    TReal *       vData)
{
  using RowMajor = Eigen::Matrix<TReal, Eigen::Dynamic, Eigen::Dynamic, Eigen::RowMajor>;
  using ColMajor = Eigen::Matrix<TReal, Eigen::Dynamic, Eigen::Dynamic>;
  constexpr int      thin = Eigen::ComputeThinU | Eigen::ComputeThinV;
  const unsigned int k = (rows < cols) ? rows : cols;

  const Eigen::Map<const RowMajor> inMap(inData, rows, cols);
  const auto                       svd = ComputeBDCSVD<ColMajor, thin>(inMap);
  if (svd.info() != Eigen::Success)
  {
    itkGenericExceptionMacro("itk::bridge::Math::SVD failed; input is likely non-finite (NaN/Inf).");
  }
  Eigen::Map<RowMajor> uMap(uData, rows, k);
  Eigen::Map<RowMajor> vMap(vData, cols, k);
  uMap = svd.matrixU();
  vMap = svd.matrixV();
  for (unsigned int i = 0; i < k; ++i)
  {
    wData[i] = svd.singularValues()[i];
  }
}
template <typename T>
struct IsComplex : std::false_type
{};
template <typename T>
struct IsComplex<std::complex<T>> : std::true_type
{};

// Eigen's SVD takes complex input and returns real singular values, so complex
// matrices bypass SVDResult, whose element type doubles as the singular-value type.
template <typename TComplex>
vnl_matrix<TComplex>
ComplexPseudoInverse(const vnl_matrix<TComplex> & A)
{
  using TReal = typename TComplex::value_type;
  using RowMajor = Eigen::Matrix<TComplex, Eigen::Dynamic, Eigen::Dynamic, Eigen::RowMajor>;
  using ColMajor = Eigen::Matrix<TComplex, Eigen::Dynamic, Eigen::Dynamic>;
  constexpr int thin = Eigen::ComputeThinU | Eigen::ComputeThinV;

  const unsigned int rows = A.rows();
  const unsigned int cols = A.cols();
  if (rows == 0 || cols == 0)
  {
    itkGenericExceptionMacro("itk::bridge::Math::PseudoInverse requires a non-empty matrix.");
  }
  const Eigen::Map<const RowMajor> inMap(A.data_block(), rows, cols);
  const auto                       svd = ComputeBDCSVD<ColMajor, thin>(inMap);
  if (svd.info() != Eigen::Success)
  {
    itkGenericExceptionMacro("itk::bridge::Math::PseudoInverse failed; input is likely non-finite (NaN/Inf).");
  }

  const unsigned int k = svd.singularValues().size();
  const TReal        tol = ResolveRcond(TReal{ -1 }, k) * svd.singularValues()[0];
  ColMajor           scaledV = svd.matrixV();
  for (unsigned int col = 0; col < k; ++col)
  {
    const TReal w = svd.singularValues()[col];
    scaledV.col(col) *= (w > tol) ? TReal{ 1 } / w : TReal{ 0 };
  }
  vnl_matrix<TComplex> result(cols, rows);
  Eigen::Map<RowMajor> resultMap(result.data_block(), cols, rows);
  resultMap = scaledV * svd.matrixU().adjoint();
  return result;
}
} // namespace detail

// The Eigen JacobiSVD/BDCSVD instantiations behind the detail engines dominate
// compile memory: without pre-instantiation, GCC needs ~2 GB per translation unit
// that inverts an itk::Matrix. Declare the common specializations extern and define
// them once in itkBridgeMathSVD.cxx so consumers link instead of re-instantiating them.
#if defined(ITKCommon_EXPORTS)
#  define ITKCommon_EXPORT_EXPLICIT ITK_TEMPLATE_EXPORT
#else
#  define ITKCommon_EXPORT_EXPLICIT ITKCommon_EXPORT
#endif

#define ITK_MATH_SVD_FIXED_DIMS(F) F(1) F(2) F(3) F(4) F(5) F(6)

namespace detail
{
ITK_GCC_PRAGMA_DIAG_PUSH()
ITK_GCC_PRAGMA_DIAG(ignored "-Wattributes")

#define ITK_MATH_SVD_EXTERN_FIXED(D)                                                                                 \
  extern template ITKCommon_EXPORT_EXPLICIT void SquareSVDEigen<D, float>(const float *, float *, float *, float *); \
  extern template ITKCommon_EXPORT_EXPLICIT void SquareSVDEigen<D, double>(                                          \
    const double *, double *, double *, double *);
ITK_MATH_SVD_FIXED_DIMS(ITK_MATH_SVD_EXTERN_FIXED)
#undef ITK_MATH_SVD_EXTERN_FIXED

extern template ITKCommon_EXPORT_EXPLICIT void
DynamicSquareSVDEigen<float>(const float *, unsigned int, float *, float *, float *);
extern template ITKCommon_EXPORT_EXPLICIT void
DynamicSquareSVDEigen<double>(const double *, unsigned int, double *, double *, double *);
extern template ITKCommon_EXPORT_EXPLICIT void
RectangularSVDEigen<float>(const float *, unsigned int, unsigned int, float *, float *, float *);
extern template ITKCommon_EXPORT_EXPLICIT void
RectangularSVDEigen<double>(const double *, unsigned int, unsigned int, double *, double *, double *);
extern template ITKCommon_EXPORT_EXPLICIT vnl_matrix<std::complex<float>>
ComplexPseudoInverse<std::complex<float>>(const vnl_matrix<std::complex<float>> &);
extern template ITKCommon_EXPORT_EXPLICIT vnl_matrix<std::complex<double>>
ComplexPseudoInverse<std::complex<double>>(const vnl_matrix<std::complex<double>> &);

ITK_GCC_PRAGMA_DIAG_POP()
} // namespace detail

#undef ITKCommon_EXPORT_EXPLICIT

/** \brief Singular value decomposition A = U diag(W) V^T, backed by Eigen.
 *
 * Opt-in Eigen-backed alternative to vnl_svd: the optimized Eigen path is
 * competitive with vnl_svd at the small fixed sizes that dominate ITK usage and
 * at large sizes (via BDCSVD), at equal accuracy. Factors are returned as vnl
 * matrices/vectors, so no Eigen type appears in the interface. The result offers
 * PseudoInverse(), Solve(), Rank() and Recompose(); their default rcond truncates
 * singular values at k*epsilon*max(W), so pass rcond = 0 to keep every nonzero
 * singular value.
 *
 * Fixed compile-time sizes use JacobiSVD with NoQRPreconditioner (valid for
 * square inputs) over a zero-copy Eigen::Map; runtime square sizes select JacobiSVD
 * for small n and BDCSVD for larger n. Runtime rectangular inputs use BDCSVD with
 * thin U/V (the dispatch is a single dimension comparison, so the square fast path
 * is unaffected). Fixed-size overloads are square-only by signature.
 *
 * Singular vectors are defined only up to a sign (and, for repeated singular
 * values, a rotation within the shared subspace). With \a canonicalizeSigns
 * (default) the largest-magnitude entry of each U column is made positive and the
 * paired V column flipped to match, giving a deterministic convention when the
 * singular values are distinct; a degenerate subspace still has an arbitrary
 * basis. Unlike vnl_svd -- whose singular-vector signs depend on solver internals
 * and SIMD width -- this canonicalization makes results reproducible across builds
 * and platforms at negligible cost (under 1% of the decomposition); it is an added
 * benefit of the Eigen-backed path. Pass canonicalizeSigns = false to instead
 * reproduce vnl_svd's raw (non-canonical) signs, e.g. for equivalence testing. A
 * non-finite input throws an itk::ExceptionObject.
 *
 * \ingroup ITKCommon
 */
template <typename TReal, unsigned int VDim>
FixedSquareSVDResult<TReal, VDim>
SVD(const vnl_matrix_fixed<TReal, VDim, VDim> & A, bool canonicalizeSigns = true)
{
  FixedSquareSVDResult<TReal, VDim> result;
  detail::SquareSVDEigen<VDim>(A.data_block(), result.U.data_block(), result.W.data_block(), result.V.data_block());
  if (canonicalizeSigns)
  {
    itk::bridge::detail::CanonicalizeColumnSignsPaired(result.U, result.V);
  }
  return result;
}

/** SVD of a fixed-size square itk::Matrix. */
template <typename TReal, unsigned int VDim>
FixedSquareSVDResult<TReal, VDim>
SVD(const Matrix<TReal, VDim, VDim> & A, bool canonicalizeSigns = true)
{
  return SVD<TReal, VDim>(A.GetVnlMatrix(), canonicalizeSigns);
}

/** SVD of a fixed-size rectangular vnl_matrix_fixed (thin U/V factors); serves
 * fixed non-square consumers such as an OutputDim x InputDim transform Jacobian.
 * Square fixed inputs take the dedicated square overload. */
template <typename TReal, unsigned int VRows, unsigned int VCols, typename = std::enable_if_t<VRows != VCols>>
FixedRectangularSVDResult<TReal, VRows, VCols>
SVD(const vnl_matrix_fixed<TReal, VRows, VCols> & A, bool canonicalizeSigns = true)
{
  FixedRectangularSVDResult<TReal, VRows, VCols> result;
  detail::RectangularSVDEigen<TReal>(
    A.data_block(), VRows, VCols, result.U.data_block(), result.W.data_block(), result.V.data_block());
  if (canonicalizeSigns)
  {
    itk::bridge::detail::CanonicalizeColumnSignsPaired(result.U, result.V);
  }
  return result;
}

/** SVD of a fixed-size rectangular itk::Matrix (thin U/V factors). */
template <typename TReal, unsigned int VRows, unsigned int VCols, typename = std::enable_if_t<VRows != VCols>>
FixedRectangularSVDResult<TReal, VRows, VCols>
SVD(const Matrix<TReal, VRows, VCols> & A, bool canonicalizeSigns = true)
{
  return SVD<TReal, VRows, VCols>(A.GetVnlMatrix(), canonicalizeSigns);
}

/** SVD of a runtime-sized vnl_matrix (square or rectangular). Square inputs take
 * the fast square path (JacobiSVD+NoQRPreconditioner / BDCSVD); rectangular inputs
 * use BDCSVD with thin U/V. The dispatch is a single dimension comparison. */
template <typename TReal>
SVDResult<TReal>
SVD(const vnl_matrix<TReal> & A, bool canonicalizeSigns = true)
{
  const unsigned int rows = A.rows();
  const unsigned int cols = A.cols();
  if (rows == 0 || cols == 0)
  {
    itkGenericExceptionMacro("itk::bridge::Math::SVD requires a non-empty matrix.");
  }
  const unsigned int k = (rows < cols) ? rows : cols;
  SVDResult<TReal>   result;
  result.U.set_size(rows, k);
  result.V.set_size(cols, k);
  result.W.set_size(k);
  if (rows == cols)
  {
    detail::DynamicSquareSVDEigen<TReal>(
      A.data_block(), rows, result.U.data_block(), result.W.data_block(), result.V.data_block());
  }
  else
  {
    detail::RectangularSVDEigen<TReal>(
      A.data_block(), rows, cols, result.U.data_block(), result.W.data_block(), result.V.data_block());
  }
  if (canonicalizeSigns)
  {
    itk::bridge::detail::CanonicalizeColumnSignsPaired(result.U, result.V);
  }
  return result;
}

/** Moore-Penrose pseudo-inverse of a runtime-sized real or complex vnl_matrix. Real
 * inputs use SVD(A).PseudoInverse(); complex inputs use Eigen's complex SVD with the
 * same k*epsilon relative threshold. */
template <typename TScalar>
vnl_matrix<TScalar>
PseudoInverse(const vnl_matrix<TScalar> & A)
{
  if constexpr (detail::IsComplex<TScalar>::value)
  {
    return detail::ComplexPseudoInverse(A);
  }
  else
  {
    return SVD(A).PseudoInverse();
  }
}

} // namespace Math
} // namespace itk::bridge

#endif // itkBridgeMathSVD_h
