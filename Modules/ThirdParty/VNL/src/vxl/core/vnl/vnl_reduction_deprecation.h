// This is core/vnl/vnl_reduction_deprecation.h
#ifndef vnl_reduction_deprecation_h_
#define vnl_reduction_deprecation_h_
//:
// \file
// \brief Deprecation of vnl reductions whose length is unsigned, following ITK's legacy settings.
// vnl's own sources compile without itkConfigure.h and use only the vnl_detail:: spellings.

#if __has_include(<itkConfigure.h>)
#  include <itkConfigure.h>
#endif

#if defined(ITK_LEGACY_REMOVE) && !defined(ITK_LEGACY_SILENT) && !defined(ITK_LEGACY_TEST)
#  define VNL_REDUCTION_DEPRECATED [[deprecated("vnl reduces over an unsigned length; use std::inner_product")]]
#else
#  define VNL_REDUCTION_DEPRECATED
#endif

#if !defined(ITK_FUTURE_LEGACY_REMOVE) || defined(ITK_LEGACY_TEST)
#  define VNL_DECLARE_DEPRECATED_REDUCTIONS 1
#else
#  define VNL_DECLARE_DEPRECATED_REDUCTIONS 0
#endif

#endif // vnl_reduction_deprecation_h_
