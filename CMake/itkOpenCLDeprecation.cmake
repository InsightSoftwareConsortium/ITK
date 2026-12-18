# Report a request for the deprecated in-tree OpenCL GPU code.
#   selection: the option or modules that requested it, named in the message
function(itk_check_opencl_deprecation selection)
  set(
    _guidance
    "For GPU acceleration use RTK's CUDA support or the ITKVkFFTBackend remote module. "
    "See https://github.com/InsightSoftwareConsortium/ITK/issues/6075"
  )
  if(
    ITK_LEGACY_REMOVE
    OR
      ITK_FUTURE_LEGACY_REMOVE
    OR
      ITK_VERSION_MAJOR
        GREATER_EQUAL
        7
  )
    message(
      FATAL_ERROR
      "${selection} selects the in-tree OpenCL GPU code, which is targeted for "
      "removal in ITKv7 and is not supported when ITK_LEGACY_REMOVE or "
      "ITK_FUTURE_LEGACY_REMOVE is ON, or when ITK_VERSION_MAJOR >= 7. "
      "(ITK_VERSION_MAJOR=${ITK_VERSION_MAJOR}, "
      "ITK_LEGACY_REMOVE=${ITK_LEGACY_REMOVE}, "
      "ITK_FUTURE_LEGACY_REMOVE=${ITK_FUTURE_LEGACY_REMOVE}; "
      "enabling ITK wrapping forces ITK_LEGACY_REMOVE=ON.) "
      ${_guidance}
    )
  elseif(NOT ITK_LEGACY_SILENT)
    message(
      WARNING
      "${selection} selects the in-tree OpenCL GPU code, which is DEPRECATED and "
      "targeted for removal in ITKv7. No ITK CI job builds it. "
      ${_guidance}
    )
  endif()
endfunction()
