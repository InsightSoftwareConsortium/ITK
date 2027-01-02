#!/usr/bin/env bash

set -e
set -x
shopt -s dotglob

readonly name="nifti"
readonly ownership="NIFTI Upstream <nifti@github.com>"
readonly subtree="Modules/ThirdParty/NIFTI/src/nifti"
readonly repo="https://github.com/InsightSoftwareConsortium/nifti_clib.git"
readonly tag="master"
readonly exact_tree_match=false
readonly paths="
CMakeLists.txt
LICENSE
cmake/cmake_uninstall.cmake.in
cmake/nifti_macros.cmake
cmake/nifti_warnings.cmake
niftilib/CMakeLists.txt
niftilib/nifti1.h
niftilib/nifti1_io.c
niftilib/nifti1_io.h
niftilib/nifti1_io_version.h
znzlib/CMakeLists.txt
znzlib/znzlib.c
znzlib/znzlib.h
znzlib/znzlib_version.h
"

extract_source () {
    git_archive
    pushd "${extractdir}/${name}-reduced"
    echo "* -whitespace" > .gitattributes
    popd
}

. "${BASH_SOURCE%/*}/../../../Utilities/Maintenance/update-third-party.bash"
