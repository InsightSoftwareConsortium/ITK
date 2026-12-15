#!/usr/bin/env bash

#% NAME
#%     cid-normalize.sh - convert .md5 and .shaNNN content links to .cid
#%
#% SYNOPSIS
#%     cid-normalize.sh <path> [--dry-run] [--verify]
#%                      [--testing-data-repo <ITKTestingDataCID clone>]
#%     cid-normalize.sh -h | --help
#%
#% DESCRIPTION
#%     Convert every .md5, .sha1, .sha224, .sha256, .sha384, and .sha512
#%     content link under <path> with
#%     Utilities/Maintenance/ExternalDataUpload/normalize.py --hash-only.
#%     For each link that script downloads the data, checks it against the
#%     hash in the link, uploads it to Filebase, writes a .cid file that
#%     holds the unixfs-v1-2025 CID of the same bytes, deletes the old
#%     link, and records the CID in Testing/Data/content-links.manifest.
#%     The data does not change, only the link format.
#%
#%     Nothing is staged.
#%
#%     Exit status: 0 on success or when nothing needs converting; 1 for a
#%     usage error or missing Filebase credentials; 2 when a link could not
#%     be converted. With --verify, the status of verify-cid-access.sh once
#%     every link converted.
#%
#% OPTIONS
#%     <path>
#%         Directory to search, relative to the current directory, such as
#%         Modules/Filtering/AnisotropicDiffusionLBR.
#%     --dry-run
#%         List the links that would be converted; download, upload, and
#%         change nothing.
#%     --verify
#%         When no link failed, run verify-cid-access.sh on <path>, also
#%         with --dry-run; its exit status then becomes this script's.
#%     --testing-data-repo <ITKTestingDataCID clone>
#%         Also copy the data of each link into CID/ of that clone and stage
#%         it there, for the GitHub Pages mirror. Files over 50 MB are left
#%         out, since GitHub rejects them.
#%     -h, --help
#%         Print this help and exit.
#%
#% IMPLEMENTATION
#%     Needs pixi and network access. A conversion also needs the Filebase
#%     credentials described in
#%     Utilities/Maintenance/ExternalDataUpload/README.md; --dry-run does
#%     not.
#%
#% EXAMPLES
#%     Utilities/Maintenance/RemoteModuleIngest/cid-normalize.sh \
#%       Modules/Filtering/AnisotropicDiffusionLBR --dry-run
#%         List the links that would be converted in that module.
#%
#%     Utilities/Maintenance/RemoteModuleIngest/cid-normalize.sh \
#%       Modules/Filtering/AnisotropicDiffusionLBR --verify \
#%       --testing-data-repo ~/src/ITKTestingDataCID
#%         Convert the links, mirror the data, then check that every .cid
#%         resolves.
#%
#% SEE ALSO
#%     Documentation/docs/contributing/script_documentation.md:
#%         How these help sections are written.
#%     Documentation/docs/contributing/upload_binary_data.md:
#%         How to upload test data and create a .cid link by hand.
#%     Utilities/Maintenance/ExternalDataUpload/normalize.py:
#%         The conversion itself.
#%     Utilities/Maintenance/RemoteModuleIngest/verify-cid-access.sh:
#%         Check that every .cid link resolves through a mirror or gateway.

set -euo pipefail

die()  { printf 'ERROR: %s\n' "$*" >&2; exit 1; }

show_help() {
  sed -n 's/^#% \{0,1\}//p' "${BASH_SOURCE[0]}"
  exit 0
}

SELF_DIR="$(dirname "$(readlink -f "$0")")"
MODULE_PATH=""
VERIFY=false
NORMALIZE_ARGS=(--hash-only)

while [[ $# -gt 0 ]]; do
  case "$1" in
    -h|--help)   show_help ;;
    --dry-run)   NORMALIZE_ARGS+=(--dry-run); shift ;;
    --verify)    VERIFY=true; shift ;;
    --testing-data-repo)
      [[ $# -ge 2 ]] || die "--testing-data-repo needs a path."
      NORMALIZE_ARGS+=(--testing-data-repo "$2")
      shift 2
      ;;
    -*)          die "Unknown option: $1" ;;
    *)
      [[ -z "$MODULE_PATH" ]] || die "Unexpected positional arg: $1"
      MODULE_PATH="$1"
      shift
      ;;
  esac
done

[[ -n "$MODULE_PATH" ]] || die "Module path required.  Example: cid-normalize.sh Modules/Filtering/<Name>"
[[ -d "$MODULE_PATH" ]] || die "Not a directory: $MODULE_PATH"
command -v pixi >/dev/null 2>&1 || die "pixi is required to run ExternalDataUpload/normalize.py."

pixi run --manifest-path "$SELF_DIR/../../../pyproject.toml" -e external-data-upload python \
  "$SELF_DIR/../ExternalDataUpload/normalize.py" "$MODULE_PATH" "${NORMALIZE_ARGS[@]}"

if $VERIFY; then
  "$SELF_DIR/verify-cid-access.sh" "$MODULE_PATH"
fi
