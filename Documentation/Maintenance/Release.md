There are typically two feature releases a year, around June and December, and
one to three bug fix releases between feature releases. Releasing ITK has many
steps. This document is a central location for all of the tribal knowledge
around it.

Current Maintainers
-------------------

The current ITK maintainers with a trusted GPG key are:

  * Matt McCormick (@thewtex) <matt@mmmccormick.com>
  * Pablo Hernandez-Cerdan <pablo.hernandez.cerdan@outlook.com>
  * Brad King (@bradking) <brad.king@kitware.com>
  * Jean-Christophe Fillion-Robin (@jcfr) <jchris.fillionr@kitware.com>

Release Life Cycle
------------------

The first release candidate (RC) is the initial branch point, so it does not have
special steps to create. However, as `main` moves fairly quickly, branches
need to be corralled into the `release` branch afterwards.

When releasing a new ITK version, the following steps are be taken:

### Bug fix release

  * **Before the release**: post a topic on the [ITK discussion] requesting
    additional bug fix patches that should be merged to the `release` branch.
  * **Create the release**.
    * Update content links
    * Bump ITK's version
    * Tag the ITK repository
    * Bump ITKPythonPackage's version
  * **Generate tarballs**
    * Generate the *InsightToolkit* and *InsightData* tarballs.
    * Tarballs are tested locally.
    * Generate Python packages and ITKPythonBuilds.
    * Tarballs are posted to [ITK GitHub Releases].
    * Tarballs are archived on the [ITKReleases NumFOCUS GDrive].
    * Tarballs are linked from the [ITK Documentation].
    * Python packages are uploaded to PyPI
    * conda-forge libitk and itk Packages are updated
  * Announcement
    * GitHub Release
    * Discourse
    * Kitware Blog


### Feature release

  * **Before the RC announcement**: last period for adding classes and
    features.
    * New features and new methods can be added during this period.
  * **Feature freeze**
    * Increase code coverage
      * Address any **UNTESTED** files
      * Address files with code coverage lower than 80%
  * **Address run-time memory issues**
    * Purify reports
    * Valgrind reports
  * **RC process**: two to three release candidates are generally used before
    releasing a new version. A one-week notice on the [ITK discussion] should
    be sufficient as an initial deadline for RCs.
    * No new features should merged during the feature freeze, i.e. `ENH:`
    commits, although they can be prepared in Gerrit.
    * Release candidates (RC's) will be tagged weekly.
    * RC's will be tagged after [Dashboard] examination and discussion at the
    Friday ITK Confab.
    * The repository will be hard frozen to only allow merging by gatekeepers
    on Wednesday evening before the [Dashboard] builds start. The freeze will
    be released after tagging.
    * For the final RC, only gatekeeper merges will occur.
  * **Create the release**.
  * **Updating documentation, guides and websites**.
  * **Generate tarballs**
    * Tarballs are posted to [ITK GitHub Releases].
    * Tarballs are linked from the [ITK Documentation].
  * Announcement

Initial steps
-------------

Check the [ITK issue tracking] for critical bugs, or [GitHub] for critical
fixes.

### Announcements

Announcements should be sent to the community first and Linux distribution
maintainers.

#### ITK Discussion

Announce to the [community] that a release is being planned. Template:

    Hi,

    Does anyone have work in progress that should delay the branch point for
    $version?

    If so, please add the $version_rc1 milestone on any relevant merge requests
    and @mention $maintainers so they can be more easily tracked.

    We are hoping to get $version started by $date.

    Thanks,

    The ITK Maintenance Team

#### Distributions

Patches can accumulate over time in distributions as time goes on. An email
asking if anything needs to go into the next release should be sent to
maintainers of the packages.

This ITK [blog post] describes the Linux distributions that package ITK.

Integrate bug fixes in the release branch
-----------------------------------------

Update `main` and `release` branches:

```bash
git fetch upstream
git checkout main
git reset --hard upstream/main
git checkout release
git reset --hard upstream/release
```

List differences between last release and current release branch:

```bash
git shortlog --no-merges $release_version..release
```

When creating a new major or minor release, a new branch should be pushed to
the InsightSoftwareConsortium/ITK repository on GitHub. For example, `5.4` for
the 5.4 release series. This is used by ReadTheDocs to build and deploy
versioned documentation for that release. After creating that branch,
[Activate it in the ReadTheDocs
configuration](https://readthedocs.org/projects/itk/versions/), then [trigger
a build for the branch](https://readthedocs.org/projects/itk/).

Merge bug fix commits in release. The topic branch should be named
`<bug-name>-for-release`:
  * If topic branch was created from the `release` branch, `checkout` topic
    in new branch.
  * If topic branch was created on `main`, `cherry-pick` commit (see
    command line on [GitHub]) on a topic branch created off `release`. The
    commit will be visible twice in the history once release in merged into
    `main`.
  * Merge new branch on `release`:

```bash
$ git merge <bug-name>-for-release --no-ff
```

Pre-tag activities
------------------

The following must be ensured before tagging the ITK repository:

  * Check the [Dashboard].
  * Make sure to **update the versions** in `ITK/CMake/itkVersion.cmake`.
    * For bugfix releases, this is done before the tag. For feature releases,
    this is done after the final tag.
  * Make sure **all new remote modules are built in by the Doxygen build**.
  * **Update** the `SphinxExamples` remote modules.

### Increment the version number

If the version number in `ITK/CMake/itkVersion.cmake` is not already set accordingly,
submit a pull request to update ITK's version number in the `main` branch to
what the new release is called. Any point beyond that in the `main` branch
could serve as the start of the new release branch.

After creating the release branch, submit another merge request to update the
main branch's minor version number.

Assign migration records to the release
---------------------------------------

Before tagging, list the unreleased migration records under the new version:

```bash
python Utilities/Maintenance/MigrationRecords.py release 6.0b03
git add -- Documentation/docs/migration_guides/records/itk6/releases.yaml
git commit -m "DOC: Assign migration records to ITK 6.0b03"
```

Update Zenodo Citation Configuration
------------------------------------

Install the python packages:

```bash
python -m pip install python-Levenshtein fuzzywuzzy
```

Update `.mailmap` first, so every contributor is one identity in `git shortlog`.
The script reports an e-mail used under two names; add each to `.mailmap`.

Run the update script:

```bash
./Utilities/Maintenance/UpdateZenodo.py
```

The script lists everyone with at least 10 commits, ordered by commit count,
and adds missing people by name. Review the lines it prints: check each added
name's `Last, First` form and add an ORCID or affiliation where known.
`UpdateZenodo.py --check` exits 1 when `.zenodo.json` is out of date.

Commit the result:

```bash
git add -- .zenodo.json
git commit -m "DOC: Update .zenodo"
```

Archive ExternalData
--------------------

More background on the testing data can be found in the
[Contributing Upload Binary Data](../docs/contributing/upload_binary_data.md) documentation.

The following steps archive data for release on various resources. [datalad],
the [kubo] `ipfs` cli, and the Hugging Face [hf] cli should be installed
locally. It is recommended to install and run [ipfs-desktop] and symlink
the `ipfs` cli it comes with into your PATH.

A `.cid` content link holds the CID of its file under the [unixfs-v1-2025]
profile, so the local IPFS node must import with that profile. Apply it once
and restart the daemon:

```bash
ipfs config profile apply unixfs-v1-2025
```

### Fetch the latest ITKData datalad repository

Clone the ITKData datalad repository, if not already available.

```bash
cd ~/data/
datalad clone https://gin.g-node.org/InsightSoftwareConsortium/ITKData.git
cd ITKData
```

Make sure the datalad repository is up-to-date.

```bash
datalad update -r .
datalad get .
```

### Fetch new data locally

Checkout the tag which we are archiving.

```bash
cd ~/src/ITK
git checkout <version>
```

And fetch new data into the datalad repository. An object is copied from
`ExternalData_OBJECT_STORES`, here an up-to-date clone of [ITKTestingDataCID],
and fetched from IPFS when it is not there.

```bash
git -C ~/data/ITKTestingDataCID pull
cd ~/data/ITKData
ExternalData_OBJECT_STORES=~/data/ITKTestingDataCID ./ContentLinkSynchronization.sh --create ~/src/ITK
datalad status
```

If there is new content, commit it with:

```bash
datalad save -m "ENH: Pre-updates for ITK-v<itk-release-version>"
```

Add the tree to the local IPFS node. The command prints the root CID.

```bash
ipfs add -r -Q --cid-version=1 --dereference-symlinks .
```

Verify the CIDs in the ITK repository against that root CID, and copy the
data files into their location in the tree. The script stops at a content
link that is not the unixfs-v1-2025 CID of its file.

```bash
./ContentLinkSynchronization.sh --root-cid bafy<rest-of-the-cid> ~/src/ITK
datalad status
```

If there is new content, commit it with:

```bash
datalad save -m "ENH: Updates for ITK-v<itk-release-version>"
```

Add the tree again. This prints the root CID of the release and pins it
locally:

```bash
ipfs add -r -Q --cid-version=1 --dereference-symlinks --pin-name=ITKData-ITK-v<itk-release-version> .
```

### Pin the CID on Pinata

If the [pinata] pinning service is not already available, create it:

```bash
ipfs pin remote service add pinata https://api.pinata.cloud/psa/ PINATA_JWT
```
Where `PINATA_JWT` is the secret key associated to an API key at the
InsightSoftwareConsortium workspace in pinata.

Then pin the root CID on Pinata:

```bash
ipfs pin remote add --service=pinata --name=ITKData-ITK-v<itk-release-version> /ipfs/bafy<rest-of-cid>
```

The `itk.mypinata.cloud` gateway serves only paths under a pinned root CID.
Check that it serves the new root:

```bash
curl -sfI https://itk.mypinata.cloud/ipfs/bafy<rest-of-cid>/README.md
```

Edit the *README.md* file with the new root CID and push.

```bash
datalad save -m "DOC: Update root CID for ITK-v<itk-release-version>"
datalad push
```

In the ITK repository, set the root CID in the `itk.mypinata.cloud` entry of
`ExternalData_URL_TEMPLATES` in *CMake/ITKExternalData.cmake* and commit:

```bash
cd ~/src/ITK
git commit -m "ENH: Update ITKData root CID for ITK-v<itk-release-version>" -- CMake/ITKExternalData.cmake
```

### Push the data to GitHub Pages

Push the data to the [ITKTestingDataCID] `gh-pages` branch. GitHub restricts size
of files.

```
cd ~/data/ITKData
rsync -vrtL --max-size=45m ./Objects/CID ~/data/ITKTestingDataCID/
cd ~/data/ITKTestingDataCID
git add .
git commit -m "ENH: Updates for ITK <version>"
git push
```

### Push the data to Hugging Face

Upload the tree to the [ITKData Hugging Face dataset], which the build tries
after GitHub Pages. The first time, log in with `hf auth login`, using a
token that can write to the *InsightSoftwareConsortium* organization.

```bash
cd ~/data/ITKData
hf upload InsightSoftwareConsortium/ITKData . . --type dataset \
  --exclude ".*" --exclude "*/.*" \
  --commit-message "ENH: Updates for ITK-v<itk-release-version>"
```

The *.gitattributes* file of the dataset is kept on Hugging Face only. It
stores every file under *Examples*, *Modules*, *Objects*, *Testing*, and
*Wrapping* with Xet. The Hub rejects a binary file that no rule there covers,
so a new top-level directory needs a rule of its own.

Tag the ITK repository
----------------------

Tagging the repository should only be done with the agreement of the
maintainers after an ITK Confab.

### Update the repository

Use the command:

```bash
git checkout main
git pull
```

to make sure that the source tree is updated. This must correspond to a source
tree that has been fully tested in the [Dashboard].

  * When tagging a **bugfix release** on the `release` branch, make sure to
    bump the `ITK_VERSION_PATCH` variable in the `CMake/itkVersion.cmake`
    file before tagging.
  * When tagging a **feature release**, make sure to bump the
   `ITK_VERSION_MINOR` version on the `main` branch after tagging.

### Tag with a branch point reference

In the documentation below `$version` examples are `5.4rc03`, `5.4.0`, or
`5.4.1`.

In the source tree that was just updated, use the command

```bash
git tag -m "ITK $version" -s v$version $commit_hash_to_be_tagged
```

where, of course, `$version` must be changed for the for the correct release
number and $commit_hash_to_be_tagged` to the correct commit hash.

Push it to the repository

```bash
git push upstream v$version
```

Note that only trusted GPG key holders may do this step.

### Update the release branch

Update the `release` branch only during feature releases after the tag for the
release. Perform a `fast-forward` merge of `main` into release:

```bash
git checkout release
git reset --hard upstream/release
git merge --ff-only v$version
git push upstream release
git checkout main
```

This will not create a new commit, only move the release branch to the tag,
i.e. it will be fast forwarded.

For minor releases, merge the release branch into `main` branch as for a
normal commit, and resolve conflicts (arising from mismatch in version number)
by keeping `main` branch versions.

Merge the `release` branch into the current named `$major_minor` version branch, e.g. `5.4`.

```bash
git checkout $major_minor
git merge --ff-only release
git push upstream $major_minor
```

After a patch release of an older series, merge `release-X.X` into `release`
and `release` into `main`, one pull request each. Then confirm the branches
are connected with the checks in
[release-branches.md](../AI/release-branches.md#checking-conformance): each
prints nothing when every maintenance commit and release tag has reached
`main`.

### Remote modules

Add any new remote modules to nightly builds. Some builds may be difficult to add
due to third-party dependencies.

When a new ITK version is released, experience has shown that the remote
module packages are not binary compatible across ITK major or minor releases.
While we attempt to maintain API compatibility between ITK minor releases, the
ABI generally changes. This can be due to features and bug fixes in the ITK
source code, but there are also usually build system changes that cause ABI
changes. Thus, remote module versions should be bumped into a new major
version when requiring a new ITK major or minor version. The process described
below ensures appropriate versioning and compatibility of the remotes with ITK.

Update Remote Modules
---------------------

In order to have the latest versions for all remote modules, and have them use
the latest ITK tag, the following steps should be performed:

1. Update the ITK tag used in the `azure-pipelines.yml` CI configuration and
the `setup.py` Python setup files, and update the remote module Python package
version to a new major version using the [UpdateRequiredITKVersionInRemoteModules.sh](https://github.com/InsightSoftwareConsortium/ITK/tree/main/Utilities/Maintenance/UpdateRequiredITKVersionInRemoteModules.sh)
script. This will involve merging a new pull request to each remote module
repository.

2. Upload the new remote module Python wheel to [PyPI].

3. Update the remote modules to their latest commits using the
[UpdateRemoteModules.sh](https://github.com/InsightSoftwareConsortium/ITK/tree/main/Utilities/Maintenance/UpdateRemoteModules.sh)
script.


Create Tarballs
---------------

Tarballs need to be created and uploaded for each release. The source tarballs
should be generated in both `.tar.gz` format and `.zip` format. The `.zip`
files are for Windows users and the non-data files contain Windows newline
endings.

The `InsightData` tarballs are generated along with the source code tarballs.

Data is fetched from [IPFS]. An IPFS daemon must be running to fetch the data
- [ipfs-desktop] is recommended.

Once the repository has been tagged, we use the following script in the
repository to create the tarballs:

### Unix

Run:

```bash
./Utilities/Maintenance/SourceTarball.bash --tgz
```

This will generate tarballs for the source and testing data.

### Windows

From a Git Bash shell, run:

```bash
./Utilities/Maintenance/SourceTarball.bash --zip
```

This should be done on Windows so that the sources have Windows-style newline
endings.

**Note**: tarballs can be created from a specific commit. The user can manually
specify the version of ITK used to name the output files:

```bash
./Utilities/Maintenance/SourceTarball.bash -v $version $commit_hash_to_be_tagged
```
where, of course, `$version` must be changed for the for the correct release
number and `$commit_hash_to_be_tagged` to the correct commit hash.

Alternatively,

```bash
./Utilities/Maintenance/SourceTarball.bash -v $version v$version
```
can be used to specify the version starting with `v`.

Once all tarballs have been collected for upload to GitHub, create *MD5SUMS* and
*SHA512SUMS* checksum files. These checksums are used by clients downloading
the source tarballs to verify their contents, e.g. with `sha512sum -c
SHA512SUMS`.

```bash
md5sum ./Insight* > MD5SUMS
sha512sum ./Insight* > SHA512SUMS
```

Sign the source and data tarballs.

```
for ff in Insight*; do gpg --armor --detach-sign $ff; done
```

The `*.asc` files provide a [signed release].

Generate Python Packages
------------------------

The [ITKPythonPackage](https://itkpythonpackage.readthedocs.io/en/latest/) website describes how to
[build ITK Python wheels](https://itkpythonpackage.readthedocs.io/en/latest/Build_ITK_Python_packages.html).

Python packages are currently generated nightly by the systems, `blaster`,
`grax`, `misty`, and `overload` at Kitware and uploaded to the [ITKPythonPackage
GitHub Release
page](https://github.com/InsightSoftwareConsortium/ITKPythonPackage/releases/tag/latest).

Additionally, external module wheels can also be generated. Please, visit the
[ITK module Python packages](https://itkpythonpackage.readthedocs.io/en/latest/Build_ITK_Module_Python_packages.html)
documentation for further information.

### Generate release ITK Python wheels

First, merge the
[ITKPythonPackage](https://github.com/InsightSoftwareConsortium/ITKPythonPackage)
`main` branch into the `release` branch.

Next, update the `VERSION` variable in *ITKPythonPackage/itkVersion.py* and
`ITK_GIT_TAG` in *ITKPythonPackage/CMakeLists.txt*. Commit the update locally
to the release branch and push to GitHub `upstream`.

Then [build the
wheels](https://itkpythonpackage.readthedocs.io/en/latest/Build_ITK_Python_packages.html)
and the build tarballs from the `release` branch locally.

  * Wheel archives are named `dist-<platform>.tar.gz` and contain loadable Python packages;
  * Build tarballs are named `ITKPythonBuilds-<platform>.tar.zst` and contain ITK dependencies,
      source and build trees, and scripts for building ITK remote module Python wheels.

Build the sdist and wheels for Linux (amd64):

```bash
cd ~/Packaging/ITKPythonPackage

export MANYLINUX_VERSION=_2_28
git reset --hard HEAD
git checkout release
git pull origin release
sudo git clean -fdx
sudo rm -rf ITK-source
./scripts/dockcross-manylinux-build-wheels.sh
tar cvzf /tmp/dist-linux-manylinux_2_28.tar.gz ./dist
rm -f dist/*
cd ..
./ITKPythonPackage/scripts/dockcross-manylinux-build-tarball.sh
mv ITKPythonBuilds-linux.tar.zst ITKPythonBuilds-linux-manylinux_2_28.tar.zst
```

For Linux ARM builds, the steps are similar, but the wheel build step is on an
ARM Mac:

```bash
# FLOSS Docker on mac
brew install colima
colima start --cpu 9 --memory 20 --mount $PWD:/work:w

# Get your UID, e.g. 501
id -u
# Get your GID, e.g. 20
id -g
docker run --name itk-manylinux-aarch64-base-2025-08-12 -it quay.io/pypa/manylinux_2_28_aarch64:2025.08.12-1
# Upgrade GPG keys
dnf upgrade -y almalinux-release
yum install sudo ninja-build vim
# Set up corresponding uid, gid accounts
mkdir /home/manualuser
echo "manualuser:x:501:20:,,,:/home/manualuser:/bin/bash" >> /etc/passwd
# Ensure that a group exists for your GID in /etc/group
chown -R manualuser:20 /home/manualuser
sudo visudo
# Add at the end: manualuser ALL=(ALL) NOPASSWD: ALL
# Add to the end of /etc/shadow: manualuser:*:19485:0:99999:7:::
exit
docker commit itk-manylinux-aarch64-base-2025-08-12 itk-manylinux-aarch64-build-2025-08-12

# For subsequent builds with the same base image, the previous steps can be
# skipped
docker run -it --rm -u $(id -u):$(id -g) -v /work/:/work/ itk-manylinux-aarch64-build-2025-08-12
# In the container
cd /work
./scripts/internal/manylinux-build-wheels.sh
# Exit the container
exit

tar cvzf /tmp/dist-linux-manylinux_2_28_aarch64.tar.gz ./dist
rm -f dist/*
cd ..
./ITKPythonPackage/scripts/dockcross-manylinux-build-tarball.sh
mv ITKPythonBuilds-linux.tar.zst ITKPythonBuilds-linux-manylinux_2_28_aarch64.tar.zst
```

On the macOS build system, we use the same build toolchain, toolchain path, and build
path as is used in the remote module GitHub Actions builds on the [macos-15 GitHub Action Runner].

- Install Xcode 16.4 from https://developer.apple.com/downloads/all/
- Unpack and move to /Applications/Xcode_16.4.app
``` bash
sudo xcode-select -s /Applications/Xcode_16.4.app
sudo xcodebuild -license
xcodebuild -version
# Xcode 16.4
# Build version 16F6
```

Build the wheels for macOS.

```bash
cd /Users/svc-dashboard/D/P/ITKPythonPackage
git reset --hard HEAD
git checkout release
git pull
git clean -fdx
./scripts/macpython-build-wheels.sh
# Create wheel archive
tar cvzf /tmp/dist-macos.tar.gz ./dist
rm dist/*
# Create build tarball
cd ..
./ITKPythonPackage/scripts/macpython-build-tarball.sh
```

Build the wheels for Windows:

```bash
cd /c/P/IPP
git reset --hard HEAD
git checkout release
git pull
git clean -fdx
# Open a x64 Native Tools Command Prompt for VS 2022
cd C:\P\IPP
set PATH=C:\P\doxygen;%PATH%
C:\Python39-x64\python.exe ./scripts/windows_build_wheels.py
# Back in Git Bash...
# Create wheel archive
tar cvzf /c/P/dist-windows.tar.gz ./dist
rm dist/*
# Create build tarball
cd ..
rm -f ./ITKPythonBuilds-windows.zip
powershell "IPP/scripts/windows-build-tarball.ps1"
```

Next, tag the release branch `HEAD` and push to GitHub:

```bash
git tag -m "ITKPythonPackage $version" -s v$version HEAD
git push upstream release v$version
```

### Upload the wheels to PyPI

Next, [upload the wheels to the Python Package Index
(PyPI)](https://itkpythonpackage.readthedocs.io/en/latest/Build_ITK_Module_Python_packages.html#upload-the-packages-to-pypi).

### Verify the binaries

Run `pip install itk` in a fresh virtualenv and run all the
[ITKSphinxExamples](https://github.com/InsightSoftwareConsortium/ITKSphinxExamples) Python
tests against this Python. For example,

```bash
virtualenv itk-venv
./itk-venv/bin/python -m pip install itk
git clone https://github.com/InsightSoftwareConsortium/ITKSphinxExamples
mkdir ITKSphinxExamples-build
cd ITKSphinxExamples-build
cmake -DITK_DIR=/path/to/ITK-build -DPython3_ROOT_DIR=../itk-venv -DPython3_FIND_VIRTUALENV=ONLY -DPYTHON_EXECUTABLE=../itk-venv/bin/python3 ../ITKSphinxExamples
ctest -R Python
```

### Upload the ITKPythonBuilds

Create a new GitHub Release from the new git tag in the
[ITKPythonPackage repository](https://github.com/InsightSoftwareConsortium/ITKPythonPackage/releases),
and upload the wheels there.

Also, create a corresponding GitHub Release in the
[ITKPythonBuilds](https://github.com/InsightSoftwareConsortium/ITKPythonBuilds)
repository. Upload builds tarballs created from the build trees with
scripts found in *ITKPythonPackage/scripts/*, i.e.
*ITKPythonPackage/scripts/macpython-build-tarball.sh*, etc..

Update the *ITKPythonPackage/scripts/*download-cache-and-build-module-wheels**
scripts to use the new version of *ITKPythonBuilds*.

### Verify external module GitHub CI builds

Re-run
[TravisCI](https://travis-ci.org/InsightSoftwareConsortium/ITKModuleTemplate),
[AppveyorCI](https://ci.appveyor.com/project/itkrobot/itkmoduletemplate), and
[CircleCI](https://circleci.com/gh/InsightSoftwareConsortium/ITKModuleTemplate) in the
[ITKModuleTemplate](https://github.com/InsightSoftwareConsortium/ITKModuleTemplate)
repository to ensure the new *ITKPythonBuilds* and external module package
build scripts are functioning properly.

### Update the conda-forge package

Create a PR to update
[conda-forge/itk-feedstock](https://github.com/conda-forge/itk-feedstock) to
the new version. This conda recipe downloads the wheel binary packages and
re-packages them as conda packages.

Note: A `post1` wheel corresponds to bumping the *build.number* field in
*recipe/meta.yml*. `POST` variables in *bld.bat* and *build.sh* are available
to specify an optional wheel post version.

Generate Doxygen Documentation
------------------------------

Note: links to the nightly generated Doxygen can be found in the footer of the
Doxygen HTML pages. Use the files to upload and create:

  * `InsightDoxygenDocTag-$MAJOR_VERSION.$MINOR_VERSION.$PATCH_VERSION.gz`
  * `InsightDoxygenXml-$MAJOR_VERSION.$MINOR_VERSION.$PATCH_VERSION.tar.gz`
  * `InsightDoxygenDocHtml-$MAJOR_VERSION.$MINOR_VERSION.$PATCH_VERSION.tar.gz.`

Prior to the release, new `Remote` modules should be enabled in the Doxygen
build's configuration.

Download the tarballs from the `latest` [ITKDoxygen Release] and rename the files to use
the current version. Create a new [ITKDoxygen Release] with the files on a
`v$MAJOR_VERSION.$MINOR_VERSION.$PATCH_VERSION` tag.

ReadTheDocs will automatically generate a new rendered version based on this
tagged release.

Update the ITK Software Guide
-----------------------------

The [ITK Software Guide] is available in both electronic and printed formats.
Every time a new ITK version is released, the following steps must be taken to
update the guide and make it available:

  * Add the necessary ITK contents (i.e. new modules, etc.).
  * Update the compiler and necessary tool (e.g. CMake minimum version)
    information if necessary.
  * Bump the ITK version in `Superbuild/External_ITK.cmake`.
  * Set the `DRAFT_WATERMARK` CMake variable to `OFF` to remove the draft
    watermark.
  * Set the `PDF_QUALITY_LEVEL` CMake configuration option to `Screen` for the
    electronic version and `Printer` for the print version.
  * Generate the cover page for the concatenated, single PDF by exporting a
    PDF from *SoftwareGuide/Cover/ITKSoftwareGuideSinglePDFCoverPage.odt*.

To create `ItkSoftwareGuide.pdf` to deposit at itk.org/ItkSoftwareGuide.pdf from
`InsightSoftwareGuide-Book{1,2}-5.X.0.pdf`, use `pdftk`:

```bash
pdftk ITKSoftwareGuideSinglePDFCoverPage.pdf ITKSoftwareGuide-Book1.pdf ITKSoftwareGuide-Book2.pdf cat output /tmp/ItkSoftwareGuide.pdf
```

Update *ItkSoftwareGuide.pdf* hosted at itk.org. Many links point at this resource.


```bash
scp /tmp/ItkSoftwareGuide.pdf public.kitware.com:/tmp/
cd /projects/Insight/WWW/InsightWeb
rm ItkSoftwareGuide.pdf
mv /tmp/ItkSoftwareGuide.pdf ./ItkSoftwareGuide.pdf
```
### Prepare the print version

Set the `PDF_QUALITY_LEVEL` to `Printer`, and rebuild. Remove the junk initial
page, and then also one of the blank pages so pages fall on
*left-side*/*right-side* as formatted.

Then, run:

```bash
pdftk ITKSoftwareGuide-Book1.pdf cat 2-3 5-end output /tmp/ITKSoftwareGuide-Book1.pdf
pdftk ITKSoftwareGuide-Book2.pdf cat 2-3 5-end output /tmp/ITKSoftwareGuide-Book2.pdf
```

Update ITK Sphinx Examples
--------------------------

In order to update the [ITK Sphinx examples], bump the `Superbuild` ITK
version in `Superbuild/External-ITK.cmake`.

Update the CMake minimum version in the example files if necessary.

Rendered versions can be downloaded from the recent `build-test-publish`
[Documentation GitHub Artifact](https://github.com/InsightSoftwareConsortium/ITKSphinxExamples/actions/workflows/build-test-publish.yml?query=branch%3Amain).
These should be added to a new GitHub Release on the ITKSphinxExamples
repository with the tag `v$version`.

These html tarballs are also renamed for distribution with the ITK release.

To generate source tarballs, set the prefix and tag:

```bash
tag = $(git describe)
prefix = InsightSphinxExamples-$version
```
where `$version` is the appropriate release number, e.g., `4.12.0`.

Generate the `.tar.gz` and `.zip` tarballs:

```bash
git archive --format=tar --prefix=${prefix}/ --output=${prefix}.tar ${tag}
gzip -9 ${prefix}.tar
git archive --format=zip -9 --prefix=${prefix}/ --output=${prefix}.zip ${tag}
```

Release Notes Posts
-------------------

To get started with the release notes, first use the download link
cookiecutter to generate [download page](https://github.com/InsightSoftwareConsortium/ITK/blob/main/Documentation/docs/download.md) markdown:

```bash
pip install cookiecutter
cookiecutter ~/src/ITK/Utilities/Maintenance/DownloadLinksCookieCutter/
```

Start with the previous GitHub Release markdown content to produce the
release notes.

To generate the changelog by running

```bash
cd ITK
./Utilities/Maintenance/AuthorsChangesSince.py $old_version
```

The log is generated at */tmp/AuthorsChangesSince/Changelog.md*.

The count of recent authors is found in the script output, and a list of new authors
are found at */tmp/AuthorsChangesSince/NewAuthors.txt*.


Upload the release artifacts to GitHub
--------------------------------------

[GitHub Releases](https://help.github.com/articles/creating-releases/) are how
we distribute project release artifacts from ITK 5 and onward. Prior to ITK 5,
ITK releases were [hosted on
Sourceforge.net](https://sourceforge.net/projects/itk/).

Visit the [ITK GitHub
Releases](https://github.com/InsightSoftwareConsortium/ITK/releases) page.
There will be a new release that was generated by pushing the Git tag. Click
the tag's link to start creating the GitHub Release.

Then, click the *Edit Tag* link.

Set the release title to "ITK $version", e.g. *ITK 5.0.0* or *ITK 5.0 Release
Candidate 1*.

Add the release notes (described below). Note: Do not publish the release
until the release notes and all artifacts have been added. The Zenodo citation
is created at the time of the release publication and will not include amended
information.

Upload the release artifacts. These include:

- InsightToolkit-$version.tar.gz
- InsightToolkit-$version.zip
- InsightData-$version.tar.gz
- InsightData-$version.zip
- InsightToolkit-$version.tar.gz.asc
- InsightToolkit-$version.zip.asc
- InsightData-$version.tar.gz.asc
- InsightData-$version.zip.asc
- MD5SUMS
- SHA512SUMS
- InsightDoxygenDocHtml-$version.tar.gz
- InsightDoxygenDocTag-$version.gz
- InsightDoxygenDocXml-$version.tar.gz
- InsightSoftwareGuide-Book1-$version.pdf
- InsightSoftwareGuide-Book2-$version.pdf
- InsightSphinxExamples-5.1.0.tar.gz
- InsightSphinxExamples-5.1.0.zip
- InsightSphinxExamplesHtml-5.1.0.zip


If this is an alpha, beta, or release candidate release, check the *This is a
pre-release* box.

Click *Update release*.


Upload the release artifacts to GDrive
------------------------------------------------

Backup and archive the release artifacts in the [ITKReleases NumFOCUS GDrive].

This should include

1. GitHub Release artifacts
2. Python packages
3. Python builds

Update the Website
------------------

Update the [download].

Access is currently granted to the ITK
maintainer group.

  * Add or modify the `Current Release` entries on the
    [download page]
  * Verify that the links work !

The itk.org website is managed by Kitware folks. Contact Dženan Zukić <dzenan.zukic@kitware.com>
in order to create a WordPress blog post for the release with the release
notes. This will generate a new entry on the https://itk.org landing page for
the release.

Update Issue Tracker
--------------------

In the [ITK GitHub
Milestones](https://github.com/InsightSoftwareConsortium/ITK/milestones),
create a new milestone for the next release. Migrate issues to the new
milestone, and close the current release's milestone.

Delete the `kwrobot` time stamp commits.

Further Testing
---------------

The purpose of this testing is to replicate the experience that a user may have
when trying the new release.

This means that a number of ITK developers should download the tarballs or do
Git checkouts with the release tag, and build the toolkit in as many
configurations as possible.

Announcements
-------------

For the final release, the release notes produced should be used to

  * Provide the release notes in the [ITK GitHub Releases]
  * Post a message in the [ITK discussion]
  * Create a post in the [Kitware blog]
  * Add a release note doc in [ITK/Documentation/ReleaseNotes](https://github.com/InsightSoftwareConsortium/ITK/tree/main/Documentation/docs/releases)
  * Update [ITK's Wikipedia page](https://en.wikipedia.org/wiki/Insight_Segmentation_and_Registration_Toolkit).
  * Send out a summary to Arliss <help@numfocus.org> at NumFOCUS to announce
    the release in the NumFOCUS project update monthly newsletter.
  * Post on the [ITK Open Collective page].
  * Post a message on the [Image.sc Forum].

Finally, inform Communications at <comm@kitware.com>.

Send Contributor Momentos
-------------------------

This file:

https://github.com/thewtex/vtkGEB/blob/itk/itkgeb.stl

can be ordered from ShapeWays and sent to contributors. Deb Howell has generated
excellent packaging.



[Kitware blog]: https://blog.kitware.com/
[blog post]: https://blog.kitware.com/itk-packages-in-linux-distributions/
[Dashboard]: https://open.cdash.org/index.php?project=Insight
[datalad]: https://www.datalad.org/
[community]: https://discourse.itk.org/
[documentation page]: https://docs.itk.org/
[download page]: https://docs.itk.org/en/latest/download.html
[GitHub]: https://github.com/InsightSoftwareConsortium/ITK
[hf]: https://huggingface.co/docs/huggingface_hub/guides/cli
[IPFS]: https://ipfs.tech/
[ipfs-desktop]: https://github.com/ipfs/ipfs-desktop/releases
[ITKData Hugging Face dataset]: https://huggingface.co/datasets/InsightSoftwareConsortium/ITKData
[ITKDoxygen Release]: https://github.com/InsightSoftwareConsortium/ITKDoxygen/releases
[ITKPythonPackage]: https://itkpythonpackage.readthedocs.io/en/latest/index.html
[ITKTestingDataCID]: https://github.com/InsightSoftwareConsortium/ITKTestingDataCID
[ITK discussion]: https://discourse.itk.org/
[Image.sc Forum]: https://image.sc
[ITK Open Collective page]: https://opencollective.org/itk
[ITK issue tracking]: https://issues.itk.org/
[ITK Software Guide]: https://itk.org/ItkSoftwareGuide.pdf
[ITK wiki]: https://insightsoftwareconsortium.github.io/ITKWikiArchive/Wiki/ITK
[ITK Sphinx examples]: https://examples.itk.org/
[ITKReleases NumFOCUS GDrive]: https://drive.google.com/drive/folders/1NFEZGTs_axoJUXox3JsRKCqw2QQCY_Ri
[kubo]: https://github.com/ipfs/kubo
[pinata]: https://pinata.cloud
[releases page]: https://insightsoftwareconsortium.github.io/ITKWikiArchive/Wiki/ITK/Releases
[release schedule]: https://insightsoftwareconsortium.github.io/ITKWikiArchive/Wiki/ITK/Release_Schedule
[signed release]: https://github.com/ossf/scorecard/blob/49c0eed3a423f00c872b5c3c9f1bbca9e8aae799/docs/checks.md#signed-releases
[Software Guide]: https://itk.org/ItkSoftwareGuide.pdf
[unixfs-v1-2025]: https://specs.ipfs.tech/ipips/ipip-0499/

[kitware]: https://www.kitware.com/
[public.kitware.com]: public.kitware.com

[Doxygen]: https://www.stack.nl/~dimitri/doxygen/
[PyPi]: https://pypi.python.org/pypi
[ResearchGate]: https://www.researchgate.net/project/Insight-Toolkit-ITK
[SourceForge]: https://sourceforge.net/downloads/itk/itk/
[ITK GitHub Releases]: https://github.com/InsightSoftwareConsortium/ITK/releases
[ITK GitHub Milestones]: https://github.com/InsightSoftwareConsortium/ITK/milestones
[macos-15 GitHub Action Runner]: https://github.com/actions/runner-images/blob/main/images/macos/macos-15-Readme.md
