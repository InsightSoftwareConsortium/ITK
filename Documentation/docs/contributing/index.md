Contribute to ITK
=================

Welcome to the Insight Toolkit (ITK) ! We are excited that you are here! Join us as a contributing member of the community.

[![Alt](https://repobeats.axiom.co/api/embed/e2194d411e086b1a9a9db4336692fdb302612295.svg "Repobeats analytics image")](https://github.com/InsightSoftwareConsortium/ITK/pulse/monthly)

This article documents how to contribute improvements to ITK.

For a *quick start guide*, see the [ITK Git Cheatsheet].

If you are looking for an issue to resolve that will help the ITK community, see the *good first issue* label in the [ITKSphinxExamples](https://github.com/InsightSoftwareConsortium/ITKSphinxExamples/labels/good-first-issue) or [ITK](https://github.com/InsightSoftwareConsortium/ITK/labels/Good%20first%20issue) repositories.

Setup
-----

Before you begin, perform initial setup:

  1. [Register for a GitHub](https://github.com/join) account.
  2. Optionally download our [one page PDF desk reference](https://raw.githubusercontent.com/InsightSoftwareConsortium/ITK/main/Documentation/docs/contributing/GitCheatSheet.pdf).
  3. Follow the [download instructions] to create a local ITK clone:

```bash
git clone https://github.com/InsightSoftwareConsortium/ITK
```

  4. Run the developer setup script [`SetupForDevelopment.sh`] to prepare your
     ITK work tree and create Git command aliases used below:

```bash
./Utilities/SetupForDevelopment.sh
```

This script helps configure your GitHub fork remote, Git client-side hooks,
and useful Git aliases. The default Git remote names for your fork and
`InsightSoftwareConsortium/ITK` are `origin` and `upstream`, respectively.
However, other remote names can be used. Note that ITK defines some useful
Git aliases, such as `review-push`, `pr`, `pr-clean`, and `prepush`, through
the [`setup-git-aliases`] script for general Git tasks in ITK.

Visit the *Pro Git: Setup* resource in [Git Help] for further
information on setting up your local Git environment.

If you develop in additional [git worktrees], note that the commit-message
hooks run Python from a [Pixi] environment resolved relative to each
checkout's root. Provision it once per worktree:

```bash
pixi install -e pre-commit
```

(build)=
Local Build and Testing
-----------------------

See our guide on how to [build and test ITK] to make and test your change
locally.

(workflow)=
Git Workflow
------------

ITK development uses a branchy workflow based on topic branches.
This corresponds to the *Fork & Pull Model* mentioned in the
[GitHub flow guide]. Our collaboration workflow consists of
three main steps:

  1. Local Development
     * [Update](#update)
     * [Create a Topic](#create-a-topic)
  2. Code Review
     * [Share a Topic](#share-a-topic)
     * [Test a Topic](#test-a-topic)
     * [Revise a Topic](#revise-a-topic)
  3. Integrate Changes
     * [Merge a Topic](#merge-a-topic)
     * [Delete a Topic](#delete-a-topic)

(update)=
Update
------

Update your local `main` branch:

```bash
git checkout main
git pullall
```

(create-a-topic)=
Create a Topic
--------------

All new work must be committed on topic branches. Name topics like you might
name functions: concise but precise. A reader should have a general idea of the
feature or fix to be developed given just the branch name.

To start a new topic branch:

```bash
git fetch upstream
```

For new development, start the topic from `upstream/main`:

```bash
git checkout -b my-topic upstream/main
```

For release branch fixes, start the topic from `upstream/release`:

```bash
git checkout -b my-topic upstream/release
```

(*You may visit the* Pro Git: Basic Branching *resource in [Git Help] for
further information on working with branches.*)

Edit files and create commits (repeat as needed). Add a prefix to your commit
message (see below).

```bash
edit file1 file2 file3
```
(*To add data follow [these instructions](data.md).*)

```sh
git add file1 file2 file3
git commit
```

(*You may visit the* Pro Git: Recording Changes *resource in [Git Help] for
further information on making changes and committing snapshots.*)

**Note**: *If your change modifies any of the modules in the
`Modules/ThirdParty` directory, please read our
[Updating Third Party] guide.*

(breaking-changes)=
Breaking Changes
----------------

Breaking changes are defined in ITK as those changes that introduce changes to
the API of the [major version](https://semver.org/) of the toolkit, and as
such, make a component of the toolkit no longer backwards compatible. Breaking
changes are only allowed in new major releases. Thus, the change may be held
up by the toolkit's maintainers to ensure consistency in the toolkit. Before
making such changes to the code, and considering other options to keep the
code backward-compatible, please either open an
[issue](https://github.com/InsightSoftwareConsortium/ITK/issues/new/choose)
from the appropriate category or discuss the subject in [ITK's Discourse]. If
the change finally is made into a *pull request*, cross-reference the issue
and/or the discussion with the appropriate link.

(design-changes)=
Design Changes
--------------

Design changes should be discussed in [ITK's Discourse]. A
[Design Impact
Report](https://github.com/InsightSoftwareConsortium/ITK/issues/new?labels=type%3ADesign&template=design_impact_report.md)
can also be opened to keep track of the requested change. Design changes need
explicit approval from the toolkit's maintainers.

(logical-commits)=
Logical Commits
---------------

Make each commit one logical change that builds and passes tests on its own
(check with `git rebase -x '<build and test command>' <base>`, where `<base>`
is the commit the topic branched from).
Split unrelated changes into separate commits. Keep together changes that are
not correct apart. When a later change completes or corrects an earlier
commit of the topic, amend that commit (see [Revise a Topic](#revise-a-topic))
instead of adding a new one.

(commit-messages)=
Commit Messages
---------------

Write your commit messages using the standard prefixes for ITK commit
messages:

  * `BUG:` Fix for runtime crash or incorrect result
  * `COMP:` Compiler error or warning fix
  * `DOC:` Documentation change
  * `ENH:` New functionality
  * `PERF:` Performance improvement
  * `STYLE:` No logic impact (indentation, comments)
  * `WIP:` Work In Progress not ready for merge

The body of the message should clearly describe the motivation of the commit
(**what**, **why**, and **how**). In order to ease the task of reviewing
commits, the message body should follow the following guidelines:

  1. Leave a blank line between the subject and the body.
  This helps `git log` and `git rebase` work nicely, and allows to smooth
  generation of release notes.
  2. Try to keep the subject line below 72 characters, ideally 50.
  3. Capitalize the subject line.
  4. Do not end the subject line with a period.
  5. Use the imperative mood in the subject line (e.g. `STYLE: Change
  template parameter name prefix N to V`).
  6. Use semantic line feeds to separate different ideas, which improves the
  readability.
  7. Be concise, but honor the change: if significant alternative solutions
  were available, explain why they were discarded.
  8. If the commit refers to a topic discussed in [ITK's Discourse], or fixes
  a regression test, provide the link. If it fixes a compiler error, provide a
  minimal verbatim message of the compiler error. If the commit closes an
  issue, use the [GitHub issue closing
  keywords](https://help.github.com/en/articles/closing-issues-using-keywords).

Keep in mind that the significant time is invested in reviewing commits and
*pull requests*, so following these guidelines will greatly help the people
doing reviews.

These guidelines are largely inspired by Chris Beam's
[How to Write a Commit Message](https://chris.beams.io/posts/git-commit/)
post.

(share-a-topic)=
Share a Topic
-------------

When a topic is ready for review and possible inclusion, share it by pushing
to GitHub and opening a *pull request* on the *InsightSoftwareConsortium/ITK*
upstream repository.

Checkout the topic if it is not your current branch:

```bash
git checkout my-topic
```

Check what commits will be pushed to GitHub for review:

```bash
git prepush
```

Push commits in your topic branch for review by the community:

```bash
git review-push --force
```

A URL will be provided in the terminal.

(create-a-pr)=
Create a Pull Request
---------------------

Follow the URL provided in the terminal to open a pull request against the
upstream repository. **Open the pull request as a Draft** until the automated
tests pass. A draft PR signals that the work is still in progress and prevents
reviewers from spending time on code that is not yet ready.

Once the CI tests pass and you are satisfied with the change, convert the draft
to *Ready for Review* and request reviewers. This notifies maintainers that the
code is ready for their attention and ensures their review time is spent
effectively.

```{important}
**Please open AI-agent-assisted pull requests in Draft mode.** We prefer that
an AI-agent-assisted PR not be converted to *Ready for Review* until the human
author has personally verified that:

- all automated CI tests pass,
- the implementation is correct, complete and fully understood,
- the PR description accurately reflects the changes made.

Reviewer time is a finite human resource. Please allow at least 1 working day
for low-impact changes (e.g., single test changes, documentation updates) and
longer for changes that impact core infrastructure or fundamental algorithmic
behavior before merging.
```

Optionally, discuss the change by opening a topic on [ITK's Discourse].

(paired-pull-requests)=
### Open paired pull requests

When the same change is proposed to more than one branch in separate pull
requests, for example to `main` and to `release-5.4`, one of them is the
primary pull request and each other one is its backport. The primary pull
request is the one against the newest branch, usually `main`.

- **Titles differ.** The backport's title is the primary's title followed by
  the target series and the primary pull request, for example
  `STYLE: Replace obsolescent egrep with grep -E (5.4 backport of #NNNN)`.
- **The primary pull request carries the description**: what changed, why,
  and how it was tested.
- **The backport links to the primary pull request and states only how it
  differs**: files or commits added or dropped for that branch, conflict
  resolutions, branch-specific testing, and any merge-forward conflict to
  expect. It does not repeat the background and reasoning. A backport
  identical to its primary pull request needs only the link.

(test-a-topic)=
Test a Topic
------------

When a topic is submitted, it is tested across the three major platforms
before being merged thanks to the [Azure DevOps Pipelines CI
system](https://azure.microsoft.com/en-ca/services/devops/pipelines/),
as well as the [CDash GitHub
Checks](https://github.com/InsightSoftwareConsortium/ITKGitHubCDashStatus),
and [ITK Coding Style
check](https://github.com/InsightSoftwareConsortium/ITKClangFormatLinterAction).

If a platform configuration test failure appears to be a false positive, the
test can be re-executed by adding a comment to the pull request with the
content `/azp run <ConfigurationName>`. For example:

```
/azp run ITK.Linux
```

After the topic has been merged, it is tested on many
platforms and configurations on the [nightly
dashboard](https://open.cdash.org/index.php?project=Insight).

If tests fail on a submitted topic, see the [Revise a Topic](#revise-a-topic)
step on how to submit a revised version. After a topic is merged, please check
the next day's nightly dashboard to ensure there are not any regressions. If
there are any new warnings or errors, submit a follow-up patch as soon as
possible.

(revise-a-topic)=
Revise a Topic
--------------

Usually, a topic goes through several revisions in the review process.
Once a topic is approved during GitHub review, proceed to the
[next step](#merge-a-topic).

Checkout the topic if it is not your current branch:

```bash
git checkout my-topic
```

To revise the most recent commit on the topic edit files and add changes
normally and then amend the commit:

```bash
git commit --amend
```

(*You may visit the* Pro Git: Changing the Last Commit *resource in [Git Help]
for further information on revising and rewriting your commit history.*)

To revise commits further back on the topic, say the `3`rd commit back:

```bash
git rebase -i HEAD~3
```

(*Substitute the correct number of commits back, as low as `1`.*)

Follow Git's interactive instructions.

To fold a new change into an earlier commit, commit it as a fixup and let Git
squash it into place:

```bash
git commit --fixup=<sha>
git rebase -i --autosquash <sha>~
```

Return to the [Share a Topic](#share-a-topic) step to share the revised topic.

(*You may visit the* Pro Git: Changing Multiple Commits *resource in [Git Help]
for further information on changing multiple commits -i.e. not only the last
one, but further back in your history-, and the* Pro Git: Rebasing *resource on
taking all the changes that were committed on one branch and replaying them on
another one.*)

(merge-a-topic)=
Merge a Topic
-------------

**Only authorized developers with GitHub merge permissions execute this step.**

After a feature topic has been reviewed and approved in GitHub, ITK
maintainers will merge it into the upstream repository via the GitHub user
interface.

If the merge conflicts follow the printed instructions to resolve them.

If a new contributor has not learned how to amend and force-push updates to
their branch into [logical commits](#logical-commits) (preferred), and the
pull request is a single logical change, maintainers should use the *Squash
and merge* button to consolidate its patches into one commit.

### Merge a bug fix for a patch release

For bug fixes that need to be included in a patch release, follow these steps
to merge the topic into the `release`, `release-X.X`, and `main` branches,
where `X.X` is the maintenance version targeted by the fix (e.g., `5.4`).

1. Branch the topic appropriately:

   - If the patch applies to the **upcoming patch of the most recent release**,
     fork the topic off `release`.
   - If the patch applies to an **older maintenance series** (e.g., ITK 5),
     fork the topic off `release-5.4` (or the corresponding `release-X.X`
     branch). Open the pull request against that same `release-X.X` branch.
   - If the fix is **already merged on `main`**, fork the topic off the
     maintenance branch as above and cherry-pick the `main` commit onto it.
     The commit appears twice in the history after the merges below.

2. Merge the topic into the `release-X.X` branch:

```bash
git checkout release-X.X
git pull --ff-only upstream release-X.X
git merge --no-ff my-topic
git push upstream release-X.X
```

3. Merge the `release-X.X` branch into the `release` branch:

```bash
git checkout release
git pull --ff-only upstream release
git merge --no-ff release-X.X
git push upstream release
```

4. Finally, merge the `release` branch back into the `main` branch:

```bash
git checkout main
git pull --ff-only upstream main
git merge --no-ff release
git push upstream main
```

This ensures the bug fix is included in the patch release and the `main`
development branch, and that `release-X.X`, `release`, and `main` all stay
connected in the Git history (the directed acyclic graph that records branch
ancestry). Keeping the branches connected also avoids future merge conflicts
between the maintenance and development lines.

Steps 3 and 4 may be done later by a release manager, but no later than
after the next patch release is tagged, so the tag becomes an ancestor of
`main`. When a merge conflicts because `main` already holds the fix in a newer
form, keep `main`'s version, and list each conflict and its resolution in the
pull request. The rules and the commands that check the branches are
connected are in
[Documentation/AI/release-branches.md](https://github.com/InsightSoftwareConsortium/ITK/blob/main/Documentation/AI/release-branches.md).

(delete-a-topic)=
Delete a Topic
--------------

After a topic has been merged upstream, delete your local branch for the topic.

Checkout and update the `main` branch:

```bash
git checkout main
git pullall
```

Delete the local topic branch:

```bash
git branch -d my-topic
```

The `branch -d` command works only when the topic branch has been correctly
merged. Use `-D` instead of `-d` to force the deletion of an unmerged topic
branch (*warning*: you could lose commits).

(citation-addition)=
Citation Addition
-----------------

To connect your [ORCID](https://orcid.org/) profile to the [ITK Zenodo
citation](https://zenodo.org/record/3592082), add your name and ORCID iD to
the *ITK/.zenodo* file after contributing 10 or more commits.

Branches
--------

At the time of this writing the `ITK` repository has the following
branches:

  * `main`: Development (default)
  * `release`: Maintenance of latest release
  * `release-3.20`: Maintenance of the ITKv3 series
  * `release-4.13`: Maintenance of the ITKv4 series
  * `release-5.4`: Maintenance of the ITKv5 series.
  * `nightly-main`: Follows main, updated at 01:00 UTC for nightly dashboard build consistency.
  * `hooks`: Local commit hooks (place in `.git/hooks`)
  * `dashboard`: Dashboard script (setup a CDash client)

Actual releases have tags named by the release version number.

```{toctree}
:hidden:
:maxdepth: 3
:caption: 📖 More Information

build_test_itk.md
document_itk.md
upload_binary_data.md
data.md
module_workflows.md
ITK Software Guide, Book 1, Part III: Development Guidelines <https://itk.org/ItkSoftwareGuide.pdf>
git_help.md
GitHub flow guide <https://guides.github.com/introduction/flow/index.html>
ITK Git Cheatsheet <https://github.com/InsightSoftwareConsortium/ITK/blob/main/Documentation/docs/contributing/GitCheatSheet.pdf>
CDash Dashboard <https://open.cdash.org/index.php?project=Insight>
dashboard.md
updating_third_party.md
script_documentation.md
Migration records <https://github.com/InsightSoftwareConsortium/ITK/blob/main/Documentation/AI/migration-records.md>
python_packaging.md
../README.md
```

[ITK Git Cheatsheet]: ./GitCheatSheet.pdf
[download instructions]: ../download.md
[Updating Third Party]: ./updating_third_party.md
[build and test ITK]: ./build_test_itk.md

[`SetupForDevelopment.sh`]: https://github.com/InsightSoftwareConsortium/ITK/blob/main/Utilities/SetupForDevelopment.sh
[git worktrees]: https://git-scm.com/docs/git-worktree
[Pixi]: https://pixi.sh/
[`setup-git-aliases`]: https://github.com/InsightSoftwareConsortium/ITK/blob/main/Utilities/GitSetup/setup-git-aliases

[ITK's Discourse]: https://discourse.itk.org/

[Git]: https://git-scm.com
