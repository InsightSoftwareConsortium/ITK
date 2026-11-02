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
#include "ITKCommonExport.h"
#include "itkStringConvert.h"

#include <algorithm>
#include <cstdint>
#include <fstream>
#include <limits>
#include <sstream>
#include <string>
#include <vector>

namespace itk
{
namespace
{
// Parses a whole token as a decimal 64-bit integer; StringToInt64 alone would accept a prefix such as "1" of "1.5e5".
bool
ParseInt64(const std::string & token, std::int64_t & value)
{
  const std::size_t start = !token.empty() && token[0] == '-' ? 1 : 0;
  if (start == token.size() || token.find_first_not_of("0123456789", start) != std::string::npos)
  {
    return false;
  }
  try
  {
    value = StringToInt64(token, "cgroup CPU quota");
  }
  catch (const ExceptionObject &)
  {
    return false; // Out of range.
  }
  return true;
}

// Reads the first whitespace-separated tokens of a small file; an unreadable file gives no tokens.
std::vector<std::string>
ReadTokens(const std::string & path)
{
  std::ifstream            file(path);
  std::vector<std::string> tokens;
  std::string              token;
  while (tokens.size() < 2 && file >> token)
  {
    tokens.push_back(token);
  }
  return tokens;
}

// Undoes the octal escapes (\040 for a space, for example) that /proc/self/mountinfo uses in paths.
std::string
UnescapeMountPath(const std::string & path)
{
  std::string result;
  for (std::size_t i = 0; i < path.size(); ++i)
  {
    if (path[i] == '\\' && i + 3 < path.size() && path.find_first_not_of("01234567", i + 1) >= i + 4)
    {
      result += static_cast<char>((path[i + 1] - '0') * 64 + (path[i + 2] - '0') * 8 + (path[i + 3] - '0'));
      i += 3;
    }
    else
    {
      result += path[i];
    }
  }
  return result;
}

// A mounted cgroup hierarchy: the cgroup at Root appears at MountPoint.
struct CgroupMount
{
  std::string Root;
  std::string MountPoint;
  bool        IsVersion2{};
  std::string Controllers; // Comma-separated, with a comma at each end; empty for version 2.
};

// Parses the cgroup lines of /proc/self/mountinfo:
// "id parent major:minor root mount-point options [optional fields] - type source super-options".
std::vector<CgroupMount>
ParseCgroupMounts(const std::string & mountinfo)
{
  std::vector<CgroupMount> mounts;
  std::istringstream       lines(mountinfo);
  std::string              line;
  while (std::getline(lines, line))
  {
    std::istringstream       fieldStream(line);
    std::vector<std::string> fields;
    std::string              field;
    while (fieldStream >> field)
    {
      fields.push_back(field);
    }
    const auto separator = std::find(fields.begin(), fields.end(), "-");
    if (separator - fields.begin() < 6 || fields.end() - separator < 4)
    {
      continue;
    }
    const std::string & type = *(separator + 1);
    if (type != "cgroup2" && type != "cgroup")
    {
      continue;
    }
    CgroupMount mount;
    mount.Root = UnescapeMountPath(fields[3]);
    mount.MountPoint = UnescapeMountPath(fields[4]);
    mount.IsVersion2 = type == "cgroup2";
    if (!mount.IsVersion2)
    {
      mount.Controllers = ',' + *(separator + 3) + ',';
    }
    mounts.push_back(mount);
  }
  return mounts;
}

// Applies the quota of the cgroup at path, which mount shows, and of each of its ancestors that the mount shows,
// since those also apply.
template <typename TApplyQuota>
void
ApplyQuotasOfAncestors(const CgroupMount & mount, const std::string & path, TApplyQuota & applyQuota)
{
  // Only the part of path under the mount root is visible, at the mount point.
  std::string relativePath;
  if (mount.Root == "/")
  {
    relativePath = path;
  }
  else if (path == mount.Root)
  {
    relativePath = "/";
  }
  else if (path.compare(0, mount.Root.size() + 1, mount.Root + '/') == 0)
  {
    relativePath = path.substr(mount.Root.size());
  }
  else
  {
    return;
  }
  while (true)
  {
    const std::string directory = mount.MountPoint + (relativePath == "/" ? "" : relativePath);
    std::int64_t      quota = 0;
    std::int64_t      period = 0;
    if (mount.IsVersion2)
    {
      const auto tokens = ReadTokens(directory + "/cpu.max");
      if (tokens.size() == 2 && tokens[0] != "max" && ParseInt64(tokens[0], quota) && ParseInt64(tokens[1], period))
      {
        applyQuota(quota, period);
      }
    }
    else
    {
      const auto quotaTokens = ReadTokens(directory + "/cpu.cfs_quota_us");
      const auto periodTokens = ReadTokens(directory + "/cpu.cfs_period_us");
      if (!quotaTokens.empty() && !periodTokens.empty() && ParseInt64(quotaTokens[0], quota) &&
          ParseInt64(periodTokens[0], period))
      {
        applyQuota(quota, period);
      }
    }
    if (relativePath == "/")
    {
      break;
    }
    const auto slash = relativePath.rfind('/');
    relativePath = slash == 0 ? "/" : relativePath.substr(0, slash);
  }
}

} // namespace

namespace detail
{
// Exported only for itkCgroupCpuLimitGTest; no header declares it.
ITKCommon_EXPORT unsigned int
ComputeCgroupCpuLimit(const std::string & procSelfCgroup, const std::string & procSelfMountinfo)
{
  std::uint64_t limit = std::numeric_limits<unsigned int>::max(); // No limit.
  auto          applyQuota = [&limit](std::int64_t quota, std::int64_t period) {
    if (quota > 0 && period > 0)
    {
      limit = std::min(limit, static_cast<std::uint64_t>(quota / period + (quota % period != 0)));
    }
  };

  const std::vector<CgroupMount> mounts = ParseCgroupMounts(procSelfMountinfo);
  std::istringstream             lines(procSelfCgroup);
  std::string                    line;
  while (std::getline(lines, line))
  {
    // Lines are "hierarchy-ID:controller-list:cgroup-path".
    const auto first = line.find(':');
    const auto second = first == std::string::npos ? std::string::npos : line.find(':', first + 1);
    if (second == std::string::npos || second + 1 >= line.size() || line[second + 1] != '/')
    {
      continue;
    }
    const std::string controllers = line.substr(first + 1, second - first - 1);
    const std::string path = line.substr(second + 1);

    const bool isVersion2 = controllers.empty();
    if (!isVersion2 && (',' + controllers + ',').find(",cpu,") == std::string::npos)
    {
      continue;
    }
    // A container usually mounts only its own cgroup (the mount root), so mountinfo, not /sys/fs/cgroup + path,
    // says where the files of path are.
    for (const CgroupMount & mount : mounts)
    {
      if (mount.IsVersion2 == isVersion2 && (isVersion2 || mount.Controllers.find(",cpu,") != std::string::npos))
      {
        ApplyQuotasOfAncestors(mount, path, applyQuota);
      }
    }
  }
  return static_cast<unsigned int>(limit);
}

// ComputeCgroupCpuLimit for this process; declared in itkMultiThreaderBase.cxx.
unsigned int
GetProcessCgroupCpuLimit()
{
#if defined(__linux__)
  const auto readFile = [](const char * path) {
    std::stringstream content;
    content << std::ifstream(path).rdbuf();
    return content.str();
  };
  return ComputeCgroupCpuLimit(readFile("/proc/self/cgroup"), readFile("/proc/self/mountinfo"));
#else
  return std::numeric_limits<unsigned int>::max();
#endif
}
} // namespace detail
} // namespace itk
