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
#include "itksys/SystemTools.hxx"
#include "itkGTest.h"

#include <cstdlib>
#include <fstream>
#include <limits>
#include <string>
#include <vector>

#include <unistd.h> // mkdtemp, on macOS

namespace itk::detail
{
// Defined in itkCgroupCpuLimit.cxx, which has no header.
ITKCommon_EXPORT unsigned int
ComputeCgroupCpuLimit(const std::string & procSelfCgroup, const std::string & procSelfMountinfo);
} // namespace itk::detail

namespace
{
using itk::detail::ComputeCgroupCpuLimit;

constexpr unsigned int NoLimit = std::numeric_limits<unsigned int>::max();

// A cgroup file system fixture in a new private directory under the GoogleTest temporary directory.
class CgroupTree
{
public:
  CgroupTree()
  {
    const std::string pattern = ::testing::TempDir() + "itkCgroupCpuLimitGTest_XXXXXX";
    std::vector<char> buffer(pattern.begin(), pattern.end());
    buffer.push_back('\0');
    if (mkdtemp(buffer.data()) != nullptr)
    {
      m_Root = buffer.data();
    }
  }
  ~CgroupTree()
  {
    if (!m_Root.empty())
    {
      itksys::SystemTools::RemoveADirectory(m_Root);
    }
  }
  CgroupTree(const CgroupTree &) = delete;
  CgroupTree &
  operator=(const CgroupTree &) = delete;

  bool
  IsCreated() const
  {
    return !m_Root.empty();
  }

  void
  Write(const std::string & relativePath, const std::string & content) const
  {
    const std::string path = m_Root + relativePath;
    itksys::SystemTools::MakeDirectory(itksys::SystemTools::GetFilenamePath(path));
    std::ofstream file(path);
    file << content;
    ASSERT_TRUE(file.good()) << path;
  }

  // A /proc/self/mountinfo line for a cgroup hierarchy whose cgroup root appears at mountPoint in this tree.
  std::string
  Mount(const std::string & type,
        const std::string & root,
        const std::string & mountPoint,
        const std::string & superOptions = "rw") const
  {
    return "30 25 0:26 " + root + ' ' + m_Root + mountPoint + " rw,nosuid shared:4 - " + type + ' ' + type + ' ' +
           superOptions + '\n';
  }

  // The usual cgroup v2 mount of the whole hierarchy at the top of this tree.
  std::string
  Version2() const
  {
    return Mount("cgroup2", "/", "");
  }

private:
  std::string m_Root;
};
} // namespace

class CgroupCpuLimit : public ::testing::Test
{
protected:
  void
  SetUp() override
  {
    ASSERT_TRUE(tree.IsCreated());
  }

  const CgroupTree tree;
};

TEST_F(CgroupCpuLimit, Version2NoQuota)
{
  tree.Write("/a/b/cpu.max", "max 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a/b\n", tree.Version2()), NoLimit);
}

TEST_F(CgroupCpuLimit, Version2QuotaRoundsUp)
{
  tree.Write("/a/b/cpu.max", "250000 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a/b\n", tree.Version2()), 3U);
  tree.Write("/a/b/cpu.max", "400000 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a/b\n", tree.Version2()), 4U);
  tree.Write("/a/b/cpu.max", "9223372036854775807 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a/b\n", tree.Version2()), NoLimit);
}

TEST_F(CgroupCpuLimit, Version2ContainerRootCgroup)
{
  // With a private cgroup namespace the process cgroup is "/", and the mount point holds its files.
  tree.Write("/cpu.max", "200000 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/\n", tree.Version2()), 2U);
}

TEST_F(CgroupCpuLimit, QuotaOnParentOnly)
{
  tree.Write("/a/cpu.max", "150000 100000\n");
  tree.Write("/a/b/cpu.max", "max 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a/b\n", tree.Version2()), 2U);
}

TEST_F(CgroupCpuLimit, SmallestQuotaOfAncestorsApplies)
{
  tree.Write("/a/cpu.max", "800000 100000\n");
  tree.Write("/a/b/cpu.max", "100000 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a/b\n", tree.Version2()), 1U);
}

TEST_F(CgroupCpuLimit, MountOfASubtree)
{
  // Only the cgroup /jobs is mounted, so /jobs/worker is the directory "worker" under the mount point.
  tree.Write("/worker/cpu.max", "200000 100000\n");
  tree.Write("/jobs/worker/cpu.max", "100000 100000\n"); // Not /jobs/worker: it would be /jobs/jobs/worker.
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/jobs/worker\n", tree.Mount("cgroup2", "/jobs", "")), 2U);
}

TEST_F(CgroupCpuLimit, CgroupOutsideTheMountRootIsIgnored)
{
  tree.Write("/cpu.max", "100000 100000\n");
  tree.Write("/x/cpu.max", "100000 100000\n");
  const std::string mountinfo = tree.Mount("cgroup2", "/jobs", "");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/other\n", mountinfo), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/jobsx/x\n", mountinfo), NoLimit);
}

TEST_F(CgroupCpuLimit, EscapedMountPoint)
{
  tree.Write("/with space/a/cpu.max", "300000 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a\n", tree.Mount("cgroup2", "/", "/with\\040space")), 3U);
}

TEST_F(CgroupCpuLimit, Version1)
{
  tree.Write("/cpu,cpuacct/job/cpu.cfs_quota_us", "-1\n");
  tree.Write("/cpu,cpuacct/job/cpu.cfs_period_us", "100000\n");
  const std::string cgroup = "12:memory:/job\n4:cpu,cpuacct:/job\n";
  const std::string mountinfo =
    tree.Mount("cgroup", "/", "/memory", "rw,memory") + tree.Mount("cgroup", "/", "/cpu,cpuacct", "rw,cpu,cpuacct");
  EXPECT_EQ(ComputeCgroupCpuLimit(cgroup, mountinfo), NoLimit);
  tree.Write("/cpu,cpuacct/job/cpu.cfs_quota_us", "350000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit(cgroup, mountinfo), 4U);
}

TEST_F(CgroupCpuLimit, Version1ContainerMountsItsOwnCgroup)
{
  // Docker on cgroup v1 without a cgroup namespace: the container's cgroup is the root of its mount.
  tree.Write("/cpu/cpu.cfs_quota_us", "200000\n");
  tree.Write("/cpu/cpu.cfs_period_us", "100000\n");
  EXPECT_EQ(
    ComputeCgroupCpuLimit("4:cpuacct,cpu:/docker/abc\n", tree.Mount("cgroup", "/docker/abc", "/cpu", "rw,cpuacct,cpu")),
    2U);
}

TEST_F(CgroupCpuLimit, MalformedInputIsIgnored)
{
  tree.Write("/a/cpu.max", "300000 100000\n");
  tree.Write("/b/cpu.max", "lots 100000\n");
  tree.Write("/c/cpu.max", "1.5e5 100000\n");
  tree.Write("/d/cpu.max", "-\n100000\n");
  tree.Write("/e/cpu.max", "99999999999999999999 100000\n");
  const std::string mountinfo = "garbage\n30 25 0:26 / /nowhere - cgroup2\n" + tree.Version2();
  EXPECT_EQ(ComputeCgroupCpuLimit("garbage\n0::relative\n0::/a\n", mountinfo), 3U);
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/b\n", mountinfo), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/c\n", mountinfo), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/d\n", mountinfo), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/e\n", mountinfo), NoLimit);
}

TEST_F(CgroupCpuLimit, MissingFilesMeanNoQuota)
{
  tree.Write("/a/cpu.max", "300000 100000\n");
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/not/there\n", tree.Version2()), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("4:cpu:/not/there\n", tree.Mount("cgroup", "/", "/cpu", "rw,cpu")), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("", tree.Version2()), NoLimit);
  EXPECT_EQ(ComputeCgroupCpuLimit("0::/a\n", ""), NoLimit); // No cgroup mounts.
}
