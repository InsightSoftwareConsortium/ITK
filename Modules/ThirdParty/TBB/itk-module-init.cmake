find_package(Threads REQUIRED) # TBB depends on Threads::Threads
include("${CMAKE_CURRENT_LIST_DIR}/itkTBBMinimumVersion.cmake")
find_package(TBB ${ITKTBB_MINIMUM_VERSION} REQUIRED CONFIG)
get_target_property(TBB_INCLUDE_DIRS TBB::tbb INTERFACE_INCLUDE_DIRECTORIES)
