cmake_minimum_required(VERSION 3.20)
project(Star)

set(_cpack_bin_pkg "${CPACK_PACKAGE_NAME}-${CPACK_PACKAGE_VERSION}-${CPACK_SYSTEM_NAME}")
set(_cpack_src_pkg "${CPACK_SOURCE_PACKAGE_FILE_NAME}")
include(CPack)
include(InstallRequiredSystemLibraries)

set(PROJECT_VERSION_MAJOR 1)
set(PROJECT_VERSION_MINOR 0)

set(version "${PROJECT_VERSION_MAJOR}.${PROJECT_VERSION_MINOR}")

add_subdirectory("src")
add_subdirectory("Docs")

set(CPACK_PACKAGE_NAME "star")
set(CPACK_PACKAGE_VENDOR "Francis G. McCabe")
set(CPACK_PACKAGE_VERSION_MAJOR ${PROJECT_VERSION_MAJOR})
set(CPACK_PACKAGE_VERSION_MINOR ${PROJECT_VERSION_MINOR})

add_custom_target(dist
  COMMAND cpack --C Release)

set(_cpack_clean_files "${CMAKE_BINARY_DIR}/_CPack_Packages")
foreach(_ext sh tar.gz tar.bz2 tar.xz tar.Z zip dmg pkg deb rpm)
  list(APPEND _cpack_clean_files
    "${CMAKE_BINARY_DIR}/${_cpack_bin_pkg}.${_ext}"
    "${CMAKE_BINARY_DIR}/${_cpack_src_pkg}.${_ext}")
endforeach()
set_property(DIRECTORY APPEND PROPERTY ADDITIONAL_CLEAN_FILES ${_cpack_clean_files})


