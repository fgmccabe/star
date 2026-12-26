cmake_minimum_required(VERSION 3.20)
project(compiler)

set(STAGE1_REPO "${CMAKE_BINARY_DIR}/.temp-repo")
set(STAGE2_REPO "${CMAKE_BINARY_DIR}/.stage2-repo")
set(STAGE3_REPO "${CMAKE_BINARY_DIR}/.stage3-repo")
set(REPO_DIR "${CMAKE_BINARY_DIR}/.star-repo")

set(STAGE1_STAMP "${CMAKE_BINARY_DIR}/.stage1.stamp")
set(STAGE2_STAMP "${CMAKE_BINARY_DIR}/.stage2.stamp")
set(STAGE3_STAMP "${CMAKE_BINARY_DIR}/.stage3.stamp")
set(STAGE4_STAMP "${CMAKE_BINARY_DIR}/.stage4.stamp")

file(MAKE_DIRECTORY ${STAGE1_REPO})
file(MAKE_DIRECTORY ${STAGE2_REPO})
file(MAKE_DIRECTORY ${STAGE3_REPO})
file(MAKE_DIRECTORY ${REPO_DIR})
set_property(DIRECTORY APPEND PROPERTY ADDITIONAL_CLEAN_FILES
  "${STAGE1_REPO}" "${STAGE2_REPO}" "${STAGE3_REPO}" "${REPO_DIR}"
  "${STAGE1_STAMP}" "${STAGE2_STAMP}" "${STAGE3_STAMP}" "${STAGE4_STAMP}")

set(SBC "${CMAKE_CURRENT_BINARY_DIR}/../BootCompiler/sbc")
set(STAR "${CMAKE_BINARY_DIR}/src/Engine/star")
set(BOOTSTRAP_SCRIPT "${CMAKE_CURRENT_SOURCE_DIR}/bootstrap.sh")
set(STAR_COMPILER_FLAGS "-h2g -p1 -s1m")
set(STAR_COMPILER_FLAGS_LIST -h2g -p1 -s1m)

file(GLOB COMPILER_DEPS
  CONFIGURE_DEPENDS
  LIST_DIRECTORIES false
  "${CMAKE_CURRENT_SOURCE_DIR}/*.star"
  "${CMAKE_CURRENT_SOURCE_DIR}/catalog"
  "${CMAKE_CURRENT_SOURCE_DIR}/../Star/*.star"
  "${CMAKE_CURRENT_SOURCE_DIR}/../Star/catalog")

file(GLOB BOOT_DEPS
  CONFIGURE_DEPENDS
  LIST_DIRECTORIES false
  "${CMAKE_CURRENT_SOURCE_DIR}/../BootCompiler/*.pl")

# Stage 1: Boot compiler with sbc.
add_custom_command(OUTPUT "${STAGE1_STAMP}"
  DEPENDS ${COMPILER_DEPS} ${BOOT_DEPS} "${SBC}"
  COMMENT "Stage 1: Boot compiler with sbc into ${STAGE1_REPO}"
  WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}"
  COMMAND ${CMAKE_COMMAND} -E rm -rf "${STAGE1_REPO}"
  COMMAND ${CMAKE_COMMAND} -E make_directory "${STAGE1_REPO}"
  COMMAND "${SBC}" -w "${CMAKE_CURRENT_SOURCE_DIR}/" -r "${STAGE1_REPO}/" star.compiler
  COMMAND ${CMAKE_COMMAND} -E touch "${STAGE1_STAMP}")

# Stage 2: Compile compiler and optimizer (unoptimized) with Stage 1.
add_custom_command(OUTPUT "${STAGE2_STAMP}"
  DEPENDS ${COMPILER_DEPS} star "${STAGE1_STAMP}"
  COMMENT "Stage 2: Compile compiler + optimizer (unoptimized) into ${STAGE2_REPO}"
  COMMAND ${CMAKE_COMMAND} -E rm -rf "${STAGE2_REPO}"
  COMMAND ${CMAKE_COMMAND} -E make_directory "${STAGE2_REPO}"
  COMMAND "${STAR}" ${STAR_COMPILER_FLAGS_LIST} -r "${STAGE1_REPO}/" star.compiler -R "${STAGE2_REPO}/" -W "${CMAKE_CURRENT_SOURCE_DIR}/" star.compiler
  COMMAND "${STAR}" ${STAR_COMPILER_FLAGS_LIST} -r "${STAGE1_REPO}/" star.compiler -R "${STAGE2_REPO}/" -W "${CMAKE_CURRENT_SOURCE_DIR}/" star.opt
  COMMAND ${CMAKE_COMMAND} -E touch "${STAGE2_STAMP}")

# Stage 3: Compile and optimize compiler + optimizer with Stage 2.
add_custom_command(OUTPUT "${STAGE3_STAMP}"
  DEPENDS ${COMPILER_DEPS} star "${STAGE2_STAMP}" "${BOOTSTRAP_SCRIPT}"
  COMMENT "Stage 3: Compile and optimize compiler + optimizer into ${STAGE3_REPO}"
  COMMAND ${CMAKE_COMMAND} -E rm -rf "${STAGE3_REPO}"
  COMMAND ${CMAKE_COMMAND} -E make_directory "${STAGE3_REPO}"
  COMMAND "${STAR}" ${STAR_COMPILER_FLAGS_LIST} -r "${STAGE2_REPO}/" star.compiler -R "${STAGE3_REPO}/" -W "${CMAKE_CURRENT_SOURCE_DIR}/" star.compiler
  COMMAND "${STAR}" ${STAR_COMPILER_FLAGS_LIST} -r "${STAGE2_REPO}/" star.compiler -R "${STAGE3_REPO}/" -W "${CMAKE_CURRENT_SOURCE_DIR}/" star.opt
  COMMAND bash "${BOOTSTRAP_SCRIPT}" optimize "${STAR}" "${STAGE2_REPO}" "${STAGE3_REPO}" ${STAR_COMPILER_FLAGS_LIST}
  COMMAND ${CMAKE_COMMAND} -E touch "${STAGE3_STAMP}")

# Stage 4: Rebuild and optimize with optimized Stage 3, then verify fixed point.
add_custom_command(OUTPUT "${STAGE4_STAMP}"
  BYPRODUCTS "${REPO_DIR}/manifest"
  DEPENDS ${COMPILER_DEPS} star "${STAGE3_STAMP}" "${BOOTSTRAP_SCRIPT}"
  COMMENT "Stage 4: Rebuild and optimize compiler with optimized Stage 3 into ${REPO_DIR}"
  COMMAND ${CMAKE_COMMAND} -E rm -rf "${REPO_DIR}"
  COMMAND ${CMAKE_COMMAND} -E make_directory "${REPO_DIR}"
  COMMAND "${STAR}" ${STAR_COMPILER_FLAGS_LIST} -r "${STAGE3_REPO}/" star.compiler -R "${REPO_DIR}/" -W "${CMAKE_CURRENT_SOURCE_DIR}/" star.compiler
  COMMAND "${STAR}" ${STAR_COMPILER_FLAGS_LIST} -r "${STAGE3_REPO}/" star.compiler -R "${REPO_DIR}/" -W "${CMAKE_CURRENT_SOURCE_DIR}/" star.opt
  COMMAND bash "${BOOTSTRAP_SCRIPT}" optimize "${STAR}" "${STAGE3_REPO}" "${REPO_DIR}" ${STAR_COMPILER_FLAGS_LIST}
  COMMAND bash "${BOOTSTRAP_SCRIPT}" verify "${STAR}" "${CMAKE_CURRENT_SOURCE_DIR}" "${STAGE3_REPO}" "${REPO_DIR}" ${STAR_COMPILER_FLAGS_LIST}
  COMMAND ${CMAKE_COMMAND} -E touch "${STAGE4_STAMP}")

add_custom_target(compiler-stage2
  DEPENDS "${STAGE2_STAMP}")

add_custom_target(compiler
  DEPENDS "${STAGE4_STAMP}")

#add_dependencies(compiler star.memnonics star.operators star.escapes star.intrinsics)

set(INSTALLED_STAR ${CMAKE_INSTALL_PREFIX}/bin/star)
set(INSTALLED_STAR_SHARE ${CMAKE_INSTALL_PREFIX}/share/star)
set(INSTALLED_STAR_REPO ${INSTALLED_STAR_SHARE}/.star-repo)
set(COMPILER_REPOSITORY ${REPO_DIR})

configure_file(${CMAKE_CURRENT_SOURCE_DIR}/sc.in ${CMAKE_BINARY_DIR}${CMAKE_FILES_DIRECTORY}/sc @ONLY)
file(COPY ${CMAKE_BINARY_DIR}${CMAKE_FILES_DIRECTORY}/sc
  DESTINATION ${CMAKE_CURRENT_BINARY_DIR}
  FILE_PERMISSIONS OWNER_READ OWNER_EXECUTE GROUP_READ
  GROUP_EXECUTE WORLD_READ WORLD_EXECUTE)

configure_file(${CMAKE_CURRENT_SOURCE_DIR}/so.in ${CMAKE_BINARY_DIR}${CMAKE_FILES_DIRECTORY}/so @ONLY)
file(COPY ${CMAKE_BINARY_DIR}${CMAKE_FILES_DIRECTORY}/so
  DESTINATION ${CMAKE_CURRENT_BINARY_DIR}
  FILE_PERMISSIONS OWNER_READ OWNER_EXECUTE GROUP_READ
  GROUP_EXECUTE WORLD_READ WORLD_EXECUTE)

add_custom_target(sc)

install(PROGRAMS ${CMAKE_BINARY_DIR}${CMAKE_FILES_DIRECTORY}/sc ${CMAKE_BINARY_DIR}${CMAKE_FILES_DIRECTORY}/so DESTINATION bin)
install(DIRECTORY ${CMAKE_BINARY_DIR}/.star-repo DESTINATION share/star)
