# This program is a part of EASIFEM library Expandable And Scalable
# Infrastructure for Finite Element Methods htttps://www.easifem.com Vikas
# Sharma, Ph.D., vickysharma0812@gmail.com
#
# This program is free software: you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation, either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program.  If not, see <https: //www.gnu.org/licenses/>
#

cmake_minimum_required(VERSION 3.28.0 FATAL_ERROR)

set(PROJECT_NAME "easifemBase")
project(${PROJECT_NAME})

enable_language(C Fortran CXX)

set(VERSION_MAJOR "26")
set(VERSION_MINOR "12")
set(VERSION_BugFix "8")

set(PROJECT_VERSION ${VERSION_MAJOR}.${VERSION_MINOR}.${VERSION_BugFix})

set(CMAKE_PROJECT_DESCRIPTION
    "${PROJECT_NAME} is  part of EASIFEM platform.
    EASIFEM: Expandable and Scalable Infrastructure for Finite Element Methods.
    ")

set(CMAKE_PROJECT_HOMEPAGE_URL "https://www.easifem.com")

set(TARGETS_EXPORT_NAME "${PROJECT_NAME}Targets")

set(namespace "${PROJECT_NAME}")

include(CMakePrintHelpers)
include(FortranCInterface)

FortranCInterface_VERIFY()

list(APPEND TARGET_COMPILE_DEF "-DUSE_CMAKE")

# find my cmake modules here...
list(APPEND CMAKE_MODULE_PATH ${CMAKE_CURRENT_SOURCE_DIR}/cmake/Modules)

# check error
if(" ${CMAKE_CURRENT_SOURCE_DIR}" STREQUAL " ${CMAKE_CURRENT_BINARY_DIR}")
  message(
    FATAL_ERROR
      "[ERROR] :: Build directory and Source directory cannot be same.")
endif()

# make directories

include(GNUInstallDirs)

set(CMAKE_Fortran_MODULE_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_INCLUDEDIR})

set(CMAKE_LIBRARY_OUTPUT_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_LIBDIR})

set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_LIBDIR})

set(CMAKE_RUNTIME_OUTPUT_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_BINDIR})

set(INSTALL_LIBDIR
    ${CMAKE_INSTALL_LIBDIR}
    CACHE PATH "Installation location of lib")

set(INSTALL_INCLUDEDIR
    ${CMAKE_INSTALL_INCLUDEDIR}
    CACHE PATH "Installation location of module files")

set(INSTALL_BINDIR
    ${CMAKE_INSTALL_BINDIR}
    CACHE PATH "Installation location of binary files")

if(WIN32 AND NOT CYGWIN)
  set(DEF_INSTALL_CMAKEDIR CMake)
else()
  set(DEF_INSTALL_CMAKEDIR share/cmake/${PROJECT_NAME})
endif()

set(INSTALL_CMAKEDIR
    ${DEF_INSTALL_CMAKEDIR}
    CACHE PATH "Installation directory for CMake files")

foreach(p LIB BIN INCLUDE CMAKE)
  file(TO_NATIVE_PATH ${CMAKE_INSTALL_PREFIX}/${INSTALL_${p}DIR} _path)
  message(STATUS "Installing ${p} componenets to ${_path}")
endforeach()

option(BUILD_SHARED_LIBS "Build shared library" ON)

if(BUILD_SHARED_LIBS)
  message(STATUS "${PROJECT_NAME} will be built as a shared library.")
  add_library(${PROJECT_NAME} SHARED "")
  set_property(TARGET ${PROJECT_NAME} PROPERTY POSITION_INDEPENDENT_CODE TRUE)
else()
  message(STATUS "${PROJECT_NAME} will be built as a static library.")
  add_library(${PROJECT_NAME} STATIC "")
endif()

# include(${PROJECT_SOURCE_DIR}/cmake/Compiler.cmake)

message(
  STATUS
    "[INFO] :: Is the Fortran compiler loaded? ${CMAKE_Fortran_COMPILER_LOADED}"
)

if(CMAKE_Fortran_COMPILER_LOADED)
  message(STATUS "[INFO] :: Fortran compiler: ${CMAKE_Fortran_COMPILER_ID}")
  message(
    STATUS
      "[INFO] :: Fortran compiler version is: ${CMAKE_Fortran_COMPILER_VERSION}"
  )
endif()

if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE
      Release
      CACHE STRING "Build type" FORCE)
endif()

if(${CMAKE_Fortran_COMPILER_ID} STREQUAL "GNU" OR Fortran_COMPILER_NAME MATCHES
                                                  "gfortran*")
  list(
    APPEND
    FORTRAN_FLAGS
    "-ffree-form"
    "-ffree-line-length-none"
    "-std=f2018"
    "-fimplicit-none"
    "-fno-range-check")

  list(APPEND FORTRAN_FLAGS_RELEASE "-O3")

  if(APPLE)
    list(
      APPEND
      FORTRAN_FLAGS_DEBUG
      "-fbounds-check"
      "-g"
      "-fbacktrace"
      "-Wextra"
      "-Wall"
      # "-fprofile-arcs"
      "-ftest-coverage"
      "-Wimplicit-interface")
  else()
    list(
      APPEND
      FORTRAN_FLAGS_DEBUG
      "-fbounds-check"
      "-g"
      "-fbacktrace"
      "-Wextra"
      "-Wall"
      # "-fprofile-arcs"
      "-ftest-coverage"
      "-Wimplicit-interface")
  endif()
elseif(${CMAKE_Fortran_COMPILER_ID} STREQUAL "Intel" OR Fortran_COMPILER_NAME
                                                        MATCHES "ifort*")
  list(APPEND FORTRAN_FLAGS "-r8" "-W1")
  list(APPEND FORTRAN_FLAGS_RELEASE "-O3")
  list(
    APPEND
    FORTRAN_FLAGS_DEBUG
    "-O0"
    "-traceback"
    "-g"
    "-debug all"
    "-check all"
    "-ftrapuv"
    "-warn"
    "nointerfaces")
elseif(${CMAKE_Fortran_COMPILER_ID} STREQUAL "XL" OR Fortran_COMPILER_NAME
                                                     MATCHES "xlf*")
  list(APPEND FORTRAN_FLAGS "-q64" "-qrealsize=8" "-qsuffix=f=f90:cpp=f90")
  list(APPEND FORTRAN_FLAGS_RELEASE "-O3" "-qstrict")
  list(APPEND FORTRAN_FLAGS_DEBUG "-O0" "-g" "-qfullpath" "-qkeepparm")
else()
  message(ERROR "[ERROR] :: No optimized Fortran compiler flags are known")
endif()

cmake_print_variables(FORTRAN_FLAGS)
cmake_print_variables(FORTRAN_FLAGS_RELEASE)
cmake_print_variables(FORTRAN_FLAGS_DEBUG)

target_compile_options(
  ${PROJECT_NAME}
  PRIVATE ${TARGET_COMPILE_OPT} ${FORTRAN_FLAGS}
          "$<$<CONFIG:Debug>:${FORTRAN_FLAGS_DEBUG}>"
          "$<$<CONFIG:Release>:${FORTRAN_FLAGS_RELEASE}>")

target_include_directories(
  ${PROJECT_NAME} PUBLIC $<BUILD_INTERFACE:${CMAKE_Fortran_MODULE_DIRECTORY}>
                         $<INSTALL_INTERFACE:${INSTALL_INCLUDEDIR}>
  # "${EASIFEM_EXTPKGS}/include"
)

# target properties
set_target_properties(
  ${PROJECT_NAME}
  PROPERTIES POSITION_INDEPENDENT_CODE 1
             SOVERSION ${VERSION_MAJOR}
             OUTPUT_NAME ${PROJECT_NAME}
             LIBRARY_OUTPUT_DIRECTORY ${CMAKE_LIBRARY_OUTPUT_DIRECTORY}
             ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_LIBRARY_OUTPUT_DIRECTORY}
             RUNTIME_OUTPUT_DIRECTORY ${CMAKE_RUNTIME_OUTPUT_DIRECTORY}
             MACOSX_RPATH ON
             WINDOWS_EXPORT_ALL_SYMBOLS ON)

# some options for easifem
option(USE_REAL32 OFF)
option(USE_REAL64 ON)

if(USE_REAL32)
  list(APPEND TARGET_COMPILE_DEF "-DUSE_Real32")
endif()

if(USE_REAL64)
  list(APPEND TARGET_COMPILE_DEF "-DUSE_Real64")
endif()

option(USE_INT32 ON)
if(USE_INT32)
  list(APPEND TARGET_COMPILE_DEF "-DUSE_Int32")
endif()

option(USE_INT64 OFF)
if(USE_INT64)
  list(APPEND TARGET_COMPILE_DEF "-DUSE_Int64")
endif()

list(APPEND TARGET_COMPILE_DEF "-D${CMAKE_HOST_SYSTEM_NAME}_SYSTEM")

# DEFINE DEBUG
if(${CMAKE_BUILD_TYPE} STREQUAL "Debug")
  list(APPEND TARGET_COMPILE_DEF "-DDEBUG_VER")
endif()

option(USE_COLORDISP ON)
if(USE_COLORDISP)
  list(APPEND TARGET_COMPILE_DEF "-DCOLOR_DISP")
endif()

# MAX_PHYSICAL_VARS are used in DOF and TypeDOFOpt in BaseType.F90 Generally we
# do not work with a lot of physical variables So I have kept it 16. We can set
# it to lower value like 8, 16, 32, 64 too
set(MAX_PHYSICAL_VARS
    16
    CACHE STRING "Maximum number of physical variables allowed")
list(APPEND TARGET_COMPILE_DEF "MAX_PHYSICAL_VARS=${MAX_PHYSICAL_VARS}")

# MAX_SPACE_COMPO are used in DOF and TypeDOFOpt in BaseType.F90. This variable
# denotes the maximum number of space components in the simulation I have kept
# it to 3. You can set it to any valye you want.
set(MAX_SPACE_COMPO
    3
    CACHE STRING "Maximum number of space components in a variables")
list(APPEND TARGET_COMPILE_DEF "MAX_SPACE_COMPO=${MAX_SPACE_COMPO}")

# MAX_TIME_COMPO are used in DOF and TypeDOFOpt in BaseType.F90. This variable
# denotes the maximum number of TIME components in the simulation I have kept it
# to 20. You can set it to any valye you want.
set(MAX_TIME_COMPO
    20
    CACHE STRING "Maximum number of TIME components in a variables")
list(APPEND TARGET_COMPILE_DEF "MAX_TIME_COMPO=${MAX_TIME_COMPO}")

# REFELEM_MAX_FACES are used in TypeRefelemOpt in BaseType.F90. This variable
# denotes the maximum number of FACES the reference element. It is equal to 6
# for Hexahedral element. You do not need to chagne it. But in case you want to
# change it, specify the value here.
set(REFELEM_MAX_FACES
    6
    CACHE STRING "Maximum number of FACES in a reference element")
list(APPEND TARGET_COMPILE_DEF "REFELEM_MAX_FACES=${REFELEM_MAX_FACES}")

# REFELEM_MAX_EDGES are used in TypeRefelemOpt in BaseType.F90. This variable
# denotes the maximum number of EDGES the reference element. It is equal to 12
# for Hexahedral element. You do not need to chagne it. But in case you want to
# change it, specify the value here.
set(REFELEM_MAX_EDGES
    12
    CACHE STRING "Maximum number of EDGES in a reference element")
list(APPEND TARGET_COMPILE_DEF "REFELEM_MAX_EDGES=${REFELEM_MAX_EDGES}")

# REFELEM_MAX_POINTS are used in TypeRefelemOpt in BaseType.F90. This variable
# denotes the maximum number of POINTS in the reference element. It is equal to
# 8 for Hexahedral element. You do not need to chagne it. But in case you want
# to change it, specify the value here.
set(REFELEM_MAX_POINTS
    8
    CACHE STRING "Maximum number of POINTS in a reference element")
list(APPEND TARGET_COMPILE_DEF "REFELEM_MAX_POINTS=${REFELEM_MAX_POINTS}")

# REFELEM_MAX_LINE_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for line element used in the
# mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is linear.

set(REFELEM_MAX_LINE_ORDER
    2
    CACHE STRING "Maximum order of LINE element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_LINE_ORDER=${REFELEM_MAX_LINE_ORDER}")

# REFELEM_MAX_TRIANGLE_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for TRIANGLE element used in the
# mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is TRIANGLEar.

set(REFELEM_MAX_TRIANGLE_ORDER
    2
    CACHE STRING "Maximum order of TRIANGLE element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_TRIANGLE_ORDER=${REFELEM_MAX_TRIANGLE_ORDER}")

# REFELEM_MAX_QUADRANGLE_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for QUADRANGLE element used in
# the mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is QUADRANGLEar.

set(REFELEM_MAX_QUADRANGLE_ORDER
    2
    CACHE STRING "Maximum order of QUADRANGLE element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_QUADRANGLE_ORDER=${REFELEM_MAX_QUADRANGLE_ORDER}")

# REFELEM_MAX_TETRAHEDRON_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for TETRAHEDRON element used in
# the mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is TETRAHEDRONar.

set(REFELEM_MAX_TETRAHEDRON_ORDER
    2
    CACHE STRING "Maximum order of TETRAHEDRON element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_TETRAHEDRON_ORDER=${REFELEM_MAX_TETRAHEDRON_ORDER}")

# REFELEM_MAX_HEXAHEDRON_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for HEXAHEDRON element used in
# the mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is HEXAHEDRONar.

set(REFELEM_MAX_HEXAHEDRON_ORDER
    2
    CACHE STRING "Maximum order of HEXAHEDRON element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_HEXAHEDRON_ORDER=${REFELEM_MAX_HEXAHEDRON_ORDER}")

# REFELEM_MAX_PRISM_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for PRISM element used in the
# mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is PRISMar.

set(REFELEM_MAX_PRISM_ORDER
    2
    CACHE STRING "Maximum order of PRISM element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_PRISM_ORDER=${REFELEM_MAX_PRISM_ORDER}")

# REFELEM_MAX_PYRAMID_ORDER are used in TypeRefelemOpt in BaseType.F90. This
# variable denotes the maximum number of orders for PYRAMID element used in the
# mesh. This value depends on the Mesh generator used. I have kept it to 2.
# Please note that it has nothing to do with the order of interpolation . You
# can still use any order of interpolation even if the mesh is PYRAMIDar.

set(REFELEM_MAX_PYRAMID_ORDER
    2
    CACHE STRING "Maximum order of PYRAMID element in mesh")
list(APPEND TARGET_COMPILE_DEF
     "REFELEM_MAX_PYRAMID_ORDER=${REFELEM_MAX_PYRAMID_ORDER}")

# include(${PROJECT_SOURCE_DIR}/cmake/install.cmake) Installation
install(
  DIRECTORY ${CMAKE_Fortran_MODULE_DIRECTORY}
  DESTINATION "./"
  COMPONENT "${PROJECT_NAME}")

# The licenses must go with the binary library
install(
  FILES "${PROJECT_SOURCE_DIR}/LICENSE" "${PROJECT_SOURCE_DIR}/LICENSE.gpl3.md"
  DESTINATION "share/licenses/${PROJECT_NAME}"
  COMPONENT "${PROJECT_NAME}")

install(
  FILES "${PROJECT_SOURCE_DIR}/src/modules/Arnoldi/LICENSE"
  DESTINATION "share/licenses/${PROJECT_NAME}"
  RENAME "LICENSE.arpack"
  COMPONENT "${PROJECT_NAME}")

install(
  EXPORT ${TARGETS_EXPORT_NAME}
  FILE "${TARGETS_EXPORT_NAME}.cmake"
  NAMESPACE ${namespace}::
  DESTINATION ${INSTALL_CMAKEDIR}
  COMPONENT "${PROJECT_NAME}")

include(CMakePackageConfigHelpers)

write_basic_package_version_file(
  "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake"
  VERSION "${PROJECT_VERSION}"
  COMPATIBILITY AnyNewerVersion)

configure_package_config_file(
  ${CMAKE_CURRENT_SOURCE_DIR}/cmake/Config.cmake.in
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
  INSTALL_DESTINATION ${INSTALL_CMAKEDIR}
  PATH_VARS INSTALL_INCLUDEDIR)

install(
  FILES "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake"
        "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake"
  DESTINATION ${INSTALL_CMAKEDIR}
  COMPONENT "${PROJECT_NAME}-dev")

# Find external dependency of the project FIXME:
if(NOT CMAKE_PREFIX_PATH)
  list(APPEND CMAKE_PREFIX_PATH "$ENV{EASIFEM_EXTPKGS}")
endif()

include(${PROJECT_SOURCE_DIR}/cmake/addRaylib.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addOpenBLAS.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addLapack95.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addToml.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addOpenMP.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addSuperLU.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addLIS.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addMetis.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addARPACK.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addPLPLOT.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addFFTW.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addGTKFortran.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addLua.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addGmsh.cmake)
include(${PROJECT_SOURCE_DIR}/cmake/addHDF5.cmake)

# Add source files
include(src/modules/CMakeLists.txt)
include(src/submodules/CMakeLists.txt)

# this should be in the end.
target_compile_definitions(${PROJECT_NAME} PUBLIC ${TARGET_COMPILE_DEF})
message(STATUS "[INFO] :: Compiler definition : ${TARGET_COMPILE_DEF}")

install(
  TARGETS ${PROJECT_NAME} ${C_PROJECTS}
  EXPORT ${TARGETS_EXPORT_NAME}
  COMPONENT "${PROJECT_NAME}"
  ARCHIVE DESTINATION ${INSTALL_LIBDIR}
  RUNTIME DESTINATION ${INSTALL_BINDIR}
  LIBRARY DESTINATION ${INSTALL_LIBDIR})

include(${PROJECT_SOURCE_DIR}/cmake/packaging.cmake)
