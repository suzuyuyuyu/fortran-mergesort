cmake_minimum_required(VERSION 3.14)

project(fortran_mergesort VERSION 1.0.0 LANGUAGES Fortran)

include(GNUInstallDirs)

option(BUILD_EXAMPLES "Build example programs" OFF)
option(MERGESORT_USE_OPENMP "Sort large arrays in parallel with OpenMP" OFF)

add_library(mergesort src/merge_sort.F90)

if(MERGESORT_USE_OPENMP)
    find_package(OpenMP REQUIRED COMPONENTS Fortran)
    target_link_libraries(mergesort PUBLIC OpenMP::OpenMP_Fortran)
endif()

set_target_properties(mergesort PROPERTIES
    Fortran_MODULE_DIRECTORY ${CMAKE_BINARY_DIR}/include
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    LIBRARY_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin
)

# src/*.inc are included by merge_sort.F90
target_include_directories(mergesort
    PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR}/src
    PUBLIC
        $<BUILD_INTERFACE:${CMAKE_BINARY_DIR}/include>
        $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>
)

install(TARGETS mergesort
    EXPORT mergesortTargets
    ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
    LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
    RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
)

set(INSTALL_MODULE_DIR ${CMAKE_INSTALL_INCLUDEDIR} CACHE PATH "Installation directory for Fortran module files")

install(DIRECTORY ${CMAKE_BINARY_DIR}/include/
    DESTINATION ${INSTALL_MODULE_DIR}
)

include(CMakePackageConfigHelpers)

write_basic_package_version_file(
    "${CMAKE_CURRENT_BINARY_DIR}/fortran_mergesortConfigVersion.cmake"
    VERSION ${PROJECT_VERSION}
    COMPATIBILITY AnyNewerVersion
)

install(EXPORT mergesortTargets
    FILE fortran_mergesortTargets.cmake
    NAMESPACE fortran_mergesort::
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortran_mergesort
)

file(WRITE "${CMAKE_CURRENT_BINARY_DIR}/fortran_mergesortConfig.cmake"
    "include(CMakeFindDependencyMacro)\n"
    "if(${MERGESORT_USE_OPENMP})\n"
    "    find_dependency(OpenMP COMPONENTS Fortran)\n"
    "endif()\n"
    "include(\"\${CMAKE_CURRENT_LIST_DIR}/fortran_mergesortTargets.cmake\")\n"
    "if(NOT TARGET mergesort)\n"
    "    add_library(mergesort ALIAS fortran_mergesort::mergesort)\n"
    "endif()\n"
)

install(FILES
    "${CMAKE_CURRENT_BINARY_DIR}/fortran_mergesortConfig.cmake"
    "${CMAKE_CURRENT_BINARY_DIR}/fortran_mergesortConfigVersion.cmake"
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortran_mergesort
)

include(CTest)
if(BUILD_TESTING OR BUILD_EXAMPLES)
    add_subdirectory(tests)
endif()
