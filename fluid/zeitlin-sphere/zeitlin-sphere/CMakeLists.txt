cmake_minimum_required(VERSION 3.16)
project(zeitlin_sphere LANGUAGES Fortran)

# Zeitlin su(N) model of 2D Euler flow on the sphere -- fixed-step isospectral Lie-Poisson integrator.
# Dependencies: Fortran 2008 compiler, BLAS, LAPACK; optional: HDF5 with Fortran bindings.
#   cmake -S . -B build-cmake [-DZEITLIN_USE_HDF5=OFF]  &&  cmake --build build-cmake  &&  ctest --test-dir build-cmake

option(ZEITLIN_USE_HDF5 "Write snapshots/fields as HDF5 when the Fortran bindings are found" ON)
set(CMAKE_Fortran_MODULE_DIRECTORY ${CMAKE_BINARY_DIR}/modules)

find_package(BLAS REQUIRED)
find_package(LAPACK REQUIRED)

set(ZEITLIN_SOURCES  # topological (dependency) order
  precision constants timing lie_algebra matrix_operations spherical_harmonics zeitlin_basis
  discrete_laplacian zeitlin_model hamiltonian casimirs integrator_types isospectral_integrator
  rk4_reference configuration step_controller initial_conditions field_reconstruction diagnostics simulation error_analysis)
list(TRANSFORM ZEITLIN_SOURCES PREPEND ${CMAKE_SOURCE_DIR}/src/)
list(TRANSFORM ZEITLIN_SOURCES APPEND .f90)
add_library(zeitlin STATIC ${ZEITLIN_SOURCES} src/data_output.F90)

set(_have_hdf5 OFF)
if(ZEITLIN_USE_HDF5)
  find_package(HDF5 COMPONENTS Fortran)
  if(HDF5_FOUND AND HDF5_Fortran_FOUND)
    # FindHDF5 does not always report the high-level (h5lt) Fortran libraries: look them up next to the others.
    set(_h5hints)
    foreach(_l IN LISTS HDF5_Fortran_LIBRARIES)
      get_filename_component(_d ${_l} DIRECTORY)
      list(APPEND _h5hints ${_d})
    endforeach()
    find_library(HDF5_HLF_LIB hdf5hl_fortran HINTS ${_h5hints} ${HDF5_Fortran_LIBRARY_DIRS})
    find_library(HDF5_HL_LIB  hdf5_hl        HINTS ${_h5hints} ${HDF5_Fortran_LIBRARY_DIRS})
    if(HDF5_HLF_LIB AND HDF5_HL_LIB)
      set(_have_hdf5 ON)
    endif()
  endif()
  if(NOT _have_hdf5)
    message(WARNING "HDF5 Fortran (+high-level) bindings not found: snapshots use the documented binary fallback.")
  endif()
endif()
if(_have_hdf5)
  target_compile_definitions(zeitlin PUBLIC ZEITLIN_HDF5)
  target_include_directories(zeitlin PUBLIC ${HDF5_Fortran_INCLUDE_DIRS} ${HDF5_INCLUDE_DIRS})
  target_link_libraries(zeitlin PUBLIC ${HDF5_HLF_LIB} ${HDF5_HL_LIB} ${HDF5_Fortran_LIBRARIES})
endif()
message(STATUS "Zeitlin snapshot format: ${_have_hdf5}  (ON = HDF5, OFF = binary fallback)")
target_compile_options(zeitlin PUBLIC -ffree-line-length-none -std=f2008 -Wall -Wextra -fimplicit-none
  $<$<CONFIG:Debug>:-fcheck=all -g -O0 -ffpe-trap=invalid,zero,overflow>
  $<$<NOT:$<CONFIG:Debug>>:-O2 -g -fcheck=all -ffpe-trap=invalid,zero,overflow>)
target_link_libraries(zeitlin PUBLIC ${LAPACK_LIBRARIES} ${BLAS_LIBRARIES})

add_executable(zeitlin_run src/main.f90)
set_target_properties(zeitlin_run PROPERTIES OUTPUT_NAME zeitlin)
target_link_libraries(zeitlin_run zeitlin)
add_executable(zeitlin_verify src/verify_main.f90)
target_link_libraries(zeitlin_verify zeitlin)

enable_testing()
add_library(test_utils STATIC tests/test_utils.f90)
target_link_libraries(test_utils zeitlin)
foreach(t basis commutator integrator invariants laplacian regression adaptive)
  add_executable(test_${t} tests/test_${t}.f90)
  target_link_libraries(test_${t} test_utils)
  # tests read config/sample.toml with a path relative to the project root
  add_test(NAME ${t} COMMAND test_${t} WORKING_DIRECTORY ${CMAKE_SOURCE_DIR})
endforeach()
add_test(NAME verification COMMAND zeitlin_verify config/verify.toml WORKING_DIRECTORY ${CMAKE_SOURCE_DIR})
