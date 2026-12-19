cmake_minimum_required(VERSION 3.14)

project(example_sort LANGUAGES Fortran)

if(NOT TARGET mergesort)
    find_package(fortran_mergesort REQUIRED)
endif()

if(BUILD_TESTING)
    add_executable(test_sort test_sort.F90)
    target_link_libraries(test_sort PRIVATE mergesort)
    add_test(NAME test_sort COMMAND test_sort)
    if(MERGESORT_USE_OPENMP)
        foreach(nthreads 1 2 4 24)
            add_test(NAME test_sort_omp${nthreads} COMMAND test_sort)
            set_tests_properties(test_sort_omp${nthreads} PROPERTIES ENVIRONMENT OMP_NUM_THREADS=${nthreads})
        endforeach()
    endif()
endif()

if(BUILD_EXAMPLES)
    add_executable(example_sort ../example/main.F90)
    target_link_libraries(example_sort PRIVATE mergesort)
endif()
