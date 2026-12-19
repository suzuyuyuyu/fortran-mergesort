<h1 align='center'> Fortran Merge Sort </h1>

A Fortran library that implements the merge sort.

## Usage
### 1. Clone this repository.

```bash
git clone https://github.com/suzuyuyuyu/fortran-mergesort.git
```

### 2. Compile the library.

```bash
cd fortran-mergesort
make
```
You can change the compiler, optimization flags, and so on in the `Makefile`.

| Flag | Default Value |
|--- | --- |
| `FC` | `ifx` |
| `FFLAGS` | `-O3` |
| `AR` | `llvm-ar rcs` |
| `OMP` | `0` (`1`: sort large arrays in parallel with OpenMP) |
| `LIB_OUT_DIR` | `lib` |
| `INC_OUT_DIR` | `include` |

e.g.,
```bash
make FC=gfortran FFLAGS='-O0 -g -Wall -Wextra'
make FC=gfortran AR='ar rcs' OMP=1      # OpenMP; link your program with -fopenmp (ifx: -qopenmp)
```

Run the correctness test (with `OMP=1` it runs on 1, 2, 4 and 24 threads):
```bash
make test
```

#### Or with CMake

Presets: `gfortran-release`, `gfortran-debug` (checks, builds the example), `ifx-release`.
```bash
cmake --preset gfortran-release                         # add -DMERGESORT_USE_OPENMP=ON for OpenMP (default OFF)
cmake --build --preset gfortran-release
ctest --test-dir build/gfortran-release                 # with OpenMP also on 1, 2, 4 and 24 threads
cmake --install build/gfortran-release --prefix ~/.local/opt/gnu/fortran-mergesort-0.2.0
```
In another CMake project (the OpenMP dependency is carried by the target):
```cmake
find_package(fortran_mergesort REQUIRED)   # set CMAKE_PREFIX_PATH to the install prefix
target_link_libraries(my_app PRIVATE fortran_mergesort::mergesort)
```

### 3. Link the library and module in your Fortran code.

```fortran
program main
    use merge_sort_mod
    implicit none
    ⋮
    call sort(array)
    ! or
    call sort(array, history, reverse=.true.)   ! descending; equal values keep their input order
    ! or
    call sort(array_2d) ! 2d array, e.g., [ [2, 3, 1], [1, 2, 3] ] -> [ [1, 2, 3], [3, 2, 1] ]
    ! or
    call sort(array_2d, history, aref, reverse) ! aref: array reference line
    
    call reverse(array)

    call rearrange(array, history) ! rearrange array based on history after sorting other arrays
```

To find more details, see the sample code in the `examples` directory.
