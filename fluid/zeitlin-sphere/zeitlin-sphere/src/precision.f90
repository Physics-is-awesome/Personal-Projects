!> Central precision definitions.  Change `wp` here (and the BLAS/LAPACK
!> prefixes in matrix_operations.f90 / discrete_laplacian.f90) to change precision.
module precision
  use, intrinsic :: iso_fortran_env, only: real64, int64, int32
  implicit none
  private
  integer, parameter, public :: wp  = real64   !< working precision (IEEE binary64)
  integer, parameter, public :: i8  = int64
  integer, parameter, public :: i4  = int32
end module precision
