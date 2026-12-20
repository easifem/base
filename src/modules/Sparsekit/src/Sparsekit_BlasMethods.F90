!> author: Y. Saad
! date: 2026-12-20
! summary: Interfaces of the BLAS routines that the library calls
!
! The code is in the BLAS library. The module `Sparsekit` does not export
! these interfaces.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_BlasMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: daxpy
PUBLIC :: dcopy
PUBLIC :: ddot
PUBLIC :: dnrm2

INTERFACE
  FUNCTION ddot(n, dx, incx, dy, incy)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx, incy
    REAL(DFP), INTENT(IN) :: dx(*), dy(*)
    REAL(DFP) :: ddot
  END FUNCTION ddot
  FUNCTION dnrm2(n, x, incx)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx
    REAL(DFP), INTENT(IN) :: x(*)
    REAL(DFP) :: dnrm2
  END FUNCTION dnrm2
  SUBROUTINE daxpy(n, da, dx, incx, dy, incy)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx, incy
    REAL(DFP), INTENT(IN) :: da, dx(*)
    REAL(DFP), INTENT(INOUT) :: dy(*)
  END SUBROUTINE daxpy
  SUBROUTINE dcopy(n, dx, incx, dy, incy)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx, incy
    REAL(DFP), INTENT(IN) :: dx(*)
    REAL(DFP), INTENT(INOUT) :: dy(*)
  END SUBROUTINE dcopy
END INTERFACE

END MODULE Sparsekit_BlasMethods
