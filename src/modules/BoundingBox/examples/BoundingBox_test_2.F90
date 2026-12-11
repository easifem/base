!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing BoundingBox, the box of zero points is empty

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: BoundingBox
USE BoundingBox_Method, ONLY: isEmpty
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxNSD = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: no points in 1D, 2D and 3D give zero limits
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  TYPE(BoundingBox_) :: obj
  INTEGER(I4B) :: nsd
  DO nsd = 1, maxNSD
    ALLOCATE (xij(nsd, 0))
    obj = BoundingBox(xij)
    CALL OK(obj%nsd .EQ. nsd, "BoundingBox: no points, nsd")
    CALL OK(ALL(ABS(obj%box) .LT. tol), "BoundingBox: no points, limits")
    CALL OK(ALL(ABS(obj%l) .LT. tol), "BoundingBox: no points, lengths")
    CALL OK(isEmpty(obj), "BoundingBox: no points, isEmpty")
    DEALLOCATE (xij)
  END DO
END BLOCK

END PROGRAM main
