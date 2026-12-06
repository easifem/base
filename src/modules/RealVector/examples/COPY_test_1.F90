!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing COPY between RealVector_ and Fortran arrays
!
! COPY(Y, X) makes Y a copy of X. Y is reallocated to the size of X.
! When Y and X are RealVector_, Y takes the total dimension of X.
! When X is a Fortran array, the total dimension of Y is set to 1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: COPY
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: RealVector
USE RealVector_Method, ONLY: SetTotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: RealVector_ into a larger RealVector_
BLOCK
  TYPE(RealVector_) :: x, y
  x = RealVector([1.0_DFP, 2.0_DFP, 3.0_DFP])
  y = RealVector([9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP])
  CALL SetTotalDimension(y, 3_I4B)
  CALL COPY(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 3, "COPY: RealVector_, size")
  CALL OK(ALL(y%val .EQ. x%val), "COPY: RealVector_, values")
  CALL OK(GetTotalDimension(y) .EQ. 1, "COPY: RealVector_, tDimension")
END BLOCK

! Test 2: Fortran array into an unallocated RealVector_
BLOCK
  TYPE(RealVector_) :: y
  CALL COPY(Y=y, X=[4.0_DFP, 5.0_DFP])
  CALL OK(SIZE(y%val) .EQ. 2, "COPY: array into RealVector_, size")
  CALL OK(ALL(y%val .EQ. [4.0_DFP, 5.0_DFP]), &
          "COPY: array into RealVector_, values")
END BLOCK

! Test 3: RealVector_ into an unallocated Fortran array
BLOCK
  TYPE(RealVector_) :: x
  REAL(DFP), ALLOCATABLE :: y(:)
  x = RealVector([6.0_DFP, 7.0_DFP, 8.0_DFP])
  CALL COPY(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 3, "COPY: RealVector_ into array, size")
  CALL OK(ALL(y .EQ. x%val), "COPY: RealVector_ into array, values")
END BLOCK

! Test 4: empty RealVector_ gives an empty RealVector_
BLOCK
  TYPE(RealVector_) :: x, y
  REAL(DFP) :: none(0)
  x = RealVector(none)
  y = RealVector([1.0_DFP])
  CALL COPY(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 0, "COPY: empty RealVector_")
END BLOCK

END PROGRAM main
