!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that COPY between RealVector_ copies the total dimension
!
! COPY(Y, X) with Y and X of type RealVector_ gives Y the total
! dimension of X. This also holds entry by entry for vectors of
! RealVector_. When X is a Fortran array, or entries are joined into
! one RealVector_, the total dimension of Y is set to 1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: COPY
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: SetTotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: RealVector_ into RealVector_ copies the total dimension
BLOCK
  TYPE(RealVector_) :: x, y
  x%val = [1.0_DFP, 2.0_DFP]
  CALL SetTotalDimension(x, 3_I4B)
  CALL COPY(Y=y, X=x)
  CALL OK(GetTotalDimension(y) .EQ. 3, "COPY: scalar, tDimension")
  CALL OK(ALL(y%val .EQ. [1.0_DFP, 2.0_DFP]), "COPY: scalar, values")
END BLOCK

! Test 2: vector of RealVector_ copies each total dimension
BLOCK
  TYPE(RealVector_) :: x(2)
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  x(1)%val = [1.0_DFP]
  x(2)%val = [2.0_DFP, 3.0_DFP]
  CALL SetTotalDimension(x(1), 2_I4B)
  CALL SetTotalDimension(x(2), 3_I4B)
  CALL COPY(Y=y, X=x)
  CALL OK(GetTotalDimension(y(1)) .EQ. 2, "COPY: vector, tDimension 1")
  CALL OK(GetTotalDimension(y(2)) .EQ. 3, "COPY: vector, tDimension 2")
END BLOCK

! Test 3: Fortran array into RealVector_ sets the total dimension to 1
BLOCK
  TYPE(RealVector_) :: y
  CALL SetTotalDimension(y, 3_I4B)
  CALL COPY(Y=y, X=[1.0_DFP, 2.0_DFP])
  CALL OK(GetTotalDimension(y) .EQ. 1, "COPY: array, tDimension")
END BLOCK

! Test 4: joining a vector of RealVector_ sets the total dimension to 1
BLOCK
  TYPE(RealVector_) :: x(2), y
  x(1)%val = [1.0_DFP]
  x(2)%val = [2.0_DFP]
  CALL SetTotalDimension(x(1), 3_I4B)
  CALL SetTotalDimension(y, 3_I4B)
  CALL COPY(Y=y, X=x)
  CALL OK(GetTotalDimension(y) .EQ. 1, "COPY: join, tDimension")
END BLOCK

END PROGRAM main
