!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing COPY with vectors of RealVector_
!
! COPY(Y, X) with X(:) and Y(:) copies entry by entry. COPY(Y, X) with
! a scalar Y joins all entries of X(:) into one RealVector_.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: COPY
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: vector of RealVector_ into an unallocated vector
BLOCK
  TYPE(RealVector_) :: x(2)
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  x(1) = RealVector([1.0_DFP, 2.0_DFP])
  x(2) = RealVector([3.0_DFP])
  CALL COPY(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "COPY: vector, size")
  CALL OK(ALL(y(1)%val .EQ. [1.0_DFP, 2.0_DFP]), "COPY: vector, entry 1")
  CALL OK(ALL(y(2)%val .EQ. [3.0_DFP]), "COPY: vector, entry 2")
END BLOCK

! Test 2: vector into an allocated vector of another size
BLOCK
  TYPE(RealVector_) :: x(1)
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  ALLOCATE (y(3))
  x(1) = RealVector([5.0_DFP])
  CALL COPY(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 1, "COPY: vector, resized")
  CALL OK(ALL(y(1)%val .EQ. [5.0_DFP]), "COPY: vector, resized value")
END BLOCK

! Test 3: vector of RealVector_ joined into one RealVector_
BLOCK
  TYPE(RealVector_) :: x(3)
  TYPE(RealVector_) :: y
  x(1) = RealVector([1.0_DFP, 2.0_DFP])
  x(2) = RealVector([3.0_DFP])
  x(3) = RealVector([4.0_DFP, 5.0_DFP])
  CALL COPY(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 5, "COPY: join, size")
  CALL OK(ALL(y%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                          5.0_DFP]), "COPY: join, values")
END BLOCK

END PROGRAM main
