!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing .EQ. for RealVector_ without values
!
! Two unallocated vectors are equal, and an unallocated vector is equal
! to itself. An unallocated vector is not equal to an allocated one,
! even when the allocated one has size zero.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: OPERATOR(.EQ.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: two unallocated vectors are equal
BLOCK
  TYPE(RealVector_) :: a, b
  CALL OK(a .EQ. b, ".EQ.: both unallocated")
END BLOCK

! Test 2: an unallocated vector is equal to itself
BLOCK
  TYPE(RealVector_) :: a
  CALL OK(a .EQ. a, ".EQ.: unallocated, reflexive")
END BLOCK

! Test 3: two vectors of size zero are equal
BLOCK
  TYPE(RealVector_) :: c, d
  ALLOCATE (c%val(0), d%val(0))
  CALL OK(c .EQ. d, ".EQ.: both of size zero")
END BLOCK

! Test 4: unallocated and size zero are not equal
BLOCK
  TYPE(RealVector_) :: a, c
  ALLOCATE (c%val(0))
  CALL OK(.NOT. (a .EQ. c), ".EQ.: unallocated and size zero")
  CALL OK(.NOT. (c .EQ. a), ".EQ.: size zero and unallocated")
END BLOCK

! Test 5: unallocated and allocated with data are not equal
BLOCK
  TYPE(RealVector_) :: a, c
  c%val = [1.0_DFP]
  CALL OK(.NOT. (a .EQ. c), ".EQ.: unallocated and allocated")
END BLOCK

END PROGRAM main
