!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Compact for unallocated arrays and lower bounds
!
! An unallocated Val does not change. For an array with lower bound
! other than 1, the first row entries are kept and the result has
! lower bound 1.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Compact
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: unallocated real array stays unallocated
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL Compact(val, 2_I4B)
  CALL OK(.NOT. ALLOCATED(val), "Compact real: unallocated")
END BLOCK

! Test 2: unallocated integer array stays unallocated
BLOCK
  INTEGER(I4B), ALLOCATABLE :: val(:)
  CALL Compact(val, 2_I4B)
  CALL OK(.NOT. ALLOCATED(val), "Compact int: unallocated")
END BLOCK

! Test 3: real array with lower bound 0
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (val(0:3))
  val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL Compact(val, 2_I4B)
  CALL OK(SIZE(val) .EQ. 2 .AND. LBOUND(val, 1) .EQ. 1, &
          "Compact real: lower bound 0, shape")
  CALL OK(ALL(val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Compact real: lower bound 0, values")
END BLOCK

END PROGRAM main
