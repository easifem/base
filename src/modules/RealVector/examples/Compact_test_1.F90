!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Compact for real and integer arrays
!
! Compact(Val, row) keeps the first row entries of Val. It does
! nothing when Val has row entries or fewer.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Compact
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: real array is shrunk to row entries
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL Compact(val, 2_I4B)
  CALL OK(SIZE(val) .EQ. 2, "Compact real: size")
  CALL OK(ALL(val .EQ. [1.0_DFP, 2.0_DFP]), "Compact real: values")
END BLOCK

! Test 2: real array with fewer entries than row is not changed
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  val = [1.0_DFP, 2.0_DFP]
  CALL Compact(val, 5_I4B)
  CALL OK(SIZE(val) .EQ. 2, "Compact real: row > size, size")
  CALL OK(ALL(val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Compact real: row > size, values")
END BLOCK

! Test 3: integer array is shrunk to row entries
BLOCK
  INTEGER(I4B), ALLOCATABLE :: val(:)
  val = [7_I4B, 8_I4B, 9_I4B]
  CALL Compact(val, 1_I4B)
  CALL OK(SIZE(val) .EQ. 1, "Compact int: size")
  CALL OK(val(1) .EQ. 7, "Compact int: value")
END BLOCK

! Test 4: row = 0 gives an empty array
BLOCK
  INTEGER(I4B), ALLOCATABLE :: val(:)
  val = [7_I4B, 8_I4B]
  CALL Compact(val, 0_I4B)
  CALL OK(SIZE(val) .EQ. 0, "Compact int: row = 0")
END BLOCK

END PROGRAM main
