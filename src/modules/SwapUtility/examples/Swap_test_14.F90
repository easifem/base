!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Swap of real and complex vectors when b is shorter than a

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK

IMPLICIT NONE

! Test 1: real vectors, b is the first part of a longer array, so that
! an access past the end of b changes b(3)
BLOCK
  REAL(DFP) :: a(3), b(3)

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = [7.0_DFP, 8.0_DFP, 9.0_DFP]
  CALL Swap(a, b(1:2))
  CALL OK(ALL(a .EQ. [7.0_DFP, 8.0_DFP, 3.0_DFP]), "real: a")
  CALL OK(ALL(b(1:2) .EQ. [1.0_DFP, 2.0_DFP]), "real: b")
  CALL OK(b(3) .EQ. 9.0_DFP, "real: entry after b is not changed")
END BLOCK

! Test 2: the same with complex vectors
BLOCK
  COMPLEX(DFPC) :: a(3), b(3), a0(3), b0(3)

  a0 = [(1.0_DFP, -1.0_DFP), (2.0_DFP, -2.0_DFP), (3.0_DFP, -3.0_DFP)]
  b0 = [(7.0_DFP, 0.5_DFP), (8.0_DFP, 0.5_DFP), (9.0_DFP, 0.5_DFP)]
  a = a0
  b = b0
  CALL Swap(a, b(1:2))
  CALL OK(ALL(a .EQ. [b0(1), b0(2), a0(3)]), "complex: a")
  CALL OK(ALL(b(1:2) .EQ. a0(1:2)), "complex: b")
  CALL OK(b(3) .EQ. b0(3), "complex: entry after b is not changed")
END BLOCK

END PROGRAM main
