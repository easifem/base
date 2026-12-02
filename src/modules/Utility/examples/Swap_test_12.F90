!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Swap of real and complex matrices of different shapes

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: real matrices, the common block is (2, 2)
BLOCK
  REAL(DFP) :: a(2, 3), b(3, 2)
  a = 1.0_DFP
  b = 2.0_DFP
  CALL Swap(a, b)
  CALL OK(ALL(ABS(a(1:2, 1:2) - 2.0_DFP) .LT. tol), "real: block of a")
  CALL OK(ALL(ABS(a(:, 3) - 1.0_DFP) .LT. tol), "real: a(:, 3)")
  CALL OK(ALL(ABS(b(1:2, 1:2) - 1.0_DFP) .LT. tol), "real: block of b")
  CALL OK(ALL(ABS(b(3, :) - 2.0_DFP) .LT. tol), "real: b(3, :)")
END BLOCK

! Test 2: complex matrices, the common block is (1, 2)
BLOCK
  COMPLEX(DFPC) :: a(1, 3), b(2, 2)
  COMPLEX(DFPC), PARAMETER :: za = (1.0_DFP, 2.0_DFP)
  COMPLEX(DFPC), PARAMETER :: zb = (-3.0_DFP, 4.0_DFP)
  a = za
  b = zb
  CALL Swap(a, b)
  CALL OK(ALL(ABS(a(1, 1:2) - zb) .LT. tol), "complex: block of a")
  CALL OK(ABS(a(1, 3) - za) .LT. tol, "complex: a(1, 3)")
  CALL OK(ALL(ABS(b(1, :) - za) .LT. tol), "complex: block of b")
  CALL OK(ALL(ABS(b(2, :) - zb) .LT. tol), "complex: b(2, :)")
END BLOCK

! Test 3: a matrix with no rows leaves the other one unchanged
BLOCK
  INTEGER(I4B) :: a(0, 2), b(2, 2)
  b = 5_I4B
  CALL Swap(a, b)
  CALL OK(ALL(b .EQ. 5_I4B), "empty matrix")
END BLOCK

END PROGRAM main
