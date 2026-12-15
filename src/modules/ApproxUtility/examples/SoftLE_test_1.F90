!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing SOFTLE, SOFTLT, SOFTGE and SOFTGT

PROGRAM main
USE ApproxUtility, ONLY: SOFTGE
USE ApproxUtility, ONLY: SOFTGT
USE ApproxUtility, ONLY: SOFTLE
USE ApproxUtility, ONLY: SOFTLT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! All values below are exact in binary, so the bounds are exact too.
REAL(DFP), PARAMETER :: one = 1.0_DFP
REAL(DFP), PARAMETER :: tol = 0.5_DFP

! Test 1: SOFTLE is true for a <= b + tol
BLOCK
  CALL OK(SOFTLE(0.0_DFP, one, tol), "SOFTLE: smaller value")
  CALL OK(SOFTLE(1.5_DFP, one, tol), "SOFTLE: on the upper bound")
  CALL OK(.NOT. SOFTLE(1.75_DFP, one, tol), "SOFTLE: above the bound")
END BLOCK

! Test 2: SOFTLT is true for a < b - tol
BLOCK
  CALL OK(SOFTLT(0.25_DFP, one, tol), "SOFTLT: below the lower bound")
  CALL OK(.NOT. SOFTLT(0.5_DFP, one, tol), "SOFTLT: on the lower bound")
  CALL OK(.NOT. SOFTLT(0.75_DFP, one, tol), "SOFTLT: within tolerance")
END BLOCK

! Test 3: SOFTGE is true for a >= b - tol
BLOCK
  CALL OK(SOFTGE(2.0_DFP, one, tol), "SOFTGE: larger value")
  CALL OK(SOFTGE(0.5_DFP, one, tol), "SOFTGE: on the lower bound")
  CALL OK(.NOT. SOFTGE(0.25_DFP, one, tol), "SOFTGE: below the bound")
END BLOCK

! Test 4: SOFTGT is true for a > b + tol
BLOCK
  CALL OK(SOFTGT(1.75_DFP, one, tol), "SOFTGT: above the upper bound")
  CALL OK(.NOT. SOFTGT(1.5_DFP, one, tol), "SOFTGT: on the upper bound")
  CALL OK(.NOT. SOFTGT(1.25_DFP, one, tol), "SOFTGT: within tolerance")
END BLOCK

! Test 5: SOFTLT is the opposite of SOFTGE, SOFTGT is the opposite of
! SOFTLE. The functions are elemental.
BLOCK
  REAL(DFP) :: a(7)
  LOGICAL(LGT) :: x(7), y(7)
  a = [0.25_DFP, 0.5_DFP, 0.75_DFP, 1.0_DFP, 1.25_DFP, 1.5_DFP, 1.75_DFP]

  x = SOFTLT(a, one, tol)
  y = SOFTGE(a, one, tol)
  CALL OK(ALL(x .NEQV. y), "SOFTLT is the opposite of SOFTGE")

  x = SOFTGT(a, one, tol)
  y = SOFTLE(a, one, tol)
  CALL OK(ALL(x .NEQV. y), "SOFTGT is the opposite of SOFTLE")
END BLOCK

END PROGRAM main
