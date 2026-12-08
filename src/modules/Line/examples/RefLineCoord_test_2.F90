!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: RefLineCoord gives the biunit line for an unknown name.

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceLine_Method, ONLY: RefLineCoord
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: biunit(2) = [-1.0_DFP, 1.0_DFP]
REAL(DFP) :: x(1, 2)

! Test 1: GENERAL gives [-1, 1]
x = 999.0_DFP
x = RefLineCoord("GENERAL")
CALL OK(MAXVAL(ABS(x(1, :) - biunit)) < tol, "GENERAL gives [-1, 1]")

! Test 2: another unknown name gives [-1, 1]
x = 999.0_DFP
x = RefLineCoord("xyz")
CALL OK(MAXVAL(ABS(x(1, :) - biunit)) < tol, "xyz gives [-1, 1]")

! Test 3: an empty name gives [-1, 1]
x = 999.0_DFP
x = RefLineCoord("")
CALL OK(MAXVAL(ABS(x(1, :) - biunit)) < tol, "empty name gives [-1, 1]")

END PROGRAM main
