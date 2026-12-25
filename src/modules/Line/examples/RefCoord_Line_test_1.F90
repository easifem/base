!> author: Vikas Sharma, Ph.D.
! date: 2026-11-20
! summary: End point coordinates of the unit and biunit reference lines.

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceLine_Method, ONLY: RefCoord_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: UNIT gives [0, 1]
BLOCK
  REAL(DFP) :: x(1, 2)
  x = RefCoord_Line("UNIT")
  CALL OK(MAXVAL(ABS(x(1, :) - [0.0_DFP, 1.0_DFP])) < tol, "UNIT")
END BLOCK

! Test 2: BIUNIT gives [-1, 1]
BLOCK
  REAL(DFP) :: x(1, 2)
  x = RefCoord_Line("BIUNIT")
  CALL OK(MAXVAL(ABS(x(1, :) - [-1.0_DFP, 1.0_DFP])) < tol, "BIUNIT")
END BLOCK

! Test 3: lower case names are accepted
BLOCK
  REAL(DFP) :: x(1, 2)
  x = RefCoord_Line("unit")
  CALL OK(MAXVAL(ABS(x(1, :) - [0.0_DFP, 1.0_DFP])) < tol, "unit")
END BLOCK

END PROGRAM main
