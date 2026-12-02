!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing RefCoord_Prism for the unit prism

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: unit prism, triangle (0,0),(1,0),(0,1) between z = 0 and z = 1
BLOCK
  REAL(DFP) :: ans(3, 6), expected(3, 6)
  expected = RESHAPE([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                      0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])
  ans = RefCoord_Prism("UNIT")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "unit prism vertices")
END BLOCK

! Test 2: unit and biunit prisms differ
BLOCK
  REAL(DFP) :: unitXij(3, 6), biunitXij(3, 6)
  unitXij = RefCoord_Prism("UNIT")
  biunitXij = RefCoord_Prism("BIUNIT")
  CALL OK(ANY(ABS(unitXij - biunitXij) .GT. tol), &
          "unit and biunit prisms differ")
END BLOCK

END PROGRAM main
