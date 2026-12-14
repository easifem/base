!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing GetTotalQuadraturePoints of prism and pyramid

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a supported element
CALL OK(GetCount(Hexahedron8) .EQ. 8_I4B, "hexahedron has 8 points")

! Test 2: 3 triangle points times 2 points in z
CALL OK(GetCount(Prism6) .EQ. 6_I4B, "prism has 6 points")

! Test 3: pyramid has no rule yet
CALL OK(GetCount(Pyramid5) .EQ. 0_I4B, "pyramid gives 0")

CONTAINS

FUNCTION GetCount(elemType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B) :: ans
  !! number of quadrature points of order 2 in each direction
  INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre

  ans = GetTotalQuadraturePoints(elemType=elemType, p=2_I4B, q=2_I4B, &
                                 r=2_I4B, quadratureType1=gl, &
                                 quadratureType2=gl, quadratureType3=gl)
END FUNCTION GetCount

END PROGRAM main
