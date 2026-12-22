!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RefElemDomain reads family names the same way for triangles
! and tetrahedrons
!
! Changes:
!
! - 2026-12-22: Hierarchical and orthogonal names give UNIT.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE InterpolationUtility, ONLY: RefElemDomain
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: long and short hierarchical names give UNIT for both
BLOCK
  CALL OK(GetName(Tetrahedron, "Hierarchical") .EQ. "UNIT", &
          "Tetrahedron, Hierarchical")
  CALL OK(GetName(Tetrahedron, "HIER") .EQ. "UNIT", &
          "Tetrahedron, HIER")
  CALL OK(GetName(Triangle, "Hierarchical") .EQ. "UNIT", &
          "Triangle, Hierarchical")
  CALL OK(GetName(Triangle, "HIER") .EQ. "UNIT", "Triangle, HIER")
END BLOCK

! Test 2: Hermit gives UNIT for both elements
BLOCK
  CALL OK(GetName(Triangle, "Hermit") .EQ. "UNIT", "Triangle, Hermit")
  CALL OK(GetName(Tetrahedron, "Hermit") .EQ. "UNIT", &
          "Tetrahedron, Hermit")
END BLOCK

! Test 3: long names with a suffix are accepted
BLOCK
  CALL OK(GetName(Triangle, "LagrangeInterpolation") .EQ. "UNIT", &
          "Triangle, LagrangeInterpolation")
  CALL OK(GetName(Tetrahedron, "OrthogonalPolynomial") .EQ. "UNIT", &
          "Tetrahedron, OrthogonalPolynomial")
END BLOCK

! Test 4: short or unknown names give an empty string for both
! (an error message goes to stderr)
BLOCK
  CALL OK(GetName(Triangle, "H") .EQ. "", "Triangle, H")
  CALL OK(GetName(Tetrahedron, "H") .EQ. "", "Tetrahedron, H")
  CALL OK(GetName(Triangle, "Legendre") .EQ. "", "Triangle, Legendre")
END BLOCK

CONTAINS

FUNCTION GetName(elemType, baseInterpol) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  CHARACTER(*), INTENT(IN) :: baseInterpol
  CHARACTER(:), ALLOCATABLE :: ans
  TYPE(String) :: domain
  domain = RefElemDomain(elemType=elemType, baseContinuity="H1", &
                         baseInterpol=baseInterpol)
  ans = domain%chars()
END FUNCTION GetName

END PROGRAM main
