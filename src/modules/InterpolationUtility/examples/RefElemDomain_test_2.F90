!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing RefElemDomain for several elements and basis families
!
! Changes:
!
! - 2026-12-22: Triangles and tetrahedra give UNIT for every family.

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle6
USE InterpolationUtility, ONLY: RefElemDomain
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a point has an empty domain name
BLOCK
  CALL OK(LEN(GetName(Point, "Lagrange")) .EQ. 0, "Point")
END BLOCK

! Test 2: tensor product elements are always biunit
BLOCK
  CALL OK(GetName(Line, "Lagrange") .EQ. "BIUNIT", "Line, Lagrange")
  CALL OK(GetName(Line3, "Lagrange") .EQ. "BIUNIT", "Line3, Lagrange")
  CALL OK(GetName(Line, "Hierarchy") .EQ. "BIUNIT", "Line, Hierarchy")
  CALL OK(GetName(Quadrangle, "Lagrange") .EQ. "BIUNIT", &
          "Quadrangle, Lagrange")
  CALL OK(GetName(Hexahedron, "Orthogonal") .EQ. "BIUNIT", &
          "Hexahedron, Orthogonal")
END BLOCK

! Test 3: a triangle uses the UNIT domain for every basis family
BLOCK
  CALL OK(GetName(Triangle, "Lagrange") .EQ. "UNIT", "Triangle, Lagrange")
  CALL OK(GetName(Triangle6, "Lagrange") .EQ. "UNIT", &
          "Triangle6, Lagrange")
  CALL OK(GetName(Triangle, "Serendipity") .EQ. "UNIT", &
          "Triangle, Serendipity")
  CALL OK(GetName(Triangle, "Hierarchy") .EQ. "UNIT", &
          "Triangle, Hierarchy")
  CALL OK(GetName(Triangle, "Orthogonal") .EQ. "UNIT", &
          "Triangle, Orthogonal")
END BLOCK

! Test 4: a tetrahedron uses the UNIT domain for every basis family
BLOCK
  CALL OK(GetName(Tetrahedron, "Lagrange") .EQ. "UNIT", &
          "Tetrahedron, Lagrange")
  CALL OK(GetName(Tetrahedron10, "Lagrange") .EQ. "UNIT", &
          "Tetrahedron10, Lagrange")
  CALL OK(GetName(Tetrahedron, "Hierarchy") .EQ. "UNIT", &
          "Tetrahedron, Hierarchy")
  CALL OK(GetName(Tetrahedron, "Orthogonal") .EQ. "UNIT", &
          "Tetrahedron, Orthogonal")
END BLOCK

! Test 5: the names are not case sensitive
BLOCK
  CALL OK(GetName(Tetrahedron, "lagrange") .EQ. "UNIT", &
          "Tetrahedron, lower case family name")
  CALL OK(GetName(Triangle, "lagrange") .EQ. "UNIT", &
          "Triangle, lower case family name")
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
