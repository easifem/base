!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RefElemDomain for prisms, pyramids and unknown elements
!
! Changes:
!
! - 2026-12-22: Prism keeps BIUNIT for hierarchical bases.
! - 2026-12-22: Pyramid gives BIUNIT.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Pyramid5
USE InterpolationUtility, ONLY: RefElemDomain
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Prism uses the unit prism for Lagrange bases
BLOCK
  CALL OK(GetName(Prism) .EQ. "UNIT", "Prism")
  CALL OK(GetName(Prism6) .EQ. "UNIT", "Prism6")
END BLOCK

! Test 2: Prism keeps the biunit prism for hierarchical bases
BLOCK
  CALL OK(GetName(Prism, "Hierarchy") .EQ. "BIUNIT", "Prism, Hierarchy")
  CALL OK(GetName(Prism, "Orthogonal") .EQ. "BIUNIT", &
          "Prism, Orthogonal")
END BLOCK

! Test 3: Pyramid uses the biunit pyramid for all bases
BLOCK
  CALL OK(GetName(Pyramid) .EQ. "BIUNIT", "Pyramid")
  CALL OK(GetName(Pyramid5) .EQ. "BIUNIT", "Pyramid5")
  CALL OK(GetName(Pyramid, "Hierarchy") .EQ. "BIUNIT", &
          "Pyramid, Hierarchy")
  CALL OK(GetName(Pyramid, "Orthogonal") .EQ. "BIUNIT", &
          "Pyramid, Orthogonal")
END BLOCK

! Test 4: an unknown element type gives an empty name
! (an error message goes to stderr)
BLOCK
  CALL OK(GetName(0_I4B) .EQ. "", "unknown element type")
END BLOCK

CONTAINS

FUNCTION GetName(elemType, family) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  CHARACTER(*), OPTIONAL, INTENT(IN) :: family
  !! basis family, default is Lagrange
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the domain
  TYPE(String) :: domain
  IF (PRESENT(family)) THEN
    domain = RefElemDomain(elemType=elemType, baseContinuity="H1", &
                           baseInterpol=family)
  ELSE
    domain = RefElemDomain(elemType=elemType, baseContinuity="H1", &
                           baseInterpol="Lagrange")
  END IF
  ans = domain%chars()
END FUNCTION GetName

END PROGRAM main
