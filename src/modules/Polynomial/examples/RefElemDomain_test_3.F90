!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RefElemDomain gives an empty name for unsupported elements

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

! Test 1: Prism is not implemented, the name is empty
! (an error message goes to stderr)
BLOCK
  CALL OK(GetName(Prism) .EQ. "", "Prism")
  CALL OK(GetName(Prism6) .EQ. "", "Prism6")
END BLOCK

! Test 2: Pyramid is not implemented, the name is empty
BLOCK
  CALL OK(GetName(Pyramid) .EQ. "", "Pyramid")
  CALL OK(GetName(Pyramid5) .EQ. "", "Pyramid5")
END BLOCK

! Test 3: an unknown element type gives an empty name
BLOCK
  CALL OK(GetName(0_I4B) .EQ. "", "unknown element type")
END BLOCK

CONTAINS

FUNCTION GetName(elemType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  CHARACTER(:), ALLOCATABLE :: ans
  TYPE(String) :: domain
  domain = RefElemDomain(elemType=elemType, baseContinuity="H1", &
                         baseInterpol="Lagrange")
  ans = domain%chars()
END FUNCTION GetName

END PROGRAM main
