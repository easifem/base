!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing ElementName_Prism for all prism types

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE ReferencePrism_Method, ONLY: ElementName_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of the three prism types
BLOCK
  CALL OK(ElementName_Prism(Prism6) .EQ. "Prism6", "Prism6 name")
  CALL OK(ElementName_Prism(Prism15) .EQ. "Prism15", "Prism15 name")
  CALL OK(ElementName_Prism(Prism18) .EQ. "Prism18", "Prism18 name")
END BLOCK

! Test 2: a type that is not a prism gives NONE
BLOCK
  CALL OK(ElementName_Prism(Hexahedron8) .EQ. "NONE", &
          "non-prism type gives NONE")
END BLOCK

END PROGRAM main
