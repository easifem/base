!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing ElementOrder_Prism for all prism types

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE ReferencePrism_Method, ONLY: ElementOrder_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: linear prism has order 1
BLOCK
  CALL OK(ElementOrder_Prism(Prism6) .EQ. 1, "Prism6 has order 1")
END BLOCK

! Test 2: both quadratic prisms have order 2
BLOCK
  CALL OK(ElementOrder_Prism(Prism15) .EQ. 2, "Prism15 has order 2")
  CALL OK(ElementOrder_Prism(Prism18) .EQ. 2, "Prism18 has order 2")
END BLOCK

! Test 3: a type that is not a prism gives 0
BLOCK
  CALL OK(ElementOrder_Prism(Hexahedron8) .EQ. 0, "non-prism gives 0")
END BLOCK

END PROGRAM main
