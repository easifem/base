!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing ElementType_Prism for all prism names

PROGRAM main
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE ReferencePrism_Method, ONLY: ElementType_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: "Prism" and "Prism6" both give Prism6
BLOCK
  CALL OK(ElementType_Prism("Prism") .EQ. Prism6, "Prism gives Prism6")
  CALL OK(ElementType_Prism("Prism6") .EQ. Prism6, "Prism6 gives Prism6")
END BLOCK

! Test 2: quadratic prism names
BLOCK
  CALL OK(ElementType_Prism("Prism15") .EQ. Prism15, "Prism15 type")
  CALL OK(ElementType_Prism("Prism18") .EQ. Prism18, "Prism18 type")
END BLOCK

! Test 3: an unknown name gives 0
BLOCK
  CALL OK(ElementType_Prism("Hexahedron8") .EQ. 0, "unknown name gives 0")
END BLOCK

END PROGRAM main
