!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing ElementName_Pyramid and ElementType_Pyramid

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE ReferencePyramid_Method, ONLY: ElementName_Pyramid
USE ReferencePyramid_Method, ONLY: ElementType_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: name of each pyramid element type
BLOCK
  CALL OK(ElementName_Pyramid(Pyramid5) == "Pyramid5", &
          "ElementName_Pyramid: Pyramid5")
  CALL OK(ElementName_Pyramid(Pyramid13) == "Pyramid13", &
          "ElementName_Pyramid: Pyramid13")
  CALL OK(ElementName_Pyramid(Pyramid14) == "Pyramid14", &
          "ElementName_Pyramid: Pyramid14")
END BLOCK

! Test 2: unknown element type gives NONE
BLOCK
  CALL OK(ElementName_Pyramid(-1_I4B) == "NONE", &
          "ElementName_Pyramid: unknown type")
END BLOCK

! Test 3: element type from name, and round trip
BLOCK
  CALL OK(ElementType_Pyramid("Pyramid") == Pyramid5, &
          "ElementType_Pyramid: Pyramid")
  CALL OK(ElementType_Pyramid("Pyramid5") == Pyramid5, &
          "ElementType_Pyramid: Pyramid5")
  CALL OK(ElementType_Pyramid("Pyramid13") == Pyramid13, &
          "ElementType_Pyramid: Pyramid13")
  CALL OK(ElementType_Pyramid("Pyramid14") == Pyramid14, &
          "ElementType_Pyramid: Pyramid14")
  CALL OK(ElementType_Pyramid(ElementName_Pyramid(Pyramid14)) &
          == Pyramid14, "ElementType_Pyramid: round trip")
END BLOCK

! Test 4: unknown name gives 0
BLOCK
  CALL OK(ElementType_Pyramid("Prism6") == 0, &
          "ElementType_Pyramid: unknown name")
END BLOCK
END PROGRAM main
