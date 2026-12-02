!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ElementType_Hexahedron for all hexahedron names

PROGRAM main
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: Hexahedron8
USE ReferenceHexahedron_Method, ONLY: ElementName_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ElementType_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: types of the known hexahedron names
BLOCK
  CALL OK(ElementType_Hexahedron("Hexahedron8") .EQ. Hexahedron8, &
          "Hexahedron8 type")
  CALL OK(ElementType_Hexahedron("Hexahedron") .EQ. Hexahedron8, &
          "Hexahedron is Hexahedron8")
  CALL OK(ElementType_Hexahedron("Hexahedron20") .EQ. Hexahedron20, &
          "Hexahedron20 type")
  CALL OK(ElementType_Hexahedron("Hexahedron27") .EQ. Hexahedron27, &
          "Hexahedron27 type")
  CALL OK(ElementType_Hexahedron("Hexahedron64") .EQ. Hexahedron64, &
          "Hexahedron64 type")
  CALL OK(ElementType_Hexahedron("Hexahedron125") .EQ. Hexahedron125, &
          "Hexahedron125 type")
END BLOCK

! Test 2: an unknown name gives 0
BLOCK
  CALL OK(ElementType_Hexahedron("Quadrangle4") .EQ. 0, &
          "unknown name gives 0")
END BLOCK

! Test 3: ElementType_Hexahedron inverts ElementName_Hexahedron
BLOCK
  CALL OK(ElementType_Hexahedron(ElementName_Hexahedron(Hexahedron64)) &
          .EQ. Hexahedron64, "name and type round trip")
END BLOCK

END PROGRAM main
