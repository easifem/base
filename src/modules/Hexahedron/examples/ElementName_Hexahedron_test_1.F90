!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ElementName_Hexahedron for all hexahedron types

PROGRAM main
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Quadrangle4
USE ReferenceHexahedron_Method, ONLY: ElementName_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of the known hexahedron types
BLOCK
  CALL OK(ElementName_Hexahedron(Hexahedron8) .EQ. "Hexahedron8", &
          "Hexahedron8 name")
  CALL OK(ElementName_Hexahedron(Hexahedron20) .EQ. "Hexahedron20", &
          "Hexahedron20 name")
  CALL OK(ElementName_Hexahedron(Hexahedron27) .EQ. "Hexahedron27", &
          "Hexahedron27 name")
  CALL OK(ElementName_Hexahedron(Hexahedron64) .EQ. "Hexahedron64", &
          "Hexahedron64 name")
  CALL OK(ElementName_Hexahedron(Hexahedron125) .EQ. "Hexahedron125", &
          "Hexahedron125 name")
END BLOCK

! Test 2: a type that is not a hexahedron gives NONE
BLOCK
  CALL OK(ElementName_Hexahedron(Quadrangle4) .EQ. "NONE", &
          "non-hexahedron type gives NONE")
END BLOCK

END PROGRAM main
