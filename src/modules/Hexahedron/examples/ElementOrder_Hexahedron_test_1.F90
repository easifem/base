!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ElementOrder_Hexahedron for all hexahedron types

PROGRAM main
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Quadrangle4
USE ReferenceHexahedron_Method, ONLY: ElementOrder_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order of the known hexahedron types
BLOCK
  CALL OK(ElementOrder_Hexahedron(Hexahedron8) .EQ. 1, &
          "Hexahedron8 is order 1")
  CALL OK(ElementOrder_Hexahedron(Hexahedron20) .EQ. 2, &
          "Hexahedron20 is order 2")
  CALL OK(ElementOrder_Hexahedron(Hexahedron27) .EQ. 2, &
          "Hexahedron27 is order 2")
  CALL OK(ElementOrder_Hexahedron(Hexahedron64) .EQ. 3, &
          "Hexahedron64 is order 3")
  CALL OK(ElementOrder_Hexahedron(Hexahedron125) .EQ. 4, &
          "Hexahedron125 is order 4")
END BLOCK

! Test 2: a type that is not a hexahedron gives 0
BLOCK
  CALL OK(ElementOrder_Hexahedron(Quadrangle4) .EQ. 0, &
          "non-hexahedron type gives 0")
END BLOCK

END PROGRAM main
