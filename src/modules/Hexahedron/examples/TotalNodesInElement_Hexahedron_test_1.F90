!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing TotalNodesInElement_Hexahedron for all hexahedron types

PROGRAM main
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Quadrangle4
USE ReferenceHexahedron_Method, ONLY: TotalNodesInElement_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: node count of the known hexahedron types
BLOCK
  CALL OK(TotalNodesInElement_Hexahedron(Hexahedron8) .EQ. 8, &
          "Hexahedron8 has 8 nodes")
  CALL OK(TotalNodesInElement_Hexahedron(Hexahedron20) .EQ. 20, &
          "Hexahedron20 has 20 nodes")
  CALL OK(TotalNodesInElement_Hexahedron(Hexahedron27) .EQ. 27, &
          "Hexahedron27 has 27 nodes")
  CALL OK(TotalNodesInElement_Hexahedron(Hexahedron64) .EQ. 64, &
          "Hexahedron64 has 64 nodes")
  CALL OK(TotalNodesInElement_Hexahedron(Hexahedron125) .EQ. 125, &
          "Hexahedron125 has 125 nodes")
END BLOCK

! Test 2: a type that is not a hexahedron gives 0
BLOCK
  CALL OK(TotalNodesInElement_Hexahedron(Quadrangle4) .EQ. 0, &
          "non-hexahedron type gives 0")
END BLOCK

END PROGRAM main
