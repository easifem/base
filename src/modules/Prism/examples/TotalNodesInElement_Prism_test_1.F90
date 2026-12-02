!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing TotalNodesInElement_Prism for all prism types

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE ReferencePrism_Method, ONLY: TotalNodesInElement_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: number of nodes of each prism type
BLOCK
  CALL OK(TotalNodesInElement_Prism(Prism6) .EQ. 6, "Prism6 has 6 nodes")
  CALL OK(TotalNodesInElement_Prism(Prism15) .EQ. 15, &
          "Prism15 has 15 nodes")
  CALL OK(TotalNodesInElement_Prism(Prism18) .EQ. 18, &
          "Prism18 has 18 nodes")
END BLOCK

! Test 2: a type that is not a prism gives 0
BLOCK
  CALL OK(TotalNodesInElement_Prism(Hexahedron8) .EQ. 0, &
          "non-prism gives 0")
END BLOCK

END PROGRAM main
