!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing TotalEntities_Prism for linear and quadratic prisms

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism6
USE ReferencePrism_Method, ONLY: TotalEntities_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: linear prism has 6 nodes, 9 edges, 5 faces and 1 cell
BLOCK
  INTEGER(I4B) :: ans(4)
  ans = TotalEntities_Prism(Prism6)
  CALL OK(ALL(ans .EQ. [6, 9, 5, 1]), "Prism6 entities")
END BLOCK

! Test 2: only the node count changes for a quadratic prism
BLOCK
  INTEGER(I4B) :: ans(4)
  ans = TotalEntities_Prism(Prism15)
  CALL OK(ALL(ans .EQ. [15, 9, 5, 1]), "Prism15 entities")
END BLOCK

END PROGRAM main
