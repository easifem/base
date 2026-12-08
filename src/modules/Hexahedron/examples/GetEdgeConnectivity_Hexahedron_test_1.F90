!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetEdgeConnectivity_Hexahedron for orders 1 and 3

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: GetEdgeConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: linear edges, default order
BLOCK
  INTEGER(I4B) :: con(2, 12), nrow, ncol

  CALL GetEdgeConnectivity_Hexahedron(con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 12, "order 1: con is 2 by 12")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2]), "order 1: edge 1 is 1-2")
  CALL OK(ALL(con(:, 3) .EQ. [1, 5]), "order 1: edge 3 is 1-5")
  CALL OK(ALL(con(:, 12) .EQ. [7, 8]), "order 1: edge 12 is 7-8")
END BLOCK

! Test 2: cubic edges carry two interior nodes each
BLOCK
  INTEGER(I4B) :: con(4, 12), nrow, ncol

  CALL GetEdgeConnectivity_Hexahedron(con=con, order=3_I4B, nrow=nrow, &
                                      ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 12, "order 3: con is 4 by 12")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 9, 10]), &
          "order 3: edge 1 has nodes 9, 10")
  CALL OK(ALL(con(:, 12) .EQ. [7, 8, 31, 32]), &
          "order 3: edge 12 has nodes 31, 32")
END BLOCK

END PROGRAM main
