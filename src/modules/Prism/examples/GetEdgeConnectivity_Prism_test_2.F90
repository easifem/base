!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetEdgeConnectivity_Prism for high orders

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferencePrism_Method, ONLY: GetEdgeConnectivity_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 2, node 6 + e is inside edge e
BLOCK
  INTEGER(I4B) :: con(3, 9), nrow, ncol, ii
  con = 0
  CALL GetEdgeConnectivity_Prism(con=con, opt=2_I4B, order=2_I4B, &
                                 nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3, "order 2: nrow is 3")
  CALL OK(ncol .EQ. 9, "order 2: ncol is 9")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 7]), "order 2: edge 1")
  CALL OK(ALL(con(3, :) .EQ. [(6 + ii, ii=1, 9)]), "order 2: inner nodes")
END BLOCK

! Test 2: order 3, two nodes inside each edge
BLOCK
  INTEGER(I4B) :: con(4, 9), nrow
  con = 0
  CALL GetEdgeConnectivity_Prism(con=con, order=3_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 4, "order 3: nrow is 4")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 7, 8]), "order 3: edge 1")
  CALL OK(ALL(con(:, 9) .EQ. [5, 6, 23, 24]), "order 3: edge 9")
END BLOCK

! Test 3: rows that do not fit in con are dropped
BLOCK
  INTEGER(I4B) :: con(2, 9), nrow
  con = 0
  CALL GetEdgeConnectivity_Prism(con=con, order=2_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 2, "small con: nrow is 2")
  CALL OK(ALL(con(:, 9) .EQ. [5, 6]), "small con: edge 9")
END BLOCK

END PROGRAM main
