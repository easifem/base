!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetEdgeConnectivity_Prism for the linear prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferencePrism_Method, ONLY: GetEdgeConnectivity_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the nine edges, one edge per column, and the written size
BLOCK
  INTEGER(I4B) :: con(2, 9), expected(2, 9), nrow, ncol
  expected = RESHAPE([1, 2, 1, 3, 1, 4, 2, 3, 2, 5, 3, 6, 4, 5, 4, 6, &
                      5, 6], [2, 9])
  con = 0
  CALL GetEdgeConnectivity_Prism(con=con, nrow=nrow, ncol=ncol)
  CALL OK(ALL(con .EQ. expected), "edge connectivity")
  CALL OK(nrow .EQ. 2, "nrow is 2")
  CALL OK(ncol .EQ. 9, "ncol is 9")
END BLOCK

! Test 2: nrow and ncol are optional
BLOCK
  INTEGER(I4B) :: con(2, 9)
  con = 0
  CALL GetEdgeConnectivity_Prism(con=con)
  CALL OK(ALL(con(:, 9) .EQ. [5, 6]), "last edge joins nodes 5 and 6")
END BLOCK

END PROGRAM main
