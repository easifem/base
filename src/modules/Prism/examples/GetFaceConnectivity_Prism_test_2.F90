!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceConnectivity_Prism for high orders

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferencePrism_Method, ONLY: GetFaceConnectivity_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 2 with 9 rows, the faces of Prism18
BLOCK
  INTEGER(I4B) :: con(9, 5), nrow, ncol
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, opt=2_I4B, order=2_I4B, &
                                 nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 9, "Prism18: nrow is 9")
  CALL OK(ncol .EQ. 5, "Prism18: ncol is 5")
  CALL OK(ALL(con(:, 1) .EQ. [1, 3, 2, 8, 10, 7, 0, 0, 0]), &
          "Prism18: face 1")
  CALL OK(ALL(con(:, 2) .EQ. [2, 3, 6, 5, 10, 12, 15, 11, 18]), &
          "Prism18: face 2")
  CALL OK(ALL(con(:, 3) .EQ. [1, 2, 5, 4, 7, 11, 13, 9, 16]), &
          "Prism18: face 3")
  CALL OK(ALL(con(:, 4) .EQ. [1, 4, 6, 3, 9, 14, 12, 8, 17]), &
          "Prism18: face 4")
  CALL OK(ALL(con(:, 5) .EQ. [4, 5, 6, 13, 15, 14, 0, 0, 0]), &
          "Prism18: face 5")
END BLOCK

! Test 2: order 2 with 8 rows, the faces of Prism15
BLOCK
  INTEGER(I4B) :: con(8, 5), nrow
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, opt=2_I4B, order=2_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 8, "Prism15: nrow is 8")
  CALL OK(ALL(con(:, 2) .EQ. [2, 3, 6, 5, 10, 12, 15, 11]), &
          "Prism15: face 2")
END BLOCK

! Test 3: order 3, an edge from a higher to a lower vertex is reversed
BLOCK
  INTEGER(I4B) :: con(12, 5), nrow
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, order=3_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 12, "order 3: nrow is 12")
  CALL OK(ALL(con(1:9, 1) .EQ. [1, 3, 2, 9, 10, 14, 13, 8, 7]), &
          "order 3: face 1")
END BLOCK

! Test 4: order 1 writes only the vertices
BLOCK
  INTEGER(I4B) :: con(9, 5), nrow
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, order=1_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 4, "order 1: nrow is 4")
  CALL OK(ALL(con(1:4, 4) .EQ. [1, 4, 6, 3]), "order 1: face 4")
  CALL OK(ALL(con(5:9, :) .EQ. -1), "order 1: other rows are untouched")
END BLOCK

END PROGRAM main
