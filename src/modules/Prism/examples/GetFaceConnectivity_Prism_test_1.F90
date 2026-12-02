!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceConnectivity_Prism for the linear prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferencePrism_Method, ONLY: GetFaceConnectivity_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the five faces, one face per column, padded with 0
BLOCK
  INTEGER(I4B) :: con(4, 5), expected(4, 5), nrow, ncol
  expected = RESHAPE([1, 3, 2, 0, &
                      2, 3, 6, 5, &
                      1, 2, 5, 4, &
                      1, 4, 6, 3, &
                      4, 5, 6, 0], [4, 5])
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, nrow=nrow, ncol=ncol)
  CALL OK(ALL(con .EQ. expected), "face connectivity")
  CALL OK(nrow .EQ. 4, "nrow is 4")
  CALL OK(ncol .EQ. 5, "ncol is 5")
END BLOCK

! Test 2: faces 1 and 5 are triangles, so their fourth row is 0
BLOCK
  INTEGER(I4B) :: con(4, 5)
  con = -1
  CALL GetFaceConnectivity_Prism(con=con)
  CALL OK(con(4, 1) .EQ. 0 .AND. con(4, 5) .EQ. 0, &
          "triangle faces end with 0")
END BLOCK

END PROGRAM main
