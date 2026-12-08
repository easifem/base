!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetFaceConnectivity_Hexahedron for orders 1 and 2

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: GetFaceConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: linear faces, default order
BLOCK
  INTEGER(I4B) :: con(4, 6), nrow, ncol

  CALL GetFaceConnectivity_Hexahedron(con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 6, "order 1: con is 4 by 6")
  CALL OK(ALL(con(:, 1) .EQ. [1, 4, 3, 2]), "order 1: face 1 is 1-4-3-2")
  CALL OK(ALL(con(:, 2) .EQ. [5, 6, 7, 8]), "order 1: face 2 is 5-6-7-8")
  CALL OK(ALL(con(:, 6) .EQ. [3, 4, 8, 7]), "order 1: face 6 is 3-4-8-7")
END BLOCK

! Test 2: quadratic faces (Hexahedron27) have 4 edge nodes and a centre
BLOCK
  INTEGER(I4B) :: con(9, 6), nrow, ncol

  con = 0
  CALL GetFaceConnectivity_Hexahedron(con=con, order=2_I4B, nrow=nrow, &
                                      ncol=ncol)
  CALL OK(nrow .EQ. 9 .AND. ncol .EQ. 6, "order 2: con is 9 by 6")
  CALL OK(ALL(con(:, 1) .EQ. [1, 4, 3, 2, 10, 14, 12, 9, 21]), &
          "order 2: face 1 nodes")
  CALL OK(ALL(con(:, 6) .EQ. [3, 4, 8, 7, 14, 16, 20, 15, 26]), &
          "order 2: face 6 nodes")
END BLOCK

END PROGRAM main
