!> author: Vikas Sharma, Ph.D.
! date: 2026-11-20
! summary: Testing GetEdgeConnectivity_Quadrangle and
! GetFaceConnectivity_Quadrangle, also for a cubic element

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferenceQuadrangle_Method, ONLY: GetEdgeConnectivity_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: GetFaceConnectivity_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order of the edges
BLOCK
  INTEGER(I4B) :: con(2, 4), nrow, ncol

  CALL GetEdgeConnectivity_Quadrangle(con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 4, "edges: nrow and ncol")
  CALL OK(ALL(con .EQ. RESHAPE([1, 2, 4, 3, 1, 4, 2, 3], [2, 4])), &
          "edges [1,2], [4,3], [1,4], [2,3]")
END BLOCK

! Test 2: the faces are in cyclic order
BLOCK
  INTEGER(I4B) :: con(2, 4)

  CALL GetFaceConnectivity_Quadrangle(con=con)
  CALL OK(ALL(con .EQ. RESHAPE([1, 2, 2, 3, 3, 4, 4, 1], [2, 4])), &
          "faces [1,2], [2,3], [3,4], [4,1]")
END BLOCK

! Test 3: cubic element, interior face nodes follow the vertices
BLOCK
  INTEGER(I4B) :: con(4, 4), nrow, ncol

  CALL GetFaceConnectivity_Quadrangle(con=con, order=3_I4B, &
                                      nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "order=3: nrow and ncol")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 5, 6]) .AND. &
          ALL(con(:, 4) .EQ. [4, 1, 11, 12]), &
          "order=3: first and last face nodes")
END BLOCK

! Test 4: quadratic element
BLOCK
  INTEGER(I4B) :: con(3, 4), nrow, ncol

  CALL GetFaceConnectivity_Quadrangle(con=con, order=2_I4B, &
                                      nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "face order=2: nrow and ncol")
  CALL OK(ALL(con(:, 2) .EQ. [2, 3, 6]), &
          "face order=2: second face is [2, 3, 6]")
END BLOCK

! Test 5: inner nodes of the edges, order 2
BLOCK
  INTEGER(I4B) :: con(3, 4)

  CALL GetEdgeConnectivity_Quadrangle(con=con, order=2_I4B)
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 5]), "edges, order 2: edge 1")
  CALL OK(ALL(con(:, 2) .EQ. [4, 3, 7]), "edges, order 2: edge 2")
  CALL OK(ALL(con(:, 3) .EQ. [1, 4, 8]), "edges, order 2: edge 3")
  CALL OK(ALL(con(:, 4) .EQ. [2, 3, 6]), "edges, order 2: edge 4")
END BLOCK

! Test 6: inner nodes of the edges, order 3
BLOCK
  INTEGER(I4B) :: con(4, 4)

  CALL GetEdgeConnectivity_Quadrangle(con=con, order=3_I4B)
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 5, 6]), "edges, order 3: edge 1")
  CALL OK(ALL(con(:, 2) .EQ. [4, 3, 9, 10]), "edges, order 3: edge 2")
  CALL OK(ALL(con(:, 3) .EQ. [1, 4, 11, 12]), "edges, order 3: edge 3")
  CALL OK(ALL(con(:, 4) .EQ. [2, 3, 7, 8]), "edges, order 3: edge 4")
END BLOCK

END PROGRAM main
