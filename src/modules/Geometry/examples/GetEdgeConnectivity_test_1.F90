!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Edge connectivity of an element with GetEdgeConnectivity
!
! Description:
!   GetEdgeConnectivity writes the local node numbers of each edge into
!   the columns of con. opt = 1 (default) gives the hierarchical
!   orientation, opt = 2 the Lagrange (cyclic) orientation. nrow and
!   ncol return the used shape of con.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: GetEdgeConnectivity
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: hierarchical edges of a triangle (default opt)
BLOCK
  INTEGER(I4B) :: con(2, 3), nrow, ncol
  CALL GetEdgeConnectivity(elemType=Triangle3, con=con, nrow=nrow, &
                           ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "triangle: shape")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2]) .AND. &
          ALL(con(:, 2) .EQ. [1, 3]) .AND. &
          ALL(con(:, 3) .EQ. [2, 3]), "triangle: opt=1 edges")
END BLOCK

! Test 2: Lagrange edges of a triangle
BLOCK
  INTEGER(I4B) :: con(2, 3)
  CALL GetEdgeConnectivity(elemType=Triangle3, con=con, opt=2_I4B)
  CALL OK(ALL(con(:, 1) .EQ. [1, 2]) .AND. &
          ALL(con(:, 2) .EQ. [2, 3]) .AND. &
          ALL(con(:, 3) .EQ. [3, 1]), "triangle: opt=2 edges")
END BLOCK

! Test 3: edges of a hexahedron, order 1
BLOCK
  INTEGER(I4B) :: con(2, 12), nrow, ncol
  CALL GetEdgeConnectivity(elemType=Hexahedron8, con=con, order=1_I4B, &
                           nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 12, "hexahedron: shape")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2]) .AND. ALL(con(:, 12) .EQ. [7, 8]), &
          "hexahedron: first and last edge")
END BLOCK

! Test 4: unknown element type gives an empty shape
BLOCK
  INTEGER(I4B) :: con(2, 3), nrow, ncol
  CALL GetEdgeConnectivity(elemType=-1_I4B, con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "unknown element")
END BLOCK

END PROGRAM main
