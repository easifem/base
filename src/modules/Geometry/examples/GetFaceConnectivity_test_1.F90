!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Face connectivity of an element with GetFaceConnectivity
!
! Description:
!   GetFaceConnectivity writes the local node numbers of each face into
!   the columns of con. nrow and ncol return the used shape of con.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: GetFaceConnectivity
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: faces of a Triangle6 are its 3 edges with a mid node each
BLOCK
  INTEGER(I4B) :: con(3, 3), nrow, ncol
  CALL GetFaceConnectivity(elemType=Triangle6, con=con, order=2_I4B, &
                           nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "Triangle6: shape")
  CALL OK(ALL(con(:, 1) .EQ. [1, 2, 4]) .AND. &
          ALL(con(:, 2) .EQ. [2, 3, 5]) .AND. &
          ALL(con(:, 3) .EQ. [3, 1, 6]), "Triangle6: faces")
END BLOCK

! Test 2: faces of a hexahedron
BLOCK
  INTEGER(I4B) :: con(4, 6), ncol
  CALL GetFaceConnectivity(elemType=Hexahedron8, con=con, ncol=ncol)
  CALL OK(ncol .EQ. 6, "Hexahedron8: 6 faces")
  CALL OK(ALL(con(:, 1) .EQ. [1, 4, 3, 2]) .AND. &
          ALL(con(:, 2) .EQ. [5, 6, 7, 8]), "Hexahedron8: faces 1 and 2")
END BLOCK

! Test 3: faces of a line are its end points
BLOCK
  INTEGER(I4B) :: con(1, 2), nrow, ncol
  CALL GetFaceConnectivity(elemType=Line2, con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 2, "Line2: shape")
  CALL OK(con(1, 1) .EQ. 1 .AND. con(1, 2) .EQ. 2, "Line2: faces")
END BLOCK

! Test 4: unknown element type gives an empty shape
BLOCK
  INTEGER(I4B) :: con(2, 3), nrow, ncol
  CALL GetFaceConnectivity(elemType=-1_I4B, con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "unknown element")
END BLOCK

END PROGRAM main
