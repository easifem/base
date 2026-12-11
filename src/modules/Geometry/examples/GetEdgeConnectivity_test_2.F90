!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: GetEdgeConnectivity without nrow and ncol, element without edges
!
! Description:
!   nrow and ncol are optional. For a point or an unknown element type
!   GetEdgeConnectivity leaves con unchanged, and it must not touch an
!   absent nrow or ncol.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point1
USE ReferenceElement_Method, ONLY: GetEdgeConnectivity
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: point element, nrow and ncol absent
BLOCK
  INTEGER(I4B) :: con(2, 3)
  con = 7
  CALL GetEdgeConnectivity(elemType=Point1, con=con)
  CALL OK(ALL(con .EQ. 7), "point: con unchanged")
END BLOCK

! Test 2: unknown element type, nrow and ncol absent
BLOCK
  INTEGER(I4B) :: con(2, 3)
  con = 7
  CALL GetEdgeConnectivity(elemType=-1_I4B, con=con)
  CALL OK(ALL(con .EQ. 7), "unknown element: con unchanged")
END BLOCK

! Test 3: only one of nrow and ncol present
BLOCK
  INTEGER(I4B) :: con(2, 3), nrow, ncol
  nrow = 7
  ncol = 7
  CALL GetEdgeConnectivity(elemType=Point1, con=con, nrow=nrow)
  CALL OK(nrow .EQ. 0, "point: only nrow")
  CALL GetEdgeConnectivity(elemType=Point1, con=con, ncol=ncol)
  CALL OK(ncol .EQ. 0, "point: only ncol")
END BLOCK

END PROGRAM main
