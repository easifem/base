!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: VTK node order of the quadratic pyramids
!
! Description:
!   Pyramid13 maps to VTK_QUADRATIC_PYRAMID (27). Nodes 6 to 13 are the
!   mid-edge nodes. Node 5 + e is on edge e of GetEdgeConnectivity. VTK
!   orders the edges in another way, so nptrs(5 + i) must be the easifem
!   node on VTK edge i. VTK has no 14-node pyramid, so Pyramid14 is not
!   supported.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE ReferenceElement_Method, ONLY: GetEdgeConnectivity
USE ReferenceElement_Method, ONLY: GetVTKElementType_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Pyramid13
BLOCK
  ! end nodes of the VTK edges
  INTEGER(I4B), PARAMETER :: vtkEdge(2, 8) = &
    RESHAPE([1, 2, 2, 3, 3, 4, 4, 1, 1, 5, 2, 5, 3, 5, 4, 5], [2, 8])
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(13), con(2, 8), tsize, ii, iedge
  LOGICAL :: isok

  nptrs = 0
  CALL GetVTKElementType_(Pyramid13, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. 27, "Pyramid13: VTK_QUADRATIC_PYRAMID")
  CALL OK(tsize .EQ. 13, "Pyramid13: tsize")

  isok = .TRUE.
  DO ii = 1, 13
    isok = isok .AND. COUNT(nptrs .EQ. ii) .EQ. 1
  END DO
  CALL OK(isok, "Pyramid13: nptrs is a permutation")

  CALL OK(ALL(nptrs(1:5) .EQ. [1, 2, 3, 4, 5]), "Pyramid13: vertices")

  CALL GetEdgeConnectivity(elemType=Pyramid13, con=con)
  isok = .TRUE.
  DO ii = 1, 8
    iedge = nptrs(5 + ii) - 5
    isok = isok .AND. iedge .GE. 1 .AND. iedge .LE. 8
    iedge = MAX(1, MIN(8, iedge))
    isok = isok .AND. &
           MINVAL(con(:, iedge)) .EQ. MINVAL(vtkEdge(:, ii)) .AND. &
           MAXVAL(con(:, iedge)) .EQ. MAXVAL(vtkEdge(:, ii))
  END DO
  CALL OK(isok, "Pyramid13: mid-edge nodes are on the VTK edges")
END BLOCK

! Test 2: Pyramid14 has no VTK cell
BLOCK
  INTEGER(INT8) :: vtk_type
  INTEGER(I4B) :: nptrs(14), tsize
  CALL GetVTKElementType_(Pyramid14, vtk_type, nptrs, tsize)
  CALL OK(vtk_type .EQ. -1 .AND. tsize .EQ. 0, "Pyramid14: unsupported")
END BLOCK

END PROGRAM main
