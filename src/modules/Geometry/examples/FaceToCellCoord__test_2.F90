!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Points on the reference face mapped to the faces of 1D and
! 3D cells
!
! Description:
!   FaceToCellCoord_ maps points on the reference face to each face of a
!   line, a unit tetrahedron and a biunit hexahedron. The points are the
!   vertices and the centroid of the reference face. A vertex of the
!   reference face must go to the matching vertex of the face, and the
!   centroid to the mean of the face vertices. The face vertices come
!   from FacetConnectivity_Tetrahedron and FacetConnectivity_Hexahedron.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Tetrahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE ReferenceElement_Method, ONLY: FaceToCellCoord_
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP

! Test 1: the faces of a line are its vertices
BLOCK
  REAL(DFP) :: xij(1, 2), eta(1, 2), ans(1, 2)
  INTEGER(I4B) :: nrow, ncol, iface
  CHARACTER(1) :: fstr

  xij(1, :) = [-1.0_DFP, 1.0_DFP]
  eta = 0.0_DFP

  DO iface = 1, 2
    WRITE (fstr, "(I1)") iface
    CALL FaceToCellCoord_(elemTopo=Line, localFaceNumber=iface, &
                          xij=xij, eta=eta, ans=ans, nrow=nrow, ncol=ncol)
    CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 2, &
            "Line face "//fstr//": nrow = 1, ncol = 2")
    CALL OK(ALL(ABS(ans(1, 1:2) - xij(1, iface)) .LT. tol), &
            "Line face "//fstr//": points are the vertex")
  END DO
END BLOCK

! Test 2: faces of a unit tetrahedron, unit and biunit face triangles
BLOCK
  REAL(DFP) :: xij(3, 4), etaUnit(3, 4), etaBiunit(3, 4)
  INTEGER(I4B) :: con(3, 4), iface

  xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
                [3, 4])
  con = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                      baseContinuity="H1")

  ! columns: vertex 1, 2, 3 and the centroid; row 3: weights
  etaUnit = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP, &
                     1.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP, third, third, &
                     1.0_DFP], [3, 4])
  etaBiunit = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                       1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -third, &
                       -third, 1.0_DFP], [3, 4])

  DO iface = 1, 4
    CALL CheckFace(Tetrahedron, iface, xij, con(1:3, iface), etaUnit, &
                   "Tetrahedron (unit)")
    CALL CheckFace(Tetrahedron, iface, xij, con(1:3, iface), etaBiunit, &
                   "Tetrahedron (biunit)", "BIUNIT")
  END DO
END BLOCK

! Test 3: faces of a biunit hexahedron
BLOCK
  REAL(DFP) :: xij(3, 8), eta(3, 5)
  INTEGER(I4B) :: con(4, 6), iface

  xij = RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                 -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, &
                 -1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                 1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP, &
                 1.0_DFP], [3, 8])
  con = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                     baseContinuity="H1")

  ! columns: vertex 1, 2, 3, 4 and the centroid; row 3: weights
  eta = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                 1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP, &
                 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [3, 5])

  DO iface = 1, 6
    CALL CheckFace(Hexahedron, iface, xij, con(1:4, iface), eta, &
                   "Hexahedron")
  END DO
END BLOCK

CONTAINS

! Map the vertices and the centroid of the reference face, and compare
! with the face vertices of the cell
SUBROUTINE CheckFace(elemTopo, iface, xij, con, eta, label, refTriangle)
  INTEGER(I4B), INTENT(IN) :: elemTopo
  INTEGER(I4B), INTENT(IN) :: iface
  REAL(DFP), INTENT(IN) :: xij(:, :)
  INTEGER(I4B), INTENT(IN) :: con(:)
  REAL(DFP), INTENT(IN) :: eta(:, :)
  CHARACTER(*), INTENT(IN) :: label
  CHARACTER(*), OPTIONAL, INTENT(IN) :: refTriangle

  REAL(DFP) :: ans(3, 5), expected(3, 5)
  INTEGER(I4B) :: nrow, ncol, nv, iv
  CHARACTER(1) :: fstr

  nv = SIZE(con)
  DO iv = 1, nv
    expected(:, iv) = xij(:, con(iv))
  END DO
  expected(:, nv + 1) = SUM(xij(:, con), dim=2) / REAL(nv, DFP)

  CALL FaceToCellCoord_(elemTopo=elemTopo, localFaceNumber=iface, &
                        xij=xij, eta=eta, ans=ans, nrow=nrow, ncol=ncol, &
                        refTriangle=refTriangle)

  WRITE (fstr, "(I1)") iface
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. nv + 1, &
          label//" face "//fstr//": nrow and ncol")
  CALL OK(ALL(ABS(ans(1:3, 1:nv + 1) - expected(1:3, 1:nv + 1)) &
              .LT. tol), label//" face "//fstr//": points")
END SUBROUTINE CheckFace

END PROGRAM main
