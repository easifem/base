!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Points on the reference face mapped to the faces of a cell
!
! Description:
!   FaceToCellCoord_ maps points on [-1, 1] to each face of a unit
!   triangle and of a biunit quadrangle. The points are the two ends and
!   the midpoint of [-1, 1]. The face vertices are 1-2, 2-3, 3-1 for the
!   triangle and 1-2, 2-3, 3-4, 4-1 for the quadrangle.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE ReferenceElement_Method, ONLY: FaceToCellCoord_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: eta(2, 3) = RESHAPE( &
                        [-1.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP, &
                         1.0_DFP, 1.0_DFP], [2, 3])
!! row 1: points on [-1, 1], row 2: weights, which the routine ignores

! Test 1: faces of a unit triangle
BLOCK
  REAL(DFP) :: xij(2, 3)
  INTEGER(I4B), PARAMETER :: facecon(2, 3) = RESHAPE( &
                             [1, 2, 2, 3, 3, 1], [2, 3])
  INTEGER(I4B) :: iface

  xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
                [2, 3])

  DO iface = 1, 3
    CALL CheckFace(Triangle, iface, xij, facecon(:, iface), "Triangle")
  END DO
END BLOCK

! Test 2: faces of a biunit quadrangle
BLOCK
  REAL(DFP) :: xij(2, 4)
  INTEGER(I4B), PARAMETER :: facecon(2, 4) = RESHAPE( &
                             [1, 2, 2, 3, 3, 4, 4, 1], [2, 4])
  INTEGER(I4B) :: iface

  xij = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP, &
                 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])

  DO iface = 1, 4
    CALL CheckFace(Quadrangle, iface, xij, facecon(:, iface), &
                   "Quadrangle")
  END DO
END BLOCK

CONTAINS

! Map eta to one face and compare with the formula
SUBROUTINE CheckFace(elemTopo, iface, xij, con, label)
  INTEGER(I4B), INTENT(IN) :: elemTopo
  INTEGER(I4B), INTENT(IN) :: iface
  REAL(DFP), INTENT(IN) :: xij(:, :)
  INTEGER(I4B), INTENT(IN) :: con(2)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP) :: ans(3, 5), expected(2, 3)
  INTEGER(I4B) :: nrow, ncol, iq
  CHARACTER(1) :: fstr

  CALL FaceToCellCoord_(elemTopo=elemTopo, localFaceNumber=iface, &
                        xij=xij, eta=eta, ans=ans, nrow=nrow, ncol=ncol)

  DO iq = 1, 3
    expected(:, iq) = 0.5_DFP * (1.0_DFP - eta(1, iq)) * xij(:, con(1)) &
                      + 0.5_DFP * (1.0_DFP + eta(1, iq)) * xij(:, con(2))
  END DO

  WRITE (fstr, "(I1)") iface
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, &
          label//" face "//fstr//": nrow = 2, ncol = 3")
  CALL OK(ALL(ABS(ans(1:2, 1:3) - expected) .LT. tol), &
          label//" face "//fstr//": points")
END SUBROUTINE CheckFace

END PROGRAM main
