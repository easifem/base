!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Points on a face mapped between the local and canonical order
!
! Description:
!   A face with fixed global vertex numbers is listed in every local
!   order: 2 for a line, 8 for a quadrangle and 6 for a triangle.
!   For each order, FaceShapeMetaData_* (or the sign rule of a line)
!   gives the orientation code and the canonical vertex order.
!
!   FaceLocalToCanonical_ must send local vertex i to the canonical
!   vertex with the same global number. FaceCanonicalToLocal_ must send
!   the points back. Two listings of the same face must give the same
!   canonical point for the same physical vertex.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE ReferenceElement_Method, ONLY: FaceCanonicalToLocal_
USE ReferenceElement_Method, ONLY: FaceLocalToCanonical_
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: line face, both listings
BLOCK
  INTEGER(I4B), PARAMETER :: glob(2) = [7, 3]
  REAL(DFP), PARAMETER :: refVert(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], &
                                                  [1, 2])
  REAL(DFP), PARAMETER :: pt(1, 1) = RESHAPE([0.3_DFP], [1, 1])
  INTEGER(I4B) :: face(2), sorted(2), orient(1), ilist
  LOGICAL :: isok

  isok = .TRUE.
  DO ilist = 1, 2
    face = glob
    IF (ilist .EQ. 2) face = glob(2:1:-1)
    sorted = [MINVAL(face), MAXVAL(face)]
    orient(1) = 1
    IF (face(1) .GT. face(2)) orient(1) = -1
    CALL CheckOrder(Line, orient, face, sorted, refVert, pt, isok)
  END DO
  CALL OK(isok, "Line: vertices go to the canonical vertices")
END BLOCK

! Test 2: quadrangle face, all 8 listings
BLOCK
  INTEGER(I4B), PARAMETER :: glob(4) = [5, 9, 7, 3]
  REAL(DFP), PARAMETER :: refVert(2, 4) = RESHAPE( &
                          [-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP, &
                           1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
  REAL(DFP), PARAMETER :: pt(2, 1) = RESHAPE([0.3_DFP, -0.6_DFP], [2, 1])
  INTEGER(I4B) :: face(4), sorted(4), orient(3), ilist, ii, rot
  LOGICAL :: isok

  isok = .TRUE.
  DO ilist = 1, 8
    rot = MOD(ilist - 1, 4)
    DO ii = 1, 4
      IF (ilist .LE. 4) THEN
        face(ii) = glob(MOD(rot + ii - 1, 4) + 1)
      ELSE
        face(ii) = glob(MOD(rot - ii + 1 + 8, 4) + 1)
      END IF
    END DO
    CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                      faceOrient=orient)
    CALL CheckOrder(Quadrangle, orient, face, sorted, refVert, pt, isok)
  END DO
  CALL OK(isok, "Quadrangle: vertices go to the canonical vertices")
END BLOCK

! Test 3: triangle face, all 6 listings, unit and biunit
BLOCK
  INTEGER(I4B), PARAMETER :: glob(3) = [8, 2, 6]
  INTEGER(I4B), PARAMETER :: perms(3, 6) = RESHAPE( &
                             [1, 2, 3, 2, 3, 1, 3, 1, 2, 1, 3, 2, 3, 2, 1, &
                              2, 1, 3], [3, 6])
  REAL(DFP), PARAMETER :: unitVert(2, 3) = RESHAPE( &
                          [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                           1.0_DFP], [2, 3])
  REAL(DFP), PARAMETER :: biunitVert(2, 3) = RESHAPE( &
                          [-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                           -1.0_DFP, 1.0_DFP], [2, 3])
  REAL(DFP), PARAMETER :: unitPt(2, 1) = RESHAPE([0.2_DFP, 0.5_DFP], &
                                                 [2, 1])
  REAL(DFP), PARAMETER :: biunitPt(2, 1) = RESHAPE([-0.6_DFP, 0.0_DFP], &
                                                   [2, 1])
  INTEGER(I4B) :: face(3), sorted(3), orient(2), ilist
  LOGICAL :: isok, isokB

  isok = .TRUE.
  isokB = .TRUE.
  DO ilist = 1, 6
    face = glob(perms(:, ilist))
    CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                    faceOrient=orient)
    CALL CheckOrder(Triangle, orient, face, sorted, unitVert, unitPt, &
                    isok)
    CALL CheckOrder(Triangle, orient, face, sorted, biunitVert, biunitPt, &
                    isokB, "BIUNIT")
  END DO
  CALL OK(isok, "Triangle (unit): vertices go to the canonical vertices")
  CALL OK(isokB, &
          "Triangle (biunit): vertices go to the canonical vertices")
END BLOCK

! Test 4: master and slave listings of a quadrangle face meet
BLOCK
  INTEGER(I4B) :: faceM(4), faceS(4), sorted(4), orientM(3), orientS(3)
  REAL(DFP) :: etaM(2, 1), canon(2, 1), etaS(2, 1)
  INTEGER(I4B) :: nrow, ncol

  ! the same face, listed in a different order by the slave
  faceM = [5, 9, 7, 3]
  faceS = [9, 5, 3, 7]
  CALL FaceShapeMetaData_Quadrangle(face=faceM, sorted_face=sorted, &
                                    faceOrient=orientM)
  CALL FaceShapeMetaData_Quadrangle(face=faceS, sorted_face=sorted, &
                                    faceOrient=orientS)

  ! a point near vertex 9, which is local vertex 2 of the master
  etaM(:, 1) = [0.9_DFP, -0.8_DFP]
  CALL FaceLocalToCanonical_(faceTopo=Quadrangle, faceOrient=orientM, &
                             eta=etaM, ans=canon, nrow=nrow, ncol=ncol)
  CALL FaceCanonicalToLocal_(faceTopo=Quadrangle, faceOrient=orientS, &
                             eta=canon, ans=etaS, nrow=nrow, ncol=ncol)

  ! The slave axis 1 runs from 9 to 5, against the master axis 1 (5 to
  ! 9). The slave axis 2 runs from 9 to 7, along the master axis 2 (5 to
  ! 3). So the slave point is (-0.9, -0.8).
  CALL OK(ALL(ABS(etaS(:, 1) - [-0.9_DFP, -0.8_DFP]) .LT. tol), &
          "Quadrangle: master point found in the slave frame")
END BLOCK

CONTAINS

! Checks one listing: local vertex i must go to the canonical vertex k
! with sorted(k) = face(i), and pt must come back after the inverse
SUBROUTINE CheckOrder(faceTopo, orient, face, sorted, refVert, pt, isok, &
                      refTriangle)
  INTEGER(I4B), INTENT(IN) :: faceTopo
  INTEGER(I4B), INTENT(IN) :: orient(:)
  INTEGER(I4B), INTENT(IN) :: face(:)
  INTEGER(I4B), INTENT(IN) :: sorted(:)
  REAL(DFP), INTENT(IN) :: refVert(:, :)
  REAL(DFP), INTENT(IN) :: pt(:, :)
  LOGICAL, INTENT(INOUT) :: isok
  CHARACTER(*), OPTIONAL, INTENT(IN) :: refTriangle

  REAL(DFP) :: canon(3, 4), back(3, 4)
  INTEGER(I4B) :: nv, ii, kk, nrow, ncol, xidim

  nv = SIZE(face)
  xidim = SIZE(refVert, 1)

  CALL FaceLocalToCanonical_(faceTopo=faceTopo, faceOrient=orient, &
                             eta=refVert, ans=canon, nrow=nrow, &
                             ncol=ncol, refTriangle=refTriangle)
  isok = isok .AND. (nrow .EQ. xidim) .AND. (ncol .EQ. nv)

  DO ii = 1, nv
    kk = FINDLOC(sorted, face(ii), 1)
    isok = isok .AND. &
           ALL(ABS(canon(1:xidim, ii) - refVert(:, kk)) .LT. tol)
  END DO

  CALL FaceLocalToCanonical_(faceTopo=faceTopo, faceOrient=orient, &
                             eta=pt, ans=canon, nrow=nrow, ncol=ncol, &
                             refTriangle=refTriangle)
  CALL FaceCanonicalToLocal_(faceTopo=faceTopo, faceOrient=orient, &
                             eta=canon(1:xidim, 1:1), ans=back, &
                             nrow=nrow, ncol=ncol, refTriangle=refTriangle)
  isok = isok .AND. ALL(ABS(back(1:xidim, 1) - pt(:, 1)) .LT. tol)
END SUBROUTINE CheckOrder

END PROGRAM main
