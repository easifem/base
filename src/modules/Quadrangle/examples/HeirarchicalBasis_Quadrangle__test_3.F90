!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing HeirarchicalBasis_Quadrangle_ cell modes for all eight
! listings of a quadrangle

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: HeirarchicalBasis_Quadrangle_
IMPLICIT NONE

! The physical square [-1,1]^2 has global vertex numbers g at its corners.
! An element can list it in eight ways (four rotations, each possibly
! reflected). With the code from FaceShapeMetaData_Quadrangle, the cell
! modes must be the same function of the physical point for every
! listing. Order 4 gives 9 cell modes, with Lobatto degrees 2 to 4.
! The edges have order 1, so the columns are 4 vertex and 9 cell modes.
INTEGER(I4B), PARAMETER :: p = 4, m = (p - 1)**2, np = 3
INTEGER(I4B), PARAMETER :: g(4) = [5, 2, 7, 9]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: corner(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                 1.0_DFP], [2, 4])
REAL(DFP) :: xp(2, np), ref(np, m), err
INTEGER(I4B) :: r, s, perm(4), ii
LOGICAL :: first

! physical points
xp(:, 1) = [0.2_DFP, -0.3_DFP]
xp(:, 2) = [-0.6_DFP, 0.45_DFP]
xp(:, 3) = [0.7_DFP, 0.8_DFP]

first = .TRUE.
err = 0.0_DFP

DO s = 1, -1, -2
  DO r = 0, 3
    ! local corner ii sits at physical corner perm(ii)
    DO ii = 1, 4
      perm(ii) = MODULO(r + s * (ii - 1), 4) + 1
    END DO
    CALL Compare(perm)
  END DO
END DO

! Test 1: the cell modes agree for all eight listings
CALL OK(err .LT. tol, "cell modes agree for all eight listings")

CONTAINS

SUBROUTINE Compare(pm)
  INTEGER(I4B), INTENT(IN) :: pm(4)
  !! local corner i sits at physical corner pm(i)

  REAL(DFP) :: rot(2, 2), b(2), xij(2, np), ans(np, 4 + m)
  INTEGER(I4B) :: face(4), sorted(4), fo(3), nrow, ncol, jj

  ! physical point = rot * local point + b
  rot(:, 1) = 0.5_DFP * (corner(:, pm(2)) - corner(:, pm(1)))
  rot(:, 2) = 0.5_DFP * (corner(:, pm(4)) - corner(:, pm(1)))
  b = corner(:, pm(1)) + rot(:, 1) + rot(:, 2)

  ! rot is orthogonal, so local point = TRANSPOSE(rot) * (x - b)
  DO jj = 1, np
    xij(:, jj) = MATMUL(TRANSPOSE(rot), xp(:, jj) - b)
  END DO

  face = g(pm)
  CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                    faceOrient=fo)

  CALL HeirarchicalBasis_Quadrangle_(pb=p, qb=p, pe3=1_I4B, pe4=1_I4B, &
         qe1=1_I4B, qe2=1_I4B, xij=xij, pe3Orient=1_I4B, pe4Orient=1_I4B, &
         qe1Orient=1_I4B, qe2Orient=1_I4B, faceOrient=fo, ans=ans, &
         nrow=nrow, ncol=ncol)

  IF (first) THEN
    ref = ans(:, 5:4 + m)
    first = .FALSE.
  END IF

  err = MAX(err, MAXVAL(ABS(ans(:, 5:4 + m) - ref)))
END SUBROUTINE Compare

END PROGRAM main
