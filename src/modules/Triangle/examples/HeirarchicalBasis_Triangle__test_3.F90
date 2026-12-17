!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing HeirarchicalBasis_Triangle_ cell modes for all six
! listings of a triangle

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasis_Triangle_
IMPLICIT NONE

! A triangle with global vertices 1, 2 and 3 can be listed in six ways.
! With the code (r, sigma) from FaceShapeMetaData_Triangle, the cell
! modes must be the same function of the global vertices for every
! listing. Order 5 gives 6 cell modes, with kernels of degree 0 to 2.
! The edges have order 1, so the columns are 3 vertex and 6 cell modes.
INTEGER(I4B), PARAMETER :: p = 5, m = (p - 1) * (p - 2) / 2, np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: mu(3, np), ref(np, m), err
INTEGER(I4B) :: perm(3), i, j, k
LOGICAL :: first

! points in global barycentric coordinates
mu(:, 1) = [0.2_DFP, 0.3_DFP, 0.5_DFP]
mu(:, 2) = [0.6_DFP, 0.1_DFP, 0.3_DFP]
mu(:, 3) = [0.15_DFP, 0.55_DFP, 0.3_DFP]

first = .TRUE.
err = 0.0_DFP

DO i = 1, 3
  DO j = 1, 3
    DO k = 1, 3
      IF (i == j .OR. i == k .OR. j == k) CYCLE
      perm = [i, j, k]
      CALL Compare(perm)
    END DO
  END DO
END DO

! Test 1: the cell modes agree for all six listings
CALL OK(err .LT. tol, "cell modes agree for all six listings")

CONTAINS

SUBROUTINE Compare(g)
  INTEGER(I4B), INTENT(IN) :: g(3)
  !! g(i) is the global number of local vertex i

  REAL(DFP) :: xij(2, np), ans(np, 3 + m)
  INTEGER(I4B) :: face(3), sorted(3), fo(2), nrow, ncol

  face = g
  CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                  faceOrient=fo)

  ! UNIT triangle: x = lambda(2), y = lambda(3)
  xij(1, :) = mu(g(2), :)
  xij(2, :) = mu(g(3), :)

  CALL HeirarchicalBasis_Triangle_(order=p, pe1=1_I4B, pe2=1_I4B, &
         pe3=1_I4B, xij=xij, refTriangle="UNIT", edgeOrient1=1_I4B, &
         edgeOrient2=1_I4B, edgeOrient3=1_I4B, faceOrient=fo, ans=ans, &
         nrow=nrow, ncol=ncol)

  IF (first) THEN
    ref = ans(:, 4:3 + m)
    first = .FALSE.
  END IF

  err = MAX(err, MAXVAL(ABS(ans(:, 4:3 + m) - ref)))
END SUBROUTINE Compare

END PROGRAM main
