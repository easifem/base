!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: OrthogonalEvalAll with higher order element names

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle6
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: Line3 gives the same values as Line
BLOCK
  REAL(DFP) :: xij(1, 4)
  REAL(DFP), ALLOCATABLE :: y1(:, :), y2(:, :)

  xij(1, :) = [-1.0_DFP, -0.3_DFP, 0.4_DFP, 1.0_DFP]

  y1 = OrthogonalEvalAll(order=2_I4B, elemType=Line, xij=xij, &
                         domainName="BIUNIT", basisType=poly%Legendre)
  y2 = OrthogonalEvalAll(order=2_I4B, elemType=Line3, xij=xij, &
                         domainName="BIUNIT", basisType=poly%Legendre)

  CALL OK(ALL(SHAPE(y2) .EQ. [4, 3]), "Line3: shape")
  CALL OK(MAXVAL(ABS(y1 - y2)) .LT. tol, "Line3 equals Line")
END BLOCK

! Test 2: Triangle6 gives the same values as Triangle
BLOCK
  REAL(DFP) :: xij(2, 3)
  REAL(DFP), ALLOCATABLE :: y1(:, :), y2(:, :)

  xij(1, :) = [0.1_DFP, 0.5_DFP, 0.2_DFP]
  xij(2, :) = [0.2_DFP, 0.3_DFP, 0.7_DFP]

  y1 = OrthogonalEvalAll(order=2_I4B, elemType=Triangle, xij=xij, &
                         domainName="UNIT", basisType=poly%Legendre)
  y2 = OrthogonalEvalAll(order=2_I4B, elemType=Triangle6, xij=xij, &
                         domainName="UNIT", basisType=poly%Legendre)

  CALL OK(ALL(SHAPE(y2) .EQ. [3, 6]), "Triangle6: shape")
  CALL OK(MAXVAL(ABS(y1 - y2)) .LT. tol, "Triangle6 equals Triangle")
END BLOCK

! Test 3: Quadrangle9 with OrthogonalEvalAll_ gives the same values
BLOCK
  REAL(DFP) :: xij(2, 3), ans1(3, 9), ans2(3, 9)
  INTEGER(I4B) :: nrow, ncol

  xij(1, :) = [-0.5_DFP, 0.25_DFP, 0.9_DFP]
  xij(2, :) = [0.5_DFP, -1.0_DFP, 0.35_DFP]

  CALL OrthogonalEvalAll_(order=2_I4B, elemType=Quadrangle, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre, &
                          ans=ans1, nrow=nrow, ncol=ncol)
  CALL OrthogonalEvalAll_(order=2_I4B, elemType=Quadrangle9, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre, &
                          ans=ans2, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 9, "Quadrangle9: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans1 - ans2)) .LT. tol, &
          "Quadrangle9 equals Quadrangle")
END BLOCK

! Test 4: an unsupported element gives sizes 0 (an error is printed)
BLOCK
  REAL(DFP) :: xij(1, 2), ans(2, 2)
  REAL(DFP), ALLOCATABLE :: y(:, :)
  INTEGER(I4B) :: nrow, ncol

  xij(1, :) = [0.0_DFP, 0.5_DFP]

  CALL OrthogonalEvalAll_(order=1_I4B, elemType=Point, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre, &
                          ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "Point: nrow = ncol = 0")

  y = OrthogonalEvalAll(order=1_I4B, elemType=Point, xij=xij, &
                        domainName="BIUNIT", basisType=poly%Legendre)
  CALL OK(SIZE(y) .EQ. 0, "Point: empty result")
END BLOCK

END PROGRAM main
