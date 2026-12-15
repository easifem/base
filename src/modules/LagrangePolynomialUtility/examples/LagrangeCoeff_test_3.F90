!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeCoeff for prisms and pyramids
!
! For a prism, V C = I, where V is the Vandermonde matrix.
! Pyramids are not supported yet; they give zero sizes and print an
! error to stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6)

xij = RESHAPE([0, 0, -1, 1, 0, -1, 0, 1, -1, &
               0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])

! Test 1: one polynomial of a prism, V c = e_1
BLOCK
  REAL(DFP) :: c(6), v(6, 6)
  c = LagrangeCoeff(order=1_I4B, elemType=Prism, i=1_I4B, xij=xij)
  v = LagrangeVandermonde(order=1_I4B, xij=xij, elemType=Prism)
  CALL OK(ALL(ABS(MATMUL(v, c) - [1, 0, 0, 0, 0, 0]) .LT. 1.0E-10_DFP), &
          "Prism, one polynomial: V c = e_1")
END BLOCK

! Test 2: all polynomials of a prism, V C = I
BLOCK
  REAL(DFP) :: c(6, 6), v(6, 6), eye(6, 6)
  INTEGER(I4B) :: ii
  c = LagrangeCoeff(order=1_I4B, elemType=Prism, xij=xij)
  v = LagrangeVandermonde(order=1_I4B, xij=xij, elemType=Prism)
  eye = 0.0_DFP
  DO ii = 1, 6
    eye(ii, ii) = 1.0_DFP
  END DO
  CALL OK(ALL(ABS(MATMUL(v, c) - eye) .LT. 1.0E-10_DFP), &
          "Prism, all polynomials: V C = I")
END BLOCK

! Test 3: the subroutines report zero sizes for a pyramid
BLOCK
  REAL(DFP) :: c1(5), c2(5, 5)
  INTEGER(I4B) :: tsize, nrow, ncol
  CALL LagrangeCoeff_(order=1_I4B, elemType=Pyramid, i=1_I4B, &
                      xij=xij(:, 1:5), ans=c1, tsize=tsize)
  CALL OK(tsize .EQ. 0_I4B, "Pyramid, one polynomial: tsize=0")
  CALL LagrangeCoeff_(order=1_I4B, elemType=Pyramid, xij=xij(:, 1:5), &
                      ans=c2, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, &
          "Pyramid, all polynomials: nrow=ncol=0")
END BLOCK

END PROGRAM main
