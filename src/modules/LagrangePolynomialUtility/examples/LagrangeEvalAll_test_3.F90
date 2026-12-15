!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeEvalAll for prisms and pyramids
!
! Prism polynomials are 1 at their node and 0 at the other nodes.
! Pyramids are not supported yet; they give zeros and print an error to
! stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6), x(3, 2)

xij = RESHAPE([0, 0, 0, 1, 0, 0, 0, 1, 0, &
               0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])
x = RESHAPE([0.2_DFP, 0.2_DFP, 0.0_DFP, 0.1_DFP, 0.3_DFP, 0.5_DFP], [3, 2])

! Test 1: prism polynomials at the nodes and at two points
BLOCK
  REAL(DFP) :: ans(6, 6), ans2(2, 6), eye(6, 6)
  INTEGER(I4B) :: ii
  ans = LagrangeEvalAll(order=1_I4B, elemType=Prism, x=xij, xij=xij, &
                        domainName="UNIT")
  eye = 0.0_DFP
  DO ii = 1, 6
    eye(ii, ii) = 1.0_DFP
  END DO
  CALL OK(ALL(ABS(ans - eye) .LT. 1.0E-10_DFP), "Prism: delta at nodes")
  ans2 = LagrangeEvalAll(order=1_I4B, elemType=Prism, x=x, xij=xij, &
                         domainName="UNIT")
  CALL OK(ALL(ABS(SUM(ans2, dim=2) - 1.0_DFP) .LT. 1.0E-10_DFP), &
          "Prism: values sum to 1")
END BLOCK

! Test 2: values are zeros for a pyramid
BLOCK
  REAL(DFP) :: ans(2, 5), xij5(3, 5)
  xij5 = xij(:, 1:5)
  ans = LagrangeEvalAll(order=1_I4B, elemType=Pyramid, x=x, xij=xij5, &
                        domainName="BIUNIT")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "Pyramid values: zeros")
END BLOCK

END PROGRAM main
