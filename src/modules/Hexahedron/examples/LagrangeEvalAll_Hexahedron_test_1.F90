!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing LagrangeEvalAll_Hexahedron and
! LagrangeEvalAll_Hexahedron_, values of all Lagrange polynomials

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeEvalAll_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeEvalAll_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: xij(:, :), eye(:, :)
INTEGER(I4B) :: n, ii

! Order 2: 27 nodes; Lagrange polynomial j is 1 at node j, 0 at the rest
xij = EquidistancePoint_Hexahedron(order=2_I4B)
n = SIZE(xij, 2)
ALLOCATE (eye(n, n))
eye = 0.0_DFP
DO ii = 1, n
  eye(ii, ii) = 1.0_DFP
END DO

! Test 1: at the nodes the values are the identity matrix
BLOCK
  REAL(DFP) :: v(27, 27), x(3, 27)

  x = xij
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij)
  CALL OK(MAXVAL(ABS(v - eye)) .LT. tol, "monomial: identity at nodes")
END BLOCK

! Test 2: another basis for the coefficients gives the same polynomials
BLOCK
  REAL(DFP) :: v(27, 27), x(3, 27)

  x = xij
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, &
                                 basisType=poly%legendre)
  CALL OK(MAXVAL(ABS(v - eye)) .LT. tol, "Legendre: identity at nodes")
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, &
                                 basisType=poly%hierarchical)
  CALL OK(MAXVAL(ABS(v - eye)) .LT. tol, "hierarchical: identity at nodes")
END BLOCK

! Test 3: one point, the values sum to 1
BLOCK
  REAL(DFP) :: v(27), x(3)

  x = [0.2_DFP, -0.4_DFP, 0.6_DFP]
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij)
  CALL OK(ABS(SUM(v) - 1.0_DFP) .LT. tol, "one point: partition of unity")
  x = xij(:, 5)
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij)
  CALL OK(MAXVAL(ABS(v - eye(:, 5))) .LT. tol, "one point: node 5 gives e5")
END BLOCK

! Test 4: compute the coefficients once, then reuse them
BLOCK
  REAL(DFP) :: v(27, 27), w(27, 27), x(3, 27), coeff(27, 27)

  x = xij
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, coeff=coeff, &
                                 firstCall=.TRUE._LGT)
  w = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, coeff=coeff, &
                                 firstCall=.FALSE._LGT)
  CALL OK(MAXVAL(ABS(w - v)) .LT. tol, "reused coeff: same values")
END BLOCK

! Test 5: the subroutines write into larger arrays
BLOCK
  REAL(DFP) :: v(27, 27), x(3, 27), ans(30, 30), ans1(30), p(3)
  INTEGER(I4B) :: nrow, ncol, tsize

  x = xij
  v = LagrangeEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij)
  CALL LagrangeEvalAll_Hexahedron_(order=2_I4B, x=x, xij=xij, ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 27 .AND. ncol .EQ. 27, "subroutine: nrow=ncol=27")
  CALL OK(MAXVAL(ABS(ans(1:27, 1:27) - v)) .LT. tol, &
          "subroutine: same values as the function")

  p = xij(:, 9)
  CALL LagrangeEvalAll_Hexahedron_(order=2_I4B, x=p, xij=xij, ans=ans1, &
                                   tsize=tsize)
  CALL OK(tsize .EQ. 27, "subroutine, one point: tsize=27")
  CALL OK(MAXVAL(ABS(ans1(1:27) - eye(:, 9))) .LT. tol, &
          "subroutine, one point: node 9 gives e9")
END BLOCK

DEALLOCATE (xij, eye)

END PROGRAM main
