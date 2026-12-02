!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing LagrangeCoeff_Hexahedron and LagrangeCoeff_Hexahedron_,
! coefficients of Lagrange polynomials on a hexahedron

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: LagrangeDegree_Hexahedron
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: xij(:, :), v(:, :), eye(:, :)
INTEGER(I4B) :: n, ii

! Order 1: 8 nodes, the vertices of [-1, 1]^3
! v(i, j) is monomial j at node i, so v * coeff must be the identity
xij = EquidistancePoint_Hexahedron(order=1_I4B)
n = SIZE(xij, 2)
v = MonomialVandermonde(order=1_I4B, nodes=xij)
ALLOCATE (eye(n, n))
eye = 0.0_DFP
DO ii = 1, n
  eye(ii, ii) = 1.0_DFP
END DO

! Test 1: all coefficients at once, monomial basis
BLOCK
  REAL(DFP) :: c(8, 8)

  c = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij, &
                               basisType=poly%monomial)
  CALL OK(MAXVAL(ABS(MATMUL(v, c) - eye)) .LT. tol, &
          "monomial: v * coeff is the identity")
END BLOCK

! Test 2: coefficients of the i-th polynomial from the nodes
BLOCK
  REAL(DFP) :: c(8, 8), ci(8)

  c = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij, &
                               basisType=poly%monomial)
  ci = LagrangeCoeff_Hexahedron(order=1_I4B, i=3_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(ci - c(:, 3))) .LT. tol, &
          "i=3 from xij: column 3 of all coefficients")
END BLOCK

! Test 3: coefficients of the i-th polynomial from the Vandermonde matrix
BLOCK
  REAL(DFP) :: c(8, 8), ci(8)

  c = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij, &
                               basisType=poly%monomial)
  ci = LagrangeCoeff_Hexahedron(order=1_I4B, i=5_I4B, v=v, &
                                isVandermonde=.TRUE.)
  CALL OK(MAXVAL(ABS(ci - c(:, 5))) .LT. tol, &
          "i=5 from v: column 5 of all coefficients")
END BLOCK

! Test 4: Legendre basis with a different order in each direction
! t(i, j) is basis j at node i, so t * coeff must be the identity
BLOCK
  REAL(DFP), ALLOCATABLE :: x2(:, :), t(:, :), c(:, :), eye2(:, :)
  INTEGER(I4B) :: m

  x2 = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  m = SIZE(x2, 2)
  t = TensorProdBasis_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=x2, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%legendre, &
                                 basisType3=poly%legendre)
  c = LagrangeCoeff_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=x2, &
                               basisType1=poly%legendre, &
                               basisType2=poly%legendre, &
                               basisType3=poly%legendre)
  ALLOCATE (eye2(m, m))
  eye2 = 0.0_DFP
  DO ii = 1, m
    eye2(ii, ii) = 1.0_DFP
  END DO
  CALL OK(MAXVAL(ABS(MATMUL(t, c) - eye2)) .LT. tol, &
          "Legendre p=2,q=1,r=1: t * coeff is the identity")
END BLOCK

! Test 5: the subroutines write into larger arrays
BLOCK
  REAL(DFP) :: c(8, 8), ans(10, 10), ans1(10)
  INTEGER(I4B) :: nrow, ncol, tsize

  c = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij, &
                               basisType=poly%monomial)
  CALL LagrangeCoeff_Hexahedron_(order=1_I4B, xij=xij, &
                                 basisType=poly%monomial, ans=ans, &
                                 nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "subroutine: nrow=8, ncol=8")
  CALL OK(MAXVAL(ABS(ans(1:8, 1:8) - c)) .LT. tol, &
          "subroutine: same coefficients as the function")

  CALL LagrangeCoeff_Hexahedron_(order=1_I4B, i=2_I4B, xij=xij, &
                                 ans=ans1, tsize=tsize)
  CALL OK(tsize .EQ. 8, "subroutine i=2: tsize=8")
  CALL OK(MAXVAL(ABS(ans1(1:8) - c(:, 2))) .LT. tol, &
          "subroutine i=2: column 2")
END BLOCK

! Test 6: basisType is optional, the default is the monomial basis
BLOCK
  REAL(DFP) :: c(8, 8)

  c = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(MATMUL(v, c) - eye)) .LT. tol, &
          "default basisType: v * coeff is the identity")
END BLOCK

DEALLOCATE (xij, v, eye)

CONTAINS

FUNCTION MonomialVandermonde(order, nodes) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the Lagrange space
  REAL(DFP), INTENT(IN) :: nodes(:, :)
  !! nodes in xij format
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! ans(i, j) is monomial j at node i
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  INTEGER(I4B) :: i, j

  d = LagrangeDegree_Hexahedron(order=order)
  ALLOCATE (ans(SIZE(nodes, 2), SIZE(d, 1)))
  DO j = 1, SIZE(d, 1)
    DO i = 1, SIZE(nodes, 2)
      ans(i, j) = nodes(1, i)**d(j, 1) * nodes(2, i)**d(j, 2) &
                  * nodes(3, i)**d(j, 3)
    END DO
  END DO
END FUNCTION MonomialVandermonde

END PROGRAM main
