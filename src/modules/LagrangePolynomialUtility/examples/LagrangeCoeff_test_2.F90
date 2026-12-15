!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Coefficients of one Lagrange polynomial from the nodes, from the
! Vandermonde matrix and from its LU decomposition

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Lapack_Method, ONLY: GetLU
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: quadratic polynomial of the middle node, 1 - x^2
BLOCK
  REAL(DFP) :: xij(1, 3), coeff(3)
  xij(1, :) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  coeff = LagrangeCoeff(order=2_I4B, elemType=Line, i=2_I4B, xij=xij)
  CALL OK(ALL(ABS(coeff - [1.0_DFP, 0.0_DFP, -1.0_DFP]) &
              .LT. 1.0E-12_DFP), "Line: coefficients of 1 - x^2")
END BLOCK

! Test 2: the overloads agree on each element
CALL TestElement(elemType=Line, order=3_I4B, label="Line")
CALL TestElement(elemType=Triangle, order=2_I4B, label="Triangle")
CALL TestElement(elemType=Quadrangle, order=2_I4B, label="Quadrangle")
CALL TestElement(elemType=Tetrahedron, order=2_I4B, label="Tetrahedron")
CALL TestElement(elemType=Hexahedron, order=1_I4B, label="Hexahedron")

CONTAINS

SUBROUTINE TestElement(elemType, order, label)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the polynomials
  CHARACTER(*), INTENT(IN) :: label
  !! name of the element

  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  REAL(DFP), ALLOCATABLE :: xij(:, :), v(:, :), lu(:, :), coeff(:, :), &
                            c1(:), unit(:)
  INTEGER(I4B), ALLOCATABLE :: ipiv(:)
  INTEGER(I4B) :: i, n, info
  LOGICAL(LGT) :: ok1, ok2, ok3, ok4

  xij = EquidistancePoint(order=order, elemType=elemType)
  v = LagrangeVandermonde(xij=xij, order=order, elemType=elemType)
  coeff = LagrangeCoeff(order=order, elemType=elemType, xij=xij)
  n = SIZE(xij, 2)

  ALLOCATE (lu(n, n), ipiv(n), unit(n))
  lu = v
  CALL GetLU(A=lu, IPIV=ipiv, info=info)
  CALL OK(info .EQ. 0, label//": LU decomposition of V")

  ok1 = .TRUE.
  ok2 = .TRUE.
  ok3 = .TRUE.
  ok4 = .TRUE.

  DO i = 1, n
    unit = 0.0_DFP
    unit(i) = 1.0_DFP

    c1 = LagrangeCoeff(order=order, elemType=elemType, i=i, xij=xij)
    ok1 = ok1 .AND. ALL(ABS(MATMUL(v, c1) - unit) .LT. tol)
    ok2 = ok2 .AND. ALL(ABS(coeff(:, i) - c1) .LT. tol)

    c1 = LagrangeCoeff(order=order, elemType=elemType, i=i, v=v, &
                       isVandermonde=.TRUE.)
    ok3 = ok3 .AND. ALL(ABS(MATMUL(v, c1) - unit) .LT. tol)

    c1 = LagrangeCoeff(order=order, elemType=elemType, i=i, v=lu, &
                       ipiv=ipiv)
    ok4 = ok4 .AND. ALL(ABS(MATMUL(v, c1) - unit) .LT. tol)
  END DO

  CALL OK(ok1, label//": coefficients from the nodes")
  CALL OK(ok2, label//": column i of all coefficients")
  CALL OK(ok3, label//": coefficients from the Vandermonde matrix")
  CALL OK(ok4, label//": coefficients from the LU decomposition")
END SUBROUTINE TestElement
END PROGRAM main
