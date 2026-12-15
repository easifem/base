!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate by order on triangle and tetrahedron, all orders
!
! The economical rules end at order 20 (triangle) and 21 (tetrahedron).
! Initiate failed above these orders, and for order 0 on a triangle
! (easifem/base#1155).
! The integral of x^n is 1 / ((n + 1)(n + 2)) on the unit triangle and
! 1 / ((n + 1)(n + 2)(n + 3)) on the unit tetrahedron.
!
! The stored economical rules of the tetrahedron are not accurate to double
! precision. So, up to order 21, the test only checks that Initiate gives
! the rule of QuadraturePoint_Tetrahedron.

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle3
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: QuadraturePoint_Tetrahedron
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
INTEGER(I4B), PARAMETER :: orders(6) = [0, 2, 20, 21, 22, 23]
INTEGER(I4B) :: ii, n
REAL(DFP) :: exact

DO ii = 1, SIZE(orders)
  n = orders(ii)
  exact = 1.0_DFP / REAL((n + 1) * (n + 2), DFP)
  CALL Check(Triangle3, n, 2_I4B, 0.5_DFP, exact, "triangle")
  exact = exact / REAL(n + 3, DFP)
  CALL Check(Tetrahedron4, n, 3_I4B, 1.0_DFP / 6.0_DFP, exact, &
             "tetrahedron")
END DO

! Biunit triangle and a triangle in 3D, with a tensor product rule
BLOCK
  TYPE(QuadraturePoint_) :: obj
  REAL(DFP) :: xij(3, 3)

  CALL Initiate(obj=obj, elemType=Triangle3, domainName="BIUNIT", &
                order=22_I4B, quadratureType=gl)
  CALL OK(ABS(SUM(obj%points(3, :)) - 2.0_DFP) .LT. tol, &
          "biunit triangle, order 22: area")

  xij(:, 1) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP, 1.0_DFP]
  xij(:, 3) = [0.0_DFP, 3.0_DFP, 1.0_DFP]
  CALL Initiate(obj=obj, elemType=Triangle3, domainName="UNIT", &
                order=22_I4B, quadratureType=gl, xij=xij)
  CALL OK(obj%txi .EQ. 3 .AND. &
          ABS(SUM(obj%points(4, :)) - 3.0_DFP) .LT. tol, &
          "triangle in 3D, order 22: area")
END BLOCK

CONTAINS

! Checks the number of points, the measure and the integral of x^order
SUBROUTINE Check(elemType, order, nsd, measure, integral, label)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the integrand
  INTEGER(I4B), INTENT(IN) :: nsd
  !! dimension of the element
  REAL(DFP), INTENT(IN) :: measure
  !! exact area or volume
  REAL(DFP), INTENT(IN) :: integral
  !! exact integral of x^order
  CHARACTER(*), INTENT(IN) :: label
  !! name of the element

  TYPE(QuadraturePoint_) :: obj
  REAL(DFP), ALLOCATABLE :: rule(:, :)
  INTEGER(I4B) :: tnips
  CHARACTER(32) :: astr

  WRITE (astr, "(A, I0)") label//", order ", order
  CALL Initiate(obj=obj, elemType=elemType, domainName="UNIT", &
                order=order, quadratureType=gl)
  tnips = GetTotalQuadraturePoints(elemType=elemType, p=order, q=order, &
                                   r=order, quadratureType1=gl, &
                                   quadratureType2=gl, quadratureType3=gl)

  CALL OK(ALL(SHAPE(obj%points) .EQ. [nsd + 1, tnips]), &
          TRIM(astr)//": size")

  IF (elemType .EQ. Triangle3) THEN
    rule = QuadraturePoint_Triangle(order=order, quadType=gl, &
                                    refTriangle="UNIT")
  ELSE
    rule = QuadraturePoint_Tetrahedron(order=order, quadType=gl, &
                                       refTetrahedron="UNIT")
  END IF
  CALL OK(MAXVAL(ABS(obj%points - rule)) .LT. tol, &
          TRIM(astr)//": same rule as from the order")

  IF (elemType .EQ. Tetrahedron4 .AND. order .LE. 21) RETURN

  CALL OK(ABS(SUM(obj%points(nsd + 1, :)) - measure) .LT. tol, &
          TRIM(astr)//": measure")
  CALL OK(ABS(SUM(obj%points(1, :)**order * obj%points(nsd + 1, :)) &
              - integral) .LT. tol, TRIM(astr)//": integral of x^order")
END SUBROUTINE Check

END PROGRAM main
