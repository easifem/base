!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Testing Initiate on a pyramid, from the order and from nips
!
! The volume is 1/3 for the unit pyramid and 4/3 for the biunit pyramid.

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid5
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
TYPE(QuadraturePoint_) :: obj

! Test 1: one order; the integral of z^2 is 1/30 of the base area
CALL Initiate(obj=obj, elemType=Pyramid5, domainName="UNIT", order=2_I4B, &
              quadratureType=gl)
CALL OK(obj%txi .EQ. 3 .AND. ALL([obj%nrow, obj%ncol] .EQ. [4, 8]), &
        "order, unit: size")
CALL OK(ABS(Integral(0_I4B) - 1.0_DFP / 3.0_DFP) .LT. tol, &
        "order, unit: volume")
CALL OK(ABS(Integral(2_I4B) - 1.0_DFP / 30.0_DFP) .LT. tol, &
        "order, unit: integral of z^2")

CALL Initiate(obj=obj, elemType=Pyramid13, domainName="BIUNIT", &
              order=2_I4B, quadratureType=gl)
CALL OK(ABS(Integral(0_I4B) - 4.0_DFP / 3.0_DFP) .LT. tol, &
        "order, biunit: volume")
CALL OK(ABS(Integral(2_I4B) - 4.0_DFP / 30.0_DFP) .LT. tol, &
        "order, biunit: integral of z^2")

! Test 2: orders 0, 2 and 4, with a Lobatto rule in y
CALL Initiate(obj=obj, elemType=Pyramid5, domainName="BIUNIT", p=0_I4B, &
              q=2_I4B, r=4_I4B, quadratureType1=gl, &
              quadratureType2=qp%GaussLegendreLobatto, quadratureType3=gl)
CALL OK(obj%ncol .EQ. 9 .AND. GetTotalQuadraturePoints( &
        elemType=Pyramid5, p=0_I4B, q=2_I4B, r=4_I4B, quadratureType1=gl, &
        quadratureType2=qp%GaussLegendreLobatto, quadratureType3=gl) &
        .EQ. 9, "p, q, r: size")
! the integral of z^4 is 1/105 of the base area
CALL OK(ABS(Integral(4_I4B) - 4.0_DFP / 105.0_DFP) .LT. tol, &
        "p, q, r: integral of z^4")

! Test 3: numbers of points, on a pyramid with twice the volume
BLOCK
  REAL(DFP) :: xij(3, 5)
  xij = RefCoord_Pyramid("BIUNIT")
  xij(1, :) = 2.0_DFP * xij(1, :) + xij(3, :)
  CALL Initiate(obj=obj, elemType=Pyramid5, domainName="BIUNIT", &
                nipsx=[1_I4B], nipsy=[2_I4B], nipsz=[3_I4B], &
                quadratureType1=gl, quadratureType2=gl, &
                quadratureType3=gl, xij=xij)
  CALL OK(ALL([obj%nrow, obj%ncol] .EQ. [4, 6]), "nips, xij: size")
  CALL OK(ABS(Integral(0_I4B) - 8.0_DFP / 3.0_DFP) .LT. tol, &
          "nips, xij: volume")
END BLOCK

! Test 4: the same number of points in each direction
CALL Initiate(obj=obj, elemType=Pyramid5, domainName="UNIT", nips=[3_I4B], &
              quadratureType=gl)
CALL OK(obj%ncol .EQ. 27, "nips: size")
CALL OK(ABS(Integral(4_I4B) - 1.0_DFP / 105.0_DFP) .LT. tol, &
        "nips: integral of z^4")

CONTAINS

! Integral of z^n with the rule in obj
FUNCTION Integral(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! power of z
  REAL(DFP) :: ans
  !! integral
  ans = SUM(obj%points(3, 1:obj%ncol)**n * obj%points(4, 1:obj%ncol))
END FUNCTION Integral

END PROGRAM main
