!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Initiate on a prism, from the order and from nips
!
! The volume is 1/2 for the unit prism and 4 for the biunit prism.
! Test 4 uses a number of points without a rule and prints an error to
! stderr.

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism6
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
TYPE(QuadraturePoint_) :: obj

! Test 1: one order, unit and biunit prism
CALL Initiate(obj=obj, elemType=Prism6, domainName="UNIT", order=2_I4B, &
              quadratureType=gl)
CALL OK(obj%txi .EQ. 3 .AND. ALL([obj%nrow, obj%ncol] .EQ. [4, 6]), &
        "order, unit: size")
CALL OK(ABS(Integral(0_I4B) - 0.5_DFP) .LT. tol, "order, unit: volume")
CALL OK(ABS(Integral(2_I4B) - 1.0_DFP / 6.0_DFP) .LT. tol, &
        "order, unit: integral of z^2")

CALL Initiate(obj=obj, elemType=Prism15, domainName="BIUNIT", &
              order=2_I4B, quadratureType=gl)
CALL OK(ABS(Integral(0_I4B) - 4.0_DFP) .LT. tol, "order, biunit: volume")

! Test 2: order 2 in the triangle and order 6 in z
CALL Initiate(obj=obj, elemType=Prism6, domainName="UNIT", p=2_I4B, &
              q=0_I4B, r=6_I4B, quadratureType1=gl, quadratureType2=gl, &
              quadratureType3=gl)
CALL OK(obj%ncol .EQ. &
        GetTotalQuadraturePoints(elemType=Prism6, p=2_I4B, q=0_I4B, &
                                 r=6_I4B, quadratureType1=gl, &
                                 quadratureType2=gl, quadratureType3=gl), &
        "p, q, r: same size as GetTotalQuadraturePoints")
CALL OK(ABS(Integral(6_I4B) - 1.0_DFP / 14.0_DFP) .LT. tol, &
        "p, q, r: integral of z^6")

! Test 3: 4 points in the triangle and 2 in z, on a sheared prism
BLOCK
  REAL(DFP) :: xij(3, 6)
  xij = RefCoord_Prism("UNIT")
  xij(1, :) = 2.0_DFP * xij(1, :) + xij(3, :)
  CALL Initiate(obj=obj, elemType=Prism6, domainName="UNIT", &
                nipsx=[4_I4B], nipsy=[1_I4B], nipsz=[2_I4B], &
                quadratureType1=gl, quadratureType2=gl, &
                quadratureType3=gl, xij=xij)
  CALL OK(ALL([obj%nrow, obj%ncol] .EQ. [4, 8]), "nips, xij: size")
  CALL OK(ABS(Integral(0_I4B) - 1.0_DFP) .LT. tol, "nips, xij: volume")
END BLOCK

! Test 4: the triangle has no rule with 5 points
CALL Initiate(obj=obj, elemType=Prism6, domainName="UNIT", nips=[5_I4B], &
              quadratureType=gl)
CALL OK(.NOT. ALLOCATED(obj%points) .AND. obj%txi .EQ. 0, &
        "nips without a rule: obj is empty")

! Test 5: order 22 is above the economical triangle rules
CALL Initiate(obj=obj, elemType=Prism6, domainName="UNIT", order=22_I4B, &
              quadratureType=gl)
CALL OK(ABS(Integral(22_I4B) - 1.0_DFP / 46.0_DFP) .LT. tol, &
        "order 22: integral of z^22")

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
