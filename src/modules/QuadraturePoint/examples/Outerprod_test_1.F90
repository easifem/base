!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Outerprod of two 1D quadrature rules

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: Outerprod
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj1, obj2, ans

! 2 points in x and 3 points in y, both on [-1, 1]
CALL Initiate(obj=obj1, elemType=Line2, domainName="BIUNIT", &
              nips=[2_I4B], quadratureType=qp%GaussLegendre)
CALL Initiate(obj=obj2, elemType=Line2, domainName="BIUNIT", &
              nips=[3_I4B], quadratureType=qp%GaussLegendre)

ans = Outerprod(obj1, obj2)

! Test 1: size of the tensor product rule
CALL OK(ans%txi .EQ. 2_I4B, "Outerprod: txi is 2")
CALL OK(SIZE(ans%points, 2) .EQ. 6_I4B, "Outerprod: 2 x 3 points")

! Test 2: y varies fastest, x is fixed for each block of obj2 points
CALL OK(ALL(ABS(ans%points(1, 1:3) - obj1%points(1, 1)) .LT. tol), &
        "Outerprod: x of the first block")
CALL OK(ALL(ABS(ans%points(2, 4:6) - obj2%points(1, :)) .LT. tol), &
        "Outerprod: y of the second block")

! Test 3: weights are products and sum to the area 4
CALL OK(ABS(ans%points(3, 5) - obj1%points(2, 2) * obj2%points(2, 2)) &
        .LT. tol, "Outerprod: weight is a product")
CALL OK(ABS(SUM(ans%points(3, :)) - 4.0_DFP) .LT. tol, &
        "Outerprod: weights sum to 4")

END PROGRAM main
