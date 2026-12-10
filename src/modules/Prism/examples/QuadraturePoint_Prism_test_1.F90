!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: The quadrature routines of a prism return no points
!
! An error message goes to stderr in each test.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: QuadraturePoint_Prism
USE PrismInterpolationUtility, ONLY: TensorQuadraturePoint_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), ALLOCATABLE :: x(:, :)
INTEGER(I4B), PARAMETER :: n(1) = [2_I4B]

! Test 1: QuadraturePoint_Prism from the order
x = QuadraturePoint_Prism(order=2_I4B, quadType=GaussLegendre, &
                          refPrism="UNIT")
CALL CheckEmpty("points from order")

! Test 2: QuadraturePoint_Prism from the number of points
x = QuadraturePoint_Prism(nips=n, quadType=GaussLegendre, refPrism="UNIT")
CALL CheckEmpty("points from nips")

! Test 3: TensorQuadraturePoint_Prism from the order
x = TensorQuadraturePoint_Prism(order=2_I4B, quadType=GaussLegendre, &
                                refPrism="UNIT")
CALL CheckEmpty("tensor points from order")

! Test 4: TensorQuadraturePoint_Prism from the number of points
x = TensorQuadraturePoint_Prism(nipsx=n, nipsy=n, nipsz=n, &
                                quadType=GaussLegendre, refPrism="UNIT")
CALL CheckEmpty("tensor points from nips")

CONTAINS

! Checks that x has 4 rows and no columns
SUBROUTINE CheckEmpty(label)
  CHARACTER(*), INTENT(IN) :: label
  !! Label of the check
  LOGICAL :: isok
  isok = ALLOCATED(x)
  IF (isok) isok = ALL(SHAPE(x) .EQ. [4, 0])
  CALL OK(isok, label//": shape is (4, 0)")
  IF (ALLOCATED(x)) DEALLOCATE (x)
END SUBROUTINE CheckEmpty

END PROGRAM main
