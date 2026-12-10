!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Quadrature points of a Pyramid are empty, not implemented
!
! An error message goes to stderr in each test.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: QuadraturePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: TensorQuadraturePoint_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nips(1) = 2
REAL(DFP), ALLOCATABLE :: q(:, :)

! Test 1: quadrature points from an order
q = QuadraturePoint_Pyramid(order=2_I4B, quadType=GaussLegendre, &
                            refPyramid="BIUNIT")
CALL CheckEmpty("QuadraturePoint_Pyramid: order")

! Test 2: quadrature points from a number of points
q = QuadraturePoint_Pyramid(nips=nips, quadType=GaussLegendre, &
                            refPyramid="BIUNIT")
CALL CheckEmpty("QuadraturePoint_Pyramid: nips")

! Test 3: tensor-product quadrature points from an order
q = TensorQuadraturePoint_Pyramid(order=2_I4B, quadType=GaussLegendre, &
                                  refPyramid="BIUNIT")
CALL CheckEmpty("TensorQuadraturePoint_Pyramid: order")

! Test 4: tensor-product quadrature points from numbers of points
q = TensorQuadraturePoint_Pyramid(nipsx=nips, nipsy=nips, nipsz=nips, &
                                  quadType=GaussLegendre, &
                                  refPyramid="BIUNIT")
CALL CheckEmpty("TensorQuadraturePoint_Pyramid: nips")

CONTAINS

SUBROUTINE CheckEmpty(msg)
  CHARACTER(*), INTENT(IN) :: msg
  LOGICAL :: isok

  isok = ALLOCATED(q)
  IF (isok) isok = ALL(SHAPE(q) .EQ. [4, 0])
  CALL OK(isok, msg)
  IF (ALLOCATED(q)) DEALLOCATE (q)
END SUBROUTINE CheckEmpty

END PROGRAM main
