!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the mapped points of QuadraturePoint_Tetrahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendreQP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: QuadraturePoint_Tetrahedron
IMPLICIT NONE

! Order 4 uses a Solin rule, order 22 uses the tensor rule.
INTEGER(I4B), PARAMETER :: orders(2) = [4, 22]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A tetrahedron with volume 4 (6 times the volume is 24)
REAL(DFP), PARAMETER :: xij(3, 4) = RESHAPE([ &
  & 1.0_DFP, 1.0_DFP, 1.0_DFP, &
  & 3.0_DFP, 1.0_DFP, 1.0_DFP, &
  & 2.0_DFP, 4.0_DFP, 1.0_DFP, &
  & 1.5_DFP, 2.0_DFP, 5.0_DFP], [3, 4])

CHARACTER(2) :: str
INTEGER(I4B) :: ii
REAL(DFP), ALLOCATABLE :: unit(:, :), q(:, :), expected(:, :)

DO ii = 1, SIZE(orders)
  WRITE (str, "(I0)") orders(ii)

  unit = QuadraturePoint_Tetrahedron(order=orders(ii), &
                        quadType=GaussLegendreQP, refTetrahedron="UNIT")

  ! Test 1: BIUNIT points are 2 * x - 1, the weights are 8 times larger
  BLOCK
    q = QuadraturePoint_Tetrahedron(order=orders(ii), &
                        quadType=GaussLegendreQP, refTetrahedron="BIUNIT")
    expected = unit
    expected(1:3, :) = 2.0_DFP * unit(1:3, :) - 1.0_DFP
    expected(4, :) = 8.0_DFP * unit(4, :)
    CALL OK(MAXVAL(ABS(q - expected)) .LT. tol, "BIUNIT, order "//str)
  END BLOCK

  ! Test 2: with xij, the points are x1 + (x2-x1) x + (x3-x1) y + (x4-x1) z
  BLOCK
    REAL(DFP) :: jac(3, 3)
    q = QuadraturePoint_Tetrahedron(order=orders(ii), &
               quadType=GaussLegendreQP, refTetrahedron="UNIT", xij=xij)
    jac = xij(:, 2:4) - SPREAD(xij(:, 1), 2, 3)
    expected = unit
    expected(1:3, :) = MATMUL(jac, unit(1:3, :)) &
                       + SPREAD(xij(:, 1), 2, SIZE(unit, 2))
    expected(4, :) = 24.0_DFP * unit(4, :)
    CALL OK(MAXVAL(ABS(q - expected)) .LT. tol, "xij, order "//str)
  END BLOCK
END DO

END PROGRAM main
