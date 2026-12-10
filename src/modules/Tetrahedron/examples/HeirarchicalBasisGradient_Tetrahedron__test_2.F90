!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing HeirarchicalBasisGradient_Tetrahedron_ with one order

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Tetrahedron_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: np = 2
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xu(3, np), xb(3, np)

xu(:, 1) = [0.1_DFP, 0.2_DFP, 0.3_DFP]
xu(:, 2) = [0.3_DFP, 0.15_DFP, 0.25_DFP]
xb = 2.0_DFP * xu - 1.0_DFP

! Tests 1 and 2: the routine gives the same values as the function that
! takes one order per edge and facet
CALL Check(order=2_I4B, x=xu, ref="UNIT", label="order 2, UNIT")
CALL Check(order=4_I4B, x=xb, ref="BIUNIT", label="order 4, BIUNIT")

! Test 3: order 1 has the vertex modes only. On UNIT, mode 1 is
! 1 - x - y - z, and modes 2 to 4 are x, y and z.
BLOCK
  REAL(DFP) :: g(np, 4, 3), expected(4, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  g = 0.0_DFP
  CALL HeirarchicalBasisGradient_Tetrahedron_(order=1_I4B, xij=xu, &
         refTetrahedron="UNIT", ans=g, dim1=dim1, dim2=dim2, dim3=dim3)

  expected = 0.0_DFP
  expected(1, :) = -1.0_DFP
  expected(2, 1) = 1.0_DFP
  expected(3, 2) = 1.0_DFP
  expected(4, 3) = 1.0_DFP

  CALL OK(MAXVAL(ABS(g(1, :, :) - expected)) .LT. tol .AND. &
          MAXVAL(ABS(g(2, :, :) - expected)) .LT. tol, "order 1, UNIT")
END BLOCK

CONTAINS

SUBROUTINE Check(order, x, ref, label)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the basis
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points
  CHARACTER(*), INTENT(IN) :: ref
  !! reference tetrahedron
  CHARACTER(*), INTENT(IN) :: label
  !! name of the check

  REAL(DFP), PARAMETER :: guard = -99.0_DFP
  REAL(DFP), ALLOCATABLE :: g(:, :, :), g0(:, :, :)
  INTEGER(I4B) :: n, dim1, dim2, dim3

  n = (order + 1) * (order + 2) * (order + 3) / 6

  ! ans is larger than needed, the routine must not touch the rest
  ALLOCATE (g(np + 1, n + 1, 3), g0(np, n, 3))
  g = guard

  CALL HeirarchicalBasisGradient_Tetrahedron_(order=order, xij=x, &
           refTetrahedron=ref, ans=g, dim1=dim1, dim2=dim2, dim3=dim3)

  g0 = HeirarchicalBasisGradient_Tetrahedron(order=order, pe1=order, &
         pe2=order, pe3=order, pe4=order, pe5=order, pe6=order, &
         ps1=order, ps2=order, ps3=order, ps4=order, xij=x, &
         refTetrahedron=ref)

  CALL OK(dim1 .EQ. np .AND. dim2 .EQ. n .AND. dim3 .EQ. 3, &
          label//": dimensions")
  CALL OK(MAXVAL(ABS(g(1:np, 1:n, :) - g0)) .LT. tol, label//": values")
  CALL OK(ALL(g(np + 1, :, :) .EQ. guard) .AND. &
          ALL(g(:, n + 1, :) .EQ. guard), label//": rest of ans")
END SUBROUTINE Check

END PROGRAM main
